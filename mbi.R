# Mazzulla Ball Index (MBI) v6
# Scores all 30 NBA teams on how closely they play to Joe Mazzulla's ideal, then
# builds the website: index.html plus one leaderboard page per season.
#
# To update the site: run this whole script from the project folder, then push to GitHub.

# install.packages(c("hoopR", "dplyr", "tidyr", "readr"))
library(hoopR)
library(dplyr)
library(tidyr)

# ==============================================================================
# PART 1: SETTINGS
# ==============================================================================

options(timeout = 600)     # seconds per download; R's default of 60 is too short

# Seasons are labeled by their ending year, so 2027 means 2026-27.
first_season   <- 2023     # Mazzulla's first season as head coach
current_season <- 2027     # change this when a new season starts

# NBA Cup finals don't count in regular-season stats. Add each new one here.
cup_finals <- c(401607495, 401734908, 401809839, 401909456)

# The MBI definition. direction = -1 means lower is better.
mbi_weights <- tribble(
  ~stat,             ~label,                 ~weight, ~direction, ~pillar,
  "oreb_pct",        "OREB%",                  0.12 ,          1, "Possessionmaxxing",
  "tov_pct",         "TOV%",                   0.12 ,         -1, "Possessionmaxxing",
  "opp_oreb_pct",    "Opp OREB%",              0.12 ,         -1, "Possessionmaxxing",
  "opp_tov_pct",     "Opp TOV%",               0.12 ,          1, "Possessionmaxxing",
  "two_for_one",     "2-for-1 Rate",           0.02,           1, "Possessionmaxxing",
  "fg3a_rate",       "3PA Rate",               0.20,           1, "Killer Whale Offense",
  "isolation",       "ISO Rate",               0.08,           1, "Killer Whale Offense",
  "ft_pct",          "FT%",                    0.02,           1, "Killer Whale Offense",
  "opp_paint_share", "Opp Paint FGA%",         0.15,          -1, "The Bench Rule",
  "opp_trans_rate",  "Opp Transition%",        0.05,          -1, "The Bench Rule"
)
stopifnot(isTRUE(all.equal(sum(mbi_weights$weight), 1)))

# ESPN and the NBA abbreviate six teams differently. Everything here uses the NBA's.
to_nba <- c(GS = "GSW", NO = "NOP", NY = "NYK", SA = "SAS", UTAH = "UTA", WSH = "WAS")
nba_abbr <- function(x) coalesce(unname(to_nba[x]), x)

season_label <- function(year) paste0(year - 1, "-", substr(year, 3, 4))   # 2027 -> "2026-27"

# Reads a data file straight from the project behind hoopR.
read_release <- function(path) {
  con <- url(paste0("https://github.com/sportsdataverse/sportsdataverse-data/",
                    "releases/download/", path, ".rds"))
  on.exit(close(con))
  as_tibble(readRDS(con))
}

# ==============================================================================
# PART 2: CALCULATE ONE SEASON'S STATS
# ==============================================================================

# ---- Record, net rating, and the box score stats -----------------------------

# The NBA's own net ratings, turnovers and possession counts
get_official <- function(year) {
  nba <- read_release(paste0("nba_stats_team_season_stats/team_season_stats_", year)) |>
    filter(season_type == "regular-season", per_mode == "totals")
  opponents <- nba |>
    filter(measure_type == "opponent") |>
    select(name = team_name, opp_tov, opp_pts)
  turnovers <- nba |>
    filter(measure_type == "base") |>
    select(name = team_name, tov)

  official <- nba |>
    filter(measure_type == "advanced") |>
    select(name = team_name, net_rating, def_rating, poss) |>
    left_join(turnovers, by = "name") |>
    left_join(opponents, by = "name") |>
    mutate(across(-name, as.numeric)) |>
    transmute(
      name, net_rating, tov, poss, opp_tov,
      # Defensive rating is points allowed per 100 opponent possessions, so points
      # divided by rating gives those possessions
      opp_poss = 100 * opp_pts / def_rating
    )
  if (nrow(official) != 30) stop("Official NBA stats didn't download for ", season_label(year), ".")
  official
}

# ---- Running out the clock ---------------------------------------------------
# A team that's up big at the end will often let the shot clock expire instead of
# shooting. It isn't trying to use that possession, so it's left out of TOV% and Opp TOV%.
# Counted here: shot clock violations by a team leading by 7 or more in the last two
# minutes of the fourth quarter or overtime.

get_runouts <- function(pbp) {
  runouts <- pbp |>
    filter(type_text == "Shot Clock Turnover", period_number >= 4) |>
    mutate(
      home         = team_id == home_team_id,
      opp_id       = if_else(home, away_team_id, home_team_id),
      lead         = if_else(home, home_score - away_score, away_score - home_score),
      seconds_left = 60 * as.numeric(clock_minutes) + as.numeric(clock_seconds)
    ) |>
    filter(lead >= 7, seconds_left <= 120)
  if (nrow(runouts) == 0) message("No run-out possessions found. Fine in week one, worth checking later.")

  # Every team gets a row, even with none
  tibble(team_id = 1:30) |>
    left_join(count(runouts, team_id, name = "runouts"), by = "team_id") |>
    left_join(count(runouts, team_id = opp_id, name = "opp_runouts"), by = "team_id") |>
    mutate(across(-team_id, \(x) coalesce(x, 0L)))
}

get_team_rates <- function(year, pbp) {
  box <- load_nba_team_box(seasons = year) |>
    as_tibble() |>
    filter(season_type == 2, !game_id %in% cup_finals, team_id <= 30) |>  # drops All-Star teams
    transmute(
      game_id, game_date, team_id, name = team_display_name,
      team = nba_abbr(team_abbreviation),
      pts  = team_score,
      fga  = field_goals_attempted,
      fg3a = three_point_field_goals_attempted,
      ftm  = free_throws_made,
      fta  = free_throws_attempted,
      oreb = offensive_rebounds,
      dreb = defensive_rebounds
    )
  if (nrow(box) == 0) stop("Box scores didn't download for ", season_label(year), ".")

  # Self-join: put the opponent's numbers on the same row
  opp <- box |>
    select(game_id, opp_id = team_id, pts, oreb, dreb) |>
    rename_with(\(x) paste0("opp_", x), c(pts, oreb, dreb))

  games <- box |>
    inner_join(opp, by = "game_id", relationship = "many-to-many") |>
    filter(team_id != opp_id)       # drop the rows where a team met itself
  stopifnot(nrow(games) == nrow(box))

  # Season totals first, then rates
  games |>
    group_by(team_id, team) |>
    summarise(
      name = last(name), through = max(as.Date(game_date)),
      w = sum(pts > opp_pts), l = sum(pts < opp_pts),
      across(c(pts:dreb, opp_pts:opp_dreb), sum), .groups = "drop"
    ) |>
    mutate(
      # Players' rebounds only. The NBA's OREB% also counts team rebounds, so it's higher.
      oreb_pct     = oreb / (oreb + opp_dreb),
      opp_oreb_pct = opp_oreb / (opp_oreb + dreb),
      fg3a_rate    = fg3a / fga,
      ft_pct       = ftm / fta
    ) |>
    left_join(get_official(year), by = "name") |>
    left_join(get_runouts(pbp), by = "team_id") |>
    mutate(
      # A run-out possession comes off both the turnovers and the possessions
      tov_pct     = (tov - runouts) / (poss - runouts),
      opp_tov_pct = (opp_tov - opp_runouts) / (opp_poss - opp_runouts)
    )
}

# ---- Opponent paint share from play-by-play ----------------------------------
# Coordinates are in feet from center court, with baselines at x = +/-47.
# The paint is 16 ft wide and reaches 19 ft out: |x| >= 28 and |y| <= 8.

get_paint_share <- function(year, pbp) {
  shots <- filter(pbp, is_field_goal)

  # Since 2025-26, missed end-of-quarter heaves don't count as shots
  if (year >= 2026) shots <- filter(shots, !(is_end_period_heave & !is_made_shot))

  shots |>
    mutate(
      defense_id = if_else(team_id == home_team_id, away_team_id, home_team_id),
      paint      = abs(coordinate_x) >= 28 & abs(coordinate_y) <= 8
    ) |>
    group_by(team_id = defense_id) |>
    summarise(opp_paint_share = mean(paint, na.rm = TRUE))
}

# ---- Isolation rate -----------------------------------------------------------
# Share of a team's plays that are isolations, whether or not they score. It's the
# closest free stat to hunting a mismatch, because a ball handler who gets a switch,
# resets and then attacks counts as isolating. No free data records the screen itself.

get_isolation <- function(year) {
  read_release(paste0("nba_playtype/nba_playtype_", year)) |>
    transmute(
      team = nba_abbr(team_abbreviation), team_nba_id = as.numeric(team_id),
      isolation = off_freq_Isolation
    )
}

# ---- Possession log ----------------------------------------------------------
# One row per possession, used for the next two stats.

get_possessions <- function(year) {
  read_release(paste0("nba_stats_possessions/nba_possessions_", year)) |>
    filter(grepl("^0*22", game_id), count_as_possession)   # 22 = regular season
}

# ---- 2-for-1 rate ------------------------------------------------------------
# A chance is getting the ball with 30 to 45 seconds left in one of the first three
# quarters. It counts as taken if the team shoots, or draws free throws, with at least
# 27 seconds left, which leaves time to get the ball back (the shot clock is 24).

get_two_for_one <- function(possessions) {
  possessions |>
    filter(period <= 3, between(change_clock, 30, 45)) |>
    mutate(
      shot_early = first_shot_clock >= 27,
      fouled     = fta > 0 & end_seconds_remaining >= 27,
      took_it    = (shot_early | fouled) %in% TRUE     # no shot at all counts as FALSE
    ) |>
    group_by(team_nba_id = as.numeric(offense_team_id)) |>
    summarise(two_for_one = mean(took_it))
}

# ---- Opponent transition rate ------------------------------------------------

get_transition <- function(possessions) {
  possessions |>
    group_by(team_nba_id = as.numeric(defense_team_id)) |>
    summarise(opp_trans_rate = mean(is_transition %in% TRUE))
}

# ---- Put one season together -------------------------------------------------

calculate_season <- function(year) {
  message("Calculating ", season_label(year), "...")
  pbp <- load_nba_pbp(seasons = year)
  if (nrow(pbp) == 0) stop("Play-by-play didn't download for ", season_label(year), ".")
  pbp <- pbp |>
    as_tibble() |>
    filter(season_type == 2, !game_id %in% cup_finals)

  possessions <- get_possessions(year)

  stats <- get_team_rates(year, pbp) |>
    inner_join(get_paint_share(year, pbp), by = "team_id") |>
    inner_join(get_isolation(year), by = "team") |>
    inner_join(get_two_for_one(possessions), by = "team_nba_id") |>
    inner_join(get_transition(possessions), by = "team_nba_id") |>
    select(team, name, through, w, l, net_rating, all_of(mbi_weights$stat))

  stopifnot(nrow(stats) == 30, !anyNA(stats))
  stats
}

# Finished seasons never change, so they're saved in data/ and reused.
# Delete a season's file to recalculate it.
get_season <- function(year) {
  file <- file.path("data", paste0(season_label(year), ".csv"))
  if (year < current_season && file.exists(file)) {
    return(readr::read_csv(file, show_col_types = FALSE))
  }
  stats <- calculate_season(year)
  readr::write_csv(stats, file)
  stats
}

# ==============================================================================
# PART 3: SCORE A SEASON
# ==============================================================================

# Returns one row per team per stat
score_long <- function(stats) {
  stats |>
    pivot_longer(all_of(mbi_weights$stat), names_to = "stat", values_to = "value") |>
    left_join(mbi_weights, by = "stat") |>
    group_by(stat) |>
    mutate(
      z      = direction * (value - mean(value)) / sd(value),
      z      = pmin(pmax(z, -2), 2),      # cap at +/-2
      points = 25 * weight * z            # points this stat adds or subtracts
    ) |>
    ungroup()
}

# Scores each category on the same scale as the MBI: 50 = average, 100 = ideal.
# Dividing by the category's total weight is what puts them on that scale, and it
# means the MBI is the weighted average (50/30/20) of the three category scores.
score_pillars <- function(long) {
  long |>
    group_by(team, pillar) |>
    summarise(score = 50 + sum(points) / sum(weight), .groups = "drop")
}

# Returns one row per team, best score first
score_season <- function(stats) {
  scores <- score_long(stats) |> group_by(team) |> summarise(mbi = 50 + sum(points))
  stats |>
    left_join(scores, by = "team") |>
    arrange(desc(mbi)) |>
    mutate(rank = row_number(), .before = 1)
}

# ==============================================================================
# PART 4: BUILD THE WEB PAGES
# ==============================================================================

# Swaps every {{name}} in a template for the value you give it
fill <- function(template, ...) {
  values <- list(...)
  for (n in names(values)) {
    template <- gsub(paste0("{{", n, "}}"), values[[n]], template, fixed = TRUE)
  }
  template
}

collapse  <- function(x) paste(x, collapse = "\n")
nice_date <- function(d) paste0(format(d, "%B "), as.integer(format(d, "%d")), format(d, ", %Y"))
pct_text  <- function(x) paste0(format(100 * x, trim = TRUE, drop0trailing = TRUE), "%")

# Wraps any page's content in the shared <head>, fonts and styles
page <- function(title, description, root, body) {
  fill(r"(<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>{{title}}</title>
<meta name="description" content="{{description}}">
<link rel="stylesheet" href="{{root}}assets/style.css?v={{version}}">
</head>
<body>
{{body}}
</body>
</html>)", title = title, description = description, root = root, body = body,
     # Changes whenever style.css does, so browsers don't keep using an old copy
     version = substr(tools::md5sum("assets/style.css"), 1, 8))
}

# ---- Leaderboard page --------------------------------------------------------

# Cell color: g1-g4 = better than average, b1-b4 = worse, blank = close to average
shade <- function(z) {
  level <- pmin(floor(abs(z) / 0.5), 4)
  ifelse(level == 0, "", paste0(ifelse(z > 0, "g", "b"), level))
}

header_cell <- function(label, class = "") {
  sprintf('<th scope="col" class="%s"><button type="button">%s</button></th>', class, label)
}

standardize <- function(x) (x - mean(x)) / sd(x)

build_leaderboard <- function(year, stats, all_years) {
  # Scores are shaded like the stats: by standard deviations from that season's average
  scored <- score_season(stats) |> mutate(mbi_z = standardize(mbi))
  long   <- score_long(stats)
  pillar_scores <- score_pillars(long) |>
    group_by(pillar) |>
    mutate(z = standardize(score)) |>
    ungroup()

  rows <- vapply(seq_len(nrow(scored)), function(i) {
    t     <- scored[i, ]
    cells <- long[long$team == t$team, ]          # already in mbi_weights order
    scores <- pillar_scores[pillar_scores$team == t$team, ]
    shown <- sprintf("%.1f", 100 * cells$value) 
    stat_cells <- sprintf('<td class="%s" data-value="%.5f">%s</td>', shade(cells$z), cells$value,
                          shown)

    # Add each category's score after its last stat
    pillar_cells <- vapply(unique(cells$pillar), function(p) {
      score <- scores$score[scores$pillar == p]
      color <- shade(scores$z[scores$pillar == p])
      collapse(c(stat_cells[cells$pillar == p],
                 sprintf('<td class="score %s" data-value="%.5f">%.1f</td>', color, score, score)))
    }, character(1))
    collapse(c(
      "<tr>",
      sprintf('<td class="rank" data-value="%d">%d</td>', t$rank, t$rank),
      sprintf('<th scope="row" data-value="%s"><span class="full">%s</span><span class="short">%s</span></th>',
              t$name, t$name, t$team),
      sprintf('<td data-value="%d">%d</td>', as.integer(c(t$w, t$l)), as.integer(c(t$w, t$l))),
      sprintf('<td data-value="%.5f">%s</td>', t$net_rating, sub("-", "&minus;", sprintf("%+.1f", t$net_rating))),
      pillar_cells,
      sprintf('<td class="mbi %s" data-value="%.5f">%.1f</td>', shade(t$mbi_z), t$mbi, t$mbi),
      "</tr>"))
  }, character(1))

  pillars <- mbi_weights |>
    mutate(pillar = factor(pillar, unique(pillar))) |>
    group_by(pillar) |>
    summarise(n = n() + 1, weight = sum(weight),      # + 1 for the category score column
              headers = collapse(c(header_cell(label), header_cell("Score", "score"))))

  season_links <- vapply(rev(all_years), function(y) {
    if (y == year) sprintf('<span aria-current="page">%s</span>', season_label(y))
    else sprintf('<a href="%s.html">%s</a>', season_label(y), season_label(y))
  }, character(1))

  through <- max(as.Date(stats$through))
  body <- fill(r"(<header class="bar">
<a class="home" href="../index.html">Mazzulla Ball Index</a>
<nav aria-label="Seasons">{{seasons}}</nav>
</header>
<main class="wide">
<h1>{{season}} Leaderboard</h1>
<p class="lede">{{when}} Click any column heading to sort by it, and click again to reverse the order.</p>
<div class="key"><span><i class="g3"></i>Closer to the ideal than average</span><span><i class="b3"></i>Further from it</span></div>
<div class="scroll" tabindex="0" role="region" aria-label="{{season}} Leaderboard">
<table class="board">
<thead>
<tr class="groups"><td class="rank"></td><td colspan="4"></td>{{groups}}<td></td></tr>
<tr>{{headers}}</tr>
</thead>
<tbody>
{{rows}}
</tbody>
</table>
</div>
<section class="notes">
<h2>Reading the Columns</h2>
<dl>
<div><dt>Net Rating</dt><dd>Points scored minus points allowed per 100 possessions, from the NBA's official stats. It isn't part of the MBI.</dd></div>
<div><dt>OREB% and Opp OREB%</dt><dd>Share of available offensive rebounds grabbed, by the team and by its opponents. The NBA also counts team rebounds, such as misses that go out of bounds, so its numbers run 4 to 5 points higher.</dd></div>
<div><dt>TOV% and Opp TOV%</dt><dd>Turnovers per 100 possessions, by the team and by its opponents. Shot clock violations by a team running out the clock on a win don't count.</dd></div>
<div><dt>2-for-1 Rate</dt><dd>How often a team that gets the ball with 30 to 45 seconds left in one of the first three quarters shoots early enough to get it back.</dd></div>
<div><dt>3PA Rate</dt><dd>Share of the team's shots that are threes.</dd></div>
<div><dt>ISO Rate</dt><dd>Share of the team's plays that are isolations, whether or not they score.</dd></div>
<div><dt>FT%</dt><dd>Free throws made out of free throws taken.</dd></div>
<div><dt>Opp Paint FGA%</dt><dd>Share of opponents' shots that come from the paint.</dd></div>
<div><dt>Opp Transition%</dt><dd>Share of opponents' possessions that come in transition.</dd></div>
<div><dt>Score</dt><dd>How the team rates in that category alone, on the same scale as the MBI. Each stat counts by its weight within the category.</dd></div>
<div><dt>MBI</dt><dd>The average of the three category scores, weighted 50, 30 and 20. 50 is an average team that season. 100 means at least two standard deviations better than average in all ten stats.</dd></div>
</dl>
</section>
</main>
<script src="../assets/sort.js"></script>)",
    seasons = collapse(season_links),
    season  = season_label(year),
    when    = if (year == current_season) paste0("Regular season through ", nice_date(through), ".")
              else "Full regular season.",
    groups  = collapse(sprintf('<th scope="colgroup" colspan="%.0f" class="p%d">%s <b>%s</b></th>',
                               pillars$n, seq_len(nrow(pillars)), pillars$pillar, pct_text(pillars$weight))),
    headers = collapse(c(
      header_cell("#", "rank"), header_cell("Team", "team"),
      header_cell("W"), header_cell("L"), header_cell("Net Rating"),
      pillars$headers, header_cell("MBI", "mbi"))),
    rows    = collapse(rows))

  writeLines(
    page(paste(season_label(year), "Mazzulla Ball Index"),
         paste("All 30 NBA teams ranked by the Mazzulla Ball Index,", season_label(year)), "../", body),
    file.path("seasons", paste0(season_label(year), ".html")), useBytes = TRUE)
}

# ---- Home page ---------------------------------------------------------------

# What each stat's pop-up says. top and bottom are the two halves of its fraction.
# If you change how a stat is calculated in Part 2, update its text here too.
stat_help <- tribble(
  ~stat, ~full_name, ~top, ~bottom, ~detail,

  "oreb_pct", "Offensive Rebound Percentage",
  "Offensive rebounds", "Offensive rebounds + opponents' defensive rebounds",
  "<p>The bottom is every rebound players grabbed on the team's own misses. The result is the share it got back.</p><p>Only rebounds by players count. The NBA's version also includes team rebounds, such as misses that go out of bounds, so its numbers run 4 to 5 points higher.</p>",

  "tov_pct", "Turnover Percentage",
  "Turnovers", "Possessions",
  "<p>Shot clock violations count, except when a team is just running out the clock. If it leads by 7 or more in the last two minutes, the violation and its possession are left out.</p><p>Turnovers and possessions are the NBA's official counts, so without those run-outs this would match NBA.com.</p>",

  "opp_oreb_pct", "Opponent Offensive Rebound Percentage",
  "Opponents' offensive rebounds", "Opponents' offensive rebounds + the team's defensive rebounds",
  "<p>The same calculation as OREB%, at the other end. It's the share of opponents' misses that they got back, and again only rebounds by players count.</p>",

  "opp_tov_pct", "Opponent Turnover Percentage",
  "Opponents' turnovers", "Opponents' possessions",
  "<p>Drawing an offensive foul counts here, because every one is a turnover. That covers taking charges and fighting through illegal screens.</p><p>This is the same calculation as TOV% at the other end. When an opponent is up 7 or more in the last two minutes and lets the shot clock expire, that isn't a possession the defense won, so it's left out too.</p>",

  "two_for_one", "Two-for-One Rate",
  "Two-for-ones taken", "Chances at a two-for-one",
  "<p>Shoot early enough near the end of a quarter and you get the ball back for a second shot, while the other team gets only one.</p><p>A chance is getting the ball with 30 to 45 seconds left in one of the first three quarters. It counts as taken if the team shoots or draws free throws with at least 27 seconds left. Whether the shot goes in doesn't matter.</p><p>Teams only get about two chances a game, so this moves around more than the other stats. That's why it counts for so little.</p>",

  "fg3a_rate", "Three-Point Attempt Rate",
  "Three-point attempts", "All field goal attempts",
  "<p>This only counts how often a team shoots threes. Whether they go in doesn't matter.</p>",

  "isolation", "Isolation Rate",
  "Isolation plays", "All of the team's plays",
  "<p>This is the MBI's stand-in for hunting mismatches. It measures how often a team goes one-on-one, not how well it scores when it does.</p><p>A ball handler who comes off a screen, resets and then attacks counts as an isolation, so this includes many of the switches teams hunt for. It also counts isolations with no screen at all, because no free data records ball screens. It misses attacks straight off the screen and mismatches that end in a pass.</p><p>Players with only a few isolations are left out, so the numbers won't exactly match NBA.com's isolation page.</p>",

  "ft_pct", "Free Throw Percentage",
  "Free throws made", "Free throws attempted",
  "<p>This is the only stat here that depends on whether the team makes its shots.</p>",

  "opp_paint_share", "Opponent Paint Attempt Percentage",
  "Opponents' shots from the paint", "All opponents' field goal attempts",
  "<p>The paint is the full lane, 16 feet wide and 19 feet out from the baseline, including the restricted area. Shot locations come from the play-by-play.</p><p>Missed heaves at the end of quarters are left out from 2025-26 on, when the NBA stopped counting them as shots.</p>",

  "opp_trans_rate", "Opponent Transition Percentage",
  "Opponents' transition possessions", "All opponents' possessions",
  "<p>A possession is in transition when the first shot goes up within 8 seconds. It has to start from a rebound, a live-ball turnover or a made basket. Possessions after a timeout or other stoppage never count, and neither do ones that end without a shot.</p>"
)
stopifnot(setequal(stat_help$stat, mbi_weights$stat))

# What each category's pop-up says
pillar_help <- tribble(
  ~pillar, ~detail,
  "Possessionmaxxing",
  r"(<p>Mazzulla is locked in on winning the shot margin every game: grab the rebounds, protect the ball, take it away, and finish with more shots than the other team (<a href="https://www.nbcsportsboston.com/nba/boston-celtics/jaylen-brown-fight-magic-playoff-series/705573/">NBC Sports Boston</a>).</p>)",
  "Killer Whale Offense",
  r"(<p>Mazzulla's own name for it. He had the Celtics study how orcas hunt seals as a group, then built the offense around it (<a href="https://www.cbsnews.com/boston/news/jaylen-brown-celtics-killer-whale-mentality-hot-ones-nba">CBS Boston</a>).</p>)",
  "The Bench Rule",
  r"(<p>Mazzulla's own phrase. Nobody gets a free shot in front of Boston's bench, so he once jumped out to contest an opponent's three during a timeout. On defense, that means nothing easy (<a href="https://www.cbsnews.com/boston/news/joe-mazzulla-told-to-stop-blocking-opponents-shots">CBS Boston</a>).</p>)"
)
stopifnot(setequal(pillar_help$pillar, mbi_weights$pillar))

# One hidden pop-up per stat. A tile opens the pop-up whose id matches its popovertarget.
build_popups <- function() {
  info    <- left_join(mbi_weights, stat_help, by = "stat")
  formula <- ifelse(info$top == "", "", sprintf(
    '<p class="formula"><span>%s</span><span class="sr"> divided by </span><span>%s</span></p>',
    info$top, info$bottom))
  better  <- paste0(ifelse(info$direction == 1, "Higher", "Lower"), " is better.",
                    ifelse(info$top == "", "", " Uses season totals, not an average of each game."))
  collapse(sprintf(
    r"(<dialog popover class="popup" id="about-%s" aria-labelledby="title-%s">
<header class="p%d"><div><h3 id="title-%s">%s</h3><p>%s of the MBI</p></div>
<button type="button" popovertarget="about-%s" popovertargetaction="hide" aria-label="Close" autofocus>&times;</button></header>
<div class="text">%s%s<p class="better">%s</p></div>
</dialog>)",
    info$stat, info$stat, match(info$pillar, unique(info$pillar)), info$stat, info$full_name,
    pct_text(info$weight), info$stat, formula, info$detail, better))
}

# The same for the three categories. Their pop-ups are named category-1 to category-3.
build_pillar_popups <- function() {
  info <- mbi_weights |>
    summarise(weight = sum(weight), .by = pillar) |>
    left_join(pillar_help, by = "pillar")
  n <- seq_len(nrow(info))
  collapse(sprintf(
    r"(<dialog popover class="popup" id="category-%d" aria-labelledby="category-title-%d">
<header class="p%d"><div><h3 id="category-title-%d">%s</h3><p>%s of the MBI</p></div>
<button type="button" popovertarget="category-%d" popovertargetaction="hide" aria-label="Close" autofocus>&times;</button></header>
<div class="text">%s</div>
</dialog>)",
    n, n, n, n, info$pillar, pct_text(info$weight), n, info$detail))
}

build_index <- function(all_stats) {
  w    <- setNames(mbi_weights$weight, mbi_weights$stat)
  tile <- function(stat, text, class = "") {
    row <- mbi_weights[mbi_weights$stat == stat, ]
    sprintf('<button type="button" class="tile%s" popovertarget="about-%s" style="flex-grow:%s"><b>%s</b><strong>%s</strong>%s</button>',
            class, stat, 100 * row$weight, pct_text(row$weight), row$label,
            if (text == "") "" else paste0("<span>", text, "</span>"))
  }

  cards <- vapply(rev(names(all_stats)), function(y) {
    scored <- score_season(all_stats[[y]])
    top    <- head(scored, 3)
    fill(r"(<a class="season{{now}}" href="seasons/{{season}}.html">
<h3>{{season}}</h3>
<p>{{status}}</p>
<ol>{{top}}</ol>
</a>)",
      now    = if (as.integer(y) == current_season) " now" else "",
      season = season_label(as.integer(y)),
      status = if (as.integer(y) == current_season)
                 paste("In progress, through", nice_date(max(as.Date(scored$through)))) else "Final",
      top    = collapse(sprintf("<li><span>%s</span><b>%.1f</b></li>", top$name, top$mbi)))
  }, character(1))

  body <- fill(r"(<main>
<header class="intro">
<h1>Mazzulla Ball Index</h1>
<p class="lede">Which NBA team plays the most like Joe Mazzulla's ideal squad? The MBI scores all 30 on the things his Celtics chase: extra possessions, more threes, and nothing easy at the other end.</p>
<figure>
<img src="assets/mazzulla.jpg" width="960" height="672" alt="Celtics coach Joe Mazzulla talking to his team on the sideline">
<figcaption>
<p>Joe Mazzulla coaching the Celtics to a 112&ndash;98 win over the Washington Wizards in Washington, D.C. (December 2024).</p>
<p>Photo: <a href="https://commons.wikimedia.org/wiki/File:Celtics_at_Wizards_2024-12-046_(cropped)_(cropped).jpg">Hameltion</a>, <a href="https://creativecommons.org/licenses/by-sa/4.0">CC BY-SA 4.0</a>, via Wikimedia Commons. Cropped.</p>
</figcaption>
</figure>
<div class="mazz" aria-live="polite">
<p>&ldquo;We're all going to be dead soon ... so there's zero pressure.&rdquo;</p>
<p>Joe Mazzulla, on the pressure facing the 2024-25 Celtics (<a href="https://www.nbcsportsboston.com/nba/boston-celtics/joe-mazzulla-pressure/659476/">NBC Sports Boston</a>)</p>
</div>
<script src="assets/mazzullaisms.js"></script>
<div class="next">
<h2 id="score">What Goes Into the Score</h2>
<p>Ten stats in three categories, sized here by how much each one counts. Click any stat or category to see what's behind it.</p>
</div>
</header>

<section aria-labelledby="score">
<div class="floor">
<div class="panel p1" style="flex-grow:50"><h3><button type="button" class="name" popovertarget="category-1">Possessionmaxxing</button></h3><div class="tiles">
<div class="row" style="flex-grow:{{g5}}">{{oreb}}{{tov}}</div><div class="row" style="flex-grow:{{g6}}">{{opp_oreb}}<div class="stack" style="flex-grow:{{g7}}">{{opp_tov}}{{two}}</div></div></div></div>
<div class="panel p2" style="flex-grow:30"><h3><button type="button" class="name" popovertarget="category-2">Killer Whale Offense</button></h3><div class="tiles">
<div class="row" style="flex-grow:{{g1}}">{{three}}</div><div class="row" style="flex-grow:{{g2}}"><div class="stack" style="flex-grow:{{g2}}">{{iso}}{{ft}}</div></div></div></div>
<div class="panel p3" style="flex-grow:20"><h3><button type="button" class="name" popovertarget="category-3">The Bench Rule</button></h3><div class="tiles">
<div class="row" style="flex-grow:{{g3}}">{{paint}}</div><div class="row" style="flex-grow:{{g4}}">{{trans}}</div></div></div>
</div>
{{popups}}
</section>

<section>
<h2>Leaderboards by Season</h2>
<div class="seasons">
{{cards}}
</div>
</section>

<section class="how">
<div>
<h2>How a Team Gets Its Number</h2>
<p>Each stat is compared with the league average that season and measured in standard deviations, capped at two in either direction so one extreme number can't carry a team. Those are weighted, added up, and put on a scale where 50 is average and 100 is the ideal.</p>
<p>Every team also gets a score on that scale for each of the three categories, and its MBI is their weighted average: 50% Possessionmaxxing, 30% Killer Whale Offense and 20% The Bench Rule.</p>
<p>The MBI measures how a team plays, not how good it is. Apart from free throws, no part of it depends on whether shots go in, and net rating isn't included. A bad team can score well by playing the Mazzulla way ineffectively.</p>
<p>Scores compare teams within a season. A 70 in one year isn't automatically better than a 65 in another, because the league average moves.</p>
</div>
<aside>
<div>
<h3>When Scores Update</h3>
<p>The {{current}} leaderboard updates once a week, on Mondays, with games through Sunday, so it can be a few days behind. Past seasons are final.</p>
</div>
<div>
<h3>How Far Back It Goes</h3>
<p>The MBI starts in {{first}}, Joe Mazzulla's first season as head coach of the Celtics.</p>
</div>
</aside>
</section>
<footer><p>Data from ESPN and NBA Stats through hoopR and the SportsDataverse. A fan project, not affiliated with the NBA, the Boston Celtics or Joe Mazzulla.</p></footer>
</main>)",
    current  = season_label(current_season),
    first    = season_label(first_season),
    oreb     = tile("oreb_pct", "Get second chances"),
    tov      = tile("tov_pct", "Protect the ball"),
    opp_oreb = tile("opp_oreb_pct", "Close out opponent possessions"),
    opp_tov  = tile("opp_tov_pct", "Take the ball away"),
    two      = tile("two_for_one", "Steal an extra possession", " slim"),
    three    = tile("fg3a_rate", "Turn possessions into threes"),
    iso      = tile("isolation", "Attack the mismatch"),
    ft       = tile("ft_pct", "Take free points", " slim"),
    paint    = tile("opp_paint_share", "Keep them out of the lane"),
    trans    = tile("opp_trans_rate", "Get back on defense"),
    g1 = 100 * w[["fg3a_rate"]],       g2 = 100 * (w[["isolation"]] + w[["ft_pct"]]),
    g5 = 100 * (w[["oreb_pct"]] + w[["tov_pct"]]),
    g6 = 100 * (w[["opp_oreb_pct"]] + w[["opp_tov_pct"]] + w[["two_for_one"]]),
    g7 = 100 * (w[["opp_tov_pct"]] + w[["two_for_one"]]),
    g3 = 100 * w[["opp_paint_share"]], g4 = 100 * w[["opp_trans_rate"]],
    popups   = collapse(c(build_pillar_popups(), build_popups())),
    cards    = collapse(cards))

  writeLines(page("Mazzulla Ball Index",
                  "Ranking every NBA team by how closely it plays to Joe Mazzulla's ideal.", "", body),
             "index.html", useBytes = TRUE)
}

# ==============================================================================
# PART 5: RUN EVERYTHING
# ==============================================================================

dir.create("data", showWarnings = FALSE)
dir.create("seasons", showWarnings = FALSE)

years     <- first_season:current_season
all_stats <- setNames(lapply(years, get_season), years)

for (y in years) build_leaderboard(y, all_stats[[as.character(y)]], years)
build_index(all_stats)

message("Done. Open index.html to check the site.")

# A look at the current season in the console
score_season(all_stats[[as.character(current_season)]]) |>
  select(rank, team, w, l, net_rating, mbi) |>
  print(n = 30)
