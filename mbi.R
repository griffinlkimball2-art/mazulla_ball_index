# Mazzulla Ball Index (MBI) v5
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
  "oreb_pct",        "OREB%",                  0.125,          1, "Possessionmaxxing",
  "tov_pct",         "TOV%",                   0.125,         -1, "Possessionmaxxing",
  "opp_oreb_pct",    "Opp OREB%",              0.125,         -1, "Possessionmaxxing",
  "opp_tov_pct",     "Opp TOV%",               0.125,          1, "Possessionmaxxing",
  "fg3a_rate",       "3PA Rate",               0.20,           1, "Offensive Possession Efficiency",
  "hunting",         "Mismatch Hunting",       0.07,           1, "Offensive Possession Efficiency",
  "ft_pct",          "FT%",                    0.03,           1, "Offensive Possession Efficiency",
  "opp_paint_share", "Opp Paint Share",        0.15,          -1, "Defensive Possession Efficiency",
  "opp_trans_rate",  "Opp Transition Rate",    0.05,          -1, "Defensive Possession Efficiency"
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

# The NBA's own net ratings and turnovers per counted possession, so they match NBA.com
get_official <- function(year) {
  nba <- read_release(paste0("nba_stats_team_season_stats/team_season_stats_", year)) |>
    filter(season_type == "regular-season", per_mode == "totals")
  opponents <- nba |>
    filter(measure_type == "opponent") |>
    select(team_name, opp_tov, opp_pts)

  official <- nba |>
    filter(measure_type == "advanced") |>
    select(name = team_name, net_rating, tov_pct = tm_tov_pct, def_rating) |>
    left_join(opponents, by = c("name" = "team_name")) |>
    mutate(across(-name, as.numeric)) |>
    transmute(
      name, net_rating, tov_pct,
      # Defensive rating is points allowed per 100 opponent possessions, so points
      # divided by rating gives those possessions
      opp_tov_pct = opp_tov / (100 * opp_pts / def_rating)
    )
  if (nrow(official) != 30) stop("Official NBA stats didn't download for ", season_label(year), ".")
  official
}

get_team_rates <- function(year) {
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
    left_join(get_official(year), by = "name")
}

# ---- Opponent paint share from play-by-play ----------------------------------
# Coordinates are in feet from center court, with baselines at x = +/-47.
# The paint is 16 ft wide and reaches 19 ft out: |x| >= 28 and |y| <= 8.

get_paint_share <- function(year) {
  pbp <- load_nba_pbp(seasons = year)
  if (nrow(pbp) == 0) stop("Play-by-play didn't download for ", season_label(year), ".")

  shots <- pbp |>
    as_tibble() |>
    filter(season_type == 2, !game_id %in% cup_finals, is_field_goal)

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

# ---- Mismatch hunting --------------------------------------------------------
# Does a team go at mismatches more than usual? Three parts, counted equally:
#   1. Weak link: do its top three attackers go at a perimeter defender more when he's
#      weaker?
#   2. Bigs: do those three attack bigs more than other teams' top attackers do?
#   3. Switches: do its top two bigs attack more when a perimeter player is on them?

get_matchups <- function(year) {
  read_release(paste0("nba_stats_game_matchups/game_matchups_", year)) |>
    filter(as.numeric(season_type_id) == 2) |>
    transmute(
      year, game_id = as.character(game_id),
      team = off_team_tricode, team_nba_id = as.numeric(off_team_id),
      shooter = as.numeric(off_person_id), defender = as.numeric(def_person_id),
      poss = as.numeric(partial_possessions),
      pts  = as.numeric(player_points),
      fg3m = as.numeric(matchup_three_pointers_made),
      fg3a = as.numeric(matchup_three_pointers_attempted),
      used = as.numeric(matchup_field_goals_attempted) +      # shots, FT trips, turnovers
        0.44 * as.numeric(matchup_free_throws_attempted) +
        as.numeric(matchup_turnovers)
    )
}

standardize <- function(x) (x - mean(x)) / sd(x)

get_hunting <- function(year, matchups) {
  bigs <- bind_rows(
    read_release(paste0("nba_stats_rosters/rosters_", year)),
    read_release(paste0("nba_stats_rosters/rosters_", year - 1))
  ) |>
    distinct(player_id, .keep_all = TRUE) |>      # keeps this season's listing first
    filter(grepl("C", position)) |>               # C, C-F and F-C
    pull(player_id) |>
    as.numeric()

  attacks <- matchups |>
    filter(!shooter %in% bigs) |>
    mutate(big = defender %in% bigs) |>
    group_by(shooter) |>
    # Count threes at the shooter's usual percentage, so defenders aren't graded on
    # hot or cold shooting. The 100 pulls low-volume shooters toward 36%.
    mutate(
      usual_3p = (sum(fg3m) + 0.36 * 100) / (sum(fg3a) + 100),
      pts      = pts - 3 * fg3m + 3 * usual_3p * fg3a
    ) |>
    group_by(year, team, shooter) |>
    mutate(
      expected  = poss * sum(used) / sum(poss),              # attacks at his usual rate
      extra_pts = pts - used * sum(pts) / max(sum(used), 1)  # points above his usual
    ) |>
    ungroup() |>
    filter(poss > 0)

  # Rate each perimeter defender on extra points allowed per attack. Higher = weaker.
  # Subtracting a team's own games means it isn't graded on defenders it made look bad.
  # The + 250 pulls players with few attacks toward average.
  ratings <- attacks |>
    filter(!big) |>
    group_by(defender, team) |>
    summarise(own_pts = sum(extra_pts), own_used = sum(used), .groups = "drop") |>
    group_by(defender) |>
    mutate(weakness = (sum(own_pts) - own_pts) / (sum(own_used) - own_used + 250)) |>
    ungroup() |>
    select(defender, team, weakness)

  season <- filter(attacks, .data$year == .env$year)

  top_three <- season |>
    group_by(team, shooter) |>
    summarise(total = sum(used), .groups = "drop") |>
    group_by(team) |>
    slice_max(total, n = 3, with_ties = FALSE) |>
    select(team, shooter)

  # Part 1: % more attacks for each SD weaker the perimeter defender is
  weak_link <- season |>
    filter(!big) |>
    left_join(ratings, by = c("defender", "team")) |>
    group_by(game_id, team) |>
    mutate(gap = weakness - weighted.mean(weakness, poss)) |>  # vs his own teammates
    ungroup() |>
    mutate(gap = gap / sqrt(weighted.mean(gap^2, poss))) |>    # in SDs
    semi_join(top_three, by = c("team", "shooter")) |>
    group_by(team, shooter) |>
    mutate(expected = poss * sum(used) / sum(poss)) |>         # usual vs perimeter players
    group_by(team) |>
    summarise(weak_link = sum((used - expected) * gap) / sum(expected * gap^2))

  # Part 2: attacks on bigs, compared with what other teams' top attackers do to the
  # same big. That cancels out rim protectors, who get drives credited to them just
  # for standing at the basket. The 20 pulls little-used bigs toward the league rate.
  on_bigs <- season |>
    filter(big) |>
    semi_join(top_three, by = c("team", "shooter"))
  league_rate <- sum(on_bigs$used) / sum(on_bigs$expected)

  attack_bigs <- on_bigs |>
    group_by(defender, team) |>
    summarise(used = sum(used), expected = sum(expected), .groups = "drop") |>
    group_by(defender) |>
    mutate(others = (sum(used) - used + 20 * league_rate) /
                    (sum(expected) - expected + 20)) |>
    group_by(team) |>
    summarise(attack_bigs = sum(used) / sum(expected * others) - 1)

  # Part 3: how much more a team's top two bigs attack when a perimeter player is on
  # them than when a big is, as after a switch. Each big is measured against his own
  # usual rate, so a high-scoring center doesn't lift his team just by shooting a lot.
  big_attacks <- matchups |>
    filter(.data$year == .env$year, shooter %in% bigs, poss > 0) |>
    group_by(team, shooter) |>
    mutate(total = sum(used), expected = poss * total / sum(poss)) |>
    ungroup()

  top_two <- big_attacks |>
    distinct(team, shooter, total) |>
    group_by(team) |>
    slice_max(total, n = 2, with_ties = FALSE)

  punish_switch <- big_attacks |>
    semi_join(top_two, by = c("team", "shooter")) |>
    mutate(small = !defender %in% bigs) |>
    group_by(team) |>
    summarise(
      punish_switch = (sum(used[small])  / sum(expected[small])) /
                      (sum(used[!small]) / sum(expected[!small])) - 1
    )

  # Put the three parts on the same scale and average them. 0 = league average.
  weak_link |>
    inner_join(attack_bigs, by = "team") |>
    inner_join(punish_switch, by = "team") |>
    mutate(hunting = (standardize(weak_link) + standardize(attack_bigs) +
                      standardize(punish_switch)) / 3)
}

# ---- Opponent transition rate ------------------------------------------------

get_transition <- function(year, matchups) {
  team_ids <- matchups |> filter(.data$year == .env$year) |> distinct(team, team_nba_id)

  read_release(paste0("nba_stats_possessions/nba_possessions_", year)) |>
    filter(grepl("^0*22", game_id), count_as_possession) |>   # 22 = regular season
    group_by(team_nba_id = as.numeric(defense_team_id)) |>
    summarise(opp_trans_rate = mean(is_transition %in% TRUE)) |>
    inner_join(team_ids, by = "team_nba_id") |>
    select(team, opp_trans_rate)
}

# ---- Put one season together -------------------------------------------------

calculate_season <- function(year) {
  message("Calculating ", season_label(year), "...")
  matchups <- bind_rows(get_matchups(year), get_matchups(year - 1))  # two years of defense

  stats <- get_team_rates(year) |>
    inner_join(get_paint_share(year), by = "team_id") |>
    inner_join(get_hunting(year, matchups), by = "team") |>
    inner_join(get_transition(year, matchups), by = "team") |>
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
    # Everything is a percentage except hunting, which is a score where 0 is average
    shown <- ifelse(cells$stat == "hunting", sprintf("%+.1f", round(cells$value, 1) + 0),
                    sprintf("%.1f", 100 * cells$value))
    stat_cells <- sprintf('<td class="%s" data-value="%.5f">%s</td>', shade(cells$z), cells$value,
                          sub("-", "&minus;", shown))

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
<div><dt>TOV% and Opp TOV%</dt><dd>Turnovers per 100 possessions, by the team and by its opponents, using the NBA's official possession counts.</dd></div>
<div><dt>3PA Rate</dt><dd>Share of the team's shots that are threes.</dd></div>
<div><dt>Mismatch Hunting</dt><dd>How much a team's top three attackers go at weak perimeter defenders and at bigs, and how much its own bigs attack smaller defenders, compared with other teams. 0 is average and higher means more hunting. A team well ahead of the league is around +1.0.</dd></div>
<div><dt>FT%</dt><dd>Free throws made out of free throws taken.</dd></div>
<div><dt>Opp Paint Share</dt><dd>Share of opponents' shots that come from the paint.</dd></div>
<div><dt>Opp Transition Rate</dt><dd>Share of opponents' possessions that come in transition.</dd></div>
<div><dt>Score</dt><dd>How the team rates in that category alone, on the same scale as the MBI. Each stat counts by its weight within the category.</dd></div>
<div><dt>MBI</dt><dd>The average of the three category scores, weighted 50, 30 and 20. 50 is an average team that season. 100 means at least two standard deviations better than average in all nine stats.</dd></div>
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
  "<p>This is the NBA's official number, using its own count of possessions.</p><p>Team turnovers, such as shot clock violations, count.</p>",

  "opp_oreb_pct", "Opponent Offensive Rebound Percentage",
  "Opponents' offensive rebounds", "Opponents' offensive rebounds + the team's defensive rebounds",
  "<p>The same calculation as OREB%, at the other end. It's the share of opponents' misses that they got back, and again only rebounds by players count.</p>",

  "opp_tov_pct", "Opponent Turnover Percentage",
  "Opponents' turnovers", "Opponents' possessions",
  "<p>This uses the NBA's official count of opponents' possessions, so it's the same calculation as TOV% at the other end.</p>",

  "fg3a_rate", "Three-Point Attempt Rate",
  "Three-point attempts", "All field goal attempts",
  "<p>This only counts how often a team shoots threes. Whether they go in doesn't matter.</p>",

  "hunting", "Mismatch Hunting",
  "", "",
  "<p>Does a team go looking for mismatches? An attack is a shot, a trip to the line or a turnover. There are three parts, counted equally. The first two follow the team's top three attackers, not counting bigs.</p><ol><li><strong>Weak links.</strong> Every perimeter defender is rated by how many more points players score on him than they usually do, over that season and the one before. Threes count at each shooter's usual percentage, so hot shooting doesn't skew it. The stat then measures how much more a team's attackers go at a defender when he's weaker than the others they faced that game.</li><li><strong>Opposing bigs.</strong> This is how often they attack a big when he's on them, compared with how often other teams' top attackers go at that same big. That way a team gets no credit just for meeting a rim protector at the basket.</li><li><strong>Bigs on smaller defenders.</strong> This is how much more the team's top two bigs attack when a perimeter player is on them, such as after a switch, than when another big is.</li></ol><p>Each part is measured in standard deviations from the league average, and the three are averaged. 0 is average, and a negative number means less hunting than most.</p>",

  "ft_pct", "Free Throw Percentage",
  "Free throws made", "Free throws attempted",
  "<p>The only one of the nine stats that directly measures whether a team's shots go in.</p>",

  "opp_paint_share", "Opponent Paint Share",
  "Opponents' shots from the paint", "All opponents' field goal attempts",
  "<p>The paint is the full lane, 16 feet wide and 19 feet out from the baseline, including the restricted area. Shot locations come from the play-by-play.</p><p>Missed heaves at the end of quarters are left out from 2025-26 on, when the NBA stopped counting them as shots.</p>",

  "opp_trans_rate", "Opponent Transition Rate",
  "Opponents' transition possessions", "All opponents' possessions",
  "<p>A possession is in transition when the first shot goes up within 8 seconds. It has to start from a rebound, a live-ball turnover or a made basket. Possessions after a timeout or other stoppage never count, and neither do ones that end without a shot.</p>"
)
stopifnot(setequal(stat_help$stat, mbi_weights$stat))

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

build_index <- function(all_stats) {
  w    <- setNames(mbi_weights$weight, mbi_weights$stat)
  tile <- function(stat, text) {
    row <- mbi_weights[mbi_weights$stat == stat, ]
    sprintf('<button type="button" class="tile" popovertarget="about-%s" style="flex-grow:%s"><b>%s</b><strong>%s</strong>%s</button>',
            stat, 100 * row$weight, pct_text(row$weight), row$label,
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
<figcaption>Photo: <a href="https://commons.wikimedia.org/wiki/File:Celtics_at_Wizards_2024-12-046_(cropped)_(cropped).jpg">Hameltion</a>, <a href="https://creativecommons.org/licenses/by-sa/4.0">CC BY-SA 4.0</a>, via Wikimedia Commons. Cropped.</figcaption>
</figure>
<blockquote class="quote">
<p>&ldquo;We're all going to be dead soon, and it really doesn't matter anymore, so there's zero pressure.&rdquo;</p>
<div>Joe Mazzulla, on the pressure facing the 2024-25 Celtics (<a href="https://www.nbcsportsboston.com/nba/boston-celtics/joe-mazzulla-pressure/659476/">NBC Sports Boston</a>)</div>
</blockquote>
<div class="next">
<h2 id="score">What Goes Into the Score</h2>
<p>Nine stats, sized here by how much each one counts. Click any of them to see how it's calculated.</p>
</div>
</header>

<section aria-labelledby="score">
<div class="floor">
<div class="panel p1" style="flex-grow:50"><h3>Possessionmaxxing</h3><div class="tiles">
<div class="row">{{oreb}}{{tov}}</div><div class="row">{{opp_oreb}}{{opp_tov}}</div></div></div>
<div class="panel p2" style="flex-grow:30"><h3>Offensive Possession Efficiency</h3><div class="tiles">
<div class="row" style="flex-grow:{{g1}}">{{three}}</div><div class="row" style="flex-grow:{{g2}}">{{hunt}}{{ft}}</div></div></div>
<div class="panel p3" style="flex-grow:20"><h3>Defensive Possession Efficiency</h3><div class="tiles">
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
<p>Every team also gets a score on that scale for each of the three categories, and its MBI is their weighted average: 50% possessionmaxxing, 30% offense and 20% defense.</p>
<p>The MBI measures how a team plays, not how good it is. Apart from free throws, no part of it is simply whether shots go in, and net rating isn't included. A bad team can score well by playing the Mazzulla way ineffectively.</p>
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
    three    = tile("fg3a_rate", "Turn possessions into threes"),
    hunt     = tile("hunting", "Attack the weak defender"),
    ft       = tile("ft_pct", "Take free points"),
    paint    = tile("opp_paint_share", "Keep them out of the lane"),
    trans    = tile("opp_trans_rate", "Get back on defense"),
    g1 = 100 * w[["fg3a_rate"]],       g2 = 100 * (w[["hunting"]] + w[["ft_pct"]]),
    g3 = 100 * w[["opp_paint_share"]], g4 = 100 * w[["opp_trans_rate"]],
    popups   = build_popups(),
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
