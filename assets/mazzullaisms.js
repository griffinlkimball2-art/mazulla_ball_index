// The Mazzullaism box on the home page. To add a quote, copy a line below and change it.
// Keep quotes short and word for word, and link to where he said it.
const mazzullaisms = [
  { quote: "We're all going to be dead soon ... so there's zero pressure.", context: "On the pressure facing the 2024-25 Celtics", source: "NBC Sports Boston", url: "https://www.nbcsportsboston.com/nba/boston-celtics/joe-mazzulla-pressure/659476/" },
  { quote: "I would just go until I die.", context: "On running a marathon", source: "NBC10 Boston", url: "https://www.nbcboston.com/nba/boston-celtics/best-joe-mazzulla-quotes/3537805/" },
  { quote: "Nobody cares.", context: "After Derrick White congratulated him on winning Coach of the Month", source: "AOL", url: "https://www.aol.com/entertainment/nba-head-coach-blasts-stupid-220536271.html" },
  { quote: "I don't need it. I think it's a stupid award.", context: "On Coach of the Year, two months before he won it", source: "CBS Boston", url: "https://www.cbsnews.com/boston/news/boston-celtics-joe-mazzulla-wins-nba-coach-of-year/" },
  { quote: "There's no fouls in a war. You either die or you don't.", context: "Sam Hauser's favorite thing he's told the team", source: "NESN", url: "https://nesn.com/2024/06/celtics-players-offer-up-favorite-funny-joe-mazzulla-quotes" },
  { quote: "Jesus, Mary, and Joseph?", context: "When asked if he'd met the royal family", source: "EWTN News", url: "https://www.ewtnnews.com/world/us/boston-celtics-head-coach-now-in-nba-finals-treasures-his-catholic-faith" },
  { quote: "We're all villains in someone's eyes.", context: "On Kyrie Irving being a villain in Boston", source: "NBC Sports Boston", url: "https://www.nbcsportsboston.com/nba/boston-celtics/joe-mazzulla-kyrie-irving-villain-2024-nba-finals/617614/" },
  { quote: "How could you not go to Fenway and think you couldn't rob it?", context: "On his love of The Town", source: "Boston.com", url: "https://www.boston.com/sports/boston-celtics/2024/04/19/nba-celtics-head-coach-joe-mazzulla-the-town/" },
  { quote: "It's just a mindset. A Boston mindset.", context: "On watching The Town four times a week", source: "CBS Boston", url: "https://www.cbsnews.com/boston/news/joe-mazzulla-boston-celtics-rallying-quote-the-town-jeremy-renner" },
  { quote: "Illegal screen.", context: "His answer to all six questions after a loss to the Pacers", source: "MassLive", url: "https://www.masslive.com/celtics/2026/01/joe-mazzulla-sends-message-in-bizarre-press-conference-after-celtics-loss-to-pacers.html" },
  { quote: "I like watching him bleed on the court. I think it's important.", context: "On Kristaps Porzingis getting five stitches mid-game", source: "theScore", url: "https://thescore.com/nba/news/3273726" },
  { quote: "I don't mind getting booed. It's good for you.", context: "On being booed at home during a loss to the Lakers", source: "NBC Sports Boston", url: "https://www.nbcsportsboston.com/nba/boston-celtics/celtics-facing-burden-expectations-mini-slump-lakers-loss/584704/" },
  { quote: "Don't ask about the trade. I really don't care.", context: "On Luka Doncic going to the Lakers", source: "Sports Illustrated", url: "https://www.si.com/nba/celtics/news/celtics-joe-mazzulla-gives-blunt-response-to-lakers-trade-of-luka-doncic-01jk49mab1q2" },
  { quote: "What's more entertaining than a little scuffle?", context: "On why the NBA should bring back fighting", source: "CBS Sports", url: "https://www.cbssports.com/nba/news/celtics-joe-mazzulla-wants-to-bring-fighting-back-to-nba-whats-more-entertaining-than-a-little-scuffle" },
  { quote: "Basketball is one of the only sports that doesn't have a power play.", context: "On rule changes he'd like to see", source: "NBC Sports Boston", url: "https://www.nbcsportsboston.com/nba/boston-celtics/joe-mazzulla-rule-changes-power-plays-fights/662308/" },
  { quote: "Everybody hates you. Get used to it.", context: "His advice to Charles Lee on becoming a head coach", source: "Yahoo Sports", url: "https://sports.yahoo.com/mazzulla-reacts-charles-lee-getting-223249754.html" },
  { quote: "I hope it's even 10 times harder than it was last year.", context: "On trying to win a second straight title", source: "Boston Sports Journal", url: "https://www.bostonsportsjournal.com/2024/09/10/karalis-joe-mazzullas-intensity-is-a-necessary-part-of-boston-attacking-another-championship" },
  { quote: "Some of the strongest animals don't defend.", context: "On why the Celtics weren't defending their title", source: "Sports Illustrated", url: "https://www.si.com/nba/celtics-joe-mazzulla-bizarre-animal-metaphor-to-describe-title-defense" },
  { quote: "To me, the killer whale [is] obviously the most forceful animal in nature.", context: "On his favorite predator", source: "Boston.com", url: "https://www.boston.com/sports/boston-celtics/2024/09/05/joe-mazzulla-boston-celtics-nba-basketball-killer-whales/" },
  { quote: "I've been told I can't do that anymore.", context: "On trying to block an opponent's shot during a timeout", source: "Boston.com", url: "https://www.boston.com/sports/boston-celtics/2024/03/20/joe-mazzulla-block-shot-attempt-celtics-nba-comment/" },
  { quote: "Did you not read Hamlet?", context: "To a reporter, after winning the 2026 NBA Cup", source: "Heavy", url: "https://heavy.com/sports/nba/boston-celtics/joe-mazzulla-blasts-reporter-with-hamlet-reference/" },
  { quote: "I wouldn't say I enjoyed the offseason. I enjoyed the parade.", context: "On his summer after winning the 2024 title", source: "NBC Sports Boston", url: "https://www.nbcsportsboston.com/nba/boston-celtics/best-joe-mazzulla-quotes/662584/" },
  { quote: "Yeah, he works for the other team.", context: "On facing the Jazz, where his brother coaches", source: "ESPN", url: "https://africa.espn.com/nba/story/_/id/44774438/boston-celtics-head-coach-joe-mazzulla-top-quotes" },
  { quote: "Do not ask me any Wembanyama questions. I don't care.", context: "On Victor Wembanyama", source: "theScore", url: "https://thescore.com/nba/news/3071927/jesus-mary-and-joseph-revisiting-mazzullas-oddest-quotes" },
  { quote: "You could be fighting a cold. You could be fighting your allergies.", context: "On why he talks about fighting so much", source: "Boston.com", url: "https://www.boston.com/sports/boston-celtics/2025/10/14/joe-mazzulla-explained-why-he-talks-about-fighting-so-much" },
  { quote: "Does anybody want to watch a football game and see less touchdowns?", context: "On people who think there are too many threes", source: "Boston.com", url: "https://www.boston.com/sports/boston-celtics/2024/12/19/joe-mazzulla-nba-viewership-three-pointers" },
  { quote: "I failed medical school.", context: "When asked what a workout meant for Jayson Tatum's recovery", source: "Sports Illustrated", url: "https://www.si.com/nba/joe-mazzulla-hilarious-line-jayson-tatum-recovery-after-latest-workout" },
  { quote: "I go to bed questionable, I wake up probable.", context: "On whether Jayson Tatum would be back that week", source: "Larry Brown Sports", url: "https://larrybrownsports.com/basketball/joe-mazzulla-response-jayson-tatum-potential-return/744238" },
  { quote: "You just gotta tap into your darkness.", context: "After a win over the Knicks that cut their series lead to 2-1", source: "NBC10 Boston", url: "https://www.nbcboston.com/nba/boston-celtics/joe-mazzulla-tap-into-darkness-game-3-knicks/3710257/" },
  { quote: "40 years from now, none of you are invited to my funeral.", context: "To reporters, on pressure", source: "Boston.com", url: "https://www.boston.com/sports/boston-celtics/2024/10/21/joe-mazzulla-boston-celtics-quotes-nba-basketball-pressure/" },
  { quote: "Just a Merry Christmas and a Happy Holiday.", context: "On what he told a referee while being held back from him", source: "NBC Sports Boston", url: "https://www.nbcsportsboston.com/nba/boston-celtics/joe-mazzulla-ref-bulls-justin-duyne/675406/" },
  { quote: "I'm not waving to you at the national anthem ... You're an enemy.", context: "To Charles Lee, when he left to coach the Hornets", source: "CBS Sports", url: "https://www.cbssports.com/nba/news/celtics-coach-joe-mazzulla-keeps-his-distance-from-peers-says-charles-lee-forced-me-to-give-him-a-hug" },
  { quote: "No.", context: "When asked if it was nice to hug Charles Lee", source: "Yardbarker", url: "https://www.yardbarker.com/nba/articles/why_celtics_joe_mazzulla_is_giving_nba_coaches_the_cold_shoulder/s1_17113_41240251" },
  { quote: "There's like 20 different Spider-Mans, that's like our team.", context: "On the 2023-24 Celtics", source: "NESN", url: "https://nesn.com/2024/02/joe-mazzulla-has-creative-superhero-comparison-for-celtics" },
  { quote: "I am the worst coach ever.", context: "While leaving a Zoom call during the 2023 playoffs", source: "Boston.com", url: "https://www.boston.com/sports/boston-celtics/2023/05/04/joe-mazzulla-criticism-coach-celtics-philadelphia-76ers/" },
  { quote: "I've been thinking about maybe getting hurt every All-Star break.", context: "On winning a title with a torn meniscus", source: "NESN", url: "https://nesn.com/2024/06/celtics-joe-mazzulla-has-insane-future-idea-after-nba-finals-win" },
  { quote: "I still do it. Highly recommend it.", context: "On sleeping with his mouth taped shut", source: "NBC Sports", url: "https://nbcsports.com/boston/celtics/celtics-coach-joe-mazzulla-explains-why-he-sleeps-his-mouth-taped-shut" },
  { quote: "I hope I can see the red dot.", context: "On the Celtics having a target on them as champions", source: "Boston.com", url: "https://www.boston.com/sports/boston-celtics/2024/10/22/joe-mazzulla-boston-celtics-top-quotes-sayings-nba-basketball" },
  { quote: "I'm part of the problem.", context: "On the NBA's three-point boom", source: "CLNS Media", url: "https://clnsmedia.com/?p=142291" },
  { quote: "That'll never happen if you don't run back on defense, rebound, execute.", context: "On joining the Celtics' championship coaches", source: "Sports Illustrated", url: "https://www.si.com/nba/joe-mazzulla-celtics-great-answer" },
  { quote: "Everybody is like, ‘How are you gonna defend him?’ ... You gotta attack him.", context: "On how to defend Luka Doncic and the Lakers' stars", source: "Boston Sports Journal", url: "https://www.bostonsportsjournal.com/2026/02/23/simones-six-pritchards-fire-doncics-defense-and-the-ultimate-rivalry-in-celtics-lakers" },
  { quote: "I just give a ton of credit to my high school principal.", context: "When asked about Jaylen Brown's ejection against the Spurs", source: "Boston.com", url: "https://www.boston.com/sports/morning-sports-update/2026/03/11/joe-mazzulla-jaylen-brown-ejection/" },
  { quote: "The animal kingdom is the most pure form of hierarchy ... that there is.", context: "Before the 2024-25 season", source: "Boston.com", url: "https://www.boston.com/sports/boston-celtics/2024/09/05/joe-mazzulla-boston-celtics-nba-basketball-killer-whales/" },
  { quote: "I saw his face. And then after that, I saw just his poise.", context: "On what he saw when Jaylen Brown took off his protective mask", source: "NBC Sports Boston", url: "https://www.nbcsportsboston.com/nba/boston-celtics/best-joe-mazzulla-quotes/662584/" },
  { quote: "Make a f---ing layup.", context: "To rookie Chris Cenac Jr. on a hot mic, after he missed a putback", source: "NESN", url: "https://nesn.com/boston-celtics/news/joe-mazzulla-blunt-message-celtics-rookie-hot-mic/59afafc9cf89da43af058bfc" },
  { quote: "Save yourself the rest of the question. I don't really care.", context: "Cutting off a reporter asking about Pascal Siakam's trade to the Pacers", source: "Deadspin", url: "https://deadspin.com/joe-mazulla-bill-belichick-boston-celtics-nba-nfl-1851177477/" },
];

// Always shown last, once every quote above has come up
const finale = { quote: "You get very few chances in life to be great ... when you have few chances in life, you just got to take the bull by the horns and you got to just own it.", context: "At half court, after winning the 2024 title", source: "Inc.", url: "https://www.inc.com/bill-murphy-jr/with-10-short-words-after-nba-finals-boston-celtics-coach-joe-mazzulla-just-taught-a-powerful-lesson-in-success.html" };

const box = document.querySelector(".mazz");
const [text, note] = box.querySelectorAll("p");
const button = document.createElement("button");
button.type = "button";
button.textContent = "Get a Mazzullaism to brighten your day";

// Without this script the box just shows one quote. With it, the box starts as a button.
text.hidden = note.hidden = true;
box.classList.add("closed");
box.append(button);

// Make the box tall enough for its longest quote, so it never changes size.
// This measures every quote in an invisible copy of the box.
function fitBox() {
  const copy = box.cloneNode(true);
  const [copyText, copyNote] = copy.querySelectorAll("p");
  copyText.hidden = copyNote.hidden = false;
  copy.classList.remove("closed");
  copy.removeAttribute("aria-live");
  copy.style.cssText = `position: absolute; visibility: hidden; min-height: 0; width: ${box.getBoundingClientRect().width}px`;
  copy.querySelector("button").textContent = "Get another";
  box.after(copy);
  const heights = [...mazzullaisms, finale].map(({ quote, context, source }) => {
    copyText.textContent = `\u201C${quote}\u201D`;
    copyNote.textContent = `${context} (${source})`;
    return copy.getBoundingClientRect().height;
  });
  copy.remove();
  box.style.minHeight = `${Math.ceil(Math.max(...heights))}px`;
}
fitBox();
document.fonts.ready.then(fitBox);
window.addEventListener("resize", fitBox);

let deck = [];
let last;

// Shuffle every quote into a new deck
function shuffle() {
  deck = [...mazzullaisms];
  for (let i = deck.length - 1; i > 0; i--) {
    const j = Math.floor(Math.random() * (i + 1));
    [deck[i], deck[j]] = [deck[j], deck[i]];
  }
  if (deck.at(-1) === last) deck.reverse(); // don't open with the quote that just closed
}

function showQuote({ quote, context, source, url }, label) {
  const link = document.createElement("a");
  link.href = url;
  link.textContent = source;
  text.textContent = `\u201C${quote.replaceAll("'", "\u2019")}\u201D`;
  note.replaceChildren(`${context} (`, link, ")");
  text.hidden = note.hidden = false;
  box.classList.remove("closed");
  button.textContent = label;
}

let started = false;
button.addEventListener("click", () => {
  if (deck.length === 0 && started) {
    started = false;
    return showQuote(finale, "Start over");
  }
  if (deck.length === 0) shuffle();
  started = true;
  last = deck.pop();
  showQuote(last, "Get another");
});
