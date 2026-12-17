---
title: "First touchdown odds, from scratch"
type: analysis
sport: "NFL"
date: 2026-12-16
summary: "Three numbers from the betting lines and the box scores are all it takes. Here's how they become a fair price for every player, and a calculator for next week."
stats:
  - { value: "0.110", label: "Touchdowns per point scored in 2024, through week 13" }
  - { value: "12.2%", label: "Jahmyr Gibbs's chance to score the first touchdown, Packers at Lions, week 14 of 2024" }
  - { value: "51.0%", label: "His chance to score at any point in that game" }
data: "Lines, touchdowns and player stats from nflverse, in this site's database. Every number on this page comes from a SQL query you can edit."
code: "https://github.com/Joelwinner27/mysite/blob/main/public/analysis/first-touchdown/calculator.js"
tools: ["SQL", "DuckDB", "JavaScript"]
---

First touchdown scorer bets look like guesswork: thirty names, prices from +400 to +6000. Underneath is a clean model with three inputs, and you can build it from the betting lines and a season of box scores. The calculator at the bottom does it for every game next week. Everything above it works through one finished game, **Packers at Lions in week 14 of 2024**, using only what was known before kickoff.

Every gray box on this page is live SQL. It runs in your browser against this site's database, you can edit it, and **Open in the Data Room** takes it to the full SQL page.

## The idea: a deck of cards

Picture every touchdown in the game as a card flipped from a shuffled deck. Whoever's name is on the card scores it.

The deck isn't fair. Players who score more often hold more cards, and the team expected to score more holds more of the deck. For Packers at Lions, a 1,000 card deck looks like this:

<style>
#deck { margin: 2rem 0; }
#deck .bar { display: flex; height: 64px; border: 1px solid var(--color-ink); }
#deck .bar span { display: flex; align-items: flex-end; padding: 4px; overflow: hidden; white-space: nowrap;
  font-family: var(--font-mono, "IBM Plex Mono", monospace); font-size: 0.75rem; line-height: 1rem; text-transform: uppercase;
  border-right: 1px solid var(--color-paper); }
#deck .bar span:last-child { border-right: 0; }
#deck .det { background: var(--color-ink); color: var(--color-paper); }
#deck .gb { background: var(--color-muted); color: var(--color-paper); }
#deck .hot { background: var(--color-press); }
#deck .joker { background: repeating-linear-gradient(45deg, var(--color-paper) 0 4px, var(--color-rule-light) 4px 8px); color: var(--color-ink); }
#deck .teams { display: flex; font-family: var(--font-mono, "IBM Plex Mono", monospace); font-size: 0.75rem; line-height: 1rem; text-transform: uppercase; margin-top: 6px; }
#deck .key { display: grid; grid-template-columns: 1fr 1fr; gap: 0 2rem; margin-top: 1rem; font-size: 0.875rem; line-height: 1.25rem; }
#deck .key div { display: flex; justify-content: space-between; border-bottom: 1px dotted var(--color-rule); padding: 4px 0; }
#deck .key b { font-variant-numeric: tabular-nums; }
#deck figcaption { margin-top: 0.75rem; font-size: 0.875rem; line-height: 1.25rem; color: var(--color-muted); }
@media (max-width: 640px) { #deck .bar span { font-size: 0; } #deck .key { grid-template-columns: 1fr; } }
</style>

<figure id="deck">
  <div class="bar" role="img" aria-label="A deck of 1,000 cards: Lions 528, Packers 472">
    <span class="det hot" style="flex: 122">Gibbs</span>
    <span class="det" style="flex: 122">Montgomery</span>
    <span class="det" style="flex: 100">St. Brown</span>
    <span class="det" style="flex: 156">Other Lions</span>
    <span class="joker" style="flex: 28"></span>
    <span class="gb" style="flex: 115">Jacobs</span>
    <span class="gb" style="flex: 89">Reed</span>
    <span class="gb" style="flex: 77">Kraft</span>
    <span class="gb" style="flex: 166">Other Packers</span>
    <span class="joker" style="flex: 25"></span>
  </div>
  <div class="teams"><span style="flex: 528">Lions · 528 cards</span><span style="flex: 472">Packers · 472 cards</span></div>
  <div class="key">
    <div><span>Jahmyr Gibbs</span><b>122</b></div>
    <div><span>Josh Jacobs</span><b>115</b></div>
    <div><span>David Montgomery</span><b>122</b></div>
    <div><span>Jayden Reed</span><b>89</b></div>
    <div><span>Amon-Ra St. Brown</span><b>100</b></div>
    <div><span>Tucker Kraft</span><b>77</b></div>
    <div><span>Five other Lions</span><b>156</b></div>
    <div><span>Seven other Packers</span><b>166</b></div>
    <div><span>Lions defense and special teams</span><b>28</b></div>
    <div><span>Packers defense and special teams</span><b>25</b></div>
  </div>
  <figcaption>Packers at Lions, week 14 of 2024. Striped cards are jokers: touchdowns by a defense or special teams, like a pick six or a punt return.</figcaption>
</figure>

**First touchdown: flip one card.** Gibbs holds 122 of the 1,000 cards, so his chance of scoring first is about **12%**. That's all a first touchdown bet is: a player's share of the deck.

**Anytime touchdown: flip one card for every touchdown.** If the game has six touchdowns, flip six cards, putting each one back and reshuffling before the next. Gibbs scores if his card turns up at least once. A game with more touchdowns means more flips, and more chances for him.

The rest of the page builds this deck. Three steps work out how many cards each player gets, then a short bit of math turns the cards into odds.

## Step 1: Points from the lines

Betting lines are hard to beat, so we'll take them as the best estimate of how many points each team scores. The total (the over/under) is both teams combined, and the spread is the gap between them. Split the total by the spread:

$$
\text{favorite} = \frac{\text{total} + \text{spread}}{2} \qquad \text{underdog} = \frac{\text{total} - \text{spread}}{2}
$$

Green Bay at Detroit closed with a total of 53 and the Lions favored by 3, which works out to **28.0** points for Detroit and **25.0** for the Packers. In the data, a positive `spread_line` means the home team is favored.

<textarea class="sql-cell" data-autorun>
-- Expected points for each team: Packers at Lions, week 14 of 2024
-- Delete the last line to see the whole week
SELECT
  week,
  game_date,
  away_team || ' @ ' || home_team AS game,
  spread_line,
  total_line,
  (total_line - spread_line) / 2 AS away_pts,
  (total_line + spread_line) / 2 AS home_pts
FROM nfl.games
WHERE season = 2024
  AND week = 14
  AND home_team = 'DET'
</textarea>

## Step 2: Points to touchdowns

Points include field goals and extra points, so we need a conversion rate. Through week 13 of 2024, teams had scored 977 touchdowns and 8,879 points, or **0.110 touchdowns per point**. That makes Detroit's expected touchdowns 28.0 × 0.110 = **3.08**, and Green Bay's 25.0 × 0.110 = **2.75**. The game as a whole expects **5.83** touchdowns, so the Lions get 3.08 / 5.83 of the deck, or **528** of the 1,000 cards.

Not every touchdown belongs to an offense. Pick sixes, fumble returns and punt returns were **5.2%** of touchdowns that season. Those are the jokers, and offenses get the other 94.8% of each team's cards.

<textarea class="sql-cell" data-autorun>
-- Touchdowns per point through week 13 of 2024, and the share scored by offenses
WITH tds AS (
  SELECT
    count(*) AS touchdowns,
    count(*) FILTER (WHERE td_team = posteam AND play_type IN ('pass', 'run')) AS offense_tds
  FROM nfl.plays
  WHERE season = 2024
    AND season_type = 'REG'
    AND week < 14
    AND touchdown = 1
    AND td_team IS NOT NULL
),
pts AS (
  SELECT
    sum(home_score + away_score) AS points
  FROM nfl.games
  WHERE season = 2024
    AND game_type = 'REG'
    AND week < 14
)
SELECT
  touchdowns,
  points,
  round(touchdowns / points, 3) AS tds_per_point,
  round(100 * offense_tds / touchdowns, 1) AS offense_pct
FROM tds, pts
</textarea>

## Step 3: Each player's share

Now split each team's touchdowns among its players, by the share of the team's rushing and receiving touchdowns they'd scored so far. Jahmyr Gibbs had 11 of the Lions' 45, which is **24.4%**. His expected touchdowns in this game:

$$
3.08 \times 0.948 \times 0.244 = 0.71
$$

That's 0.71 of the game's 5.83 expected touchdowns, or **122** of the 1,000 cards.

<textarea class="sql-cell" data-autorun>
-- Each Lions player's share of the team's rushing and receiving touchdowns, weeks 1 to 13 of 2024
SELECT
  player,
  position,
  sum(coalesce(rushing_tds, 0)) AS rush_tds,
  sum(coalesce(receiving_tds, 0)) AS rec_tds,
  sum(coalesce(rushing_tds, 0) + coalesce(receiving_tds, 0)) AS tds,
  round(100 * tds / sum(tds) OVER (), 1) AS share_pct
FROM nfl.player_games
WHERE season = 2024
  AND season_type = 'REG'
  AND week < 14
  AND team = 'DET'
GROUP BY player, position
HAVING tds > 0
ORDER BY tds DESC
</textarea>

Change `'DET'` to `'GB'` to see the Packers' split, or to any other team.

## From cards to odds

### First touchdown

Gibbs's chance is his share of the deck, 0.71 of the game's 5.83 expected touchdowns. The only adjustment is the rare game with no touchdown at all, when no card gets flipped. With 5.83 expected, that happens about **0.3%** of the time:

$$
P(\text{first TD}) = \frac{0.71}{5.83} \times \left(1 - e^{-5.83}\right) = 12.2\%
$$

That's fair odds of **+719**.

<style>
.note { margin: 1.5rem 0 2rem; padding: 12px 16px; border: 1px solid var(--color-rule); background: var(--color-paper-light); font-size: 0.875rem; line-height: 1.25rem; }
.note .kicker { display: block; margin-bottom: 4px; font-family: var(--font-mono); font-size: 0.75rem; line-height: 1rem; letter-spacing: .06em; text-transform: uppercase; color: var(--color-press); }
.note p { margin: 0 0 8px; }
.note p:last-child { margin-bottom: 0; }
</style>

<aside class="note">
<span class="kicker">Where the two pieces come from</span>
<p><b>His share, 0.71 / 5.83.</b> The model treats every player's touchdowns as arriving at random moments, each at his own steady rate. The first touchdown is then a race, and each player wins it in proportion to his rate: twice the rate, twice the chance of being first. That's why the share of the deck is exact, not a rough guess.</p>
<p><b>The chance of any touchdown, 1 − e<sup>−5.83</sup>.</b> When random events average Λ per game, the count follows a Poisson distribution, and the chance of zero is e<sup>−Λ</sup>. Here that's 0.3%, so 99.7% of the time there's a first touchdown to win. It matters more in low totals: a game expecting 3 touchdowns has none about 5% of the time.</p>
</aside>

<aside class="note">
<span class="kicker">From a percentage to odds</span>
<p>Odds compare the chance it happens to the chance it doesn't: <b>p / (1 − p)</b>. For Gibbs scoring first, that's 0.122 / 0.878, or about 1 to 7.2. American odds write the same ratio against $100:</p>
<p><b>Under 50%, a plus number:</b> what a $100 bet wins, 100 × (1 − p) / p. Here 100 × 0.878 / 0.122 = <b>+719</b>.</p>
<p><b>Over 50%, a minus number:</b> what you bet to win $100, 100 × p / (1 − p). His 51.0% anytime chance below gives 100 × 0.510 / 0.490 = <b>−104</b>.</p>
<p>These are fair odds, the break even price with no sportsbook cut. A bet only pays over time when the book's price is longer than this.</p>
</aside>

### Anytime

The number of flips is the game's touchdown count. It averages 5.83 here, but some games have three and some have eight. With a set number of flips $$n$$, Gibbs's chance is $$1 - (1 - 0.122)^n$$: three flips gives him 32.4%, five gives 47.9%, eight gives 64.8%. This SQL weights each count by how likely it is:

<textarea class="sql-cell" data-autorun>
-- Flip one card per touchdown: how often does Gibbs's card turn up?
-- 5.832 = touchdowns expected in GB at DET, 0.122 = his share of the deck
SELECT
  n AS touchdowns_in_game,
  round(100 * exp(-5.832) * pow(5.832, n) / factorial(n::int), 1) AS chance_of_that_many,
  round(100 * (1 - pow(1 - 0.122, n)), 1) AS gibbs_scores_pct
FROM range(0, 11) AS t(n)
</textarea>

Averaged over every possible game, it collapses into one short formula:

$$
P(\text{anytime}) = 1 - e^{-0.71} = 51.0\%
$$

That's fair odds of **−104**.

<style>
.note table { width: 100%; margin: 8px 0; border-collapse: collapse; font-variant-numeric: tabular-nums; font-size: 0.875rem; line-height: 1.25rem; }
.note th, .note td { padding: 2px 8px; text-align: right; border-bottom: 1px dotted var(--color-rule); }
.note th { font-family: var(--font-mono); font-size: 0.75rem; line-height: 1rem; text-transform: uppercase; color: var(--color-muted); font-weight: 400; }
.note th:first-child, .note td:first-child { text-align: left; }
.note tr.total td { border-bottom: 0; border-top: 1px solid var(--color-ink); font-weight: 600; }
</style>

<aside class="note">
<span class="kicker">The average, spelled out</span>
<p>For each possible number of touchdowns, multiply how likely that many is by Gibbs's chance with that many flips, then add it all up:</p>
<table>
<thead><tr><th>Touchdowns</th><th>Chance of that many</th><th>× Gibbs scores</th><th>= Adds</th><th>Running total</th></tr></thead>
<tbody>
<tr><td>0</td><td>0.3%</td><td>0.0%</td><td>0.00%</td><td>0.0%</td></tr>
<tr><td>1</td><td>1.7%</td><td>12.2%</td><td>0.21%</td><td>0.2%</td></tr>
<tr><td>2</td><td>5.0%</td><td>23.0%</td><td>1.15%</td><td>1.4%</td></tr>
<tr><td>3</td><td>9.7%</td><td>32.4%</td><td>3.14%</td><td>4.5%</td></tr>
<tr><td>4</td><td>14.1%</td><td>40.7%</td><td>5.75%</td><td>10.2%</td></tr>
<tr><td>5</td><td>16.5%</td><td>47.9%</td><td>7.90%</td><td>18.2%</td></tr>
<tr><td>6</td><td>16.0%</td><td>54.3%</td><td>8.70%</td><td>26.9%</td></tr>
<tr><td>…</td><td>…</td><td>…</td><td>…</td><td>…</td></tr>
<tr class="total"><td>All</td><td>100%</td><td></td><td></td><td>51.0%</td></tr>
</tbody>
</table>
<p>Why it collapses: the chance he <i>doesn't</i> score is the same sum with (1 − 0.122)<sup>n</sup> in place of his scoring chance, and the Poisson terms fold that into e<sup>−5.83 × 0.122</sup> = e<sup>−0.71</sup>. So the whole table is 1 − e<sup>−0.71</sup>, and only his own expected touchdowns matter.</p>
</aside>

## What happened

The game had **eight** touchdowns, more than the 5.83 expected. The first card flipped was Montgomery's, a 3 yard run in the first quarter; at 12.2% he was tied with Gibbs as the likeliest first scorer in the game. Gibbs caught a 2 yard touchdown before halftime, so his anytime card turned up too. One game proves nothing about a model, but it's a fair picture of how the deck plays out.

## Next week, every game

The calculator runs the whole model as one query on next week's games, using the lines and stats in the database right now. It updates each morning in season.

<div id="ftd-calc"></div>

<details>
<summary>The whole query</summary>

<textarea class="sql-cell" id="ftd-sql">
-- First and anytime touchdown chances for the next week of games, from Vegas lines
-- and season-to-date touchdown shares.
WITH
-- The season and the next week that has lines posted
next_week AS (
  SELECT
    season,
    min(week) AS week
  FROM nfl.games
  WHERE game_type = 'REG'
    AND home_score IS NULL
    AND spread_line IS NOT NULL
  GROUP BY season
  ORDER BY season DESC
  LIMIT 1
),
-- 1. Each team's expected points: split the total by the spread (spread_line > 0 = home favored)
slate AS (
  SELECT
    g.game_id,
    g.game_date,
    g.home_team,
    g.away_team,
    g.spread_line,
    g.total_line,
    (g.total_line + g.spread_line) / 2 AS home_pts,
    (g.total_line - g.spread_line) / 2 AS away_pts
  FROM nfl.games g
  JOIN next_week n USING (season, week)
),
-- 2. This season's league rates: touchdowns per point, and the share scored by offenses
rates AS (
  SELECT
    sum(p.touchdown) / (
      SELECT sum(home_score + away_score)
      FROM nfl.games
      WHERE season = (SELECT season FROM next_week)
        AND home_score IS NOT NULL
        AND game_type = 'REG'
    ) AS tds_per_point,
    avg((p.td_team = p.posteam AND p.play_type IN ('pass', 'run'))::int) AS offense_share
  FROM nfl.plays p
  WHERE p.season = (SELECT season FROM next_week)
    AND p.touchdown = 1
    AND p.td_team IS NOT NULL
    AND p.season_type = 'REG'
),
-- 3. Season-to-date share of each team's offensive touchdowns (rushing + receiving)
current_team AS (
  SELECT
    player_id,
    arg_max(team, week) AS team
  FROM nfl.player_games
  WHERE season = (SELECT season FROM next_week)
    AND season_type = 'REG'
  GROUP BY player_id
),
player_tds AS (
  SELECT
    pg.player_id,
    any_value(pg.player) AS player,
    any_value(pg.position) AS position,
    pg.team,
    sum(coalesce(pg.rushing_tds, 0) + coalesce(pg.receiving_tds, 0)) AS tds
  FROM nfl.player_games pg
  JOIN current_team ct
    ON ct.player_id = pg.player_id
   AND ct.team = pg.team
  WHERE pg.season = (SELECT season FROM next_week)
    AND pg.season_type = 'REG'
  GROUP BY pg.player_id, pg.team
),
shares AS (
  SELECT
    *,
    tds / sum(tds) OVER (PARTITION BY team) AS td_share
  FROM player_tds
  WHERE tds > 0
),
-- 4. Expected touchdowns (the number of "cards") for each team and player
teams AS (
  SELECT game_id, home_team AS team, away_team AS opponent, home_pts AS pts FROM slate
  UNION ALL
  SELECT game_id, away_team, home_team, away_pts FROM slate
),
cards AS (
  SELECT
    t.game_id,
    t.team,
    t.pts,
    s.player,
    s.position,
    s.tds AS season_tds,
    s.td_share,
    t.pts * r.tds_per_point * r.offense_share * s.td_share AS exp_tds
  FROM teams t
  JOIN shares s USING (team), rates r
  UNION ALL
  SELECT
    t.game_id,
    t.team,
    t.pts,
    'Defense or special teams',
    'D/ST',
    NULL,
    NULL,
    t.pts * r.tds_per_point * (1 - r.offense_share)
  FROM teams t, rates r
),
game_total AS (
  SELECT
    game_id,
    sum(exp_tds) AS game_exp_tds
  FROM cards
  GROUP BY game_id
)
SELECT
  (SELECT week FROM next_week) AS week,
  s.game_date,
  s.away_team || ' @ ' || s.home_team AS game,
  s.spread_line,
  s.total_line,
  c.team,
  c.pts AS team_pts,
  c.player,
  c.position,
  c.season_tds,
  round(100 * c.td_share, 1) AS td_share_pct,
  round(c.exp_tds, 3) AS exp_tds,
  -- first TD: his share of all the cards, times the chance there's a touchdown at all
  round(100 * c.exp_tds / gt.game_exp_tds * (1 - exp(-gt.game_exp_tds)), 1) AS first_td_pct,
  -- anytime: at least one of his cards in the game's draws
  round(100 * (1 - exp(-c.exp_tds)), 1) AS anytime_pct
FROM cards c
JOIN game_total gt USING (game_id)
JOIN slate s USING (game_id)
ORDER BY s.game_date, s.game_id, first_td_pct DESC
</textarea>

</details>

## What this leaves out

- **Injuries.** A player who's out still shows up. To drop him, add a line `AND pg.player <> 'Name'` to the `player_tds` step in the query; his share moves to his teammates.
- **Small samples.** Shares are season to date with no smoothing, so a backup with one touchdown on a low scoring team can look high, and a player who hasn't scored yet gets zero.
- **Trades.** A traded player's share counts only his touchdowns with his current team.
- **Game script.** The model treats touchdowns as arriving at steady rates. Opening scripts and who receives the kickoff nudge the first touchdown a little.
- **Sportsbook margin.** The fair odds have none. A book's first touchdown prices usually carry a large margin across all the players, so compare after removing it.

<script type="module" src="/sql/cell.js"></script>
<script type="module" src="/analysis/first-touchdown/calculator.js"></script>
