---
title: "Down 14? Go for 2 on the first touchdown"
type: quick-hit
sport: "NFL"
date: 2026-12-03
summary: "Going for 2 on the first touchdown is the better plan. If you score twice, it wins about 60% of the time instead of 50%. In real games, it raises your chance from 11% to 14% and costs nothing."
chart: "/analysis/go-for-two/chart.png"
chartCaption: "Win probability of each plan by two-point rate, assuming two touchdowns, automatic extra points and a 50/50 overtime."
thumbnail: "/analysis/go-for-two/chart.png"
data: "The formulas need none. The section on what teams actually do uses the decisions table in this site's database, from nflverse play by play."
code: "https://github.com/Joelwinner27/mysite/blob/main/analysis/quick-hits/go-for-two.R"
tools: ["R", "ggplot2", "JavaScript", "SQL", "DuckDB"]
---

You're down 14 late and you just scored. Kick the extra point, or go for 2? Most coaches used to kick, kick again after the next touchdown, and play for overtime. The answer is go for 2 now, and this post shows it two ways:

- **Part 1, the math:** if you score twice, which plan wins most often?
- **Part 2, real games:** you have to choose before you know you'll score again. How often do you, and what is the choice really worth?

## Part 1: If you score twice

Start with the best case: you score again and the other team doesn't. Which plan wins most often?

<section aria-label="Part 1 · the bottom line" class="border-2 border-ink bg-paper-light">
<p class="kicker bg-ink px-3 py-1 text-paper">Part 1 · the bottom line</p>
<dl class="grid sm:grid-cols-3">
<div class="flex flex-col gap-1 p-4"><dd class="headline text-2xl text-ink">60.5% vs. 50%</dd><dt class="text-sm text-ink-soft">Chance to win if you go for 2 first vs. kick twice, when you score twice</dt></div>
<div class="flex flex-col gap-1 p-4 border-t border-rule-light sm:border-t-0 sm:border-l"><dd class="headline text-2xl text-ink">38.2%</dd><dt class="text-sm text-ink-soft">Two point rate needed for going early to pay off. NFL teams make about 48%</dt></div>
<div class="flex flex-col gap-1 p-4 border-t border-rule-light sm:border-t-0 sm:border-l"><dd class="headline text-2xl text-ink">Never worse</dd><dt class="text-sm text-ink-soft">Going for 2 on the first touchdown always beats waiting until the second</dt></div>
</dl>
</section>

### The assumptions

- You score a second touchdown and they don't score in between. That's needed for any of these plans to matter.
- A two-point try works with probability $$p$$. NFL teams convert about 48%.
- Extra points always go in.
- Overtime is a coin flip.

### Three plans

**A: Kick both.** Touchdown and kick puts you down 7, touchdown and kick ties it. Every game goes to overtime.

$$
P(\text{win}) = 0.5
$$

**B: Kick first, go for 2 on the second touchdown to win.** One try, no overtime.

$$
P(\text{win}) = p
$$

**C: Go for 2 on the first touchdown.** If it works, you're down 6, and the second touchdown and kick win it by 1. If it fails, you're down 8, so after the second touchdown you go for 2 again to force overtime.

$$
P(\text{win}) = p + (1-p)\cdot p \cdot 0.5
$$

| Two-point rate | A: kick both | B: 2 on the second | C: 2 on the first |
|---|---|---|---|
| 35% | 50.0% | 35.0% | 46.4% |
| 40% | 50.0% | 40.0% | 52.0% |
| **48%** | **50.0%** | **48.0%** | **60.5%** |
| 55% | 50.0% | 55.0% | 67.4% |

### When each one wins

**B beats A** only when $$p > 50\%$$. At the league rate it's slightly worse than kicking.

**C beats A** when $$p + \tfrac{p(1-p)}{2} > \tfrac12$$, which works out to $$p^2 - 3p + 1 < 0$$:

$$
p > \frac{3 - \sqrt{5}}{2} \approx 38.2\%
$$

That's ten points below the league average. (It's also $$1/\varphi^2$$, where $$\varphi$$ is the golden ratio.)

**C always beats B:**

$$
C - B = \frac{p(1-p)}{2} > 0
$$

### Why going early matters

B and C both give you one two-point try to win the game outright. The difference is what happens when it fails. In B, a miss ends the game. In C, there's still a touchdown to come, so a miss leaves you a way back to overtime. That backup is worth $$\tfrac{p(1-p)}{2}$$, or 12.5 points of win probability at $$p = 50\%$$. Going early also tells you what you need for the rest of the game, which helps with the clock, fourth downs and onside kicks.

### Changing the assumptions

Real kickers miss and overtime isn't always a coin flip. Call the extra point rate $$k$$ and your chance to win in overtime $$o$$. Each plan now has four ways it can go. Every term in its formula is one of those paths: the chance the path happens times the chance you win from there. If you're ever down 2 after the second touchdown, you go for 2 to force overtime (OT).

**A: Kick both**

| # | What happens | Chance of path | Win chance |
|---|---|---|---|
| 1 | Make kick 1 (down 7) → TD → make kick 2 (tied) | k · k | o (OT) |
| 2 | Make kick 1 → TD → miss kick 2 (down 1) | k · (1 − k) | 0 |
| 3 | Miss kick 1 (down 8) → TD (down 2) → make 2 (tied) | (1 − k) · p | o (OT) |
| 4 | Miss kick 1 → TD → miss 2 | (1−k)(1−p) | 0 |

$$
A = \underbrace{k \cdot k \cdot o}_{\text{path 1}} + \underbrace{(1-k)\cdot p \cdot o}_{\text{path 3}}
$$

**B: Kick first, go for 2 on the second touchdown**

| # | What happens | Chance of path | Win chance |
|---|---|---|---|
| 1 | Make kick (down 7) → TD (down 1) → make 2 | k · p | 1 |
| 2 | Make kick → TD → miss 2 | k · (1 − p) | 0 |
| 3 | Miss kick (down 8) → TD (down 2) → make 2 (tied) | (1 − k) · p | o (OT) |
| 4 | Miss kick → TD → miss 2 | (1−k)(1−p) | 0 |

$$
B = \underbrace{k \cdot p}_{\text{path 1}} + \underbrace{(1-k)\cdot p \cdot o}_{\text{path 3}}
$$

**C: Go for 2 on the first touchdown**

| # | What happens | Chance of path | Win chance |
|---|---|---|---|
| 1 | Make 2 (down 6) → TD (tied) → make kick | p · k | 1 |
| 2 | Make 2 → TD (tied) → miss kick (still tied) | p · (1 − k) | o (OT) |
| 3 | Miss 2 (down 8) → TD (down 2) → make 2 (tied) | (1 − p) · p | o (OT) |
| 4 | Miss 2 → TD → miss 2 | (1−p)(1−p) | 0 |

$$
\begin{aligned}
C = {} & \underbrace{p \cdot k}_{\text{path 1}} + \underbrace{p\,(1-k)\cdot o}_{\text{path 2}} \\
& + \underbrace{(1-p)\cdot p \cdot o}_{\text{path 3}}
\end{aligned}
$$

Put $$k = 1$$ and $$o = 0.5$$ back in and every $$(1-k)$$ term drops out, leaving the simple formulas from the top: $$A = 0.5$$, $$B = p$$ and $$C = p + (1-p)\cdot p \cdot 0.5$$.

Comparing C and B term by term, C's path 1 matches B's path 1 and C's path 2 matches B's path 3. What's left is C's path 3, the backup you get from going early:

$$
C - B = (1-p)\cdot p \cdot o
$$

That's never negative, whatever $$k$$ and $$o$$ are, so going early is never worse than going late.

With 94% kicks, a 48% two-point rate and a 50/50 overtime:

$$
\begin{aligned}
A &= 0.94^2 \cdot 0.5 + 0.06 \cdot 0.48 \cdot 0.5 \\
  &= 0.442 + 0.014 = 45.6\% \\[6pt]
B &= 0.94 \cdot 0.48 + 0.06 \cdot 0.48 \cdot 0.5 \\
  &= 0.451 + 0.014 = 46.6\% \\[6pt]
C &= 0.48 \cdot 0.94 + 0.48 \cdot 0.06 \cdot 0.5 \\
  &\quad + 0.52 \cdot 0.48 \cdot 0.5 \\
  &= 0.451 + 0.014 + 0.125 \\
  &= 59.0\%
\end{aligned}
$$

Move the sliders to try your own numbers. Drag on the chart to change the two-point rate.

<div id="g2-sim"></div>
<script src="/analysis/go-for-two/chart.js" defer></script>

## Part 2: In real games

Part 1 assumed you score twice. A real coach has to choose before knowing that, so this part uses real games to see how often it happens and what the choice is worth.

<section aria-label="Part 2 · the bottom line" class="border-2 border-ink bg-paper-light">
<p class="kicker bg-ink px-3 py-1 text-paper">Part 2 · the bottom line</p>
<dl class="grid sm:grid-cols-3">
<div class="flex flex-col gap-1 p-4"><dd class="headline text-2xl text-ink">14% vs. 11%</dd><dt class="text-sm text-ink-soft">Chance to win if you go for 2 vs. kick. Going for 2 costs nothing</dt></div>
<div class="flex flex-col gap-1 p-4 border-t border-rule-light sm:border-t-0 sm:border-l"><dd class="headline text-2xl text-ink">1 in 5</dd><dt class="text-sm text-ink-soft">Teams in this spot that score again, the only time the choice matters</dt></div>
<div class="flex flex-col gap-1 p-4 border-t border-rule-light sm:border-t-0 sm:border-l"><dd class="headline text-2xl text-ink">About half</dd><dt class="text-sm text-ink-soft">Of coaches now go for 2 here. From 2002 to 2017, none did</dt></div>
</dl>
</section>

The database has every try after a touchdown since 1999. The queries below find the exact spot this post is about: down 14 in the fourth quarter, score a touchdown to trail by 8, then choose. Both stop at December 16, 2026, so they match the text; delete the date line to bring them up to date.

### Coaches have come around

With 8 minutes or less left, roughly the last two possessions, teams kicked every single time from 2002 through 2017. The first try in years came in 2018, and since 2023 teams have gone for 2 in **20 of 35** chances, 57%.

<div id="g2-trend"></div>

<textarea class="sql-cell" id="g2-trend-sql" data-autorun>
-- Down 14, scored a touchdown with 8 minutes or less left to trail by 8: kick or go for 2?
SELECT
  d.season,
  count(*) FILTER (WHERE d.choice = 'go_for_2') AS went_for_2,
  count(*) FILTER (WHERE d.choice = 'kick') AS kicked
FROM nfl.decisions d
JOIN nfl.games g USING (game_id)
WHERE d.situation = 'after_touchdown'
  AND d.score_differential = -8
  AND d.qtr = 4
  AND d.game_seconds_remaining <= 8 * 60
  AND g.game_date <= DATE '2026-12-16'
GROUP BY d.season
ORDER BY d.season
</textarea>

### Does it work?

The math above skips the hard part. It assumes you score another touchdown and the other team doesn't score first, but a coach has to choose before knowing either. So start with every real chance and walk down to the games where that assumption held, over the whole fourth quarter:

| | Kicked | Went for 2 | All |
|---|---|---|---|
| Scored to trail by 8 | 402 | 50 | 452 |
| ✗ Nobody scored again | 174 | 26 | 200 |
| ✗ The other team scored first | 131 | 13 | 144 |
| ✗ Something else first (own field goal, safety) | 6 | 2 | 8 |
| **✓ Same team scored a touchdown next** | **91** | **9** | **100** |
| Then won | 42 | 5 | |
| **Win rate** | **46%** | **56%** | |
| What the math predicts | 46% | 59% | |

Only about **1 in 5** teams get to the moment this post is about. In the other 4, the choice doesn't change the result: of the 352 teams that didn't score next, 5 won.

### What it's worth when you decide

At the moment of the choice you're in deep trouble either way. You still need a stop, another touchdown drive, and one or two 2 point tries to go right. Going for 2 early only helps with the last part, so it takes you from bad to less bad:

| From the moment you score to trail by 8 | Kick | Go for 2 |
|---|---|---|
| Chance you score the next touchdown | 22% | 22% |
| Chance you win if you do | 46% | 59% |
| Chance you win some other way | 1% | 1% |
| **Chance you win the game** | **11%** | **14%** |

**The key is that it costs nothing.** In the 78% of games where you don't score next, you were losing anyway: 5 of those 352 teams won, whatever they chose. All of the difference comes from the 1 in 5 games where you do score again, and there going for 2 wins about 13 points more often. Going from 11% to 14% for free is worth taking every time.

With 8 minutes or less left, fewer teams get to score again (18%), so it's about 9% against 11%.

### Do real games agree?

- **Kicking: the math nails it.** 91 games is a fair sample, and 46% lands right on the 46% prediction.
- **Going for 2: too early to tell.** 9 games isn't a large enough sample size. And 2 of the 5 wins came after both 2 point tries failed, on a field goal at the end, which isn't the plan working.
- **A 3 point edge is too small to see in the full count yet.** Across all 452 chances, teams that kicked won 12% and teams that went for 2 won 10%. With only 50 tries, that gap is well within chance.

It will take years of games before real results can settle it, which is why this post leans on the math. The query behind the walkdown is below. It reads every scoring play since 1999, so the first run takes about half a minute. Change `15 * 60` to `8 * 60` to see only the last 8 minutes.

<textarea class="sql-cell">
-- Every time a team scored a 4th quarter touchdown to trail by 8,
-- walked down to the games where this post's assumption held:
-- the same team scored the next touchdown before anyone else scored.
WITH first_td AS (
  SELECT
    d.game_id,
    d.play_id,
    d.posteam,
    d.choice,
    CASE WHEN d.posteam = h.franchise
         THEN g.home_score > g.away_score
         ELSE g.away_score > g.home_score END AS won
  FROM nfl.decisions d
  JOIN nfl.games g USING (game_id)
  -- games keeps old team codes (SD, OAK, STL); plays use today's (LAC, LV, LA)
  JOIN nfl.teams h ON h.team = g.home_team
  WHERE d.situation = 'after_touchdown'
    AND d.score_differential = -8
    AND d.qtr = 4
    AND d.game_seconds_remaining <= 15 * 60  -- try 8 * 60 for the last 8 minutes
    AND g.game_date <= DATE '2026-12-16'
),
-- The first score after the try, if any
next_score AS (
  SELECT
    f.game_id,
    f.play_id,
    arg_min(
      CASE WHEN p.touchdown = 1 AND p.td_team = f.posteam THEN 'Same team scored a touchdown next'
           WHEN p.touchdown = 1 OR (p.field_goal_result = 'made' AND p.posteam <> f.posteam)
             THEN 'The other team scored first'
           ELSE 'Something else first (own field goal, safety)' END,
      p.play_id) AS what
  FROM first_td f
  JOIN nfl.plays p
    ON p.game_id = f.game_id
   AND p.play_id > f.play_id
   AND (p.touchdown = 1 OR p.field_goal_result = 'made' OR p.safety = 1)
  GROUP BY f.game_id, f.play_id
),
steps AS (
  SELECT
    f.choice,
    f.won,
    coalesce(n.what, 'Nobody scored again') AS what
  FROM first_td f
  LEFT JOIN next_score n USING (game_id, play_id)
)
SELECT
  what AS "What happened next",
  count(*) FILTER (WHERE choice = 'kick') AS "Kicked",
  count(*) FILTER (WHERE choice = 'go_for_2') AS "Went for 2",
  count(*) AS "All",
  round(100 * count(*) / sum(count(*)) OVER ())::int || '%' AS "Share",
  count(*) FILTER (WHERE won) AS "Won"
FROM steps
GROUP BY what
ORDER BY count(*) DESC
</textarea>

<script type="module" src="/sql/cell.js"></script>
<script type="module" src="/analysis/go-for-two/trend.js"></script>
