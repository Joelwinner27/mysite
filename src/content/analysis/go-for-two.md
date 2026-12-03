---
title: "Down 14? Go for 2 on the first touchdown"
type: quick-hit
sport: "NFL"
date: 2026-12-03
summary: "Kicking twice sends every game to overtime. Going for 2 right away wins more often whenever you convert more than 38% of the time, and NFL teams convert about 48%."
stats:
  - { value: "60.5%", label: "Win chance going for 2 on the first TD, at a 48% two-point rate" }
  - { value: "50%", label: "Win chance kicking both and playing for overtime" }
  - { value: "38.2%", label: "Two-point rate where going early stops paying off" }
chart: "/analysis/go-for-two/chart.png"
chartCaption: "Win probability of each plan by two-point rate, assuming two touchdowns, automatic extra points and a 50/50 overtime."
thumbnail: "/analysis/go-for-two/chart.png"
data: "None. Every number comes from the formulas."
code: "https://github.com/Joelwinner27/mysite/blob/main/analysis/quick-hits/go-for-two.R"
tools: ["R", "ggplot2", "JavaScript"]
---

You're down 14 late and you just scored. Kick the extra point, or go for 2? Most coaches kick, kick again after the next touchdown, and play for overtime. The math says go for 2 now.

## The assumptions

- You score a second touchdown and they don't score in between. That's needed for any of these plans to matter.
- A two-point try works with probability $$p$$. NFL teams convert about 48%.
- Extra points always go in.
- Overtime is a coin flip.

## Three plans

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

## When each one wins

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

## Why going early matters

B and C both give you one two-point try to win the game outright. The difference is what happens when it fails. In B, a miss ends the game. In C, there's still a touchdown to come, so a miss leaves you a way back to overtime. That backup is worth $$\tfrac{p(1-p)}{2}$$, or 12.5 points of win probability at $$p = 50\%$$. Going early also tells you what you need for the rest of the game, which helps with the clock, fourth downs and onside kicks.

## Changing the assumptions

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
