---
title: "Where expected points come from: football on a five-square field"
type: deep-dive
sport: "Football"
date: 2026-12-01
summary: "A toy version of football from Wayne Winston's Mathletics, solved by hand, checked by simulation, and built so you can play with it. Every step down the field turns out to be worth exactly 3.5 points."
stats:
  - { value: "+3.5", label: "Value of every step down the field" }
  - { value: "8.75", label: "Value of the ball one snap from scoring, more than a touchdown" }
  - { value: "0", label: "Average EPA of a snap, whatever the settings" }
thumbnail: "/analysis/football-states/values.png"
data: "None. Every number comes from the model."
code: "https://github.com/Joelwinner27/mysite/blob/main/analysis/deep-dives/football-states.R"
tools: ["R", "ggplot2", "JavaScript"]
---

Expected points added (EPA) is the stat behind most modern football analysis, but the models that produce it are big: down, distance, yard line, time and score, fit to years of play by play. Wayne Winston's *Mathletics* has a much smaller version that keeps the idea and drops everything else. It's small enough to solve on a whiteboard, which is where I first worked it out.

## The rules

- The field has five states. You drive from state 1 toward state 5; state 5 is one snap from the end zone.
- You get one attempt to move forward one state. It works half the time: $$p = 0.5$$.
- If it fails, it's a turnover. The other team takes over at the same spot, which from their side of the field is the mirror state: your state $$i$$ is their state $$6 - i$$.
- Advancing from state 5 is a touchdown, worth 7 points. The other team then gets the ball at its own goal line (its state 1).
- Both teams are equally good and the game never ends.

The question: **how much is the ball worth at each state?**

## Setting it up

Let $$V(i)$$ be your expected future win margin (your points minus theirs, from here on) when you have the ball at state $$i$$. From the other team's point of view the same rule holds, so if they have the ball at their state $$j$$, it's worth $$-V(j)$$ to you.

Every snap has two outcomes, so every value is an average of two other values:

$$
V(i) = \underbrace{0.5\,V(i+1)}_{\text{advance}} \;-\; \underbrace{0.5\,V(6-i)}_{\text{turnover}}, \qquad i = 1,\dots,4
$$

State 5 is different, because advancing means scoring 7 and then giving them the ball at their state 1:

$$
V(5) = 0.5\,\big(7 - V(1)\big) \;-\; 0.5\,V(1)
$$

Written out, that's five equations in five unknowns:

$$
\begin{aligned}
V(1) &= 0.5\,V(2) - 0.5\,V(5) \\
V(2) &= 0.5\,V(3) - 0.5\,V(4) \\
V(3) &= 0.5\,V(4) - 0.5\,V(3) \\
V(4) &= 0.5\,V(5) - 0.5\,V(2) \\
V(5) &= 0.5\,(7 - V(1)) - 0.5\,V(1)
\end{aligned}
$$

## Solving it

Everything can be written in terms of $$V(5)$$:

1. The middle equation gives $$1.5\,V(3) = 0.5\,V(4)$$, so $$V(3) = V(4)/3$$.
2. Then $$V(2) = V(4)/6 - V(4)/2 = -V(4)/3$$.
3. Then $$V(4) = 0.5\,V(5) + V(4)/6$$, so $$V(4) = 0.6\,V(5)$$.
4. Then $$V(1) = -V(4)/6 - 0.5\,V(5) = -0.6\,V(5)$$.
5. The last equation becomes $$V(5) = 3.5 + 0.6\,V(5)$$, so $$V(5) = 8.75$$.

| State | 1 | 2 | 3 | 4 | 5 |
|---|---|---|---|---|---|
| $$V(i)$$ | −5.25 | −1.75 | +1.75 | +5.25 | +8.75 |

In R, write the system as $$AV = b$$ and `solve(A, b)` returns all five values at once.

![Bar chart of the five state values, from -5.25 at state 1 to +8.75 at state 5, rising 3.5 each step](/analysis/football-states/values.png)

## What the numbers say

**Every step is worth the same 3.5 points.** The values sit on a straight line, $$V(i) = 3.5\,i - 8.75$$. Moving from state 1 to state 2 matters exactly as much as moving from 4 to 5.

**Every snap has an EPA of +3.5 or −3.5.** EPA is the value after the snap minus the value before it. An advance adds $$V(i+1) - V(i) = 3.5$$. A touchdown from state 5 is worth $$7 - V(1) - V(5) = 7 + 5.25 - 8.75 = 3.5$$ too. A turnover from state $$i$$ is worth $$-V(6-i) - V(i) = -3.5$$ from every state. With a coin flip between them, the average snap is worth exactly zero, which is what has to happen when two equal teams play forever.

**The ball one snap from scoring is worth more than a touchdown.** $$V(5) = 8.75 > 7$$ because both outcomes of that snap are good for you. Score, and you get 7 points plus the other team starting at its own goal line, which is worth −5.25 to them: 7 + 5.25 = 12.25. Fail, and the other team *still* starts at its own goal line, which is worth +5.25 to you. The average of 12.25 and 5.25 is 8.75.

**Having the ball is worth 1.75 points on its own.** At midfield (state 3) the field position is even, but the ball is worth +1.75, because you get the next chance to score. The break-even spot is half a state behind midfield: $$V(2) = -V(3)$$ and $$V(1) = -V(4)$$, so the values are symmetric around 2.5.

## Checking it by simulation

The math says that if you start with the ball at state $$i$$ and play a long game, your average margin should be $$V(i)$$. So I played it: 20,000 games of about 200 snaps from each starting state.

![Running average margin for each starting state as simulated games pile up, each line settling onto its exact value](/analysis/football-states/convergence.png)

There's one catch worth knowing about. The game is *periodic*: if every game stops after exactly 200 snaps, the averages land 0.35 points off the exact values, and adding games never fixes it. The parity of the snap count matters. Stopping each game at 200 or 201 snaps (a coin flip per game) cancels it, and then all five averages land within one standard error of the math.

## Changing the rules

Solving the same system for any success rate $$p$$, field length $$n$$ and touchdown value gives a closed form:

$$
V(i) = \frac{\text{pts}}{2}\Big[(1-p)(2i - n - 1) + p\Big]
$$

It's always a straight line, with each step worth $$\text{pts}\cdot(1-p)$$. An advance gains $$\text{pts}(1-p)$$ and a turnover costs $$\text{pts}\cdot p$$, so the average snap is worth $$p \cdot \text{pts}(1-p) - (1-p)\cdot \text{pts}\,p = 0$$ every time.

What changes is the slope. When both offenses get better, field position matters less: with $$p = 0.6$$ a step is worth 2.8 points, because whoever has the ball will probably move it anyway.

![State values for p = 0.4, 0.5 and 0.6; the lines get flatter as p rises](/analysis/football-states/by-p.png)

## Play with it

Snap the ball yourself and watch every play come out at plus or minus the same EPA, then change the sliders and run the simulation to see the averages settle on the exact values.

<div id="fs-sim"></div>
<script src="/analysis/football-states/sim.js" defer></script>

## Why it matters

Real expected points models work the same way, only with far more states: every combination of down, distance and yard line, with values estimated from play by play instead of solved from five equations. The ideas carry over directly. A state's value is the average of where it can lead, EPA is the change in that value, and a play that "fails" half the time can still be the right call if the two outcomes are far enough apart.
