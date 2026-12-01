# Football states: a toy expected-points model (after Winston, "Mathletics").
# Run from the repo root:  Rscript analysis/deep-dives/football-states.R
#
# The field has n states. Each snap the offense advances one state with probability p,
# otherwise it turns the ball over and the other team takes over at the mirror spot
# (state i becomes their state n + 1 - i). Advancing from state n is a score worth `pts`,
# and the other team then starts at its own state 1. Both teams are equally good and the
# game never ends, so V(i) is the expected future win margin with the ball at state i.

library(dplyr)
library(tidyr)
library(ggplot2)

out_dir <- "public/analysis/football-states"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
paper <- "#F8F2E6"; ink <- "#231C14"; muted <- "#6E604C"; press <- "#A3322A"; rule <- "#CFC3AD"

# ---- Exact values: solve the linear system ---------------------------------------
# V(i) = p * [V(i+1), or pts - V(1) when i = n] - (1 - p) * V(n + 1 - i)
# Move everything to the left side and solve A V = b.
solve_states <- function(n = 5, p = 0.5, pts = 7) {
  A <- diag(n)
  b <- numeric(n)
  for (i in 1:n) {
    if (i < n) A[i, i + 1] <- A[i, i + 1] - p
    else { A[i, 1] <- A[i, 1] + p; b[i] <- p * pts }
    j <- n + 1 - i
    A[i, j] <- A[i, j] + (1 - p)
  }
  solve(A, b)
}

V <- solve_states()
print(round(V, 4))   # -5.25 -1.75  1.75  5.25  8.75
stopifnot(isTRUE(all.equal(V, c(-5.25, -1.75, 1.75, 5.25, 8.75))))

# EPA of each outcome: advancing (or scoring) and turning it over, from each state.
n <- length(V)
epa <- tibble(
  state   = 1:n,
  success = c(V[2:n] - V[1:(n - 1)], 7 - V[1] - V[n]),
  failure = -V[n:1] - V
)
print(epa)           # every success is +3.5, every failure -3.5

# ---- Monte Carlo: play the game and see if it agrees -----------------------------
# Start with the ball at state s, play about `snaps` snaps, record the margin. With a long
# enough game, the average margin settles on V(s).
# Catch: the chain is periodic. Stopping every game after exactly 200 snaps leaves a bias of
# +/-0.35 that never goes away (it flips with the parity of the start state). Stopping at 200
# or 201 snaps, a coin flip per game, cancels it.
simulate_margin <- function(start, games, snaps = 200, n = 5, p = 0.5, pts = 7) {
  # All games at once: one vector entry per game, one loop pass per snap.
  s <- rep(start, games)     # where the ball is, from the offense's point of view
  sign <- rep(1, games)      # +1 when we have the ball, -1 when they do
  m <- numeric(games)        # our margin so far
  extra <- runif(games) < 0.5   # this game gets snap number snaps + 1
  for (k in seq_len(snaps + 1)) {
    adv <- runif(games) < p
    if (k > snaps) adv[!extra] <- NA
    play <- !is.na(adv); adv[!play] <- FALSE
    score <- play & adv & s == n
    m <- m + score * sign * pts
    s_new <- ifelse(score, 1, ifelse(adv, s + 1, n + 1 - s))
    sign_new <- ifelse(adv & !score, sign, -sign)   # a score or a turnover flips possession
    s <- ifelse(play, s_new, s); sign <- ifelse(play, sign_new, sign)
  }
  m
}

set.seed(2026)
games <- 20000
sims <- lapply(1:n, function(s) tibble(state = s, game = 1:games, margin = simulate_margin(s, games)))
sims <- bind_rows(sims) |>
  group_by(state) |>
  mutate(running = cumsum(margin) / game,
         se = sd(margin) / sqrt(game)) |>
  ungroup()

sims |> group_by(state) |> summarise(sim = mean(margin), se = sd(margin) / sqrt(n())) |>
  mutate(exact = V) |> print()

theme_paper <- theme_minimal(base_size = 13) +
  theme(plot.background = element_rect(fill = paper, colour = NA),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = rule, linewidth = 0.3),
        text = element_text(colour = ink),
        axis.text = element_text(colour = muted),
        plot.title = element_text(face = "bold", size = 16),
        plot.subtitle = element_text(colour = muted),
        plot.title.position = "plot",
        legend.position = "none",
        plot.margin = margin(14, 18, 10, 14))

# ---- Chart 1: the values ---------------------------------------------------------
vals <- tibble(state = factor(1:n), V = V)
p1 <- ggplot(vals, aes(state, V)) +
  geom_hline(yintercept = 0, colour = ink, linewidth = 0.5) +
  geom_col(aes(fill = V > 0), width = 0.62) +
  geom_text(aes(label = sprintf("%+.2f", V), vjust = ifelse(V > 0, -0.5, 1.5)),
            colour = ink, fontface = "bold", size = 4.6) +
  annotate("text", x = 1:4 + 0.5, y = -6.6, label = "+3.5 \u2192",
           colour = muted, size = 3.6, fontface = "italic") +
  scale_fill_manual(values = c(`TRUE` = press, `FALSE` = muted)) +
  scale_y_continuous(limits = c(-7, 10.5), breaks = seq(-6, 9, 3)) +
  labs(title = "Every step down the field is worth 3.5 points",
       subtitle = "Expected future win margin with the ball at each state (p = 0.5, touchdown = 7)",
       x = "State (5 is one snap from scoring)", y = "V(i), points") +
  theme_paper
ggsave(file.path(out_dir, "values.png"), p1, width = 8, height = 4.8, dpi = 200, bg = paper)

# ---- Chart 2: simulation converging to the exact values --------------------------
keep <- unique(round(10^seq(1, log10(games), length.out = 300)))
conv <- sims |> filter(game %in% keep)
p2 <- ggplot(conv, aes(game, running, group = state)) +
  geom_ribbon(aes(ymin = running - 2 * se, ymax = running + 2 * se), fill = rule, alpha = 0.45) +
  geom_segment(data = vals, aes(x = 10, xend = games, y = V, yend = V), linetype = "dashed",
               colour = ink, linewidth = 0.4, inherit.aes = FALSE) +
  geom_line(aes(colour = factor(state)), linewidth = 0.7) +
  geom_text(data = vals, aes(x = games * 1.15, y = V, label = paste0("V(", state, ") = ", sprintf("%.2f", V))),
            hjust = 0, size = 3.6, colour = ink, inherit.aes = FALSE) +
  scale_colour_manual(values = c("#6E604C", "#8B7D68", "#4A3F31", "#C25A4F", press)) +
  scale_x_log10(breaks = 10^(1:4), labels = scales::comma, expand = expansion(mult = c(0.02, 0.3))) +
  coord_cartesian(ylim = c(-16, 20)) +
  labs(title = "Play enough games and the averages land on the math",
       subtitle = "Average margin over a 200-snap game, by starting state, as simulated games pile up.\nDashed lines are the exact values; bands are \u00b12 standard errors.",
       x = "Simulated games (log scale)", y = "Average margin, points") +
  theme_paper
ggsave(file.path(out_dir, "convergence.png"), p2, width = 8, height = 4.8, dpi = 200, bg = paper)

# ---- Closed form ------------------------------------------------------------------
# The values are always a straight line: V(i) = (pts / 2) * ((1 - p) * (2i - n - 1) + p).
# Each step is worth pts * (1 - p); a success gains that, a turnover costs pts * p,
# so the average EPA of a snap is p * pts(1 - p) - (1 - p) * pts * p = 0.
closed <- function(n = 5, p = 0.5, pts = 7) pts / 2 * ((1 - p) * (2 * (1:n) - n - 1) + p)
for (pp in c(0.3, 0.5, 0.7)) for (nn in c(3, 5, 10))
  stopifnot(isTRUE(all.equal(closed(nn, pp), solve_states(nn, pp))))

# ---- Chart 3: what changes when both offenses get better --------------------------
grid <- expand_grid(p = c(0.4, 0.5, 0.6)) |>
  mutate(V = lapply(p, \(x) tibble(state = 1:5, V = solve_states(p = x)))) |>
  unnest(V)
print(grid |> pivot_wider(names_from = state, values_from = V))
p3 <- ggplot(grid, aes(state, V, colour = factor(p))) +
  geom_hline(yintercept = 0, colour = ink, linewidth = 0.5) +
  geom_line(linewidth = 0.9) + geom_point(size = 2.4) +
  geom_text(data = filter(grid, state == 5), aes(label = paste0("p = ", p)), hjust = -0.25, size = 3.8) +
  scale_colour_manual(values = c(`0.4` = muted, `0.5` = ink, `0.6` = press)) +
  scale_x_continuous(breaks = 1:5, expand = expansion(mult = c(0.04, 0.16))) +
  labs(title = "Better offenses make field position matter less",
       subtitle = "V(i) for three success rates (both teams). Each step is worth 7(1 - p): 4.2, 3.5 and 2.8 points.",
       x = "State", y = "V(i), points") +
  theme_paper
ggsave(file.path(out_dir, "by-p.png"), p3, width = 8, height = 4.8, dpi = 200, bg = paper)
