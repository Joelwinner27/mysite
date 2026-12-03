# Down 14, when do you go for 2? Win probability of three plans, by two-point success rate p.
# Run from the repo root:  Rscript analysis/quick-hits/go-for-two.R
#
# Assumes you score two touchdowns and they don't score in between.
#   k = extra point success, o = chance to win in overtime.
#   A: kick both, play for overtime
#   B: kick first, go for 2 on the second touchdown to win
#   C: go for 2 on the first touchdown (kick to win if it works, go for 2 again if not)
# A missed kick leaves you down 2 after the second touchdown, so you go for 2 to force overtime.

library(dplyr)
library(tidyr)
library(ggplot2)

A <- function(p, k = 1, o = 0.5) k^2 * o + (1 - k) * p * o
B <- function(p, k = 1, o = 0.5) k * p + (1 - k) * p * o
C <- function(p, k = 1, o = 0.5) p * (k + (1 - k) * o) + (1 - p) * p * o

# C - B is o * p * (1 - p) for any k: going early is never worse than going late.
stopifnot(isTRUE(all.equal(C(0.3, 0.9, 0.6) - B(0.3, 0.9, 0.6), 0.6 * 0.3 * 0.7)))

breakeven <- uniroot(\(p) C(p) - A(p), c(0.1, 0.9))$root
cat("C beats A when p >", round(breakeven, 4), " (3 - sqrt(5)) / 2 =", round((3 - sqrt(5)) / 2, 4), "\n")
cat("At p = 0.48:  A", A(0.48), " B", B(0.48), " C", C(0.48), "\n")
cat("Kick 94%:     A", round(A(0.48, 0.94), 4), " B", round(B(0.48, 0.94), 4), " C", round(C(0.48, 0.94), 4), "\n")

paper <- "#F8F2E6"; ink <- "#231C14"; muted <- "#6E604C"; press <- "#A3322A"; rule <- "#CFC3AD"

curves <- tibble(p = seq(0.2, 0.8, by = 0.005)) |>
  mutate(A = A(p), B = B(p), C = C(p)) |>
  pivot_longer(A:C, names_to = "plan", values_to = "win")
labels <- tibble(plan = c("A", "B", "C"),
                 text = c("A: Kick both", "B: 2 on the second TD", "C: 2 on the first TD"),
                 p = 0.8) |>
  mutate(win = c(A(0.8), B(0.8), C(0.8)))

out_dir <- "public/analysis/go-for-two"
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

g <- ggplot(curves, aes(p, win, colour = plan)) +
  annotate("rect", xmin = 0.45, xmax = 0.51, ymin = -Inf, ymax = Inf, fill = rule, alpha = 0.45) +
  annotate("text", x = 0.48, y = 0.885, label = "NFL two-point\nrate, about 48%", size = 3.3, colour = muted, lineheight = 0.9) +
  geom_vline(xintercept = breakeven, linetype = "dashed", colour = muted, linewidth = 0.4) +
  annotate("text", x = breakeven - 0.008, y = 0.24, label = sprintf("Break-even %.1f%%", 100 * breakeven),
           hjust = 1, size = 3.3, colour = muted) +
  geom_line(linewidth = 1.1) +
  geom_text(data = labels, aes(label = text), hjust = -0.06, size = 3.9, fontface = "bold") +
  scale_colour_manual(values = c(A = muted, B = ink, C = press)) +
  scale_x_continuous(labels = scales::percent, breaks = seq(0.2, 0.8, 0.1), expand = expansion(mult = c(0.02, 0.40))) +
  scale_y_continuous(labels = scales::percent, limits = c(0.18, 0.92), breaks = seq(0.2, 0.9, 0.1)) +
  labs(title = "Down 14: go for 2 on the first touchdown",
       subtitle = "Win probability of each plan, assuming two touchdowns, automatic extra points and a 50/50 overtime",
       x = "Two-point conversion rate", y = "Win probability") +
  theme_minimal(base_size = 13) +
  theme(plot.background = element_rect(fill = paper, colour = NA),
        panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = rule, linewidth = 0.3),
        text = element_text(colour = ink), axis.text = element_text(colour = muted),
        plot.title = element_text(face = "bold", size = 16), plot.subtitle = element_text(colour = muted, size = 10.5),
        plot.title.position = "plot", legend.position = "none", plot.margin = margin(14, 18, 10, 14))
ggsave(file.path(out_dir, "chart.png"), g, width = 8, height = 4.8, dpi = 200, bg = paper)
