# 05_threshold.R — "How sure do I need to be?" for out-of-bounds challenges
#
#   G = gain in win probability (WP) if the call is overturned
#   T = value of the timeout lost if the challenge fails (assumption: 1/2/3%)
#   O = value of keeping a challenge for later (from the data)
#
#   1st challenge: win -> keep timeout + still have a challenge
#                  lose -> lose timeout + no more challenges
#                  p* = (T + O) / (G + T + O)
#   2nd challenge: your last one is used up whether you win or lose
#                  p* = (T + O) / (G + T)
#
# Output: confidence_needed() calculator, p* grids, backtest of real challenges

source("00_setup.R")
library(mgcv)
library(glmnet)

fit   <- read_rds(file.path(out_dir, "best_model.rds"))$fit
ch    <- read_rds(file.path(out_dir, "challenges.rds"))          # out-of-bounds only
rates <- read_rds(file.path(out_dir, "overturn_rates.rds"))
epp   <- read_rds(file.path(out_dir, "epp_curve.rds"))
pos   <- read_rds(file.path(out_dir, "pos_model.rds"))
n_all <- read_rds(file.path(out_dir, "n_all_challenges.rds"))

# Points lost vs a fresh possession when you get the ball with s seconds left
shot_clock_adj <- function(s) approx(epp$shot_clock, epp$vs_full, xout = pmin(pmax(s, 0), 30), rule = 2)$y

# ---- G: gain if the call is overturned -----------------------------------
# Overturned: our ball, shot clock s. Stands: their ball, fresh possession.
gain_oob <- function(m, t, s = 30, sd = 0, h = 0) {
  s <- pmin(s, t)                                   # shot clock can't exceed game clock
  wp_us_ball(fit, m + shot_clock_adj(s), t, sd, h) - wp_them_ball(fit, m, t, sd, h)
}

# ---- O: value of keeping a challenge for later ---------------------------
# (challenges per team per second) x (seconds left) x (avg value of a challenge)
n_games    <- n_distinct(pos$gameId)                # needs the FULL possessions file
lambda_sec <- n_all / (2 * n_games * 2400)
ch         <- ch |> mutate(gain = gain_oob(margin, time_left, coalesce(shot_clock_before, 30), 0, home))
p_bar      <- mean(ch$overturned)
avg_value  <- mean(p_bar * ch$gain, na.rm = TRUE)
option_value <- function(t) pmin(lambda_sec * t, 1) * avg_value

cat("Challenges per team per game:", round(lambda_sec * 2400, 3), "\n")
cat("Median WP gain of real out-of-bounds challenges:", round(median(ch$gain, na.rm = TRUE), 4), "\n")
cat("Average value of a challenge (overturn rate x gain):", round(avg_value, 4), "\n")
cat("Timeout levels as a share of the median real gain:\n")
print(round(timeout_levels / median(ch$gain, na.rm = TRUE), 2))

# ---- The calculator -------------------------------------------------------
confidence_needed <- function(margin, time_left, shot_clock = 30, strength_diff = 0, home = 0,
                              challenge_number = 1, timeout_value = timeout_levels["moderate"]) {
  G <- gain_oob(margin, time_left, shot_clock, strength_diff, home)
  T <- unname(timeout_value)
  O <- option_value(time_left)
  first  <- rep_len(challenge_number == 1, length(G))
  p_star <- if_else(first, (T + O) / (G + T + O), (T + O) / (G + T))
  tibble(margin, time_left, shot_clock, strength_diff, challenge_number,
         gain = G, timeout = T, option = O, p_star = pmin(p_star, 1))
}

# Examples you can quote in the report or presentation
examples <- bind_rows(
  confidence_needed(0, 60),                 # tied, 1:00 left
  confidence_needed(-3, 300),               # down 3, 5:00 left
  confidence_needed(0, 2100),               # tied, 15 min into the game
  confidence_needed(0, 300, shot_clock = 5),# tied, 5:00 left, 5 on the shot clock
  confidence_needed(15, 600),               # up 15, 10:00 left
  confidence_needed(0, 300, challenge_number = 2)
)
print(examples)
write_csv(examples, file.path(out_dir, "table_examples.csv"))

# ---- Grids of p* -----------------------------------------------------------
grid_base <- crossing(time_left = seq(2385, 15, by = -30), margin = -20:20)
# Observed overturn rate as a reference, with its uncertainty: a Beta posterior
# Beta(1 + overturned, 1 + not overturned) gives a 95% interval for the rate.
oob_x     <- sum(rates$overturned); oob_n <- sum(rates$n)
oob_ref   <- oob_x / oob_n
oob_band  <- qbeta(c(0.025, 0.975), 1 + oob_x, 1 + oob_n - oob_x)

pstar_plot <- function(g, title) {
  ggplot(g, aes(time_left / 60, margin)) +
    geom_tile(aes(fill = p_star)) +
    facet_wrap(~scenario) +
    scale_x_reverse(breaks = c(40, 30, 20, 10, 0)) +
    scale_fill_gradient2(low = "#1f6fd1", mid = "grey92", high = "#e4002b", midpoint = 0.5,
                         limits = c(0, 1), labels = scales::percent) +
    labs(x = "Minutes left", y = "Score margin (challenging team)", fill = "Confidence\nneeded",
         title = title)
}

scen <- function(label, ...) grid_base |>
  (\(g) confidence_needed(g$margin, g$time_left, ...))() |> mutate(scenario = label)

g_shot <- bind_rows(scen("30 on shot clock", shot_clock = 30),
                    scen("15 on shot clock", shot_clock = 15),
                    scen("5 on shot clock", shot_clock = 5)) |>
  mutate(scenario = fct_inorder(scenario))
ggsave(file.path(out_dir, "fig7_pstar_shotclock.png"),
       pstar_plot(g_shot, "Confidence needed to challenge an out-of-bounds call"),
       width = 11, height = 4.8, dpi = 300, bg = "white")

g_to <- imap_dfr(timeout_levels, \(v, nm)
  scen(paste0(str_to_sentence(nm), " (timeout = ", v * 100, "% WP)"), timeout_value = v)) |>
  mutate(scenario = fct_inorder(scenario))
ggsave(file.path(out_dir, "fig8_pstar_timeout.png"),
       pstar_plot(g_to, "How much the timeout's value matters"),
       width = 11, height = 4.8, dpi = 300, bg = "white")

g_sd <- bind_rows(scen("8-pt underdog", strength_diff = -8), scen("Even", strength_diff = 0),
                  scen("8-pt favorite", strength_diff = 8)) |>
  mutate(scenario = fct_inorder(scenario))
ggsave(file.path(out_dir, "fig9_pstar_strength.png"),
       pstar_plot(g_sd, "Team strength shifts where challenges pay off"),
       width = 11, height = 4.8, dpi = 300, bg = "white")

g_num <- bind_rows(scen("1st challenge", challenge_number = 1), scen("2nd challenge", challenge_number = 2))
ggsave(file.path(out_dir, "fig10_pstar_challenge_number.png"),
       pstar_plot(g_num, "Using your last challenge raises the bar"),
       width = 9, height = 4.8, dpi = 300, bg = "white")

write_csv(bind_rows(g_shot, g_to, g_sd, g_num), file.path(out_dir, "grid_values.csv"))

# ---- Backtest: real out-of-bounds challenges ------------------------------
# These rates describe challenges coaches CHOSE to make, so they are treated as
# uncertain, not fixed:
#   (a) sampling uncertainty: draw each half's rate 2,000 times from its Beta posterior
#   (b) selection bias: what if a marginal challenge only succeeded 50% / 40% of the time?
bt <- ch |>
  filter(periodType != "OVERTIME", time_left > 0) |>   # the model covers regulation only
  mutate(res = confidence_needed(margin, time_left, coalesce(shot_clock_before, 30), 0, home,
                                 challenge_number)) |>
  unnest(res, names_sep = "_") |>
  mutate(window = if_else(time_left > 1200, "1st half", "2nd half"))

set.seed(325)
draws <- rates |>
  mutate(window = if_else(half == "1st half", "1st half", "2nd half")) |>
  select(window, overturned, n) |>
  mutate(draw = map2(overturned, n, \(x, nn) tibble(sim = 1:2000, p = rbeta(2000, 1 + x, 1 + nn - x)))) |>
  select(window, draw) |>
  unnest(draw)

bt_draws <- bt |>
  select(window, res_p_star) |>
  inner_join(draws, by = "window", relationship = "many-to-many") |>
  group_by(window, sim) |>
  summarise(share = mean(p > res_p_star), .groups = "drop") |>
  group_by(window) |>
  summarise(share_cleared = mean(share), lo95 = quantile(share, 0.025), hi95 = quantile(share, 0.975))

bt_tab <- bt |>
  group_by(window) |>
  summarise(challenges = n(), overturn_rate = mean(overturned),
            median_p_star = median(res_p_star),
            if_marginal_50 = mean(0.50 > res_p_star),
            if_marginal_40 = mean(0.40 > res_p_star), .groups = "drop") |>
  left_join(bt_draws, by = "window") |>
  relocate(share_cleared, lo95, hi95, .after = median_p_star)
print(bt_tab)
write_csv(bt_tab, file.path(out_dir, "table_backtest.csv"))
write_rds(bt, file.path(out_dir, "backtest.rds"))

p_bt <- ggplot(bt, aes(res_p_star, fill = window)) +
  geom_histogram(binwidth = 0.05, boundary = 0, colour = "white") +
  annotate("rect", xmin = oob_band[1], xmax = oob_band[2], ymin = -Inf, ymax = Inf, alpha = 0.15) +
  geom_vline(xintercept = oob_ref, linetype = "dashed") +
  facet_wrap(~window, ncol = 1) +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_fill_manual(values = c("#1f6fd1", "#e4002b"), guide = "none") +
  labs(x = "Confidence the model says was needed (p*)", y = "Real challenges",
       title = "Real out-of-bounds challenges: how high was the bar?")
ggsave(file.path(out_dir, "fig11_backtest.png"), p_bt, width = 7, height = 5.5, dpi = 300, bg = "white")

# ---- Sanity check: gain biggest when close & late, ~0 in blowouts ---------
print(confidence_needed(c(0, 0, 0, 20, -20), c(2100, 600, 60, 600, 600)))

# ---- Export for the interactive calculator page ---------------------------
# A win probability lookup table (works for whichever model won) plus the
# few numbers the page needs. Send output/calculator_wp_table.csv and
# output/calculator_params.json to build the page.
calc_table <- crossing(margin = -25:25, time_left = seq(2400, 0, by = -30),
                       strength_diff = c(-10, -5, 0, 5, 10), home = c(-1, 0, 1)) |>
  mutate(time_left = pmax(time_left, 1),
         wp = round(predict_wp(fit, pick(margin, time_left, strength_diff, home)), 4))
write_csv(calc_table, file.path(out_dir, "calculator_wp_table.csv"))

calc_params <- list(
  model         = read_rds(file.path(out_dir, "best_model.rds"))$name,
  epp           = select(epp, shot_clock, vs_full),
  lambda_sec    = lambda_sec,
  avg_value     = avg_value,
  timeout_levels = as.list(timeout_levels),
  overturn_rate = oob_ref,
  overturn_band = oob_band,
  overturn_by_half = select(rates, half, rate, n)
)
jsonlite::write_json(calc_params, file.path(out_dir, "calculator_params.json"),
                     auto_unbox = TRUE, digits = 6, pretty = TRUE)
cat("Calculator export written:", nrow(calc_table), "rows\n")
