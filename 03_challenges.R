# 03_challenges.R — what real out-of-bounds challenges tell us
# Overturn rates by half and time, plus a logistic model of overturns.
# (All call types are counted first, then the analysis keeps out-of-bounds only.)
# Output: output/challenges.rds, output/overturn_rates.rds, tables, figures

source("00_setup.R")

ch_raw <- read_csv(file.path(data_dir, "challenge_pbp.csv"), show_col_types = FALSE)

# One row per challenge: the challenge play itself (playOffset == 0)
ch <- ch_raw |>
  filter(gender == "M", playOffset == 0, actionType == "headcoachchallenge") |>
  distinct(challengeId, .keep_all = TRUE) |>
  mutate(
    overturned = case_when(str_detect(qualifiers, "accepted") ~ 1L,
                           str_detect(qualifiers, "rejected") ~ 0L),
    call_type  = recode(subType, outofbounds = "Out of bounds",
                        goalorinterference = "Goaltending / BI", .default = subType),
    time_left  = pmax(2400 - secsIntoGame, 0),
    half       = if_else(secsIntoGame < 1200, "1st half", "2nd half + OT"),
    ch_home    = teamId == homeId,
    margin     = if_else(ch_home, homeScore - awayScore, awayScore - homeScore),
    home       = case_when(isNeutral ~ 0, ch_home ~ 1, TRUE ~ -1)
  )

cat("Men's challenges:", nrow(ch), "\n")
print(count(ch, call_type, sort = TRUE))
cat("Challenges with no accepted/rejected outcome:", sum(is.na(ch$overturned)), "\n")

# Which challenge was this for the team in this game? (1st or 2nd)
ch <- ch |>
  arrange(gameId, teamId, secsIntoGame) |>
  group_by(gameId, teamId) |>
  mutate(challenge_number = pmin(row_number(), 2)) |>
  ungroup()

# Shot clock on the play just BEFORE the challenge (the out-of-bounds play),
# in case the challenge row shows the clock after the ruling
pre_sc <- ch_raw |>
  filter(playOffset == -1) |>
  distinct(challengeId, .keep_all = TRUE) |>
  select(challengeId, shot_clock_before = shotClock)

# All men's challenges (any type) — used later for how often challenges come up
write_rds(sum(!is.na(ch$overturned)), file.path(out_dir, "n_all_challenges.rds"))

ch <- ch |>
  left_join(pre_sc, by = "challengeId") |>
  filter(!is.na(overturned), subType == "outofbounds")
cat("Out-of-bounds challenges kept:", nrow(ch), "\n")
write_rds(ch, file.path(out_dir, "challenges.rds"))

# ---- Overturn rates (with 95% Wilson intervals) -------------------------
wilson <- function(x, n, z = 1.96) {
  p <- x / n; d <- 1 + z^2 / n
  tibble(lo = (p + z^2 / (2 * n) - z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / d,
         hi = (p + z^2 / (2 * n) + z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / d)
}

rates <- ch |>
  group_by(half) |>
  summarise(n = n(), overturned = sum(overturned), .groups = "drop") |>
  mutate(rate = overturned / n, wilson(overturned, n))
print(rates)
write_csv(rates, file.path(out_dir, "table_overturn_rates.csv"))
write_rds(rates, file.path(out_dir, "overturn_rates.rds"))

p_rates <- ggplot(rates, aes(half, rate)) +
  geom_col(width = 0.6, fill = "#1f6fd1") +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15) +
  geom_text(aes(label = paste0(scales::percent(rate, 1), "  (n=", n, ")"), y = 0.05), colour = "white") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(x = NULL, y = "Overturn rate",
       title = "How often men's out-of-bounds challenges are overturned")
ggsave(file.path(out_dir, "fig5a_overturn_rates.png"), p_rates, width = 7, height = 4.5, dpi = 300, bg = "white")

# Overturn rate across the game, in 5-minute buckets
by_time <- ch |>
  mutate(min_into = pmin(floor((2400 - time_left) / 300) * 5, 40)) |>
  group_by(min_into) |>
  summarise(n = n(), overturned = sum(overturned), .groups = "drop") |>
  mutate(rate = overturned / n, wilson(overturned, n))

p_time <- ggplot(by_time, aes(min_into, rate)) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = "grey85") +
  geom_line(linewidth = 1) + geom_point(aes(size = n)) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Minutes into the game (40 = OT)", y = "Overturn rate", size = "Challenges",
       title = "Out-of-bounds overturn rate across the game")
ggsave(file.path(out_dir, "fig5b_overturn_by_time.png"), p_time, width = 7, height = 4.5, dpi = 300, bg = "white")

# ---- Logistic model: what predicts an overturn? (inference) -------------
m_overturn <- glm(overturned ~ I(time_left / 60) + abs(margin) + home + factor(challenge_number),
                  family = binomial, data = ch)
overturn_tab <- broom::tidy(m_overturn, conf.int = TRUE, exponentiate = TRUE)
print(overturn_tab)
write_csv(overturn_tab, file.path(out_dir, "table_overturn_model.csv"))
