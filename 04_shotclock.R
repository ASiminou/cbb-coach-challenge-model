# 04_shotclock.R — how much is the ball worth with s seconds on the shot clock?
# Every play in the challenge windows has a shot clock. We keep the moments
# when the ball is about to be INBOUNDED (what an out-of-bounds overturn
# creates): the challenge ruling itself, timeouts, and non-shooting fouls.
# Join each to its possession and average the points the offense scored after.
# Output: output/epp_curve.rds (expected points by shot clock), figure

source("00_setup.R")

ch_raw  <- read_csv(file.path(data_dir, "challenge_pbp.csv"), show_col_types = FALSE)
pos_raw <- read_csv(file.path(data_dir, "possessions.csv"), show_col_types = FALSE) |>
  filter(gender == "M") |>
  select(gameId, possNum, off_team = teamId, homeId, homeScoreEnd, awayScoreEnd, secsInEnd)

plays <- ch_raw |>
  filter(gender == "M", !is.na(shotClock), !is.na(possNum)) |>
  distinct(gameId, actionNumber, .keep_all = TRUE) |>        # plays shared by 2 challenges
  inner_join(pos_raw, by = c("gameId", "possNum")) |>
  mutate(
    off_home        = off_team == homeId.x,
    off_score_now   = if_else(off_home, homeScore, awayScore),
    off_score_end   = if_else(off_home, homeScoreEnd, awayScoreEnd),
    pts_remaining   = off_score_end - off_score_now,
    secs_left_poss  = secsInEnd - secsIntoGame,
    period_secs_left = if_else(secsIntoGame < 1200, 1200, 2400) - secsIntoGame
  ) |>
  filter(
    actionType %in% c("headcoachchallenge", "timeout") |
      (actionType == "foul" & subType == "personal" &
         !str_detect(coalesce(qualifiers, ""), "shooting|freethrow")),
    possTeamId == off_team,                 # the team with the ball after the stoppage
    shotClock > 0, shotClock <= 30,
    pts_remaining >= 0, pts_remaining <= 4,
    period_secs_left > shotClock            # shot clock not cut off by the game clock
  )

cat("Inbound moments used for the shot-clock curve:", nrow(plays), "\n")
print(count(plays, actionType))

# Simple and explainable: the average points the offense scored after an
# inbound, grouped into 5-second shot-clock buckets.
epp_buckets <- plays |>
  mutate(bucket = cut(shotClock, breaks = c(0, 5, 10, 15, 20, 25, 30),
                      labels = c("0-5", "6-10", "11-15", "16-20", "21-25", "26-30"),
                      include.lowest = TRUE)) |>
  group_by(bucket) |>
  summarise(ppp = mean(pts_remaining), se = sd(pts_remaining) / sqrt(n()), n = n(),
            .groups = "drop")
print(epp_buckets)

# Turn the buckets into a lookup for every shot clock value 0-30
epp_curve <- tibble(shot_clock = 0:30) |>
  mutate(bucket = cut(shot_clock, breaks = c(-1, 5, 10, 15, 20, 25, 30),
                      labels = levels(epp_buckets$bucket))) |>
  left_join(select(epp_buckets, bucket, epp = ppp), by = "bucket") |>
  mutate(vs_full = epp - epp[shot_clock == 30])   # points lost vs a fresh 30-second clock
write_rds(epp_curve, file.path(out_dir, "epp_curve.rds"))
write_csv(epp_curve, file.path(out_dir, "table_epp_curve.csv"))

p_epp <- ggplot(epp_buckets, aes(bucket, ppp)) +
  geom_col(fill = "#1f6fd1", width = 0.7) +
  geom_errorbar(aes(ymin = ppp - 1.96 * se, ymax = ppp + 1.96 * se), width = 0.2) +
  geom_text(aes(label = round(ppp, 2), y = 0.08), colour = "white") +
  labs(x = "Seconds on the shot clock at the inbound", y = "Average points scored after",
       title = "What the ball is worth as the shot clock runs down",
       subtitle = "Bars = average; lines = 95% interval")
ggsave(file.path(out_dir, "fig6_epp_shotclock.png"), p_epp, width = 7, height = 4.5, dpi = 300, bg = "white")
