# 01_clean.R — build the modeling table from possessions.csv
# Output: output/pos_model.rds (one row per men's regulation possession)

source("00_setup.R")

pos_raw <- read_csv(file.path(data_dir, "possessions.csv"), show_col_types = FALSE)

# ---- Team strength proxy -------------------------------------------------
# The data has no pregame spread, so each team gets its average final margin
# in its OTHER games that season (leave-one-out), shrunk toward 0 so teams
# with few games aren't extreme. In practice you'd plug in KenPom here.
games <- pos_raw |>
  filter(gender == "M") |>
  distinct(season, gameId, homeId, awayId, homeScoreFinal, awayScoreFinal)

team_games <- bind_rows(
  games |> transmute(season, gameId, team = homeId, mov = homeScoreFinal - awayScoreFinal),
  games |> transmute(season, gameId, team = awayId, mov = awayScoreFinal - homeScoreFinal)
)

shrink_k <- 5   # acts like 5 extra games at a margin of 0
ratings <- team_games |>
  group_by(season, team) |>
  mutate(rating = (sum(mov) - mov) / (n() - 1 + shrink_k)) |>
  ungroup() |>
  select(season, gameId, team, rating)

# ---- Modeling table ------------------------------------------------------
pos_model <- pos_raw |>
  filter(gender == "M",
         secsInStart < 2400,                     # regulation only (OT dropped)
         !is.na(homeScoreStart), !is.na(awayScoreStart)) |>
  mutate(
    off_home  = teamId == homeId,
    margin    = if_else(off_home, homeScoreStart - awayScoreStart, awayScoreStart - homeScoreStart),
    time_left = 2400 - secsInStart,
    home      = case_when(isNeutral ~ 0, off_home ~ 1, TRUE ~ -1),
    won       = as.integer(if_else(off_home, didHomeWin, !didHomeWin))
  ) |>
  left_join(ratings |> rename(teamId = team, off_rating = rating), by = c("season", "gameId", "teamId")) |>
  left_join(ratings |> rename(teamIdAgst = team, def_rating = rating), by = c("season", "gameId", "teamIdAgst")) |>
  mutate(strength_diff = coalesce(off_rating, 0) - coalesce(def_rating, 0)) |>
  select(season, gameId, possNum, teamId, won, margin, time_left, strength_diff, home, ptsScored, startType)

write_rds(pos_model, file.path(out_dir, "pos_model.rds"))

# ---- Quick checks for the Data section ----------------------------------
cat("Men's games:", n_distinct(pos_model$gameId), "\n")
cat("Possessions (rows):", nrow(pos_model), "\n")
print(summary(select(pos_model, margin, time_left, strength_diff)))

# EDA figure: how often the team with the ball wins, by margin and time left
eda <- pos_model |>
  filter(abs(margin) <= 20) |>
  mutate(min_left = cut(time_left / 60, breaks = c(0, 2, 5, 10, 20, 30, 40), include.lowest = TRUE)) |>
  group_by(min_left, margin) |>
  summarise(win_pct = mean(won), n = n(), .groups = "drop") |>
  filter(n >= 30)

p_eda <- ggplot(eda, aes(margin, win_pct, colour = min_left)) +
  geom_line(linewidth = 0.8) +
  scale_y_continuous(labels = scales::percent) +
  scale_colour_viridis_d(option = "plasma", end = 0.9) +
  labs(x = "Score margin for the team with the ball", y = "Share of those teams that won",
       colour = "Minutes left",
       title = "The same lead is worth more as time runs out")
ggsave(file.path(out_dir, "fig1_eda_winpct.png"), p_eda, width = 7, height = 4.5, dpi = 300, bg = "white")
