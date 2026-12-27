# 00_setup.R — shared settings and helper functions (sourced by every script)
# Set data_dir to the folder that holds possessions.csv and challenge_pbp.csv.

library(tidyverse)

data_dir <- "."            # <- change to where your CSVs live
out_dir  <- "output"
dir.create(out_dir, showWarnings = FALSE)

theme_set(theme_minimal(base_size = 12))

# Features used by the win probability models.
# Every row is one game state from the point of view of the team WITH the ball.
#   margin        = offense score - defense score
#   time_left     = seconds left in regulation
#   strength_diff = offense rating - defense rating (points per game, see 01_clean.R)
#   home          = 1 offense at home, -1 offense away, 0 neutral
add_features <- function(df) {
  df |>
    mutate(
      frac          = time_left / 2400,                      # share of game left
      min_left      = time_left / 60,                        # minutes left (readable odds ratios)
      margin_scaled = margin / sqrt(time_left / 60 + 1),     # a lead matters more late
      ball_scaled   = 1 / sqrt(time_left / 60 + 1),          # having the ball matters more late
      strength_frac = strength_diff * frac,                  # team edge shrinks as time runs out
      home_frac     = home * frac
    )
}

# Model 2: hand-picked interactions (the inference model)
interaction_formula <- won ~ margin * min_left + margin_scaled + ball_scaled + strength_frac + home_frac

# Model 3: larger candidate set; the lasso shrinks and picks which terms to keep
lasso_formula <- ~ margin + time_left + strength_diff + home +
  margin:time_left + margin_scaled + ball_scaled + I(margin_scaled^2) + I(margin^2) + I(margin^3) +
  strength_frac + home_frac + strength_diff:margin + I(time_left^2) + margin:I(time_left^2)

# Predict P(team with the ball wins) from any of the fitted models
predict_wp <- function(fit, newdata) {
  newdata <- add_features(newdata)
  if (inherits(fit, "cv.glmnet")) {
    x <- model.matrix(lasso_formula, newdata)[, -1, drop = FALSE]
    as.numeric(predict(fit, newx = x, s = "lambda.min", type = "response"))
  } else {
    as.numeric(predict(fit, newdata = newdata, type = "response"))
  }
}

# Win probability for "us" in two possession states (m and sd are from our side)
wp_us_ball   <- function(fit, m, t, sd = 0, h = 0)
  predict_wp(fit, tibble(margin = m, time_left = t, strength_diff = sd, home = h))
wp_them_ball <- function(fit, m, t, sd = 0, h = 0)
  1 - predict_wp(fit, tibble(margin = -m, time_left = t, strength_diff = -sd, home = -h))

# Scoring rules for model comparison
log_loss <- function(y, p) { p <- pmin(pmax(p, 1e-6), 1 - 1e-6); -mean(y * log(p) + (1 - y) * log(1 - p)) }
brier    <- function(y, p) mean((p - y)^2)
auc      <- function(y, p) { r <- rank(p); n1 <- as.numeric(sum(y == 1)); n0 <- as.numeric(sum(y == 0))
                             (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (as.numeric(n1) * n0) }

# ---- Challenge assumptions (out-of-bounds only) --------------------------
# Value of a timeout in win probability (WP). It can't be estimated from this
# data, so every result is shown at three levels.
timeout_levels <- c(aggressive = 0.01, moderate = 0.02, conservative = 0.03)
