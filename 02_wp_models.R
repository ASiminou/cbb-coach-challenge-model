# 02_wp_models.R — four win probability models, from simple to flexible
#   1. Logistic, main effects        (high bias, low variance: baseline)
#   2. Logistic + interactions       (inference model: odds ratios + CIs)
#   3. Lasso over many candidates    (shrinkage + variable selection, lambda by CV)
#   4. GAM, smoothness k tuned by CV (most flexible)
# Tuning uses 5-fold CV grouped by game on the training games; the held-out
# test games are scored once at the end.
# Output: output/wp_models.rds, output/best_model.rds, tables, figures

source("00_setup.R")
library(mgcv)
library(glmnet)

pos <- read_rds(file.path(out_dir, "pos_model.rds")) |>
  filter(abs(margin) <= 40) |>
  add_features()

# ---- Train/test split BY GAME (rows in a game share the outcome) ---------
set.seed(325)
all_games   <- unique(pos$gameId)
train_games <- sample(all_games, round(0.7 * length(all_games)))
train <- filter(pos, gameId %in% train_games)
test  <- filter(pos, !gameId %in% train_games)

# Cap training rows so it runs on a laptop (glm/lasso/GAM all fine at this size)
max_train <- 400000
if (nrow(train) > max_train) train <- slice_sample(train, n = max_train)

# 5 CV folds, assigned by game so no game is split across folds
fold_of_game <- tibble(gameId = unique(train$gameId)) |>
  mutate(fold = sample(rep(1:5, length.out = n())))
train <- left_join(train, fold_of_game, by = "gameId")
cat("Train rows:", nrow(train), " Test rows:", nrow(test), "\n")

# Grouped-CV log loss for any model-fitting function (one value per fold)
cv_folds <- function(fit_fn, data = train) {
  map_dbl(1:5, \(k) {
    fit <- fit_fn(filter(data, fold != k))
    hold <- filter(data, fold == k)
    log_loss(hold$won, predict_wp(fit, hold))
  })
}
cv_logloss <- function(fit_fn, data = train) mean(cv_folds(fit_fn, data))

# ---- Model 1: logistic, main effects -------------------------------------
f_main <- won ~ margin + time_left + strength_diff + home
fit_main <- function(d) glm(f_main, family = binomial, data = d)

# ---- Model 2: logistic with interactions ---------------------------------
fit_int <- function(d) glm(interaction_formula, family = binomial, data = d)

# ---- Model 3: lasso (lambda chosen by grouped CV inside cv.glmnet) -------
x_train <- model.matrix(lasso_formula, train)[, -1]
m_lasso <- cv.glmnet(x_train, train$won, family = "binomial", alpha = 1,
                     foldid = train$fold, type.measure = "deviance")

lasso_cv <- tibble(log_lambda = log(m_lasso$lambda), cv_dev = m_lasso$cvm,
                   se = m_lasso$cvsd, n_terms = m_lasso$nzero)
p_lasso <- ggplot(lasso_cv, aes(log_lambda, cv_dev / 2)) +          # deviance/2 = log loss
  geom_ribbon(aes(ymin = (cv_dev - se) / 2, ymax = (cv_dev + se) / 2), fill = "grey85") +
  geom_line() +
  geom_vline(xintercept = log(m_lasso$lambda.min), linetype = "dashed", colour = "#e4002b") +
  geom_vline(xintercept = log(m_lasso$lambda.1se), linetype = "dotted") +
  labs(x = "log(lambda)  (more shrinkage →)", y = "CV log loss",
       title = "Lasso: choosing the amount of shrinkage",
       subtitle = "Dashed = lambda.min (used); dotted = lambda.1se (more conservative)")
ggsave(file.path(out_dir, "fig2a_lasso_cv.png"), p_lasso, width = 7, height = 4.5, dpi = 300, bg = "white")

lasso_coefs <- coef(m_lasso, s = "lambda.min") |> as.matrix() |>
  as_tibble(rownames = "term") |> rename(coef = 2)
print(lasso_coefs, n = 30)
write_csv(lasso_coefs, file.path(out_dir, "table_lasso_coefs.csv"))

# ---- Model 4: GAM, tune smoothness k by grouped CV -----------------------
# Tuning on a subsample keeps it fast; the final GAM uses all training rows.
fit_gam_k <- function(k) function(d)
  bam(won ~ te(margin, time_left, k = c(k, k)) + strength_frac + home_frac,
      family = binomial, data = d, discrete = TRUE, nthreads = 2)

tune_rows <- train |> slice_sample(n = min(nrow(train), 150000))
gam_tuning <- tibble(k = c(4, 8, 15, 25)) |>
  mutate(folds       = map(k, \(kk) cv_folds(fit_gam_k(kk), tune_rows)),
         cv_log_loss = map_dbl(folds, mean),
         cv_se       = map_dbl(folds, \(f) sd(f) / sqrt(length(f))),
         edf         = map_dbl(k, \(kk) sum(fit_gam_k(kk)(tune_rows)$edf))) |>
  select(-folds)
print(gam_tuning)

# One-standard-error rule: the SIMPLEST k whose CV log loss is within one SE of
# the best. When extra flexibility buys nothing, take the simpler model.
best_row <- slice_min(gam_tuning, cv_log_loss)
best_k   <- gam_tuning |>
  filter(cv_log_loss <= best_row$cv_log_loss + best_row$cv_se) |>
  slice_min(k) |> pull(k)
cat("GAM k with lowest CV error:", best_row$k, " | k chosen by 1-SE rule:", best_k, "\n")

# ---- Fit final models on all training rows -------------------------------
models <- list(
  `1 Logistic`      = fit_main(train),
  `2 Interactions`  = fit_int(train),
  `3 Lasso`         = m_lasso,
  `4 GAM`           = fit_gam_k(best_k)(train)
)
write_rds(models, file.path(out_dir, "wp_models.rds"))

# ---- Bias-variance figure: CV log loss vs complexity ---------------------
complexity <- tibble(
  model = c("1 Logistic", "2 Interactions", "3 Lasso"),
  df = c(length(coef(models[[1]])), length(coef(models[[2]])),
         sum(lasso_coefs$coef != 0)),
  cv_log_loss = c(cv_logloss(fit_main, tune_rows), cv_logloss(fit_int, tune_rows),
                  m_lasso$cvm[m_lasso$lambda == m_lasso$lambda.min] / 2)
) |>
  bind_rows(gam_tuning |> transmute(model = paste0("4 GAM (k=", k, ")"), df = edf, cv_log_loss))
print(complexity)
write_csv(complexity, file.path(out_dir, "table_complexity.csv"))

p_bv <- ggplot(complexity, aes(df, cv_log_loss)) +
  geom_line(data = filter(complexity, str_detect(model, "GAM")), colour = "grey60") +
  geom_point(aes(colour = str_extract(model, "^\\d")), size = 3) +
  geom_text(aes(label = model), vjust = -0.9, size = 3) +
  scale_x_log10() +
  scale_colour_manual(values = c("#7f7f7f", "#1f6fd1", "#2a9d8f", "#e4002b"), guide = "none") +
  labs(x = "Model complexity (degrees of freedom, log scale)", y = "5-fold grouped CV log loss",
       title = "Bias-variance tradeoff across the four models",
       subtitle = "Left: too rigid (bias). Right: too flexible (variance). Lower is better.")
ggsave(file.path(out_dir, "fig2b_bias_variance.png"), p_bv, width = 7.5, height = 4.8, dpi = 300, bg = "white")

# ---- Inference: odds ratios from the interaction model -------------------
inference_tab <- broom::tidy(models$`2 Interactions`, conf.int = TRUE, exponentiate = TRUE)
print(inference_tab)
write_csv(inference_tab, file.path(out_dir, "table_inference_interactions.csv"))
print(summary(models$`4 GAM`))

# ---- Score once on the held-out test games -------------------------------
preds <- imap_dfr(models, \(fit, name)
  tibble(model = name, won = test$won, time_left = test$time_left, p = predict_wp(fit, test)))

comparison <- bind_rows(
  preds |> group_by(model) |>
    summarise(log_loss = log_loss(won, p), brier = brier(won, p), auc = auc(won, p)) |>
    mutate(subset = "All test rows"),
  preds |> filter(time_left <= 300) |> group_by(model) |>
    summarise(log_loss = log_loss(won, p), brier = brier(won, p), auc = auc(won, p)) |>
    mutate(subset = "Last 5 minutes")
) |> relocate(subset)
print(comparison)
write_csv(comparison, file.path(out_dir, "table_model_comparison.csv"))

# Sanity check that matters for the decision: value of having the ball, tied, late
ball_check <- imap_dfr(models, \(fit, name) tibble(
  model = name,
  wp_tied_ball_60s  = wp_us_ball(fit, 0, 60),
  ball_swing_60s    = wp_us_ball(fit, 0, 60) - wp_them_ball(fit, 0, 60),
  ball_swing_30min  = wp_us_ball(fit, 0, 1800) - wp_them_ball(fit, 0, 1800)))
print(ball_check)
write_csv(ball_check, file.path(out_dir, "table_ball_value_check.csv"))

best_name <- comparison |> filter(subset == "All test rows") |> slice_min(log_loss) |> pull(model)
cat("Best model by test log loss:", best_name, "\n")
write_rds(list(name = best_name, fit = models[[best_name]]), file.path(out_dir, "best_model.rds"))

# ---- Calibration on held-out games ---------------------------------------
calib <- preds |>
  mutate(bin = cut(p, breaks = seq(0, 1, 0.1), include.lowest = TRUE)) |>
  group_by(model, bin) |>
  summarise(pred = mean(p), obs = mean(won), n = n(), .groups = "drop")

p_cal <- ggplot(calib, aes(pred, obs, colour = model)) +
  geom_abline(linetype = "dashed", colour = "grey50") +
  geom_point(size = 2) + geom_line() +
  coord_equal() +
  scale_x_continuous(labels = scales::percent) + scale_y_continuous(labels = scales::percent) +
  scale_colour_manual(values = c("#7f7f7f", "#1f6fd1", "#2a9d8f", "#e4002b")) +
  labs(x = "Predicted win probability", y = "Observed win rate", colour = NULL,
       title = "Calibration on held-out games")
ggsave(file.path(out_dir, "fig3_calibration.png"), p_cal, width = 6.5, height = 5, dpi = 300, bg = "white")

# ---- Interpretation: fitted win probability vs margin --------------------
curve_df <- crossing(margin = -15:15, time_left = c(1800, 600, 120, 30)) |>
  mutate(strength_diff = 0, home = 0)
curve_df$wp <- predict_wp(models[[best_name]], curve_df)

p_curve <- ggplot(curve_df, aes(margin, wp, colour = factor(time_left / 60))) +
  geom_line(linewidth = 1) +
  scale_y_continuous(labels = scales::percent) +
  scale_colour_viridis_d(option = "plasma", end = 0.9) +
  labs(x = "Score margin (team with the ball)", y = "Win probability",
       colour = "Minutes left", title = paste("Fitted win probability,", best_name))
ggsave(file.path(out_dir, "fig4_wp_curves.png"), p_curve, width = 7, height = 4.5, dpi = 300, bg = "white")
