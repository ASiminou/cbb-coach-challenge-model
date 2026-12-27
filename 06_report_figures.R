# 06_report_figures.R — final figures and table for the report and slides
# Run after 01-05. Uses saved results only (no refitting, takes seconds).
# Output: output/report/  (numbered in report order)

source("00_setup.R")
library(mgcv)
library(glmnet)

rep_dir   <- file.path(out_dir, "report")
extra_dir <- file.path(rep_dir, "extra")          # for slides / appendix, not the paper
dir.create(extra_dir, recursive = TRUE, showWarnings = FALSE)
save_fig <- function(p, name, w = 7, h = 4.5)
  ggsave(file.path(rep_dir, name), p, width = w, height = h, dpi = 300, bg = "white")

model_cols <- c("Logistic" = "#7f7f7f", "Interactions" = "#1f6fd1",
                "Lasso" = "#2a9d8f", "GAM" = "#e4002b")

# ---- Which GAM was chosen (its k) -----------------------------------------
models <- read_rds(file.path(out_dir, "wp_models.rds"))
gam_k  <- models[["4 GAM"]]$smooth[[1]]$margin[[1]]$bs.dim

# ---- Table 1: model comparison ---------------------------------------------
complexity <- read_csv(file.path(out_dir, "table_complexity.csv"), show_col_types = FALSE) |>
  filter(!str_detect(model, "GAM") | model == paste0("4 GAM (k=", gam_k, ")")) |>
  mutate(model = str_remove(model, " \\(k=.*\\)"))
comparison <- read_csv(file.path(out_dir, "table_model_comparison.csv"), show_col_types = FALSE)

table1 <- complexity |>
  left_join(comparison |> filter(subset == "All test rows") |>
              select(model, test_log_loss = log_loss, test_brier = brier, test_auc = auc),
            by = "model") |>
  left_join(comparison |> filter(subset == "Last 5 minutes") |>
              select(model, last5_log_loss = log_loss), by = "model") |>
  mutate(model = str_remove(model, "^\\d "),
         model = if_else(model == "GAM", paste0("GAM (k = ", gam_k, ")"), model),
         across(where(is.double), \(x) round(x, 3)),
         df = round(df, 1)) |>
  rename(Model = model, `Degrees of freedom` = df, `CV log loss` = cv_log_loss,
         `Test log loss` = test_log_loss, `Test Brier` = test_brier, `Test AUC` = test_auc,
         `Test log loss, last 5 min` = last5_log_loss)
print(table1)
write_csv(table1, file.path(rep_dir, "table1_model_comparison.csv"))

# ---- Figure: four models, CV error vs complexity (bias-variance) -----------
fig_models <- complexity |>
  mutate(short = str_remove(model, "^\\d "),
         label = if_else(short == "GAM", paste0("GAM (k=", gam_k, ")"), short),
         vj    = if_else(short == "Interactions", 2.2, -1.1)) |>
  ggplot(aes(df, cv_log_loss, colour = short)) +
  geom_point(size = 4) +
  geom_text(aes(label = label, vjust = vj), size = 3.8, show.legend = FALSE) +
  scale_x_log10(expand = expansion(mult = 0.15)) +
  scale_y_continuous(expand = expansion(mult = 0.25)) +
  scale_colour_manual(values = model_cols, guide = "none") +
  labs(x = "Model complexity (degrees of freedom, log scale)",
       y = "Cross-validated log loss (lower is better)",
       title = "Cross-validated error vs. model complexity")

# ---- Figure: fitted win probability curves (chosen model) -----------------
best      <- read_rds(file.path(out_dir, "best_model.rds"))
best_name <- str_remove(best$name, "^\\d ")
curve_df  <- crossing(margin = -15:15, time_left = c(1800, 600, 120, 30)) |>
  mutate(strength_diff = 0, home = 0)
curve_df$wp <- predict_wp(best$fit, curve_df)
fig_curves <- ggplot(curve_df, aes(margin, wp, colour = factor(time_left / 60))) +
  geom_line(linewidth = 1.1) +
  scale_y_continuous(labels = scales::percent) +
  scale_colour_viridis_d(option = "plasma", end = 0.9) +
  labs(x = "Score margin (team with the ball)", y = "Win probability", colour = "Minutes left",
       title = paste0("Fitted win probability (", tolower(best_name), " model)"))

# ---- Save in report order (6 figures for the paper) ------------------------
copy_fig <- function(from, to, dir = rep_dir)
  file.copy(file.path(out_dir, from), file.path(dir, to), overwrite = TRUE)
copy_fig("fig1_eda_winpct.png",          "fig1_eda_winpct.png")
copy_fig("fig5b_overturn_by_time.png",   "fig2_overturn_by_time.png")
copy_fig("fig6_epp_shotclock.png",       "fig3_shotclock_value.png")
save_fig(fig_models,                     "fig4_model_comparison.png")
copy_fig("fig7_pstar_shotclock.png",     "fig5_grid_shotclock.png")
copy_fig("fig11_backtest.png",           "fig6_backtest.png")

# ---- Extras for slides (mention in one sentence in the paper) -------------
ggsave(file.path(extra_dir, "wp_curves.png"), fig_curves, width = 7, height = 4.5, dpi = 300, bg = "white")
copy_fig("fig8_pstar_timeout.png",  "grid_timeout.png",  extra_dir)
copy_fig("fig9_pstar_strength.png", "grid_strength.png", extra_dir)

cat("Report figures and table written to", rep_dir, "\n")
print(list.files(rep_dir, recursive = TRUE))
