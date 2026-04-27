# ==============================================================================
# COMMAND+ V5 — MODEL DIAGNOSTICS
# ==============================================================================
# Three sections:
#   PART 1: Stage 1 MCMC Convergence   — requires model RDS files from SCC
#   PART 2: Pitcher Delta Analysis      — requires data_2024_scored_v5.rds (Stage 2 output)
#   PART 3: Residual Analysis           — same as V4, requires scored data
#
# Run after Stage 2 completes locally.
# Download from SCC before running Part 1:
#   ~/coastal_carolina/output/model_height_v5.rds
#   ~/coastal_carolina/output/model_side_v5.rds
#   ~/coastal_carolina/output/model_data_pruned_v5.rds
# ==============================================================================

pkgs <- c("tidyverse", "ggplot2", "moments", "patchwork", "brms", "cmdstanr")
for (pkg in pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE))
    install.packages(pkg, repos = "https://cloud.r-project.org")
}

library(tidyverse)
library(ggplot2)
library(moments)
library(patchwork)

RESULTS_DIR  <- "C:/Users/aasmi/Costal Carolina/Iteration 5"
MODEL_HEIGHT <- file.path(RESULTS_DIR, "model_height_v5.rds")
MODEL_SIDE   <- file.path(RESULTS_DIR, "model_side_v5.rds")
PRUNED_DATA  <- file.path(RESULTS_DIR, "model_data_pruned_v5.rds")
SCORED_DATA  <- file.path(RESULTS_DIR, "data_2024_scored_v5.rds")
AIM_DEV_FILE <- file.path(RESULTS_DIR, "pitcher_aim_deviations_v5.rds")
OUT_DIR      <- file.path(RESULTS_DIR, "diagnostics")

dir.create(OUT_DIR, showWarnings = FALSE)

# V4 benchmarks for comparison
V4_SERIAL_H  <- 0.4496
V4_SERIAL_S  <- 0.4544

# ==============================================================================
# PART 1: STAGE 1 MCMC CONVERGENCE
# ==============================================================================
message(paste(rep("=", 60), collapse = ""))
message("PART 1: STAGE 1 MCMC CONVERGENCE")
message(paste(rep("=", 60), collapse = ""))

if (!file.exists(MODEL_HEIGHT) || !file.exists(MODEL_SIDE)) {
  message("Model files not found. Download from SCC:")
  message("  ~/coastal_carolina/output/model_height_v5.rds")
  message("  ~/coastal_carolina/output/model_side_v5.rds")
  message("Place them in: ", RESULTS_DIR)
} else {
  library(brms)

  message("Loading Stage 1 models...")
  model_height <- readRDS(MODEL_HEIGHT)
  model_side   <- readRDS(MODEL_SIDE)

  # --- 1A. Rhat and ESS summary ---
  message("1A: Rhat and ESS...")

  check_convergence <- function(model, label) {
    s     <- summary(model)
    fixed <- as.data.frame(s$fixed)
    re    <- do.call(rbind, lapply(names(s$random), function(g) as.data.frame(s$random[[g]])))

    all_params <- rbind(fixed, re)
    n_bad_rhat <- sum(all_params$Rhat > 1.01, na.rm = TRUE)
    n_low_ess  <- sum(all_params$Bulk_ESS < 400, na.rm = TRUE)

    message(sprintf("  %s — params: %d | Rhat > 1.01: %d | Bulk ESS < 400: %d",
                    label, nrow(all_params), n_bad_rhat, n_low_ess))

    if (n_bad_rhat > 0) {
      message("  Bad Rhat params:")
      print(all_params[all_params$Rhat > 1.01, c("Rhat", "Bulk_ESS"), drop = FALSE])
    }

    invisible(all_params)
  }

  params_h <- check_convergence(model_height, "HEIGHT")
  params_s <- check_convergence(model_side,   "SIDE")

  # Rhat histogram
  rhat_df <- bind_rows(
    data.frame(Rhat = params_h$Rhat, model = "Height"),
    data.frame(Rhat = params_s$Rhat, model = "Side")
  ) %>% filter(!is.na(Rhat))

  p_rhat <- ggplot(rhat_df, aes(x = Rhat, fill = model)) +
    geom_histogram(bins = 40, alpha = 0.7, position = "identity") +
    geom_vline(xintercept = 1.01, linetype = "dashed", color = "red") +
    scale_fill_manual(values = c("Height" = "steelblue", "Side" = "darkorange")) +
    labs(title = "Stage 1 Rhat Distribution",
         subtitle = "All bars should be left of the red line (Rhat < 1.01)",
         x = "Rhat", y = "Count", fill = "Model") +
    theme_minimal()

  ggsave(file.path(OUT_DIR, "01_rhat_distribution.png"),
         p_rhat, width = 10, height = 5, dpi = 200)
  message("  Saved 01_rhat_distribution.png")

  # --- 1B. Divergence check ---
  message("1B: Divergence check...")
  divs_h <- nuts_params(model_height) %>% filter(Parameter == "divergent__") %>%
    summarise(total_divergences = sum(Value))
  divs_s <- nuts_params(model_side) %>% filter(Parameter == "divergent__") %>%
    summarise(total_divergences = sum(Value))

  message(sprintf("  Height divergences: %d  |  Side divergences: %d",
                  divs_h$total_divergences, divs_s$total_divergences))

  if (divs_h$total_divergences > 0 || divs_s$total_divergences > 0)
    message("  WARNING: Divergences present — consider raising adapt_delta above 0.95")

  # --- 1C. Nu posterior — did Student-t work? ---
  message("1C: Nu posterior distribution...")
  library(posterior)
  draws_h <- as_draws_df(model_height)
  draws_s <- as_draws_df(model_side)

  nu_df <- bind_rows(
    data.frame(nu = draws_h$nu, model = "Height"),
    data.frame(nu = draws_s$nu, model = "Side")
  )

  message(sprintf("  nu posterior — Height: mean=%.2f, median=%.2f, 95%% CI=[%.2f, %.2f]",
                  mean(draws_h$nu), median(draws_h$nu),
                  quantile(draws_h$nu, 0.025), quantile(draws_h$nu, 0.975)))
  message(sprintf("  nu posterior — Side:   mean=%.2f, median=%.2f, 95%% CI=[%.2f, %.2f]",
                  mean(draws_s$nu), median(draws_s$nu),
                  quantile(draws_s$nu, 0.025), quantile(draws_s$nu, 0.975)))

  p_nu <- ggplot(nu_df, aes(x = nu, fill = model)) +
    geom_density(alpha = 0.6) +
    geom_vline(xintercept = c(4, 5, 10, 30), linetype = "dashed",
               color = c("red","orange","gray50","gray80")) +
    annotate("text", x = c(4,5,10,30), y = 0,
             label = c("ν=4\n(heavy)","ν=5","ν=10","ν=30\n(~Normal)"),
             angle = 90, vjust = -0.3, size = 3) +
    scale_fill_manual(values = c("Height" = "steelblue", "Side" = "darkorange")) +
    labs(title = "Nu Posterior — Student-t Degrees of Freedom",
         subtitle = "Lower nu = heavier tails. V4 kurtosis evidence implied nu ~ 4-5",
         x = "nu", y = "Density", fill = "Model") +
    xlim(0, 50) +
    theme_minimal()

  ggsave(file.path(OUT_DIR, "02_nu_posterior.png"),
         p_nu, width = 10, height = 5, dpi = 200)
  message("  Saved 02_nu_posterior.png")

  # --- 1D. Posterior predictive check ---
  message("1D: Posterior predictive checks...")

  if (file.exists(PRUNED_DATA)) {
    train_data <- readRDS(PRUNED_DATA)

    p_ppc_h <- pp_check(model_height, ndraws = 200, type = "dens_overlay") +
      labs(title = "PPC — Height Model (Stage 1)",
           subtitle = "Blue = observed; light lines = model draws") +
      theme_minimal()

    p_ppc_s <- pp_check(model_side, ndraws = 200, type = "dens_overlay") +
      labs(title = "PPC — Side Model (Stage 1)") +
      theme_minimal()

    ggsave(file.path(OUT_DIR, "03_ppc_density.png"),
           p_ppc_h + p_ppc_s, width = 14, height = 5, dpi = 200)

    p_ppc_skew_h <- pp_check(model_height, ndraws = 500, type = "stat", stat = "skewness") +
      labs(title = "PPC Skewness — Height") + theme_minimal()
    p_ppc_skew_s <- pp_check(model_side,   ndraws = 500, type = "stat", stat = "skewness") +
      labs(title = "PPC Skewness — Side") + theme_minimal()

    ggsave(file.path(OUT_DIR, "04_ppc_skewness.png"),
           p_ppc_skew_h + p_ppc_skew_s, width = 14, height = 5, dpi = 200)
    message("  Saved 03_ppc_density.png, 04_ppc_skewness.png")
  } else {
    message("  model_data_pruned_v5.rds not found — skipping PPC. Download from SCC output/")
  }

  rm(model_height, model_side)
  gc()
}

# ==============================================================================
# PART 2: PITCHER DELTA ANALYSIS
# The key V5 check: are pitcher aim deviations actually spreading out vs V4?
# ==============================================================================
message(paste(rep("=", 60), collapse = ""))
message("PART 2: PITCHER DELTA ANALYSIS")
message(paste(rep("=", 60), collapse = ""))

if (!file.exists(AIM_DEV_FILE)) {
  message("pitcher_aim_deviations_v5.rds not found — run Stage 2 first.")
} else {
  aim_dev <- readRDS(AIM_DEV_FILE)
  message("Aim deviations loaded: ", nrow(aim_dev), " pitcher x cluster x batter combos")
  message("Unique pitchers: ", n_distinct(aim_dev$PitcherId))

  # --- 2A. Overall delta distributions ---
  message("2A: Delta distributions...")

  message(sprintf("  delta_h: mean=%.3f  sd=%.3f  range=[%.3f, %.3f]",
                  mean(aim_dev$delta_h), sd(aim_dev$delta_h),
                  min(aim_dev$delta_h),  max(aim_dev$delta_h)))
  message(sprintf("  delta_s: mean=%.3f  sd=%.3f  range=[%.3f, %.3f]",
                  mean(aim_dev$delta_s), sd(aim_dev$delta_s),
                  min(aim_dev$delta_s),  max(aim_dev$delta_s)))
  message("  V4 aim point SD was ~0.294 ft (collapsed to near cluster mean).")
  message("  V5 delta SD should be meaningfully larger if shrinkage is fixed.")

  p_delta <- ggplot(aim_dev) +
    geom_histogram(aes(x = delta_h, fill = "Height"), bins = 60,
                   alpha = 0.7, position = "identity") +
    geom_histogram(aes(x = delta_s, fill = "Side"), bins = 60,
                   alpha = 0.7, position = "identity") +
    geom_vline(xintercept = 0, linetype = "dashed") +
    scale_fill_manual(values = c("Height" = "steelblue", "Side" = "darkorange")) +
    labs(title = "Pitcher Aim Deviations from Population (Stage 2 Deltas)",
         subtitle = sprintf("Height SD=%.3f ft  |  Side SD=%.3f ft  (V4 aim SD was ~0.294 ft — want this larger)",
                            sd(aim_dev$delta_h), sd(aim_dev$delta_s)),
         x = "Delta (feet)", y = "Count", fill = "Dimension") +
    theme_minimal()

  ggsave(file.path(OUT_DIR, "05_pitcher_delta_distribution.png"),
         p_delta, width = 10, height = 5, dpi = 200)
  message("  Saved 05_pitcher_delta_distribution.png")

  # --- 2B. Delta spread by pitch cluster ---
  message("2B: Delta spread by pitch cluster...")

  delta_by_cluster <- aim_dev %>%
    group_by(pitch_cluster) %>%
    summarise(
      sd_delta_h = sd(delta_h),
      sd_delta_s = sd(delta_s),
      n_pitchers  = n_distinct(PitcherId),
      .groups = "drop"
    ) %>%
    arrange(desc(sd_delta_h))

  message("  Delta SD by cluster (height) — top 10:")
  print(head(as.data.frame(delta_by_cluster), 10))

  p_delta_cluster <- delta_by_cluster %>%
    pivot_longer(cols = c(sd_delta_h, sd_delta_s),
                 names_to = "dim", values_to = "sd") %>%
    mutate(dim = ifelse(dim == "sd_delta_h", "Height", "Side")) %>%
    ggplot(aes(x = reorder(pitch_cluster, -sd), y = sd, fill = dim)) +
    geom_col(position = "dodge") +
    scale_fill_manual(values = c("Height" = "steelblue", "Side" = "darkorange")) +
    labs(title = "Pitcher Aim Deviation SD by Pitch Cluster",
         subtitle = "Larger SD = more pitcher-to-pitcher variation in aim for that pitch type",
         x = "Pitch Cluster", y = "SD of Delta (feet)", fill = "Dimension") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  ggsave(file.path(OUT_DIR, "06_delta_sd_by_cluster.png"),
         p_delta_cluster, width = 12, height = 5, dpi = 200)
  message("  Saved 06_delta_sd_by_cluster.png")

  # --- 2C. Per-pitcher aim range — are pitchers actually different? ---
  message("2C: Per-pitcher aim spread...")

  pitcher_aim_spread <- aim_dev %>%
    group_by(PitcherId) %>%
    summarise(
      range_h = max(delta_h) - min(delta_h),
      range_s = max(delta_s) - min(delta_s),
      n_combos = n(),
      .groups = "drop"
    )

  message(sprintf("  Pitcher aim range (height): median=%.3f ft, 90th pct=%.3f ft",
                  median(pitcher_aim_spread$range_h),
                  quantile(pitcher_aim_spread$range_h, 0.9)))
  message(sprintf("  Pitcher aim range (side):   median=%.3f ft, 90th pct=%.3f ft",
                  median(pitcher_aim_spread$range_s),
                  quantile(pitcher_aim_spread$range_s, 0.9)))

  p_spread <- ggplot(pitcher_aim_spread, aes(x = range_h)) +
    geom_histogram(fill = "steelblue", bins = 50, alpha = 0.8) +
    labs(title = "Per-Pitcher Aim Range Across Pitch Types (Height)",
         subtitle = "max(delta) - min(delta) per pitcher. Wider = more pitch-type-specific aim",
         x = "Aim Range (feet)", y = "Count") +
    theme_minimal()

  ggsave(file.path(OUT_DIR, "07_pitcher_aim_range.png"),
         p_spread, width = 10, height = 5, dpi = 200)
  message("  Saved 07_pitcher_aim_range.png")
}

# ==============================================================================
# PART 3: RESIDUAL ANALYSIS
# Same structure as V4 — run after Stage 2 produces data_2024_scored_v5.rds
# ==============================================================================
message(paste(rep("=", 60), collapse = ""))
message("PART 3: RESIDUAL ANALYSIS")
message(paste(rep("=", 60), collapse = ""))

if (!file.exists(SCORED_DATA)) {
  message("data_2024_scored_v5.rds not found — run Stage 2 first.")
} else {
  message("Loading scored data...")
  d <- readRDS(SCORED_DATA)
  message("Rows: ", nrow(d))

  d <- d %>%
    mutate(
      Resid_Height   = PlateLocHeight - Aim_Height,
      Resid_Side     = PlateLocSide   - Aim_Side,
      Resid_Height_Z = Miss_Height_Z,
      Resid_Side_Z   = Miss_Side_Z
    )

  # --- 3A. Overall residual distributions ---
  message("3A: Overall residual distributions...")

  p_overall_h <- ggplot(d, aes(x = Resid_Height)) +
    geom_histogram(aes(y = after_stat(density)), bins = 80,
                   fill = "steelblue", alpha = 0.7) +
    stat_function(fun = dnorm,
                  args = list(mean = mean(d$Resid_Height, na.rm = TRUE),
                              sd   = sd(d$Resid_Height,   na.rm = TRUE)),
                  color = "red", linewidth = 1) +
    labs(title = "Height Residuals — Overall",
         subtitle = sprintf("Skewness = %.3f  |  Kurtosis = %.3f",
                            skewness(d$Resid_Height, na.rm = TRUE),
                            kurtosis(d$Resid_Height, na.rm = TRUE)),
         x = "Residual (feet)", y = "Density") +
    theme_minimal()

  p_overall_s <- ggplot(d, aes(x = Resid_Side)) +
    geom_histogram(aes(y = after_stat(density)), bins = 80,
                   fill = "darkorange", alpha = 0.7) +
    stat_function(fun = dnorm,
                  args = list(mean = mean(d$Resid_Side, na.rm = TRUE),
                              sd   = sd(d$Resid_Side,   na.rm = TRUE)),
                  color = "red", linewidth = 1) +
    labs(title = "Side Residuals — Overall",
         subtitle = sprintf("Skewness = %.3f  |  Kurtosis = %.3f",
                            skewness(d$Resid_Side, na.rm = TRUE),
                            kurtosis(d$Resid_Side, na.rm = TRUE)),
         x = "Residual (feet)", y = "Density") +
    theme_minimal()

  ggsave(file.path(OUT_DIR, "08_overall_residuals.png"),
         p_overall_h + p_overall_s, width = 14, height = 5, dpi = 200)

  png(file.path(OUT_DIR, "09_qq_overall.png"), width = 1200, height = 500, res = 150)
  par(mfrow = c(1, 2))
  qqnorm(d$Resid_Height, main = "QQ — Height Residuals"); qqline(d$Resid_Height, col = "red")
  qqnorm(d$Resid_Side,   main = "QQ — Side Residuals");   qqline(d$Resid_Side,   col = "red")
  dev.off()
  message("  Saved 08_overall_residuals.png, 09_qq_overall.png")

  # --- 3B. Residuals by cluster ---
  message("3B: Residuals by pitch cluster...")

  cluster_stats <- d %>%
    group_by(pitch_cluster) %>%
    summarise(
      n            = n(),
      sd_height    = sd(Resid_Height,   na.rm = TRUE),
      sd_side      = sd(Resid_Side,     na.rm = TRUE),
      skew_height  = skewness(Resid_Height, na.rm = TRUE),
      skew_side    = skewness(Resid_Side,   na.rm = TRUE),
      kurt_height  = kurtosis(Resid_Height, na.rm = TRUE),
      kurt_side    = kurtosis(Resid_Side,   na.rm = TRUE),
      mean_sigma_h = mean(sigma_height, na.rm = TRUE),
      mean_sigma_s = mean(sigma_side,   na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      ratio_h = sd_height / mean_sigma_h,
      ratio_s = sd_side   / mean_sigma_s
    ) %>%
    arrange(desc(abs(skew_height)))

  write.csv(cluster_stats, file.path(OUT_DIR, "cluster_residual_stats_v5.csv"),
            row.names = FALSE)
  message("  Top clusters by height skewness:")
  print(head(cluster_stats[, c("pitch_cluster","n","sd_height","skew_height",
                                "kurt_height","ratio_h")], 8))

  sigma_compare <- cluster_stats %>%
    select(pitch_cluster, observed_sd = sd_height, model_sigma = mean_sigma_h) %>%
    pivot_longer(cols = c(observed_sd, model_sigma), names_to = "type", values_to = "value")

  p_sigma <- ggplot(sigma_compare, aes(x = pitch_cluster, y = value, fill = type)) +
    geom_col(position = "dodge") +
    scale_fill_manual(values = c("observed_sd" = "steelblue", "model_sigma" = "tomato")) +
    labs(title = "Observed Residual SD vs. Model Sigma — By Cluster (Height)",
         x = "Pitch Cluster", y = "SD / Sigma (feet)", fill = "") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  ggsave(file.path(OUT_DIR, "10_sigma_comparison_by_cluster.png"),
         p_sigma, width = 12, height = 5, dpi = 200)
  message("  Saved 10_sigma_comparison_by_cluster.png")

  # --- 3C. Residuals by count ---
  message("3C: Residuals by count...")

  count_stats <- d %>%
    group_by(Count) %>%
    summarise(
      n      = n(),
      mean_h = mean(Resid_Height, na.rm = TRUE),
      sd_h   = sd(Resid_Height,   na.rm = TRUE),
      mean_s = mean(Resid_Side,   na.rm = TRUE),
      sd_s   = sd(Resid_Side,     na.rm = TRUE),
      .groups = "drop"
    )

  write.csv(count_stats, file.path(OUT_DIR, "count_residual_stats_v5.csv"), row.names = FALSE)

  p_count_mean <- count_stats %>%
    pivot_longer(cols = c(mean_h, mean_s), names_to = "dim", values_to = "mean_resid") %>%
    mutate(dim = ifelse(dim == "mean_h", "Height", "Side")) %>%
    ggplot(aes(x = Count, y = mean_resid, fill = dim)) +
    geom_col(position = "dodge") +
    geom_hline(yintercept = 0, linetype = "dashed") +
    scale_fill_manual(values = c("Height" = "steelblue", "Side" = "darkorange")) +
    labs(title = "Mean Residual by Count (V5)",
         subtitle = "Should be flatter than V4 — cluster_x_count absorbs these biases",
         x = "Count", y = "Mean Residual (feet)", fill = "Dimension") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  ggsave(file.path(OUT_DIR, "11_mean_residual_by_count.png"),
         p_count_mean, width = 10, height = 5, dpi = 200)
  message("  Saved 11_mean_residual_by_count.png")

  # --- 3D. Cluster x count interaction lines ---
  message("3D: Cluster x count interaction...")

  cluster_count_stats <- d %>%
    group_by(pitch_cluster, Count) %>%
    summarise(
      mean_h = mean(Resid_Height, na.rm = TRUE),
      mean_s = mean(Resid_Side,   na.rm = TRUE),
      n      = n(),
      .groups = "drop"
    ) %>%
    filter(n >= 30)

  p_interaction <- ggplot(cluster_count_stats,
                           aes(x = Count, y = mean_h,
                               color = pitch_cluster, group = pitch_cluster)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.5) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    labs(title = "Mean Height Residual — Cluster × Count (V5)",
         subtitle = "Lines should be flatter and closer to zero than V4 (cluster_x_count RE absorbed the interaction)",
         x = "Count", y = "Mean Residual (feet)", color = "Pitch Cluster") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))

  ggsave(file.path(OUT_DIR, "12_interaction_cluster_x_count.png"),
         p_interaction, width = 14, height = 6, dpi = 200)
  message("  Saved 12_interaction_cluster_x_count.png")

  # --- 3E. Within-game serial correlation ---
  message("3E: Within-game serial correlation...")

  game_serial_cor <- d %>%
    arrange(PitcherId, GameID, Date, Time) %>%
    group_by(PitcherId, GameID) %>%
    filter(n() >= 10) %>%
    summarise(
      lag1_cor_h = cor(Resid_Height, lag(Resid_Height), use = "complete.obs"),
      lag1_cor_s = cor(Resid_Side,   lag(Resid_Side),   use = "complete.obs"),
      n_pitches  = n(),
      .groups = "drop"
    ) %>%
    filter(!is.na(lag1_cor_h))

  mean_r_h <- mean(game_serial_cor$lag1_cor_h, na.rm = TRUE)
  mean_r_s <- mean(game_serial_cor$lag1_cor_s, na.rm = TRUE)

  message(sprintf("  V5 mean lag-1 r (height): %.4f  |  V4 was %.4f", mean_r_h, V4_SERIAL_H))
  message(sprintf("  V5 mean lag-1 r (side):   %.4f  |  V4 was %.4f", mean_r_s, V4_SERIAL_S))

  p_serial <- ggplot(game_serial_cor) +
    geom_histogram(aes(x = lag1_cor_h, fill = "Height"), bins = 50,
                   alpha = 0.6, position = "identity") +
    geom_histogram(aes(x = lag1_cor_s, fill = "Side"), bins = 50,
                   alpha = 0.6, position = "identity") +
    geom_vline(xintercept = 0, linetype = "dashed") +
    scale_fill_manual(values = c("Height" = "steelblue", "Side" = "darkorange")) +
    labs(title = "Within-Game Lag-1 Serial Correlation (V5)",
         subtitle = sprintf("V5: height r=%.3f, side r=%.3f  |  V4: height r=%.3f, side r=%.3f",
                            mean_r_h, mean_r_s, V4_SERIAL_H, V4_SERIAL_S),
         x = "Lag-1 Correlation", y = "Count", fill = "Dimension") +
    theme_minimal()

  ggsave(file.path(OUT_DIR, "13_within_game_serial_correlation.png"),
         p_serial, width = 10, height = 5, dpi = 200)
  message("  Saved 13_within_game_serial_correlation.png")
}

# ==============================================================================
# SUMMARY
# ==============================================================================
message("\n", paste(rep("=", 60), collapse = ""))
message("DIAGNOSTICS COMPLETE")
message(paste(rep("=", 60), collapse = ""))
message("All outputs saved to: ", OUT_DIR)
message("\nKey things to look for:")
message("  01    — Rhat all < 1.01 (MCMC converged)")
message("  02    — Nu posterior: mean near 4-5 confirms fat tails are real")
message("  03/04 — PPC: simulated data matches real data structure")
message("  05    — Delta SD >> V4 aim SD of 0.294 ft (shrinkage fixed)")
message("  06    — Which pitch types show most pitcher-to-pitcher aim variation")
message("  07    — Pitchers genuinely targeting different locations per pitch type")
message("  08/09 — Residual tails: should be slightly better than V4 (Student-t)")
message("  10    — Sigma vs observed SD: heteroscedasticity well-modeled")
message("  11    — Count mean residuals closer to 0 than V4 (cluster_x_count working)")
message("  12    — Flatter cluster x count interaction lines vs V4")
message("  13    — Serial correlation: expect similar to V4 (game RE not added)")
