# ==============================================================================
# COMMAND+ V3 — MODEL DIAGNOSTICS
# ==============================================================================
# Two sections:
#   PART 1: Residual Analysis  — runs locally on data_2024_scored_v3.rds
#   PART 2: Posterior Predictive Checks — requires model RDS files from SCC
#
# To run Part 2, download from SCC:
#   ~/coastal_carolina/output/model_height_v3.rds
#   ~/coastal_carolina/output/model_side_v3.rds
# and place them in RESULTS_DIR below.
# ==============================================================================

pkgs <- c("tidyverse", "ggplot2", "moments", "patchwork")
for (pkg in pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

library(tidyverse)
library(ggplot2)
library(moments)
library(patchwork)

# ==============================================================================
# PATHS — edit if needed
# ==============================================================================
RESULTS_DIR  <- "C:/Users/aasmi/Costal Carolina/Iteration 3 results"
SCORED_DATA  <- file.path(RESULTS_DIR, "data_2024_scored_v3.rds")
MODEL_HEIGHT <- file.path(RESULTS_DIR, "model_height_v3.rds")
MODEL_SIDE   <- file.path(RESULTS_DIR, "model_side_v3.rds")
OUT_DIR      <- file.path(RESULTS_DIR, "diagnostics")

dir.create(OUT_DIR, showWarnings = FALSE)

# ==============================================================================
# PART 1: RESIDUAL ANALYSIS
# ==============================================================================
message("Loading scored data...")
d <- readRDS(SCORED_DATA)
message("Rows: ", nrow(d))

# Compute raw residuals (feet) and standardized residuals
d <- d %>%
  mutate(
    Resid_Height = PlateLocHeight - Aim_Height,
    Resid_Side   = PlateLocSide   - Aim_Side,
    Resid_Height_Z = Miss_Height_Z,   # already (actual - aim) / sigma_height
    Resid_Side_Z   = Miss_Side_Z
  )

# ------------------------------------------------------------------------------
# 1A. Overall residual distributions — are they Gaussian?
# ------------------------------------------------------------------------------
message("1A: Overall residual distributions...")

p_overall_h <- ggplot(d, aes(x = Resid_Height)) +
  geom_histogram(aes(y = after_stat(density)), bins = 80,
                 fill = "steelblue", alpha = 0.7) +
  stat_function(fun = dnorm,
                args = list(mean = mean(d$Resid_Height),
                            sd   = sd(d$Resid_Height)),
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
                args = list(mean = mean(d$Resid_Side),
                            sd   = sd(d$Resid_Side)),
                color = "red", linewidth = 1) +
  labs(title = "Side Residuals — Overall",
       subtitle = sprintf("Skewness = %.3f  |  Kurtosis = %.3f",
                          skewness(d$Resid_Side, na.rm = TRUE),
                          kurtosis(d$Resid_Side, na.rm = TRUE)),
       x = "Residual (feet)", y = "Density") +
  theme_minimal()

ggsave(file.path(OUT_DIR, "01_overall_residuals.png"),
       p_overall_h + p_overall_s, width = 14, height = 5, dpi = 200)

# QQ plots
png(file.path(OUT_DIR, "02_qq_overall.png"), width = 1200, height = 500, res = 150)
par(mfrow = c(1, 2))
qqnorm(d$Resid_Height, main = "QQ — Height Residuals"); qqline(d$Resid_Height, col = "red")
qqnorm(d$Resid_Side,   main = "QQ — Side Residuals");   qqline(d$Resid_Side,   col = "red")
dev.off()
message("  Saved 01_overall_residuals.png, 02_qq_overall.png")

# ------------------------------------------------------------------------------
# 1B. Residuals by pitch cluster — heteroscedasticity + skewness
# ------------------------------------------------------------------------------
message("1B: Residuals by pitch cluster...")

# Density facets
p_cluster_h <- ggplot(d, aes(x = Resid_Height)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50,
                 fill = "steelblue", alpha = 0.7) +
  facet_wrap(~ pitch_cluster, scales = "free_y") +
  labs(title = "Height Residuals by Pitch Cluster",
       x = "Residual (feet)", y = "Density") +
  theme_minimal(base_size = 9)

p_cluster_s <- ggplot(d, aes(x = Resid_Side)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50,
                 fill = "darkorange", alpha = 0.7) +
  facet_wrap(~ pitch_cluster, scales = "free_y") +
  labs(title = "Side Residuals by Pitch Cluster",
       x = "Residual (feet)", y = "Density") +
  theme_minimal(base_size = 9)

ggsave(file.path(OUT_DIR, "03_cluster_residuals_height.png"),
       p_cluster_h, width = 14, height = 10, dpi = 200)
ggsave(file.path(OUT_DIR, "04_cluster_residuals_side.png"),
       p_cluster_s, width = 14, height = 10, dpi = 200)

# SD and skewness table by cluster
cluster_stats <- d %>%
  group_by(pitch_cluster) %>%
  summarise(
    n             = n(),
    sd_height     = sd(Resid_Height,   na.rm = TRUE),
    sd_side       = sd(Resid_Side,     na.rm = TRUE),
    skew_height   = skewness(Resid_Height, na.rm = TRUE),
    skew_side     = skewness(Resid_Side,   na.rm = TRUE),
    kurt_height   = kurtosis(Resid_Height, na.rm = TRUE),
    kurt_side     = kurtosis(Resid_Side,   na.rm = TRUE),
    mean_sigma_h  = mean(sigma_height, na.rm = TRUE),
    mean_sigma_s  = mean(sigma_side,   na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    # Compare observed SD to model's predicted sigma
    ratio_h = sd_height / mean_sigma_h,
    ratio_s = sd_side   / mean_sigma_s
  ) %>%
  arrange(desc(abs(skew_height)))

write.csv(cluster_stats,
          file.path(OUT_DIR, "cluster_residual_stats.csv"),
          row.names = FALSE)
message("  Saved 03/04 cluster plots and cluster_residual_stats.csv")
message("  Clusters with largest height skewness:")
print(head(cluster_stats[, c("pitch_cluster","n","sd_height","skew_height",
                              "kurt_height","ratio_h")], 8))

# SD by cluster bar chart — observed vs model sigma
sigma_compare <- cluster_stats %>%
  select(pitch_cluster, observed_sd = sd_height, model_sigma = mean_sigma_h) %>%
  pivot_longer(cols = c(observed_sd, model_sigma), names_to = "type", values_to = "value")

p_sigma_compare <- ggplot(sigma_compare, aes(x = pitch_cluster, y = value, fill = type)) +
  geom_col(position = "dodge") +
  labs(title = "Observed Residual SD vs. Model Sigma — By Pitch Cluster (Height)",
       subtitle = "If bars match, heteroscedasticity is well-modeled; large gaps = misfit",
       x = "Pitch Cluster", y = "SD / Sigma (feet)", fill = "") +
  scale_fill_manual(values = c("observed_sd" = "steelblue", "model_sigma" = "tomato")) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(OUT_DIR, "05_sigma_comparison_by_cluster.png"),
       p_sigma_compare, width = 12, height = 5, dpi = 200)
message("  Saved 05_sigma_comparison_by_cluster.png")

# ------------------------------------------------------------------------------
# 1C. Residuals by Count — count-specific patterns
# ------------------------------------------------------------------------------
message("1C: Residuals by count...")

count_stats <- d %>%
  group_by(Count) %>%
  summarise(
    n           = n(),
    mean_h      = mean(Resid_Height, na.rm = TRUE),
    sd_h        = sd(Resid_Height,   na.rm = TRUE),
    skew_h      = skewness(Resid_Height, na.rm = TRUE),
    mean_s      = mean(Resid_Side,   na.rm = TRUE),
    sd_s        = sd(Resid_Side,     na.rm = TRUE),
    skew_s      = skewness(Resid_Side,   na.rm = TRUE),
    .groups = "drop"
  )

write.csv(count_stats, file.path(OUT_DIR, "count_residual_stats.csv"), row.names = FALSE)

p_count_mean <- count_stats %>%
  pivot_longer(cols = c(mean_h, mean_s), names_to = "dim", values_to = "mean_resid") %>%
  mutate(dim = ifelse(dim == "mean_h", "Height", "Side")) %>%
  ggplot(aes(x = Count, y = mean_resid, fill = dim)) +
  geom_col(position = "dodge") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Mean Residual by Count",
       subtitle = "Non-zero means = systematic aim point bias in that count",
       x = "Count", y = "Mean Residual (feet)", fill = "Dimension") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(OUT_DIR, "06_mean_residual_by_count.png"),
       p_count_mean, width = 10, height = 5, dpi = 200)

# Violin by count for height
p_count_violin <- ggplot(d, aes(x = Count, y = Resid_Height)) +
  geom_violin(fill = "steelblue", alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(title = "Height Residual Distribution by Count",
       x = "Count", y = "Residual (feet)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(OUT_DIR, "07_violin_residual_by_count.png"),
       p_count_violin, width = 12, height = 5, dpi = 200)
message("  Saved 06/07 count plots")

# ------------------------------------------------------------------------------
# 1D. Residuals by BatterSide — directional bias check
# ------------------------------------------------------------------------------
message("1D: Residuals by batter side...")

batter_stats <- d %>%
  group_by(BatterSide) %>%
  summarise(
    mean_h = mean(Resid_Height, na.rm = TRUE),
    sd_h   = sd(Resid_Height,   na.rm = TRUE),
    mean_s = mean(Resid_Side,   na.rm = TRUE),
    sd_s   = sd(Resid_Side,     na.rm = TRUE),
    .groups = "drop"
  )

message("  Batter side residual means (should be ~0 if aim unbiased):")
print(batter_stats)

# Residuals by pitch_cluster AND batter side — asymmetric miss by pitch type
cluster_batter_stats <- d %>%
  group_by(pitch_cluster, BatterSide) %>%
  summarise(
    mean_side_resid = mean(Resid_Side, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

p_cluster_batter <- ggplot(cluster_batter_stats,
                            aes(x = pitch_cluster, y = mean_side_resid,
                                fill = BatterSide)) +
  geom_col(position = "dodge") +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(title = "Mean Side Residual by Pitch Cluster × Batter Side",
       subtitle = "Persistent non-zero = asymmetric miss bias (arm-side tendency)",
       x = "Pitch Cluster", y = "Mean Side Residual (feet)", fill = "Batter Side") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(OUT_DIR, "08_side_bias_cluster_x_batter.png"),
       p_cluster_batter, width = 12, height = 5, dpi = 200)
message("  Saved 08_side_bias_cluster_x_batter.png")

# ------------------------------------------------------------------------------
# 1E. Cluster × Count interaction — does residual mean vary by both?
#     If the surface is non-flat, V3's additive structure is misspecified.
# ------------------------------------------------------------------------------
message("1E: Cluster x Count interaction in residuals...")

cluster_count_stats <- d %>%
  group_by(pitch_cluster, Count) %>%
  summarise(
    mean_h = mean(Resid_Height, na.rm = TRUE),
    mean_s = mean(Resid_Side,   na.rm = TRUE),
    n      = n(),
    .groups = "drop"
  ) %>%
  filter(n >= 30)

p_interaction_h <- ggplot(cluster_count_stats,
                           aes(x = Count, y = mean_h,
                               color = pitch_cluster, group = pitch_cluster)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  labs(title = "Mean Height Residual — Pitch Cluster × Count",
       subtitle = "Non-parallel lines = interaction V3 did not model",
       x = "Count", y = "Mean Residual (feet)", color = "Pitch Cluster") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "right")

ggsave(file.path(OUT_DIR, "09_interaction_cluster_x_count.png"),
       p_interaction_h, width = 14, height = 6, dpi = 200)
message("  Saved 09_interaction_cluster_x_count.png")

# ------------------------------------------------------------------------------
# 1F. Within-game serial correlation — independence assumption check
# ------------------------------------------------------------------------------
message("1F: Within-game serial correlation...")

# For each pitcher-game, correlate residual[i] with residual[i-1]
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

p_serial <- ggplot(game_serial_cor) +
  geom_histogram(aes(x = lag1_cor_h, fill = "Height"), bins = 50,
                 alpha = 0.6, position = "identity") +
  geom_histogram(aes(x = lag1_cor_s, fill = "Side"), bins = 50,
                 alpha = 0.6, position = "identity") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  scale_fill_manual(values = c("Height" = "steelblue", "Side" = "darkorange")) +
  labs(title = "Within-Game Lag-1 Serial Correlation of Residuals",
       subtitle = sprintf("Height: mean r = %.3f  |  Side: mean r = %.3f",
                          mean(game_serial_cor$lag1_cor_h, na.rm = TRUE),
                          mean(game_serial_cor$lag1_cor_s, na.rm = TRUE)),
       x = "Lag-1 Correlation", y = "Count", fill = "Dimension") +
  theme_minimal()

ggsave(file.path(OUT_DIR, "10_within_game_serial_correlation.png"),
       p_serial, width = 10, height = 5, dpi = 200)

message(sprintf("  Mean within-game lag-1 r (height): %.4f",
                mean(game_serial_cor$lag1_cor_h, na.rm = TRUE)))
message(sprintf("  Mean within-game lag-1 r (side):   %.4f",
                mean(game_serial_cor$lag1_cor_s, na.rm = TRUE)))
message("  Saved 10_within_game_serial_correlation.png")

# ==============================================================================
# PART 2: POSTERIOR PREDICTIVE CHECKS
# Requires model RDS files — download from SCC first if not present
# ==============================================================================
message("\n", paste(rep("=", 60), collapse = ""))
message("PART 2: POSTERIOR PREDICTIVE CHECKS")
message(paste(rep("=", 60), collapse = ""))

if (!file.exists(MODEL_HEIGHT) || !file.exists(MODEL_SIDE)) {
  message("Model files not found locally. Skipping PPC.")
  message("To run PPC, download from SCC:")
  message("  ~/coastal_carolina/output/model_height_v3.rds")
  message("  ~/coastal_carolina/output/model_side_v3.rds")
  message("Place them in: ", RESULTS_DIR)
} else {
  if (!requireNamespace("brms", quietly = TRUE)) {
    install.packages("brms", repos = "https://cloud.r-project.org")
  }
  library(brms)

  message("Loading height model...")
  model_height <- readRDS(MODEL_HEIGHT)
  message("Loading side model...")
  model_side   <- readRDS(MODEL_SIDE)

  # Load pruned training data (needed for pp_check)
  train_data_path <- file.path(RESULTS_DIR, "model_data_pruned_v3.rds")
  if (!file.exists(train_data_path)) {
    message("model_data_pruned_v3.rds not found — also download from SCC output/")
  } else {
    train_data <- readRDS(train_data_path)

    # --- 2A. Overall density overlay ---
    message("2A: Overall PPC density overlay...")
    p_ppc_h <- pp_check(model_height, ndraws = 200, type = "dens_overlay") +
      labs(title = "PPC — Height Model: Observed vs. 200 Simulated Datasets",
           subtitle = "Blue = observed; light lines = model draws. Mismatch reveals Gaussian violations.") +
      theme_minimal()

    p_ppc_s <- pp_check(model_side, ndraws = 200, type = "dens_overlay") +
      labs(title = "PPC — Side Model: Observed vs. 200 Simulated Datasets") +
      theme_minimal()

    ggsave(file.path(OUT_DIR, "11_ppc_density_height.png"),
           p_ppc_h, width = 10, height = 5, dpi = 200)
    ggsave(file.path(OUT_DIR, "12_ppc_density_side.png"),
           p_ppc_s, width = 10, height = 5, dpi = 200)

    # --- 2B. Mean and SD test statistics ---
    message("2B: PPC test statistics (mean, SD)...")
    p_ppc_stat_h <- pp_check(model_height, ndraws = 500,
                              type = "stat_2d", stat = c("mean", "sd")) +
      labs(title = "PPC — Height: Mean & SD") + theme_minimal()

    ggsave(file.path(OUT_DIR, "13_ppc_stat_mean_sd_height.png"),
           p_ppc_stat_h, width = 8, height = 6, dpi = 200)

    # --- 2C. Skewness test — key test for non-Gaussianity ---
    message("2C: PPC skewness test...")
    p_ppc_skew_h <- pp_check(model_height, ndraws = 500,
                              type = "stat", stat = "skewness") +
      labs(title = "PPC — Height: Skewness",
           subtitle = "If observed skewness (dark line) falls in the tail, Gaussian is misspecified") +
      theme_minimal()

    p_ppc_skew_s <- pp_check(model_side, ndraws = 500,
                              type = "stat", stat = "skewness") +
      labs(title = "PPC — Side: Skewness") +
      theme_minimal()

    ggsave(file.path(OUT_DIR, "14_ppc_skewness.png"),
           p_ppc_skew_h + p_ppc_skew_s, width = 14, height = 5, dpi = 200)

    # --- 2D. Grouped PPC by pitch cluster — bimodality check ---
    message("2D: Grouped PPC by pitch cluster...")
    # Use training data subset for speed
    p_ppc_group_h <- pp_check(model_height, ndraws = 50,
                               type = "dens_overlay_grouped",
                               group = "pitch_cluster") +
      labs(title = "PPC — Height by Pitch Cluster",
           subtitle = "Bimodal observed distributions signal mixed intent") +
      theme_minimal(base_size = 9)

    ggsave(file.path(OUT_DIR, "15_ppc_by_cluster_height.png"),
           p_ppc_group_h, width = 14, height = 10, dpi = 200)

    message("PPC complete. Saved plots 11-15.")
  }
}

# ==============================================================================
# SUMMARY
# ==============================================================================
message("\n", paste(rep("=", 60), collapse = ""))
message("DIAGNOSTICS COMPLETE")
message(paste(rep("=", 60), collapse = ""))
message("All outputs saved to: ", OUT_DIR)
message("\nFiles written:")
for (f in list.files(OUT_DIR)) message("  ", f)
message("\nKey things to look for:")
message("  01/02 — Is the overall residual distribution Gaussian?")
message("  03/04 — Do shapes differ across pitch clusters? (bimodality, skew)")
message("  05    — Do observed SDs match model sigmas? (heteroscedasticity check)")
message("  06/07 — Do residual means vary by count? (should be ~0 if model fits)")
message("  08    — Directional side bias by pitch type x batter? (arm-side miss)")
message("  09    — Non-parallel cluster x count lines? (interaction misspecification)")
message("  10    — Is within-game lag-1 r near 0? (independence check)")
message("  11-15 — PPC: does simulated data match real data structure?")
