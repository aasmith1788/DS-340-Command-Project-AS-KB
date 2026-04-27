# ==============================================================================
# COMMAND+ V5 — MASTER VALIDATION SCRIPT
# ==============================================================================
# PART 0: Model ECC        — Stage 1 + Stage 2 convergence and coefficients
# PART 1: Diagnostics      — delta analysis + residuals (per year)
# PART 2: Descriptive      — Command+ vs same-year outcomes (per year)
# PART 4: Stabilization    — pitches to stabilize vs final score; extracts stab_n (per year)
# PART 3: Block Reliability — consecutive stab_n-pitch blocks, stickiness check (per year)
# PART 5: Early Predictive — early Command+ vs early BB% vs end-of-season outcomes (per year)
# PART 6: Bands            — score-to-outcome consistency by band (cross-year)
# PART 7: Pep Profiles     — Command+ vs pitch profile metrics (per year)
#
# Benchmarks: Command+ Raw, Command+ Adj, BB/9 (incumbent)
# All analyses run per year: 2022, 2023, 2024, 2025
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(moments)
  library(patchwork)
  library(DBI)
  library(RSQLite)
})

BASE    <- "C:/Users/aasmi/Costal Carolina"
VAL_DIR <- file.path(BASE, "validation/output")
DB_PATH <- file.path(BASE, "initial results/trackman.db")
dir.create(VAL_DIR, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# FILE PATHS PER YEAR
# ------------------------------------------------------------------------------
year_meta <- list(
  `2022` = list(
    scored       = file.path(BASE, "2022 Results/data_2022_scored_v5.rds"),
    cmd          = file.path(BASE, "2022 Results/command_plus_filtered_2022_v5.rds"),
    aim_dev      = file.path(BASE, "2022 Results/pitcher_aim_deviations_2022_v5.rds"),
    scaling      = file.path(BASE, "2022 Results/scaling_params_2022_v5.rds"),
    pop_coef_h   = file.path(BASE, "2022 Results/pop_coef_height_2022_v5.rds"),
    pop_coef_s   = file.path(BASE, "2022 Results/pop_coef_side_2022_v5.rds"),
    sigma_lookup = file.path(BASE, "2022 Results/sigma_lookup_2022_v5.rds")
  ),
  `2023` = list(
    scored       = file.path(BASE, "2023 Results/data_2023_scored_v5.rds"),
    cmd          = file.path(BASE, "2023 Results/command_plus_filtered_2023_v5.rds"),
    aim_dev      = file.path(BASE, "2023 Results/pitcher_aim_deviations_2023_v5.rds"),
    scaling      = file.path(BASE, "2023 Results/scaling_params_2023_v5.rds"),
    pop_coef_h   = file.path(BASE, "2023 Results/pop_coef_height_2023_v5.rds"),
    pop_coef_s   = file.path(BASE, "2023 Results/pop_coef_side_2023_v5.rds"),
    sigma_lookup = file.path(BASE, "2023 Results/sigma_lookup_2023_v5.rds")
  ),
  `2024` = list(
    scored       = file.path(BASE, "Iteration 5/data_2024_scored_v5.rds"),
    cmd          = file.path(BASE, "Iteration 5/command_plus_filtered_v5.rds"),
    aim_dev      = file.path(BASE, "Iteration 5/pitcher_aim_deviations_v5.rds"),
    scaling      = file.path(BASE, "Iteration 5/scaling_params_v5.rds"),
    pop_coef_h   = file.path(BASE, "Iteration 5/pop_coef_height_v5.rds"),
    pop_coef_s   = file.path(BASE, "Iteration 5/pop_coef_side_v5.rds"),
    sigma_lookup = file.path(BASE, "Iteration 5/sigma_lookup_v5.rds")
  ),
  `2025` = list(
    scored       = file.path(BASE, "2025 Results/data_2025_scored_v5.rds"),
    cmd          = file.path(BASE, "2025 Results/command_plus_filtered_2025_v5.rds"),
    aim_dev      = file.path(BASE, "2025 Results/pitcher_aim_deviations_2025_v5.rds"),
    scaling      = file.path(BASE, "2025 Results/scaling_params_2025_v5.rds"),
    pop_coef_h   = file.path(BASE, "2025 Results/pop_coef_height_2025_v5.rds"),
    pop_coef_s   = file.path(BASE, "2025 Results/pop_coef_side_2025_v5.rds"),
    sigma_lookup = file.path(BASE, "2025 Results/sigma_lookup_2025_v5.rds")
  )
)

for (yr in names(year_meta))
  dir.create(file.path(VAL_DIR, yr), recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# EXTERNAL DATA
# Trackman PitcherIds and TruMedia playerIds are different systems.
# Join is name-based: convert TruMedia "First Last" -> "Last, First" to match
# Trackman Pitcher column format.
# ------------------------------------------------------------------------------
trad <- read.csv(file.path(BASE, "validation/Traditional (2).csv")) %>%
  rename(BB9 = BB.9, KBB = K.BB, K9 = K.9) %>%
  mutate(Pitcher_Match = sub("^(\\S+)\\s+(.+)$", "\\2, \\1", playerFullName)) %>%
  filter(IP >= 20)

profiles <- read.csv(file.path(BASE, "validation/Pep Pitch Profiles.csv")) %>%
  mutate(Pitcher_Match = sub("^(\\S+)\\s+(.+)$", "\\2, \\1", playerFullName)) %>%
  rename(
    PitcherId   = playerId,
    Strike_pct  = Strike.,
    ZWhiff_pct  = ZWhiff.,
    Whiff_pct   = Whiff.,
    InZone_pct  = InZone.,
    Chase_pct   = Chase.,
    xBA         = x..BA,
    xSLG        = x..SLG,
    xwOBA       = x..wOBA
  ) %>%
  mutate(across(c(Strike_pct, ZWhiff_pct, Whiff_pct, InZone_pct, Chase_pct),
                ~ as.numeric(gsub("%", "", .))))

PROFILE_COLS <- c("Strike_pct","ZWhiff_pct","Whiff_pct","InZone_pct","Chase_pct","wOBA")
STAB_THRESH  <- c(25, 50, 75, 100, 150, 200, 300, 500, 700)

# ------------------------------------------------------------------------------
# HELPER: safe correlation table
# ------------------------------------------------------------------------------
cor_tbl <- function(df, x_vars, y_vars) {
  bind_rows(lapply(x_vars, function(x) {
    bind_rows(lapply(y_vars, function(y) {
      vals <- df[!is.na(df[[x]]) & !is.na(df[[y]]), ]
      r    <- if (nrow(vals) >= 5) round(cor(vals[[x]], vals[[y]]), 3) else NA
      data.frame(metric = x, outcome = y, r = r, n = nrow(vals))
    }))
  }))
}

# ------------------------------------------------------------------------------
# HELPER: weighted correlation
# ------------------------------------------------------------------------------
wtd_cor <- function(x, y, w) {
  keep <- !is.na(x) & !is.na(y) & !is.na(w) & w > 0
  x <- x[keep]; y <- y[keep]; w <- w[keep]
  if (length(x) < 5) return(NA_real_)
  w  <- w / sum(w)
  xb <- sum(w * x); yb <- sum(w * y)
  cov_xy <- sum(w * (x - xb) * (y - yb))
  var_x  <- sum(w * (x - xb)^2)
  var_y  <- sum(w * (y - yb)^2)
  cov_xy / sqrt(var_x * var_y)
}

# Collect command+ per year for cross-year band analysis
all_years_cmd <- list()

# ==============================================================================
# MAIN LOOP — PER YEAR
# ==============================================================================
for (yr in names(year_meta)) {
  meta    <- year_meta[[yr]]
  out_dir <- file.path(VAL_DIR, yr)
  yr_num  <- as.integer(yr)

  cat("\n", strrep("=", 70), "\n", sep = "")
  cat("YEAR:", yr, "\n")
  cat(strrep("=", 70), "\n", sep = "")

  missing <- !sapply(meta, file.exists)
  if (any(missing)) {
    cat("  SKIP: missing files:", paste(names(missing)[missing], collapse = ", "), "\n")
    next
  }

  cat("Loading data...\n")
  scored  <- readRDS(meta$scored)
  cmd     <- readRDS(meta$cmd)
  aim_dev <- readRDS(meta$aim_dev)
  cat(sprintf("  Scored pitches: %s  |  Qualifying pitchers: %d\n",
              format(nrow(scored), big.mark = ","), nrow(cmd)))

  trad_yr <- trad %>%
    filter(season == yr_num) %>%
    filter(!duplicated(Pitcher_Match))
  cmd_trad <- cmd %>%
    inner_join(trad_yr %>% select(Pitcher_Match, ERA, FIP, BB9, KBB, K9, IP),
               by = c("Pitcher" = "Pitcher_Match"))
  cat(sprintf("  Pitchers after join with trad stats: %d\n", nrow(cmd_trad)))

  all_years_cmd[[yr]] <- cmd %>% mutate(season = yr_num)

  # ============================================================
  # PART 0: MODEL ECC — CONVERGENCE & COEFFICIENTS
  # ============================================================
  cat("\n--- PART 0: MODEL ECC ---\n")

  ecc_files_ok <- all(sapply(meta[c("scaling","pop_coef_h","pop_coef_s","sigma_lookup")],
                             file.exists))
  if (!ecc_files_ok) {
    cat("  SKIP: Stage 1 output files not found locally.\n")
  } else {
    scaling  <- readRDS(meta$scaling)
    ph       <- readRDS(meta$pop_coef_h)
    ps       <- readRDS(meta$pop_coef_s)
    sig_look <- readRDS(meta$sigma_lookup)

    # -- 0A: Nu posterior (degrees of freedom) --
    cat("0A: Nu posterior (Student-t degrees of freedom)\n")
    cat(sprintf("  Height: nu = %.3f\n", scaling$nu_h))
    cat(sprintf("  Side:   nu = %.3f\n", scaling$nu_s))
    cat(sprintf("  Interpretation: nu >> 30 ≈ Gaussian; nu ~ 4-5 = heavy tails\n"))

    # -- 0B: Stage 1 scaling (z-score parameters) --
    cat("0B: Stage 1 scaling parameters\n")
    cat(sprintf("  Height: mean = %.4f ft  sd = %.4f ft\n",
                scaling$height_mean, scaling$height_sd))
    cat(sprintf("  Side:   mean = %.4f ft  sd = %.4f ft\n",
                scaling$side_mean, scaling$side_sd))
    cat(sprintf("  Clusters in model: %d  |  Counts in model: %d\n",
                length(scaling$common_clusters), length(scaling$common_counts)))

    # -- 0C: Fixed effects (population intercept + batter side effect) --
    cat("0C: Fixed effects\n")
    fe_h <- ph$fixef; fe_s <- ps$fixef

    cat(sprintf("  HEIGHT — Intercept (z): %.4f  |  BatterSideRight: %.4f\n",
                fe_h["Intercept"], fe_h["BatterSideRight"]))
    cat(sprintf("  SIDE   — Intercept (z): %.4f  |  BatterSideRight: %.4f\n",
                fe_s["Intercept"], fe_s["BatterSideRight"]))
    cat("  (z-score units; Intercept ≈ 0 confirms no global aim bias)\n")
    cat("  (BatterSideRight: height adjustment for RHB vs LHB)\n")

    # -- 0D: Random effect spreads (effective tau from ranef distributions) --
    cat("0D: Random effect spreads (SD of ranefs = effective group-level tau)\n")

    re_summary <- function(ranef_vec, label) {
      cat(sprintf("  %-22s  SD=%.4f  range=[%.4f, %.4f]  n=%d\n",
                  label, sd(ranef_vec), min(ranef_vec), max(ranef_vec), length(ranef_vec)))
    }

    cat("  HEIGHT:\n")
    re_summary(ph$cluster_batter, "cluster_x_batter")
    re_summary(ph$count,          "Count")
    re_summary(ph$cluster_count,  "cluster_x_count")

    cat("  SIDE:\n")
    re_summary(ps$cluster_batter, "cluster_x_batter")
    re_summary(ps$count,          "Count")
    re_summary(ps$cluster_count,  "cluster_x_count")

    # -- 0E: Sigma submodel — which clusters drive heteroscedasticity most --
    cat("0E: Sigma submodel — top clusters by magnitude (height)\n")
    sigma_fx <- fe_h[grepl("^sigma_pitch_cluster", names(fe_h))]
    sigma_fx_df <- data.frame(
      cluster = sub("sigma_pitch_cluster", "", names(sigma_fx)),
      coef    = as.numeric(sigma_fx)
    ) %>% arrange(desc(abs(coef)))

    cat("  Top 10 clusters driving sigma (log-scale coefficients):\n")
    print(head(sigma_fx_df, 10), row.names = FALSE)

    # sigma by count
    sigma_cnt <- fe_h[grepl("^sigma_Count", names(fe_h))]
    sigma_cnt_df <- data.frame(
      count = sub("sigma_Count", "", names(sigma_cnt)),
      coef  = as.numeric(sigma_cnt)
    ) %>% arrange(desc(coef))
    cat("  Sigma by count:\n")
    print(sigma_cnt_df, row.names = FALSE)

    # -- 0F: Sigma lookup range --
    cat("0F: Stage 1 sigma lookup\n")
    cat(sprintf("  Cells: %d  |  Height: [%.3f, %.3f] ft  |  Side: [%.3f, %.3f] ft\n",
                nrow(sig_look),
                min(sig_look$sigma_height), max(sig_look$sigma_height),
                min(sig_look$sigma_side),   max(sig_look$sigma_side)))

    # -- 0G: Stage 2 — delta spread and effective tau --
    cat("0G: Stage 2 — delta spread and effective tau per pitcher\n")
    cat(sprintf("  delta_h: mean=%.4f  sd=%.4f  range=[%.4f, %.4f]\n",
                mean(aim_dev$delta_h), sd(aim_dev$delta_h),
                min(aim_dev$delta_h),  max(aim_dev$delta_h)))
    cat(sprintf("  delta_s: mean=%.4f  sd=%.4f  range=[%.4f, %.4f]\n",
                mean(aim_dev$delta_s), sd(aim_dev$delta_s),
                min(aim_dev$delta_s),  max(aim_dev$delta_s)))

    pitcher_tau <- aim_dev %>%
      group_by(PitcherId) %>%
      summarise(tau_h = sd(delta_h), tau_s = sd(delta_s),
                n_combos = n(), .groups = "drop") %>%
      filter(n_combos >= 2)

    cat(sprintf("  Effective tau_h (per-pitcher delta SD): median=%.4f  90th=%.4f\n",
                median(pitcher_tau$tau_h, na.rm = TRUE),
                quantile(pitcher_tau$tau_h, 0.9, na.rm = TRUE)))
    cat(sprintf("  Effective tau_s (per-pitcher delta SD): median=%.4f  90th=%.4f\n",
                median(pitcher_tau$tau_s, na.rm = TRUE),
                quantile(pitcher_tau$tau_s, 0.9, na.rm = TRUE)))
    cat(sprintf("  Prior: tau ~ exponential(3) → prior mean = 0.333 ft\n"))
    cat(sprintf("  Shrinkage check: if median tau << 0.333, prior is dominating\n"))

    # -- 0H: Plots --
    p0a <- ggplot(sigma_fx_df, aes(x = reorder(cluster, coef), y = coef,
                                    fill = coef > 0)) +
      geom_col() +
      scale_fill_manual(values = c("TRUE" = "tomato", "FALSE" = "steelblue"),
                        labels = c("TRUE" = "More spread", "FALSE" = "Less spread")) +
      coord_flip() +
      labs(title = sprintf("%s — Sigma Submodel Coefficients by Cluster (Height)", yr),
           subtitle = "Positive = more execution variance; negative = less",
           x = "", y = "Log-scale coefficient", fill = "") +
      theme_minimal() +
      theme(axis.text.y = element_text(size = 7))
    ggsave(file.path(out_dir, "00a_sigma_submodel_clusters.png"),
           p0a, width = 10, height = 14, dpi = 200)

    p0b <- ggplot(pitcher_tau, aes(x = tau_h)) +
      geom_histogram(fill = "steelblue", bins = 50, alpha = 0.8) +
      geom_vline(xintercept = 1/3, linetype = "dashed", color = "red") +
      annotate("text", x = 1/3 + 0.01, y = Inf, vjust = 2, hjust = 0,
               label = "Prior mean (0.333)", color = "red", size = 3) +
      labs(title = sprintf("%s — Per-Pitcher Effective Tau (Height)", yr),
           subtitle = "SD of delta_h across cluster×batter combos per pitcher",
           x = "Effective tau_h (ft)", y = "Count") +
      theme_minimal()
    ggsave(file.path(out_dir, "00b_pitcher_tau.png"),
           p0b, width = 9, height = 5, dpi = 200)

    ecc_out <- data.frame(
      year       = yr,
      nu_h       = scaling$nu_h,
      nu_s       = scaling$nu_s,
      intercept_h = fe_h["Intercept"],
      batter_side_h = fe_h["BatterSideRight"],
      intercept_s = fe_s["Intercept"],
      batter_side_s = fe_s["BatterSideRight"],
      re_sd_cluster_batter_h = sd(ph$cluster_batter),
      re_sd_count_h          = sd(ph$count),
      re_sd_cluster_count_h  = sd(ph$cluster_count),
      re_sd_cluster_batter_s = sd(ps$cluster_batter),
      re_sd_count_s          = sd(ps$count),
      re_sd_cluster_count_s  = sd(ps$cluster_count),
      delta_h_sd = sd(aim_dev$delta_h),
      delta_s_sd = sd(aim_dev$delta_s),
      median_tau_h = median(pitcher_tau$tau_h, na.rm = TRUE),
      median_tau_s = median(pitcher_tau$tau_s, na.rm = TRUE),
      sigma_cells  = nrow(sig_look)
    )
    write.csv(ecc_out, file.path(out_dir, "00_ecc_summary.csv"), row.names = FALSE)
    cat("  ECC summary saved.\n")

    rm(scaling, ph, ps, sig_look)
    gc()
  }

  # ============================================================
  # PART 1: DIAGNOSTICS
  # ============================================================
  cat("\n--- PART 1: DIAGNOSTICS ---\n")

  # 1A: Delta distributions
  cat("1A: Delta distributions\n")
  cat(sprintf("  delta_h: mean=%.3f  sd=%.3f  range=[%.3f, %.3f]\n",
              mean(aim_dev$delta_h), sd(aim_dev$delta_h),
              min(aim_dev$delta_h),  max(aim_dev$delta_h)))
  cat(sprintf("  delta_s: mean=%.3f  sd=%.3f  range=[%.3f, %.3f]\n",
              mean(aim_dev$delta_s), sd(aim_dev$delta_s),
              min(aim_dev$delta_s),  max(aim_dev$delta_s)))

  p1a <- ggplot(aim_dev) +
    geom_histogram(aes(x = delta_h, fill = "Height"), bins = 60, alpha = 0.7, position = "identity") +
    geom_histogram(aes(x = delta_s, fill = "Side"),   bins = 60, alpha = 0.7, position = "identity") +
    geom_vline(xintercept = 0, linetype = "dashed") +
    scale_fill_manual(values = c("Height" = "steelblue", "Side" = "darkorange")) +
    labs(title = sprintf("%s — Pitcher Aim Deviations (delta)", yr),
         subtitle = sprintf("Height SD=%.3f ft  |  Side SD=%.3f ft",
                            sd(aim_dev$delta_h), sd(aim_dev$delta_s)),
         x = "Delta (feet)", y = "Count", fill = "") +
    theme_minimal()
  ggsave(file.path(out_dir, "01_delta_distribution.png"), p1a, width = 10, height = 5, dpi = 200)

  # 1B: Delta SD by cluster
  cat("1B: Delta SD by cluster\n")
  delta_cluster <- aim_dev %>%
    group_by(pitch_cluster) %>%
    summarise(sd_h = sd(delta_h), sd_s = sd(delta_s),
              n_pitchers = n_distinct(PitcherId), .groups = "drop") %>%
    arrange(desc(sd_h))

  cat("  Top 6 by height SD:\n")
  print(head(as.data.frame(delta_cluster[, c("pitch_cluster","sd_h","sd_s","n_pitchers")]), 6))

  p1b <- delta_cluster %>%
    pivot_longer(c(sd_h, sd_s), names_to = "dim", values_to = "sd") %>%
    mutate(dim = ifelse(dim == "sd_h", "Height", "Side")) %>%
    ggplot(aes(x = reorder(pitch_cluster, -sd), y = sd, fill = dim)) +
    geom_col(position = "dodge") +
    scale_fill_manual(values = c("Height" = "steelblue", "Side" = "darkorange")) +
    labs(title = sprintf("%s — Delta SD by Pitch Cluster", yr),
         x = "Pitch Cluster", y = "SD of Delta (ft)", fill = "") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  ggsave(file.path(out_dir, "02_delta_by_cluster.png"), p1b, width = 12, height = 5, dpi = 200)

  # 1C: Pitcher aim range
  cat("1C: Pitcher aim range\n")
  aim_range <- aim_dev %>%
    group_by(PitcherId) %>%
    summarise(range_h = max(delta_h) - min(delta_h),
              range_s = max(delta_s) - min(delta_s), .groups = "drop")
  cat(sprintf("  Height: median=%.3f ft  90th pct=%.3f ft\n",
              median(aim_range$range_h), quantile(aim_range$range_h, 0.9)))
  cat(sprintf("  Side:   median=%.3f ft  90th pct=%.3f ft\n",
              median(aim_range$range_s), quantile(aim_range$range_s, 0.9)))

  # 1D: Residual distributions
  cat("1D: Residual distributions\n")
  scored <- scored %>%
    mutate(Resid_H = PlateLocHeight - Aim_Height,
           Resid_S = PlateLocSide   - Aim_Side)

  cat(sprintf("  Height: skew=%.3f  kurt=%.3f\n",
              skewness(scored$Resid_H, na.rm = TRUE),
              kurtosis(scored$Resid_H, na.rm = TRUE)))
  cat(sprintf("  Side:   skew=%.3f  kurt=%.3f\n",
              skewness(scored$Resid_S, na.rm = TRUE),
              kurtosis(scored$Resid_S, na.rm = TRUE)))

  p1d_h <- ggplot(scored, aes(x = Resid_H)) +
    geom_histogram(aes(y = after_stat(density)), bins = 80, fill = "steelblue", alpha = 0.7) +
    stat_function(fun = dnorm,
                  args = list(mean = mean(scored$Resid_H, na.rm = TRUE),
                              sd   = sd(scored$Resid_H,   na.rm = TRUE)),
                  color = "red", linewidth = 1) +
    labs(title = sprintf("%s — Height Residuals", yr),
         subtitle = sprintf("Skew=%.3f  Kurt=%.3f",
                            skewness(scored$Resid_H, na.rm = TRUE),
                            kurtosis(scored$Resid_H, na.rm = TRUE)),
         x = "Residual (ft)", y = "Density") +
    theme_minimal()

  p1d_s <- ggplot(scored, aes(x = Resid_S)) +
    geom_histogram(aes(y = after_stat(density)), bins = 80, fill = "darkorange", alpha = 0.7) +
    stat_function(fun = dnorm,
                  args = list(mean = mean(scored$Resid_S, na.rm = TRUE),
                              sd   = sd(scored$Resid_S,   na.rm = TRUE)),
                  color = "red", linewidth = 1) +
    labs(title = sprintf("%s — Side Residuals", yr),
         subtitle = sprintf("Skew=%.3f  Kurt=%.3f",
                            skewness(scored$Resid_S, na.rm = TRUE),
                            kurtosis(scored$Resid_S, na.rm = TRUE)),
         x = "Residual (ft)", y = "Density") +
    theme_minimal()

  ggsave(file.path(out_dir, "03_residuals_overall.png"),
         p1d_h + p1d_s, width = 14, height = 5, dpi = 200)

  # 1E: Sigma calibration by cluster
  cat("1E: Sigma calibration by cluster\n")
  cluster_stats <- scored %>%
    group_by(pitch_cluster) %>%
    summarise(n           = n(),
              sd_h        = sd(Resid_H, na.rm = TRUE),
              sd_s        = sd(Resid_S, na.rm = TRUE),
              skew_h      = skewness(Resid_H, na.rm = TRUE),
              kurt_h      = kurtosis(Resid_H, na.rm = TRUE),
              mean_sig_h  = mean(sigma_height, na.rm = TRUE),
              mean_sig_s  = mean(sigma_side,   na.rm = TRUE),
              .groups = "drop") %>%
    mutate(ratio_h = sd_h / mean_sig_h, ratio_s = sd_s / mean_sig_s) %>%
    arrange(desc(abs(skew_h)))

  write.csv(cluster_stats, file.path(out_dir, "cluster_residual_stats.csv"), row.names = FALSE)
  cat("  Top 6 by skewness:\n")
  print(head(as.data.frame(cluster_stats[, c("pitch_cluster","n","sd_h","skew_h","kurt_h","ratio_h")]), 6))

  p1e <- cluster_stats %>%
    select(pitch_cluster, `Observed SD` = sd_h, `Model Sigma` = mean_sig_h) %>%
    pivot_longer(-pitch_cluster, names_to = "type", values_to = "val") %>%
    ggplot(aes(x = pitch_cluster, y = val, fill = type)) +
    geom_col(position = "dodge") +
    scale_fill_manual(values = c("Observed SD" = "steelblue", "Model Sigma" = "tomato")) +
    labs(title = sprintf("%s — Observed SD vs Model Sigma (Height)", yr),
         x = "Pitch Cluster", y = "SD / Sigma (ft)", fill = "") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  ggsave(file.path(out_dir, "04_sigma_calibration.png"), p1e, width = 12, height = 5, dpi = 200)

  # 1F: Mean residual by count
  cat("1F: Residuals by count\n")
  count_stats <- scored %>%
    group_by(Count) %>%
    summarise(mean_h = mean(Resid_H, na.rm = TRUE),
              mean_s = mean(Resid_S, na.rm = TRUE),
              n      = n(), .groups = "drop")

  p1f <- count_stats %>%
    pivot_longer(c(mean_h, mean_s), names_to = "dim", values_to = "val") %>%
    mutate(dim = ifelse(dim == "mean_h", "Height", "Side")) %>%
    ggplot(aes(x = Count, y = val, fill = dim)) +
    geom_col(position = "dodge") +
    geom_hline(yintercept = 0, linetype = "dashed") +
    scale_fill_manual(values = c("Height" = "steelblue", "Side" = "darkorange")) +
    labs(title = sprintf("%s — Mean Residual by Count", yr),
         x = "Count", y = "Mean Residual (ft)", fill = "") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  ggsave(file.path(out_dir, "05_residuals_by_count.png"), p1f, width = 10, height = 5, dpi = 200)

  # 1G: Cluster x count interaction
  cat("1G: Cluster x count interaction\n")
  cc_stats <- scored %>%
    group_by(pitch_cluster, Count) %>%
    summarise(mean_h = mean(Resid_H, na.rm = TRUE), n = n(), .groups = "drop") %>%
    filter(n >= 30)

  p1g <- ggplot(cc_stats, aes(x = Count, y = mean_h, color = pitch_cluster, group = pitch_cluster)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.5) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    labs(title = sprintf("%s — Mean Height Residual: Cluster × Count", yr),
         x = "Count", y = "Mean Residual (ft)", color = "Cluster") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  ggsave(file.path(out_dir, "06_cluster_x_count.png"), p1g, width = 14, height = 6, dpi = 200)

  # 1H: Within-game serial correlation
  cat("1H: Within-game serial correlation\n")
  game_cor <- scored %>%
    arrange(PitcherId, GameID, Date, Time) %>%
    group_by(PitcherId, GameID) %>%
    filter(n() >= 10) %>%
    summarise(r_h = cor(Resid_H, lag(Resid_H), use = "complete.obs"),
              r_s = cor(Resid_S, lag(Resid_S), use = "complete.obs"),
              .groups = "drop") %>%
    filter(!is.na(r_h))

  cat(sprintf("  Mean lag-1 r — height: %.4f  |  side: %.4f\n",
              mean(game_cor$r_h), mean(game_cor$r_s)))

  p1h <- ggplot(game_cor) +
    geom_histogram(aes(x = r_h, fill = "Height"), bins = 50, alpha = 0.6, position = "identity") +
    geom_histogram(aes(x = r_s, fill = "Side"),   bins = 50, alpha = 0.6, position = "identity") +
    geom_vline(xintercept = 0, linetype = "dashed") +
    scale_fill_manual(values = c("Height" = "steelblue", "Side" = "darkorange")) +
    labs(title = sprintf("%s — Within-Game Lag-1 Serial Correlation", yr),
         subtitle = sprintf("height r=%.3f  |  side r=%.3f",
                            mean(game_cor$r_h), mean(game_cor$r_s)),
         x = "Lag-1 Correlation", y = "Count", fill = "") +
    theme_minimal()
  ggsave(file.path(out_dir, "07_serial_correlation.png"), p1h, width = 10, height = 5, dpi = 200)

  cat("  Diagnostics saved.\n")

  # ============================================================
  # PART 2: DESCRIPTIVE VALIDITY
  # ============================================================
  cat("\n--- PART 2: DESCRIPTIVE VALIDITY ---\n")

  if (nrow(cmd_trad) < 10) {
    cat("  Too few pitchers — skipping.\n")
  } else {
    desc_cor <- cor_tbl(cmd_trad,
                        x_vars = c("Command_Plus_Raw", "Command_Plus_Adj", "BB9"),
                        y_vars = c("ERA", "FIP", "KBB"))
    cat(sprintf("  n = %d pitchers\n", nrow(cmd_trad)))
    print(as.data.frame(desc_cor))
    write.csv(desc_cor, file.path(out_dir, "descriptive_correlations.csv"), row.names = FALSE)

    p2 <- cmd_trad %>%
      select(Command_Plus_Adj, ERA, FIP, KBB) %>%
      pivot_longer(c(ERA, FIP, KBB), names_to = "outcome", values_to = "val") %>%
      ggplot(aes(x = Command_Plus_Adj, y = val)) +
      geom_point(alpha = 0.4, size = 1.2) +
      geom_smooth(method = "lm", se = TRUE, color = "red", linewidth = 0.8) +
      facet_wrap(~outcome, scales = "free_y") +
      labs(title = sprintf("%s — Command+ Adj vs Outcomes (Descriptive)", yr),
           x = "Command+ Adj", y = "") +
      theme_minimal()
    ggsave(file.path(out_dir, "08_descriptive_scatter.png"), p2, width = 14, height = 5, dpi = 200)
  }

  # ============================================================
  # PART 4: STABILIZATION (runs before Part 3 — provides stab_n)
  # ============================================================
  cat("\n--- PART 4: STABILIZATION ---\n")

  final_miss <- cmd %>% select(PitcherId, final_raw = avg_miss_raw, final_adj = avg_miss_std)

  stab_df <- bind_rows(lapply(STAB_THRESH, function(n_t) {
    early <- scored %>%
      arrange(PitcherId, Date, Time) %>%
      group_by(PitcherId) %>%
      slice_head(n = n_t) %>%
      summarise(e_raw = mean(Miss_Distance_Ft, na.rm = TRUE),
                e_adj = mean(Miss_Distance_Standardized, na.rm = TRUE),
                .groups = "drop")
    jn <- inner_join(early, final_miss, by = "PitcherId")
    data.frame(
      n_pitches  = n_t,
      r_raw      = round(cor(jn$e_raw, jn$final_raw, use = "complete.obs"), 3),
      r_adj      = round(cor(jn$e_adj, jn$final_adj, use = "complete.obs"), 3),
      n_pitchers = nrow(jn)
    )
  }))

  stab_n <- stab_df %>% filter(r_adj >= 0.70) %>% pull(n_pitches) %>% min()
  if (!is.finite(stab_n)) stab_n <- NA_integer_

  cat(sprintf("  %s — Stabilization (r with final season score):\n", yr))
  print(as.data.frame(stab_df))
  cat(sprintf("  Stabilization point (r_adj >= 0.70): %s pitches\n",
              ifelse(is.na(stab_n), "not reached in tested range", as.character(stab_n))))
  write.csv(stab_df, file.path(out_dir, "stabilization.csv"), row.names = FALSE)

  p4 <- stab_df %>%
    pivot_longer(c(r_raw, r_adj), names_to = "metric", values_to = "r") %>%
    mutate(metric = ifelse(metric == "r_raw", "Command+ Raw", "Command+ Adj")) %>%
    ggplot(aes(x = n_pitches, y = r, color = metric)) +
    geom_line(linewidth = 1) +
    geom_point(size = 2) +
    geom_hline(yintercept = 0.70, linetype = "dashed", color = "gray40") +
    annotate("text", x = max(STAB_THRESH) * 0.7, y = 0.72,
             label = "r = 0.70", size = 3, color = "gray40") +
    scale_color_manual(values = c("Command+ Raw" = "steelblue", "Command+ Adj" = "darkorange")) +
    labs(title = sprintf("%s — Stabilization: Cumulative Score vs Final Season Score", yr),
         x = "Pitches (cumulative)", y = "Correlation with Final Season Score", color = "") +
    ylim(0, 1) +
    theme_minimal()
  if (!is.na(stab_n))
    p4 <- p4 +
      geom_vline(xintercept = stab_n, linetype = "dotted", color = "red") +
      annotate("text", x = stab_n + 15, y = 0.05,
               label = sprintf("N*=%d", stab_n), color = "red", size = 3, hjust = 0)
  ggsave(file.path(out_dir, "10_stabilization.png"), p4, width = 10, height = 5, dpi = 200)

  # ============================================================
  # PART 3: BLOCK RELIABILITY (uses stab_n from Part 4)
  # ============================================================
  cat("\n--- PART 3: BLOCK RELIABILITY ---\n")

  if (is.na(stab_n)) {
    cat("  Stabilization point not reached — skipping block reliability.\n")
  } else {
    cat(sprintf("  Block size: %d pitches (stabilization point)\n", stab_n))

    blocks <- scored %>%
      arrange(PitcherId, Date, Time) %>%
      group_by(PitcherId) %>%
      mutate(pitch_n = row_number(),
             block   = ceiling(pitch_n / stab_n)) %>%
      ungroup() %>%
      group_by(PitcherId, block) %>%
      filter(n() == stab_n) %>%
      summarise(raw_score = mean(Miss_Distance_Ft,           na.rm = TRUE),
                adj_score = mean(Miss_Distance_Standardized, na.rm = TRUE),
                .groups   = "drop")

    pairs <- blocks %>%
      group_by(PitcherId) %>%
      filter(n() >= 2) %>%
      arrange(PitcherId, block) %>%
      mutate(raw_next = lead(raw_score),
             adj_next = lead(adj_score)) %>%
      filter(!is.na(raw_next)) %>%
      ungroup()

    n_pitchers_blk <- n_distinct(pairs$PitcherId)
    n_pairs        <- nrow(pairs)

    r_raw <- wtd_cor(pairs$raw_score, pairs$raw_next, rep(1, n_pairs))
    r_adj <- wtd_cor(pairs$adj_score, pairs$adj_next, rep(1, n_pairs))

    cat(sprintf("  Pitchers with >=2 blocks: %d  |  Total consecutive pairs: %d\n",
                n_pitchers_blk, n_pairs))
    cat(sprintf("  Block-to-block r — Raw: %.3f  |  Adj: %.3f\n", r_raw, r_adj))

    pair_by_pos <- pairs %>%
      group_by(block) %>%
      summarise(r_raw_pos = cor(raw_score, raw_next, use = "complete.obs"),
                r_adj_pos = cor(adj_score, adj_next, use = "complete.obs"),
                n         = n(), .groups = "drop") %>%
      rename(from_block = block)

    cat("  Correlation by block transition (stickiness check):\n")
    print(as.data.frame(pair_by_pos))

    blk_out <- data.frame(
      year       = yr,
      block_size = stab_n,
      metric     = c("Command_Plus_Raw", "Command_Plus_Adj"),
      r_block    = round(c(r_raw, r_adj), 3),
      n_pitchers = n_pitchers_blk,
      n_pairs    = n_pairs
    )
    write.csv(blk_out, file.path(out_dir, "split_half_reliability.csv"), row.names = FALSE)

    p3a <- ggplot(pairs, aes(x = raw_score, y = raw_next)) +
      geom_point(alpha = 0.3, size = 1) +
      geom_smooth(method = "lm", color = "red", se = TRUE) +
      labs(title = sprintf("%s — Block-to-Block Reliability (Raw)", yr),
           subtitle = sprintf("Block = %d pitches  |  r = %.3f  |  n = %d pairs",
                              stab_n, r_raw, n_pairs),
           x = "Block k Avg Miss (ft)", y = "Block k+1 Avg Miss (ft)") +
      theme_minimal()

    p3b <- pair_by_pos %>%
      pivot_longer(c(r_raw_pos, r_adj_pos), names_to = "metric", values_to = "r") %>%
      mutate(metric = ifelse(metric == "r_raw_pos", "Raw", "Adj")) %>%
      ggplot(aes(x = from_block, y = r, color = metric)) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      geom_hline(yintercept = 0.70, linetype = "dashed", color = "gray40") +
      scale_color_manual(values = c("Raw" = "steelblue", "Adj" = "darkorange")) +
      labs(title = sprintf("%s — Block Reliability by Position (Stickiness)", yr),
           subtitle = "Consistent r across positions = metric is truly sticky",
           x = "Block transition (k -> k+1)", y = "r", color = "") +
      ylim(0, 1) +
      theme_minimal()

    ggsave(file.path(out_dir, "09_block_reliability.png"),
           p3a + p3b, width = 14, height = 5, dpi = 200)
  }

  # ============================================================
  # PART 5: EARLY-SEASON PREDICTIVE
  # ============================================================
  cat("\n--- PART 5: EARLY-SEASON PREDICTIVE ---\n")

  if (nrow(cmd_trad) < 10) {
    cat("  Too few pitchers — skipping.\n")
  } else {
    outcome_ref <- cmd_trad %>% select(PitcherId, ERA, FIP, KBB)

    cat("  Loading raw pitch data for early BB%...\n")
    con    <- dbConnect(SQLite(), DB_PATH)
    raw_yr <- dbGetQuery(con, sprintf(
      "SELECT PitcherId, GameID, BatterId, Date, Time, PitchNo, KorBB,
              PitcherTeam, BatterTeam FROM pitches WHERE Date LIKE '%s%%'",
      yr_num))
    dbDisconnect(con)

    raw_yr <- raw_yr %>%
      filter(!is.na(PitcherTeam), !is.na(BatterTeam),
             PitcherTeam != "", BatterTeam != "",
             PitcherTeam != BatterTeam,
             !is.na(PitcherId), PitcherId != "") %>%
      arrange(PitcherId, Date, Time, PitchNo) %>%
      group_by(PitcherId) %>%
      mutate(pitch_seq = row_number()) %>%
      ungroup()

    pred_df <- bind_rows(lapply(STAB_THRESH, function(n_t) {
      early_cmd <- scored %>%
        arrange(PitcherId, Date, Time) %>%
        group_by(PitcherId) %>%
        filter(n() >= n_t) %>%
        slice_head(n = n_t) %>%
        summarise(e_raw = mean(Miss_Distance_Ft,           na.rm = TRUE),
                  e_adj = mean(Miss_Distance_Standardized, na.rm = TRUE),
                  .groups = "drop")

      early_bb <- raw_yr %>%
        filter(pitch_seq <= n_t) %>%
        group_by(PitcherId, GameID, BatterId) %>%
        summarise(had_walk = any(KorBB == "Walk", na.rm = TRUE), .groups = "drop") %>%
        group_by(PitcherId) %>%
        summarise(n_pa         = n(),
                  n_walks      = sum(had_walk),
                  early_bb_pct = n_walks / n_pa,
                  .groups = "drop")

      jn <- inner_join(early_cmd, outcome_ref, by = "PitcherId") %>%
        left_join(early_bb %>% select(PitcherId, early_bb_pct), by = "PitcherId")

      if (nrow(jn) < 5) return(NULL)

      data.frame(
        n_pitches      = n_t,
        n_pitchers     = nrow(jn),
        r_raw_ERA      = round(cor(jn$e_raw,        jn$ERA, use = "complete.obs"), 3),
        r_adj_ERA      = round(cor(jn$e_adj,        jn$ERA, use = "complete.obs"), 3),
        r_earlyBB_ERA  = round(cor(jn$early_bb_pct, jn$ERA, use = "complete.obs"), 3),
        r_raw_FIP      = round(cor(jn$e_raw,        jn$FIP, use = "complete.obs"), 3),
        r_adj_FIP      = round(cor(jn$e_adj,        jn$FIP, use = "complete.obs"), 3),
        r_earlyBB_FIP  = round(cor(jn$early_bb_pct, jn$FIP, use = "complete.obs"), 3),
        r_raw_KBB      = round(cor(jn$e_raw,        jn$KBB, use = "complete.obs"), 3),
        r_adj_KBB      = round(cor(jn$e_adj,        jn$KBB, use = "complete.obs"), 3),
        r_earlyBB_KBB  = round(cor(jn$early_bb_pct, jn$KBB, use = "complete.obs"), 3)
      )
    }))

    cat(sprintf("  %s — Early predictive vs outcomes:\n", yr))
    print(as.data.frame(pred_df))
    write.csv(pred_df, file.path(out_dir, "early_predictive.csv"), row.names = FALSE)

    p5 <- pred_df %>%
      select(n_pitches,
             `Cmd+ Raw`  = r_raw_ERA,
             `Cmd+ Adj`  = r_adj_ERA,
             `Early BB%` = r_earlyBB_ERA) %>%
      pivot_longer(-n_pitches, names_to = "metric", values_to = "r") %>%
      ggplot(aes(x = n_pitches, y = r, color = metric)) +
      geom_line(linewidth = 1) +
      geom_point(size = 2) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      scale_color_manual(values = c("Cmd+ Raw"  = "steelblue",
                                    "Cmd+ Adj"  = "darkorange",
                                    "Early BB%" = "forestgreen")) +
      labs(title = sprintf("%s — Early-Season Command+ vs End-of-Season ERA", yr),
           subtitle = "All predictors use the same early-season pitch window (fair comparison)",
           x = "Pitches Used (early season)", y = "Correlation with Season ERA", color = "") +
      theme_minimal()
    ggsave(file.path(out_dir, "11_early_predictive.png"), p5, width = 10, height = 5, dpi = 200)

    rm(raw_yr)
    gc()
  }

  # ============================================================
  # PART 7: PEP PITCH PROFILES
  # ============================================================
  cat("\n--- PART 7: PEP PITCH PROFILES ---\n")

  prof_yr  <- profiles %>%
    filter(season == yr_num) %>%
    filter(!duplicated(Pitcher_Match))
  cmd_prof <- cmd %>%
    inner_join(prof_yr %>% select(Pitcher_Match, all_of(PROFILE_COLS)),
               by = c("Pitcher" = "Pitcher_Match")) %>%
    inner_join(trad_yr %>% select(Pitcher_Match, BB9),
               by = c("Pitcher" = "Pitcher_Match"))

  avail_cols <- intersect(PROFILE_COLS, names(cmd_prof))

  if (nrow(cmd_prof) < 10 || length(avail_cols) == 0) {
    cat("  Too few pitchers or no profile cols — skipping.\n")
  } else {
    prof_cor <- cor_tbl(cmd_prof,
                        x_vars = c("Command_Plus_Raw", "Command_Plus_Adj", "BB9"),
                        y_vars = avail_cols)
    cat(sprintf("  n = %d pitchers\n", nrow(cmd_prof)))
    print(as.data.frame(prof_cor))
    write.csv(prof_cor, file.path(out_dir, "profile_correlations.csv"), row.names = FALSE)
  }

  rm(scored, aim_dev)
  gc()
  cat(sprintf("\n  Year %s complete. Output: %s\n", yr, out_dir))
}

# ==============================================================================
# PART 6: CROSS-YEAR — SCORE-TO-OUTCOME BANDS
# ==============================================================================
cat("\n", strrep("=", 70), "\n", sep = "")
cat("PART 6: SCORE-TO-OUTCOME BANDS (all years pooled)\n")
cat(strrep("=", 70), "\n", sep = "")

all_cmd <- bind_rows(all_years_cmd)
trad_clean <- trad %>%
  filter(!duplicated(paste(Pitcher_Match, season))) %>%
  select(Pitcher_Match, season, ERA, FIP, BB9, KBB)

pooled <- all_cmd %>%
  inner_join(trad_clean, by = c("Pitcher" = "Pitcher_Match", "season")) %>%
  mutate(
    band_adj = cut(Command_Plus_Adj,
                   breaks = c(-Inf, 90, 100, 110, 120, Inf),
                   labels = c("<90","90-100","100-110","110-120","120+")),
    band_raw = cut(Command_Plus_Raw,
                   breaks = c(-Inf, 90, 100, 110, 120, Inf),
                   labels = c("<90","90-100","100-110","110-120","120+"))
  )

band_adj_summary <- pooled %>%
  group_by(band_adj) %>%
  summarise(n        = n(),
            mean_ERA = round(mean(ERA, na.rm = TRUE), 3),
            mean_FIP = round(mean(FIP, na.rm = TRUE), 3),
            mean_KBB = round(mean(KBB, na.rm = TRUE), 3),
            mean_BB9 = round(mean(BB9, na.rm = TRUE), 3),
            .groups = "drop")

band_raw_summary <- pooled %>%
  group_by(band_raw) %>%
  summarise(n        = n(),
            mean_ERA = round(mean(ERA, na.rm = TRUE), 3),
            mean_FIP = round(mean(FIP, na.rm = TRUE), 3),
            mean_KBB = round(mean(KBB, na.rm = TRUE), 3),
            mean_BB9 = round(mean(BB9, na.rm = TRUE), 3),
            .groups = "drop")

cat("\nCommand+ Adj bands:\n"); print(as.data.frame(band_adj_summary))
cat("\nCommand+ Raw bands:\n"); print(as.data.frame(band_raw_summary))

write.csv(band_adj_summary, file.path(VAL_DIR, "band_adj_outcomes.csv"), row.names = FALSE)
write.csv(band_raw_summary, file.path(VAL_DIR, "band_raw_outcomes.csv"), row.names = FALSE)

p6 <- band_adj_summary %>%
  pivot_longer(c(mean_ERA, mean_FIP, mean_KBB), names_to = "outcome", values_to = "val") %>%
  mutate(outcome = recode(outcome, mean_ERA = "ERA", mean_FIP = "FIP", mean_KBB = "K/BB")) %>%
  ggplot(aes(x = band_adj, y = val, fill = band_adj)) +
  geom_col() +
  facet_wrap(~outcome, scales = "free_y") +
  labs(title = "Score-to-Outcome Consistency by Command+ Adj Band (All Years)",
       x = "Command+ Adj Band", y = "", fill = "Band") +
  theme_minimal() +
  theme(legend.position = "none",
        axis.text.x     = element_text(angle = 30, hjust = 1))
ggsave(file.path(VAL_DIR, "band_outcomes.png"), p6, width = 14, height = 5, dpi = 200)

# ==============================================================================
# SUMMARY TABLES — CROSS-YEAR (Command+ Adj)
# ==============================================================================
cat("\n", strrep("=", 70), "\n", sep = "")
cat("SUMMARY TABLES (Cross-Year)\n")
cat(strrep("=", 70), "\n", sep = "")

suppressPackageStartupMessages(library(gridExtra))
suppressPackageStartupMessages(library(grid))

load_yr_csv <- function(filename) {
  bind_rows(lapply(names(year_meta), function(yr) {
    f <- file.path(VAL_DIR, yr, filename)
    if (file.exists(f)) read.csv(f) %>% mutate(year = as.character(yr)) else NULL
  }))
}

stab_all <- load_yr_csv("stabilization.csv")
blk_all  <- load_yr_csv("split_half_reliability.csv")
desc_all <- load_yr_csv("descriptive_correlations.csv")
pred_all <- load_yr_csv("early_predictive.csv")

save_table <- function(df, filename, title = "") {
  nc <- ncol(df); nr <- nrow(df)
  x_mid <- seq_len(nc) - 0.5

  cells <- bind_rows(
    tibble(x = x_mid, y = 0,            label = names(df),       bold = TRUE),
    bind_rows(lapply(seq_len(nr), function(i)
      tibble(x = x_mid, y = i, label = as.character(unlist(df[i, ])), bold = FALSE)
    ))
  )

  p <- ggplot(cells, aes(x = x, y = y)) +
    geom_text(aes(label = label, fontface = ifelse(bold, "bold", "plain")),
              size = 3.2, vjust = 0.5) +
    annotate("segment", x = 0, xend = nc, y = -0.55, yend = -0.55, linewidth = 0.8) +
    annotate("segment", x = 0, xend = nc, y =  0.55, yend =  0.55, linewidth = 0.4) +
    annotate("segment", x = 0, xend = nc, y = nr + 0.55, yend = nr + 0.55, linewidth = 0.8) +
    scale_y_reverse(limits = c(nr + 0.7, -0.7), expand = c(0, 0)) +
    scale_x_continuous(limits = c(-0.1, nc + 0.1), expand = c(0, 0)) +
    theme_void() +
    theme(plot.background = element_rect(fill = "white", color = NA),
          plot.margin     = margin(4, 10, 4, 10))

  if (nchar(title) > 0)
    p <- p + labs(title = title) +
      theme(plot.title = element_text(size = 10, face = "bold",
                                      hjust = 0, margin = margin(b = 6)))

  ggsave(file.path(VAL_DIR, filename), p,
         width  = max(4, nc * 0.95),
         height = max(1.2, nr * 0.32 + 0.9),
         dpi = 200, bg = "white")
}

# ------------------------------------------------------------------------------
# A: STABILIZATION TABLE
# rows = year, columns = pitch thresholds, values = r_adj
# ------------------------------------------------------------------------------
stab_tbl <- stab_all %>%
  select(year, n_pitches, r_adj) %>%
  mutate(r_adj = round(r_adj, 3)) %>%
  pivot_wider(names_from = n_pitches, values_from = r_adj) %>%
  arrange(year)

save_table(stab_tbl, "summary_a_stabilization_table.png",
           "Stabilization — r(early Command+ Adj, final season score) by Year")
cat("  Saved summary_a_stabilization_table.png\n")

# ------------------------------------------------------------------------------
# B: STICKINESS TABLE
# rows = year, columns = block_size / r_block / n_pitchers / n_pairs
# ------------------------------------------------------------------------------
blk_tbl <- blk_all %>%
  filter(metric == "Command_Plus_Adj") %>%
  select(Year = year, `Block Size` = block_size,
         `r (block-to-block)` = r_block,
         `N Pitchers` = n_pitchers, `N Pairs` = n_pairs) %>%
  arrange(Year)

save_table(blk_tbl, "summary_b_stickiness_table.png",
           "Within-Season Repeatability: Does a Pitcher's Command+ in One 200-Pitch Window Predict the Next?")
cat("  Saved summary_b_stickiness_table.png\n")

# ------------------------------------------------------------------------------
# C: DESCRIPTIVE VALIDITY TABLE
# rows = year, columns = ERA / FIP / KBB  (Command+ Adj only)
# ------------------------------------------------------------------------------
desc_tbl <- desc_all %>%
  filter(metric == "Command_Plus_Adj") %>%
  select(year, outcome, r) %>%
  mutate(r = round(r, 3)) %>%
  pivot_wider(names_from = outcome, values_from = r) %>%
  arrange(year) %>%
  select(Year = year, ERA, FIP, KBB)

save_table(desc_tbl, "summary_c_descriptive_table.png",
           "Descriptive Validity — Command+ Adj vs Same-Year Outcomes")
cat("  Saved summary_c_descriptive_table.png\n")

# ------------------------------------------------------------------------------
# D: PREDICTIVE VALIDITY TABLE
# rows = n_pitches, columns = year, one table per outcome (ERA / FIP / KBB)
# ------------------------------------------------------------------------------
for (outcome_col in c("r_adj_ERA", "r_adj_FIP", "r_adj_KBB")) {
  label <- sub("r_adj_", "", outcome_col)
  pred_tbl <- pred_all %>%
    select(year, n_pitches, val = all_of(outcome_col)) %>%
    mutate(val = round(val, 3)) %>%
    pivot_wider(names_from = year, values_from = val) %>%
    rename(`N Pitches` = n_pitches)
  save_table(pred_tbl,
             sprintf("summary_d_predictive_%s_table.png", label),
             sprintf("Predictive Validity — Command+ Adj vs End-of-Season %s", label))
  cat(sprintf("  Saved summary_d_predictive_%s_table.png\n", label))
}

# ==============================================================================
# PART 8: COMMAND+ ADJ vs FULL-SEASON BB%
# ==============================================================================
cat("\n", strrep("=", 70), "\n", sep = "")
cat("PART 8: COMMAND+ ADJ vs BB%\n")
cat(strrep("=", 70), "\n", sep = "")

bbpct_rows <- bind_rows(lapply(names(year_meta), function(yr) {
  meta   <- year_meta[[yr]]
  yr_num <- as.integer(yr)
  if (!file.exists(meta$cmd)) return(NULL)

  cmd_yr <- readRDS(meta$cmd)

  con    <- dbConnect(SQLite(), DB_PATH)
  raw_yr <- dbGetQuery(con, sprintf(
    "SELECT PitcherId, GameID, BatterId, KorBB, PitcherTeam, BatterTeam
     FROM pitches WHERE Date LIKE '%s%%'", yr_num))
  dbDisconnect(con)

  bb_pct <- raw_yr %>%
    filter(!is.na(PitcherTeam), !is.na(BatterTeam),
           PitcherTeam != "", BatterTeam != "",
           PitcherTeam != BatterTeam,
           !is.na(PitcherId), PitcherId != "") %>%
    group_by(PitcherId, GameID, BatterId) %>%
    summarise(had_walk = any(KorBB == "Walk", na.rm = TRUE), .groups = "drop") %>%
    group_by(PitcherId) %>%
    summarise(BB_pct = sum(had_walk) / n(), .groups = "drop")

  jn <- inner_join(cmd_yr, bb_pct, by = "PitcherId")
  if (nrow(jn) < 5) return(NULL)

  r <- round(cor(jn$Command_Plus_Adj, jn$BB_pct, use = "complete.obs"), 3)
  cat(sprintf("  %s: r(Command_Plus_Adj, BB%%) = %.3f  (n = %d)\n", yr, r, nrow(jn)))
  data.frame(year = yr, metric = "Command_Plus_Adj", outcome = "BB_pct", r = r, n = nrow(jn))
}))

print(as.data.frame(bbpct_rows))
write.csv(bbpct_rows, file.path(VAL_DIR, "bbpct_correlation.csv"), row.names = FALSE)

cat("\n", strrep("=", 70), "\n", sep = "")
cat("MASTER VALIDATION COMPLETE\n")
cat(sprintf("All outputs in: %s\n", VAL_DIR))
cat(strrep("=", 70), "\n", sep = "")
