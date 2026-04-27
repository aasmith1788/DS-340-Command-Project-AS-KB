# ==============================================================================
# PRIOR PREDICTIVE CHECK — V4 PREPARATION
# ==============================================================================
# Fixes applied vs previous version:
#   1. Simulation structure: group effects drawn at group level (not per pitch)
#   2. Tau values derived from raw empirical data (not V3 ADVI posteriors)
#   3. Architectural decisions for V4 documented and enforced here
#   4. Plots displayed in RStudio viewer after saving
# ==============================================================================

pkgs <- c("tidyverse", "ggplot2", "patchwork")
for (pkg in pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE))
    install.packages(pkg, repos = "https://cloud.r-project.org")
}
library(tidyverse)
library(ggplot2)
library(patchwork)

set.seed(42)
N_PITCHES <- 50000

RESULTS_DIR    <- "C:/Users/aasmi/Costal Carolina/Iteration 3 results"
SCALING_PARAMS <- file.path(RESULTS_DIR, "scaling_params_v3.rds")
SCORED_DATA    <- file.path(RESULTS_DIR, "data_2024_scored_v3.rds")
PRIORS_CSV     <- file.path(RESULTS_DIR, "v3_posterior_estimates.csv")
OUT_DIR        <- file.path(RESULTS_DIR, "diagnostics")
dir.create(OUT_DIR, showWarnings = FALSE)

# ==============================================================================
# SECTION 0: V4 ARCHITECTURAL DECISIONS
# These are locked in here so there's a single source of truth before the
# model script is written. Change these, re-source, see impact on priors.
# ==============================================================================

# DECISION 1: Estimation method
# "meanfield"  = fast, but over-shrinks RE variance (V3's problem)
# "fullrank"   = slower, better variance estimation, still ADVI
# "mcmc"       = correct, very slow on SCC — use only if fullrank still over-shrinks
V4_ESTIMATION <- "fullrank"

# DECISION 2: Game-level random effect
# Within-game serial correlation was r=0.45 — strong violation of independence.
# Adding (1|PitcherId:GameID) absorbs game-to-game mechanical variation.
# Cost: more parameters, longer runtime.
V4_GAME_RE <- TRUE

# DECISION 3: Cluster x Count interaction in mean structure
# Roadmap flagged this; interaction plot (09_interaction_cluster_x_count.png)
# shows whether lines are non-parallel. Include if they are.
# (1|pitcher_x_cluster) already in model; this adds (1|cluster_x_count)
V4_CLUSTER_COUNT_INTERACTION <- TRUE

message("=== V4 ARCHITECTURAL DECISIONS ===")
message("Estimation:              ", V4_ESTIMATION)
message("Game-level random effect:", V4_GAME_RE)
message("Cluster x Count RE:      ", V4_CLUSTER_COUNT_INTERACTION)
message("===================================\n")

# ==============================================================================
# SECTION 1: LOAD DATA + COMPUTE EMPIRICAL TAU TARGETS
# All tau values derived from raw pitch location data — not V3 ADVI posteriors.
# ADVI under-estimates RE variance; using its posteriors would encode the
# over-shrinkage problem into V4's priors.
# ==============================================================================
sc <- readRDS(SCALING_PARAMS)
height_mean <- sc$height_mean;  height_sd <- sc$height_sd
side_mean   <- sc$side_mean;    side_sd   <- sc$side_sd

message("Loading scored data to compute empirical tau targets...")
scored <- readRDS(SCORED_DATA)

# --- Group sizes (used in simulation) ---
N_CLUSTER_BATTER  <- n_distinct(paste0(scored$pitch_cluster, ":", scored$BatterSide))
N_COUNT           <- n_distinct(scored$Count)
N_PITCHER_CLUSTER <- scored %>%
  count(PitcherId, pitch_cluster) %>%
  filter(n >= 20) %>%
  nrow()

message(sprintf("Group sizes — cluster_x_batter: %d | Count: %d | pitcher_x_cluster: %d",
                N_CLUSTER_BATTER, N_COUNT, N_PITCHER_CLUSTER))

# --- Empirical tau: cluster x batter ---
# SD of raw group means on standardized scale = how much aim points truly vary
raw_cxb <- scored %>%
  group_by(pitch_cluster, BatterSide) %>%
  summarise(mean_h = mean(PlateLocHeight, na.rm = TRUE),
            mean_s = mean(PlateLocSide,   na.rm = TRUE),
            .groups = "drop")

emp_tau_cluster_h <- sd(raw_cxb$mean_h) / height_sd
emp_tau_cluster_s <- sd(raw_cxb$mean_s) / side_sd

# --- Empirical tau: Count ---
raw_count <- scored %>%
  group_by(Count) %>%
  summarise(mean_h = mean(PlateLocHeight, na.rm = TRUE),
            mean_s = mean(PlateLocSide,   na.rm = TRUE),
            .groups = "drop")

emp_tau_count_h <- sd(raw_count$mean_h) / height_sd
emp_tau_count_s <- sd(raw_count$mean_s) / side_sd

# --- Empirical tau: pitcher x cluster ---
# Deviation of each pitcher's cluster mean from the overall cluster mean.
# This captures real pitcher-to-pitcher targeting differences per pitch type.
cluster_grand_means <- scored %>%
  group_by(pitch_cluster) %>%
  summarise(grand_mean_h = mean(PlateLocHeight, na.rm = TRUE),
            grand_mean_s = mean(PlateLocSide,   na.rm = TRUE),
            .groups = "drop")

pitcher_cluster_devs <- scored %>%
  group_by(PitcherId, pitch_cluster) %>%
  summarise(mean_h = mean(PlateLocHeight, na.rm = TRUE),
            mean_s = mean(PlateLocSide,   na.rm = TRUE),
            n      = n(),
            .groups = "drop") %>%
  filter(n >= 20) %>%
  left_join(cluster_grand_means, by = "pitch_cluster") %>%
  mutate(dev_h = mean_h - grand_mean_h,
         dev_s = mean_s - grand_mean_s)

emp_tau_pitcher_h <- sd(pitcher_cluster_devs$dev_h) / height_sd
emp_tau_pitcher_s <- sd(pitcher_cluster_devs$dev_s) / side_sd

message(sprintf("Empirical tau (standardized scale):"))
message(sprintf("  cluster_x_batter:  h=%.3f  s=%.3f", emp_tau_cluster_h, emp_tau_cluster_s))
message(sprintf("  Count:             h=%.3f  s=%.3f", emp_tau_count_h,   emp_tau_count_s))
message(sprintf("  pitcher_x_cluster: h=%.3f  s=%.3f", emp_tau_pitcher_h, emp_tau_pitcher_s))

# --- Plausible range and empirical benchmarks ---
SZ_HEIGHT_LO <- 1.5;  SZ_HEIGHT_HI <- 3.5
SZ_SIDE_LO   <- -0.83; SZ_SIDE_HI  <- 0.83

PLAUS_H_LO <- quantile(scored$PlateLocHeight, 0.005, na.rm = TRUE)
PLAUS_H_HI <- quantile(scored$PlateLocHeight, 0.995, na.rm = TRUE)
PLAUS_S_LO <- quantile(scored$PlateLocSide,   0.005, na.rm = TRUE)
PLAUS_S_HI <- quantile(scored$PlateLocSide,   0.995, na.rm = TRUE)

emp_raw_h_mean <- mean(scored$PlateLocHeight, na.rm = TRUE)
emp_raw_s_mean <- mean(scored$PlateLocSide,   na.rm = TRUE)

rm(scored)

# ==============================================================================
# SECTION 2: PRIOR DEFINITIONS
# Fixed effects: from V3 posteriors if available, else hardcoded
# Tau values: ALWAYS from empirical data (overrides V3 posteriors)
# ==============================================================================
if (file.exists(PRIORS_CSV)) {
  message("v3_posterior_estimates.csv found — using V3 posteriors for FIXED effects only")
  pcsv <- read.csv(PRIORS_CSV)

  get_est <- function(mdl, cls, param, dp = "mu") {
    row <- pcsv[pcsv$model == mdl & pcsv$class == cls &
                pcsv$parameter == param & pcsv$dpar == dp, ]
    if (nrow(row) == 0) return(list(mean = 0, sd = 0.3))
    list(mean = row$estimate[1], sd = max(row$est_error[1] * 2, 0.05))
  }

  h_batter  <- get_est("height", "b", "BatterSideRight")
  s_batter  <- get_est("side",   "b", "BatterSideRight")
  h_sig_int <- get_est("height", "b", "Intercept", dp = "sigma")
  s_sig_int <- get_est("side",   "b", "Intercept", dp = "sigma")

  prior_batter_h    <- h_batter
  prior_batter_s    <- s_batter
  prior_logsigma_h  <- h_sig_int
  prior_logsigma_s  <- s_sig_int
} else {
  message("No v3_posterior_estimates.csv — using hardcoded fixed effect priors")
  prior_batter_h   <- list(mean = 0,   sd = 0.15)
  prior_batter_s   <- list(mean = 0,   sd = 0.15)
  prior_logsigma_h <- list(mean = 0,   sd = 0.3)
  prior_logsigma_s <- list(mean = 0,   sd = 0.3)
}

# Intercept always 0 on standardized scale (grand mean of z-scored data = 0)
prior_intercept_h <- list(mean = 0, sd = 0.2)
prior_intercept_s <- list(mean = 0, sd = 0.2)

# Tau values: empirically grounded, NOT from ADVI posteriors
# Add small buffer above empirical estimate to allow model to learn
tau_cluster_h  <- emp_tau_cluster_h  * 1.5   # buffer: ADVI will shrink, give room
tau_cluster_s  <- emp_tau_cluster_s  * 1.5
tau_count_h    <- emp_tau_count_h    * 1.5
tau_count_s    <- emp_tau_count_s    * 1.5
tau_pitcher_h  <- emp_tau_pitcher_h  * 1.5
tau_pitcher_s  <- emp_tau_pitcher_s  * 1.5

message(sprintf("\nFinal tau priors (empirical x 1.5 buffer):"))
message(sprintf("  cluster_x_batter:  h=%.3f  s=%.3f", tau_cluster_h, tau_cluster_s))
message(sprintf("  Count:             h=%.3f  s=%.3f", tau_count_h,   tau_count_s))
message(sprintf("  pitcher_x_cluster: h=%.3f  s=%.3f", tau_pitcher_h, tau_pitcher_s))

# nu prior: gamma(5, 0.9) — mean ~5.6, informed by kurtosis evidence (nu ~4-6)
nu_draws <- rgamma(N_PITCHES, shape = 5, rate = 0.9)

# ==============================================================================
# SECTION 3: SIMULATION — CORRECT HIERARCHICAL STRUCTURE
# tau drawn once per grouping factor
# Group effects drawn once per group (J draws, not N draws)
# Each pitch assigned to a random group and gets that group's effect
# This correctly reflects the shared structure within groups
# ==============================================================================
message("\nSimulating ", N_PITCHES, " pitches from corrected hierarchical priors...")

# Draw tau from Exponential prior (one draw per grouping factor per model)
tau_cxb_h_draw <- rexp(1, rate = 1 / tau_cluster_h)
tau_cnt_h_draw <- rexp(1, rate = 1 / tau_count_h)
tau_pc_h_draw  <- rexp(1, rate = 1 / tau_pitcher_h)

tau_cxb_s_draw <- rexp(1, rate = 1 / tau_cluster_s)
tau_cnt_s_draw <- rexp(1, rate = 1 / tau_count_s)
tau_pc_s_draw  <- rexp(1, rate = 1 / tau_pitcher_s)

# Draw J group effects — one per group, shared across all pitches in that group
u_cxb_h  <- rnorm(N_CLUSTER_BATTER,  0, tau_cxb_h_draw)
u_cnt_h  <- rnorm(N_COUNT,           0, tau_cnt_h_draw)
u_pc_h   <- rnorm(N_PITCHER_CLUSTER, 0, tau_pc_h_draw)

u_cxb_s  <- rnorm(N_CLUSTER_BATTER,  0, tau_cxb_s_draw)
u_cnt_s  <- rnorm(N_COUNT,           0, tau_cnt_s_draw)
u_pc_s   <- rnorm(N_PITCHER_CLUSTER, 0, tau_pc_s_draw)

# Simulate pitches — assign each to random groups, look up group effects
sim <- tibble(
  pitch_id     = 1:N_PITCHES,
  batter_right = rbinom(N_PITCHES, 1, 0.5),
  cxb_idx      = sample(seq_len(N_CLUSTER_BATTER),  N_PITCHES, replace = TRUE),
  cnt_idx      = sample(seq_len(N_COUNT),            N_PITCHES, replace = TRUE),
  pc_idx       = sample(seq_len(N_PITCHER_CLUSTER),  N_PITCHES, replace = TRUE),
  intercept_h  = rnorm(N_PITCHES, prior_intercept_h$mean, prior_intercept_h$sd),
  intercept_s  = rnorm(N_PITCHES, prior_intercept_s$mean, prior_intercept_s$sd),
  beta_batter_h = rnorm(N_PITCHES, prior_batter_h$mean, prior_batter_h$sd),
  beta_batter_s = rnorm(N_PITCHES, prior_batter_s$mean, prior_batter_s$sd),
  log_sigma_h  = rnorm(N_PITCHES, prior_logsigma_h$mean, prior_logsigma_h$sd),
  log_sigma_s  = rnorm(N_PITCHES, prior_logsigma_s$mean, prior_logsigma_s$sd),
  nu           = nu_draws
) %>%
  mutate(
    # Look up group effects by index (correct: pitches in same group share an effect)
    u_cluster_h = u_cxb_h[cxb_idx],
    u_count_h   = u_cnt_h[cnt_idx],
    u_pitcher_h = u_pc_h[pc_idx],
    u_cluster_s = u_cxb_s[cxb_idx],
    u_count_s   = u_cnt_s[cnt_idx],
    u_pitcher_s = u_pc_s[pc_idx],

    aim_h_z = intercept_h + beta_batter_h * batter_right +
               u_cluster_h + u_count_h + u_pitcher_h,
    aim_s_z = intercept_s + beta_batter_s * batter_right +
               u_cluster_s + u_count_s + u_pitcher_s,

    sigma_h = exp(log_sigma_h),
    sigma_s = exp(log_sigma_s),
    resid_h = rt(N_PITCHES, df = nu) * sigma_h,
    resid_s = rt(N_PITCHES, df = nu) * sigma_s,

    obs_h_z = aim_h_z + resid_h,
    obs_s_z = aim_s_z + resid_s,

    aim_height = aim_h_z * height_sd + height_mean,
    aim_side   = aim_s_z * side_sd   + side_mean,
    obs_height = obs_h_z * height_sd + height_mean,
    obs_side   = obs_s_z * side_sd   + side_mean
  )

# ==============================================================================
# SECTION 4: PLOTS — saved and displayed in RStudio viewer
# ==============================================================================

# Plot 1: Aim point distributions
p_aim_h <- ggplot(sim, aes(x = aim_height)) +
  geom_histogram(aes(y = after_stat(density)), bins = 80, fill = "steelblue", alpha = 0.8) +
  geom_vline(xintercept = c(SZ_HEIGHT_LO, SZ_HEIGHT_HI),
             color = "red", linetype = "dashed", linewidth = 1) +
  geom_vline(xintercept = c(PLAUS_H_LO, PLAUS_H_HI),
             color = "orange", linetype = "dotted", linewidth = 0.8) +
  labs(title = "Prior Predictive — Aim Point Heights",
       subtitle = "Red = strike zone | Orange = observed 0.5-99.5 pct range",
       x = "Aim Height (feet)", y = "Density") +
  theme_minimal()

p_aim_s <- ggplot(sim, aes(x = aim_side)) +
  geom_histogram(aes(y = after_stat(density)), bins = 80, fill = "darkorange", alpha = 0.8) +
  geom_vline(xintercept = c(SZ_SIDE_LO, SZ_SIDE_HI),
             color = "red", linetype = "dashed", linewidth = 1) +
  geom_vline(xintercept = c(PLAUS_S_LO, PLAUS_S_HI),
             color = "orange", linetype = "dotted", linewidth = 0.8) +
  labs(title = "Prior Predictive — Aim Point Sides",
       subtitle = "Red = plate width | Orange = observed range",
       x = "Aim Side (feet)", y = "Density") +
  theme_minimal()

plot1 <- p_aim_h + p_aim_s
ggsave(file.path(OUT_DIR, "ppc_aim_points.png"), plot1, width = 14, height = 5, dpi = 200)
print(plot1)

# Plot 2: Observed pitch locations (aim + Student-t error)
p_obs_h <- ggplot(sim, aes(x = obs_height)) +
  geom_histogram(aes(y = after_stat(density)), bins = 80, fill = "steelblue", alpha = 0.8) +
  geom_vline(xintercept = c(SZ_HEIGHT_LO, SZ_HEIGHT_HI),
             color = "red", linetype = "dashed", linewidth = 1) +
  coord_cartesian(xlim = c(-1, 6)) +
  labs(title = "Prior Predictive — Observed Heights (aim + Student-t error)",
       subtitle = "Should look like real pitch location data",
       x = "Observed Height (feet)", y = "Density") +
  theme_minimal()

p_obs_s <- ggplot(sim, aes(x = obs_side)) +
  geom_histogram(aes(y = after_stat(density)), bins = 80, fill = "darkorange", alpha = 0.8) +
  geom_vline(xintercept = c(SZ_SIDE_LO, SZ_SIDE_HI),
             color = "red", linetype = "dashed", linewidth = 1) +
  coord_cartesian(xlim = c(-4, 4)) +
  labs(title = "Prior Predictive — Observed Sides",
       x = "Observed Side (feet)", y = "Density") +
  theme_minimal()

plot2 <- p_obs_h + p_obs_s
ggsave(file.path(OUT_DIR, "ppc_observed_locations.png"), plot2, width = 14, height = 5, dpi = 200)
print(plot2)

# Plot 3: 2D scatter — does it look like a real pitch chart?
p_2d <- ggplot(slice_sample(sim, n = 3000), aes(x = aim_side, y = aim_height)) +
  geom_point(alpha = 0.2, size = 0.7, color = "steelblue") +
  annotate("rect", xmin = SZ_SIDE_LO, xmax = SZ_SIDE_HI,
           ymin = SZ_HEIGHT_LO, ymax = SZ_HEIGHT_HI,
           fill = NA, color = "red", linewidth = 1) +
  coord_cartesian(xlim = c(-2.5, 2.5), ylim = c(0, 5)) +
  labs(title = "Prior Predictive — 2D Aim Point Scatter",
       subtitle = "Red box = strike zone. Should cluster around/near zone, not uniformly spread.",
       x = "Side (feet)", y = "Height (feet)") +
  theme_minimal()

ggsave(file.path(OUT_DIR, "ppc_2d_aimpoints.png"), p_2d, width = 7, height = 8, dpi = 200)
print(p_2d)

# Plot 4: nu distribution
p_nu <- ggplot(data.frame(nu = nu_draws[nu_draws < 40]), aes(x = nu)) +
  geom_histogram(bins = 60, fill = "purple", alpha = 0.7) +
  geom_vline(xintercept = c(4, 5, 10, 30),
             linetype = "dashed", color = c("red","orange","blue","gray"),
             linewidth = 0.8) +
  annotate("text", x = 4,  y = Inf, label = "ν=4\nextreme tails",
           vjust = 2, hjust = -0.1, size = 3, color = "red") +
  annotate("text", x = 30, y = Inf, label = "ν=30\n≈Gaussian",
           vjust = 2, hjust = -0.1, size = 3, color = "gray40") +
  labs(title = "Prior on ν — Student-t degrees of freedom",
       subtitle = "gamma(5, 0.9): mean=5.6, informed by kurtosis evidence (kurtosis 25-56 → ν≈4-5)",
       x = "ν", y = "Count") +
  theme_minimal()

ggsave(file.path(OUT_DIR, "ppc_nu_prior.png"), p_nu, width = 10, height = 5, dpi = 200)
print(p_nu)

# ==============================================================================
# SECTION 5: SANITY CHECKS
# ==============================================================================
pct_aim_in_sz    <- mean(sim$aim_height >= SZ_HEIGHT_LO & sim$aim_height <= SZ_HEIGHT_HI)
pct_aim_in_plaus <- mean(sim$aim_height >= PLAUS_H_LO   & sim$aim_height <= PLAUS_H_HI)
pct_obs_in_plaus <- mean(sim$obs_height >= PLAUS_H_LO   & sim$obs_height <= PLAUS_H_HI, na.rm = TRUE)

message("\n", paste(rep("=", 65), collapse = ""))
message("PRIOR PREDICTIVE SANITY CHECKS")
message(paste(rep("=", 65), collapse = ""))
message(sprintf("Aim height mean:           %.3f ft  (raw data: %.3f ft)",
                mean(sim$aim_height), emp_raw_h_mean))
message(sprintf("Aim height SD:             %.3f ft  (empirical tau_cluster x 1.5: %.3f ft standardized)",
                sd(sim$aim_height), tau_cluster_h))
message(sprintf("Aim side mean:             %.3f ft  (raw data: %.3f ft)",
                mean(sim$aim_side), emp_raw_s_mean))
message(sprintf("Aim in strike zone:        %.1f%%", pct_aim_in_sz * 100))
message(sprintf("Aim in plausible range:    %.1f%%  (want >98%%)", pct_aim_in_plaus * 100))
message(sprintf("Observed in plausible:     %.1f%%  (want >90%%)", pct_obs_in_plaus * 100))
message(sprintf("nu mean: %.2f  |  nu<4: %.1f%% of draws",
                mean(nu_draws), mean(nu_draws < 4) * 100))

message("\n--- EMPIRICAL TAU TARGETS (standardized) ---")
message(sprintf("  cluster_x_batter:  %.3f (prior: %.3f)", emp_tau_cluster_h, tau_cluster_h))
message(sprintf("  Count:             %.3f (prior: %.3f)", emp_tau_count_h,   tau_count_h))
message(sprintf("  pitcher_x_cluster: %.3f (prior: %.3f)", emp_tau_pitcher_h, tau_pitcher_h))

message("\n--- V4 DECISIONS LOCKED IN ---")
message(sprintf("  Estimation:              %s", V4_ESTIMATION))
message(sprintf("  Game-level RE:           %s", V4_GAME_RE))
message(sprintf("  Cluster x Count RE:      %s", V4_CLUSTER_COUNT_INTERACTION))
message("\nAll plots saved + displayed. Ready to write V4 model script.")
