# ==============================================================================
# COMMAND+ V4 — SCC MODEL SCRIPT
# Run on BU SCC: qsub -pe omp 16 -l h_rt=120:00:00 -l mem_per_core=8G run_command_v4_sge.sh
# ==============================================================================
# CHANGES FROM V3:
#   1. Student-t likelihood (family = student())
#      — residual kurtosis 25-56 confirmed non-Gaussian; fat tails handled
#   2. Cluster x Count RE in mean (1|cluster_x_count)
#      — non-parallel cluster x count interaction observed in V3 residuals
#   3. Empirically-grounded exponential priors on all tau parameters
#      — derived from raw between-group SDs, NOT V3 ADVI posteriors
#   4. nu prior: gamma(5, 0.9) — informed by kurtosis evidence
#
# SAME AS V3:
#   - Meanfield ADVI (fullrank infeasible at ~12k parameters)
#   - No game-level RE (pitcher_x_cluster already captures aim consistency)
# ==============================================================================

.libPaths(c(Sys.getenv("R_LIBS_USER"), .libPaths()))
set.seed(42)

# ==============================================================================
# 0. SCC SETUP
# ==============================================================================
n_cores <- as.integer(Sys.getenv("NSLOTS", "4"))

message("\n")
message("=================================================================")
message("BAYESIAN COMMAND+ MODEL — ITERATION 4 (SCC VERSION)")
message("=================================================================")
message("Job started: ", Sys.time())
message("Running on node: ", Sys.info()["nodename"])
message("Job ID: ", Sys.getenv("JOB_ID", "unknown"))
message("Cores allocated: ", n_cores)
message("=================================================================")
message("\n")

# ==============================================================================
# 1. LIBRARIES
# ==============================================================================
message("Loading libraries...")

if (!require("tidyverse"))  install.packages("tidyverse",  repos = "http://cran.us.r-project.org")
if (!require("brms"))       install.packages("brms",       repos = "http://cran.us.r-project.org")
if (!require("cmdstanr"))   install.packages("cmdstanr",   repos = c("https://mc-stan.org/r-packages/", getOption("repos")))

library(tidyverse)
library(brms)
library(cmdstanr)

options(brms.backend = "cmdstanr")
cmdstanr::check_cmdstan_toolchain(fix = TRUE, quiet = TRUE)

message("Libraries loaded. Using cmdstanr backend.")

# ==============================================================================
# 2. LOAD FULL DATA
# ==============================================================================
data_path <- "~/coastal_carolina/data/data_2024_clustered.rds"

if (!file.exists(data_path)) {
  stop("ERROR: File not found — ", data_path)
}

message("Loading full dataset from: ", data_path)
data_2024 <- readRDS(data_path)
message("Loaded ", nrow(data_2024), " total rows.")

# ==============================================================================
# 3. LOAD V3 POSTERIORS FOR INFORMED FIXED-EFFECT PRIORS
# ==============================================================================
v3_priors_path <- "~/coastal_carolina/output/v3_posterior_estimates.csv"

get_v3_est <- function(pcsv, mdl, param, dp = "mu") {
  row <- pcsv[pcsv$model == mdl & pcsv$class == "b" &
              pcsv$parameter == param & pcsv$dpar == dp, ]
  if (nrow(row) == 0) return(list(mean = 0, sd = 0.2))
  list(mean = row$estimate[1], sd = max(row$est_error[1] * 2, 0.05))
}

if (file.exists(v3_priors_path)) {
  message("Loading V3 posteriors for fixed-effect priors...")
  pcsv <- read.csv(v3_priors_path)
  h_batter  <- get_v3_est(pcsv, "height", "BatterSideRight")
  s_batter  <- get_v3_est(pcsv, "side",   "BatterSideRight")
  h_sig_int <- get_v3_est(pcsv, "height", "Intercept", dp = "sigma")
  s_sig_int <- get_v3_est(pcsv, "side",   "Intercept", dp = "sigma")
  message("V3 fixed-effect priors loaded.")
} else {
  message("v3_posterior_estimates.csv not found — using generic fixed-effect priors.")
  h_batter  <- list(mean = 0,   sd = 0.2)
  s_batter  <- list(mean = 0,   sd = 0.2)
  h_sig_int <- list(mean = 0,   sd = 0.3)
  s_sig_int <- list(mean = 0,   sd = 0.3)
}

# ==============================================================================
# 4. PREPROCESSING
# ==============================================================================
message("Preprocessing data...")

model_data <- data_2024 %>%
  mutate(
    PlateLocHeight = as.numeric(PlateLocHeight),
    PlateLocSide   = as.numeric(PlateLocSide),
    Balls          = as.numeric(Balls),
    Strikes        = as.numeric(Strikes),
    Count          = paste0(Balls, "-", Strikes)
  ) %>%
  mutate(
    Count         = factor(Count),
    BatterSide    = factor(BatterSide),
    pitch_cluster = factor(pitch_cluster),
    PitcherId     = factor(PitcherId)
  ) %>%
  filter(
    !is.na(PlateLocHeight), !is.na(PlateLocSide),
    !is.na(pitch_cluster),  !is.na(BatterSide),
    !is.na(PitcherId),      !is.na(GameID),
    BatterSide %in% c("Left", "Right"),
    !is.na(Count)
  ) %>%
  select(GameID, PitcherId, Pitcher, PitcherTeam, Date, Time,
         pitch_cluster, Count, BatterSide,
         PlateLocHeight, PlateLocSide)

message("After preprocessing: ", nrow(model_data), " rows.")
message("Unique pitchers: ", n_distinct(model_data$PitcherId))
message("Unique pitch clusters: ", n_distinct(model_data$pitch_cluster))

# ==============================================================================
# 5. PRUNING
# ==============================================================================
message("Pruning rare categories...")

cluster_counts  <- model_data %>% count(pitch_cluster)
common_clusters <- cluster_counts %>% filter(n >= 500) %>% pull(pitch_cluster)

count_counts  <- model_data %>% count(Count)
common_counts <- count_counts %>% filter(n >= 200) %>% pull(Count)

pitcher_counts  <- model_data %>% count(PitcherId)
common_pitchers <- pitcher_counts %>% filter(n >= 700) %>% pull(PitcherId)

model_data_pruned <- model_data %>%
  filter(
    pitch_cluster %in% common_clusters,
    Count         %in% common_counts,
    PitcherId     %in% common_pitchers
  )

# Prune pitcher-cluster combos with < 20 pitches
pitcher_cluster_counts <- model_data_pruned %>%
  count(PitcherId, pitch_cluster)
valid_pitcher_clusters <- pitcher_cluster_counts %>%
  filter(n >= 20) %>%
  mutate(key = paste0(PitcherId, ":", pitch_cluster))

model_data_pruned <- model_data_pruned %>%
  mutate(pc_key = paste0(PitcherId, ":", pitch_cluster)) %>%
  filter(pc_key %in% valid_pitcher_clusters$key) %>%
  select(-pc_key)

model_data_pruned <- model_data_pruned %>%
  mutate(
    pitch_cluster = droplevels(pitch_cluster),
    Count         = droplevels(Count),
    BatterSide    = droplevels(BatterSide),
    PitcherId     = droplevels(PitcherId)
  )

message("--- Pruning Summary ---")
message("Pitch clusters: ", n_distinct(model_data$pitch_cluster), " -> ", n_distinct(model_data_pruned$pitch_cluster))
message("Counts: ", n_distinct(model_data$Count), " -> ", n_distinct(model_data_pruned$Count))
message("Pitchers: ", n_distinct(model_data$PitcherId), " -> ", n_distinct(model_data_pruned$PitcherId))
message("Total rows: ", nrow(model_data), " -> ", nrow(model_data_pruned))

# ==============================================================================
# 6. SAMPLING AND CAPPING
# ==============================================================================
message("Applying sampling and caps...")

set.seed(42)
model_data_pruned <- model_data_pruned %>%
  group_by(PitcherId, pitch_cluster, Count) %>%
  slice_sample(n = 100, replace = FALSE) %>%
  ungroup() %>%
  slice_sample(prop = 0.5)

message("After cap + 50% sampling: ", nrow(model_data_pruned))
message("Final unique pitchers: ", n_distinct(model_data_pruned$PitcherId))

model_data_pruned <- model_data_pruned %>%
  mutate(
    pitch_cluster = droplevels(pitch_cluster),
    Count         = droplevels(Count),
    BatterSide    = droplevels(BatterSide),
    PitcherId     = droplevels(PitcherId)
  )

# ==============================================================================
# 7. CREATE INTERACTION COLUMNS
# ==============================================================================
message("Creating interaction factors...")

model_data_pruned <- model_data_pruned %>%
  mutate(
    pitcher_x_cluster = interaction(PitcherId,     pitch_cluster, drop = TRUE, sep = ":"),
    cluster_x_batter  = interaction(pitch_cluster, BatterSide,    drop = TRUE, sep = ":"),
    cluster_x_count   = interaction(pitch_cluster, Count,         drop = TRUE, sep = ":")
  )

message("pitcher_x_cluster levels: ", n_distinct(model_data_pruned$pitcher_x_cluster))
message("cluster_x_batter levels:  ", n_distinct(model_data_pruned$cluster_x_batter))
message("cluster_x_count levels:   ", n_distinct(model_data_pruned$cluster_x_count))

# ==============================================================================
# 8. STANDARDIZE RESPONSE VARIABLES
# ==============================================================================
message("Standardizing response variables...")

height_mean <- mean(model_data_pruned$PlateLocHeight)
height_sd   <- sd(model_data_pruned$PlateLocHeight)
side_mean   <- mean(model_data_pruned$PlateLocSide)
side_sd     <- sd(model_data_pruned$PlateLocSide)

model_data_pruned <- model_data_pruned %>%
  mutate(
    PlateLocHeight_z = (PlateLocHeight - height_mean) / height_sd,
    PlateLocSide_z   = (PlateLocSide   - side_mean)   / side_sd
  )

message("Height: mean = ", round(height_mean, 3), ", sd = ", round(height_sd, 3))
message("Side:   mean = ", round(side_mean,   3), ", sd = ", round(side_sd,   3))

# ==============================================================================
# 9. DEFINE PRIORS
# ==============================================================================
# Tau rates derived from empirical between-group SDs (x1.5 buffer):
#   cluster_x_batter:  h=0.393 (rate=2.54)  s=0.528 (rate=1.89)
#   Count:             h=0.102 (rate=9.80)  s=0.093 (rate=10.75)
#   pitcher_x_cluster: h=0.413 (rate=2.42)  s=0.423 (rate=2.37)
#   cluster_x_count:   rate=10  (similar scale to count main effect)

priors_height <- c(
  prior(normal(0, 0.2),    class = Intercept),
  prior(normal(0, 0.5),    class = b),
  prior(normal(0, 0.3),    class = b,          dpar = sigma),
  prior(normal(0, 0.3),    class = Intercept,   dpar = sigma),
  prior(exponential(2.54), class = sd,          group = cluster_x_batter),
  prior(exponential(9.80), class = sd,          group = Count),
  prior(exponential(2.42), class = sd,          group = pitcher_x_cluster),
  prior(exponential(10.0), class = sd,          group = cluster_x_count),
  prior(gamma(5, 0.9),     class = nu)
)

priors_side <- c(
  prior(normal(0, 0.2),    class = Intercept),
  prior(normal(0, 0.5),    class = b),
  prior(normal(0, 0.3),    class = b,          dpar = sigma),
  prior(normal(0, 0.3),    class = Intercept,   dpar = sigma),
  prior(exponential(1.89), class = sd,          group = cluster_x_batter),
  prior(exponential(10.75),class = sd,          group = Count),
  prior(exponential(2.37), class = sd,          group = pitcher_x_cluster),
  prior(exponential(10.0), class = sd,          group = cluster_x_count),
  prior(gamma(5, 0.9),     class = nu)
)

# ==============================================================================
# 10. MODEL SPECIFICATION
# ==============================================================================
# V4 changes vs V3:
#   gaussian() -> student()
#   meanfield  -> meanfield (unchanged — fullrank infeasible at 12k+ params)
#   + (1|cluster_x_count)  in mean structure

formula_height <- bf(
  PlateLocHeight_z ~ 1 + BatterSide +
    (1 | cluster_x_batter)  +
    (1 | Count)              +
    (1 | pitcher_x_cluster) +
    (1 | cluster_x_count),
  sigma ~ pitch_cluster + Count
)

formula_side <- bf(
  PlateLocSide_z ~ 1 + BatterSide +
    (1 | cluster_x_batter)  +
    (1 | Count)              +
    (1 | pitcher_x_cluster) +
    (1 | cluster_x_count),
  sigma ~ pitch_cluster + Count
)

# ==============================================================================
# 11. FIT MODELS — MEANFIELD ADVI
# ==============================================================================
message("Using ", n_cores, " cores.")

message("\n", paste(rep("=", 70), collapse = ""))
message("FITTING HEIGHT MODEL (Iteration 4)")
message("Started: ", Sys.time())
message(paste(rep("=", 70), collapse = ""))

start_time_height <- Sys.time()

model_height <- brm(
  formula  = formula_height,
  data     = model_data_pruned,
  family   = student(),
  prior    = priors_height,
  algorithm = "meanfield",
  seed     = 42,
  file     = "~/coastal_carolina/output/model_height_v4"
)

elapsed_height <- difftime(Sys.time(), start_time_height, units = "hours")
message("Height model completed in ", round(elapsed_height, 2), " hours.")

message("\n", paste(rep("=", 70), collapse = ""))
message("FITTING SIDE MODEL (Iteration 4)")
message("Started: ", Sys.time())
message(paste(rep("=", 70), collapse = ""))

start_time_side <- Sys.time()

model_side <- brm(
  formula  = formula_side,
  data     = model_data_pruned,
  family   = student(),
  prior    = priors_side,
  algorithm = "meanfield",
  seed     = 42,
  file     = "~/coastal_carolina/output/model_side_v4"
)

elapsed_side <- difftime(Sys.time(), start_time_side, units = "hours")
message("Side model completed in ", round(elapsed_side, 2), " hours.")

# ==============================================================================
# 12. DIAGNOSTICS
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("MODEL DIAGNOSTICS")
message(paste(rep("=", 70), collapse = ""))

message("\n--- HEIGHT MODEL SUMMARY ---")
tryCatch(print(summary(model_height)), error = function(e) message("Summary failed: ", e$message))

message("\n--- SIDE MODEL SUMMARY ---")
tryCatch(print(summary(model_side)), error = function(e) message("Summary failed: ", e$message))

# ==============================================================================
# 13. SAVE MODELS AND INTERMEDIATE OBJECTS
# ==============================================================================
message("\nSaving models and data...")

saveRDS(model_height,        "~/coastal_carolina/output/model_height_v4.rds")
saveRDS(model_side,          "~/coastal_carolina/output/model_side_v4.rds")
saveRDS(model_data_pruned,   "~/coastal_carolina/output/model_data_pruned_v4.rds")
saveRDS(model_data,          "~/coastal_carolina/output/model_data_full_v4.rds")

scaling_params <- list(
  height_mean     = height_mean,
  height_sd       = height_sd,
  side_mean       = side_mean,
  side_sd         = side_sd,
  common_clusters = common_clusters,
  common_counts   = common_counts,
  common_pitchers = common_pitchers
)
saveRDS(scaling_params, "~/coastal_carolina/output/scaling_params_v4.rds")
message("All models and data saved.")

# ==============================================================================
# 14. EXTRACT COEFFICIENTS
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("EXTRACTING MODEL COEFFICIENTS")
message(paste(rep("=", 70), collapse = ""))

extract_ranef <- function(model, group, term = "Intercept") {
  re <- ranef(model)[[group]]
  if (is.null(re)) return(setNames(numeric(0), character(0)))
  vals <- re[, , term][, "Estimate"]
  names(vals) <- rownames(re[, , term])
  vals
}

# Height model
fixef_height              <- fixef(model_height)[, "Estimate"]
cluster_batter_eff_height <- extract_ranef(model_height, "cluster_x_batter")
count_eff_height          <- extract_ranef(model_height, "Count")
pitcher_cluster_eff_height<- extract_ranef(model_height, "pitcher_x_cluster")
cluster_count_eff_height  <- extract_ranef(model_height, "cluster_x_count")
sigma_fixef_height        <- fixef(model_height, dpar = "sigma")[, "Estimate"]

# Side model
fixef_side              <- fixef(model_side)[, "Estimate"]
cluster_batter_eff_side <- extract_ranef(model_side, "cluster_x_batter")
count_eff_side          <- extract_ranef(model_side, "Count")
pitcher_cluster_eff_side<- extract_ranef(model_side, "pitcher_x_cluster")
cluster_count_eff_side  <- extract_ranef(model_side, "cluster_x_count")
sigma_fixef_side        <- fixef(model_side, dpar = "sigma")[, "Estimate"]

message("Coefficients extracted.")

# ==============================================================================
# 15. BUILD SIGMA LOOKUP TABLE
# ==============================================================================
message("Building sigma lookup tables...")

cluster_levels <- levels(model_data_pruned$pitch_cluster)
count_levels   <- levels(model_data_pruned$Count)

message("sigma_fixef_height names (first 10): ",
        paste(names(sigma_fixef_height)[1:min(10, length(sigma_fixef_height))], collapse = ", "))

# brms sanitizes factor levels for Stan identifiers — e.g. "0-1" becomes "0M1".
# Use explicit for-loops with unname() to avoid named-scalar propagation issues,
# and try both raw and sanitized count key variants.
make_sigma_lookup <- function(sigma_fixef, cluster_levels, count_levels, scale_sd) {
  # fixef(model, dpar="sigma") returns all coefficients with sigma ones prefixed "sigma_"
  # Strip the prefix so names match what we construct below
  sigma_only <- sigma_fixef[grepl("^sigma_", names(sigma_fixef))]
  names(sigma_only) <- sub("^sigma_", "", names(sigma_only))
  sigma_fixef <- sigma_only

  intercept <- unname(sigma_fixef["Intercept"])
  if (is.na(intercept)) {
    warning("Intercept not found in sigma_fixef. Names: ",
            paste(names(sigma_fixef)[1:min(5, length(sigma_fixef))], collapse = ", "))
    intercept <- 0
  }

  cluster_eff <- setNames(numeric(length(cluster_levels)), cluster_levels)
  for (cl in cluster_levels) {
    key <- paste0("pitch_cluster", cl)
    if (key %in% names(sigma_fixef)) cluster_eff[cl] <- unname(sigma_fixef[key])
  }

  count_eff <- setNames(numeric(length(count_levels)), count_levels)
  for (ct in count_levels) {
    key_raw <- paste0("Count", ct)
    key_san <- paste0("Count", gsub("[^a-zA-Z0-9]", "M", ct))
    if      (key_raw %in% names(sigma_fixef)) count_eff[ct] <- unname(sigma_fixef[key_raw])
    else if (key_san %in% names(sigma_fixef)) count_eff[ct] <- unname(sigma_fixef[key_san])
  }

  expand.grid(pitch_cluster = cluster_levels, Count = count_levels,
              stringsAsFactors = FALSE) %>%
    mutate(
      log_sigma = intercept + cluster_eff[pitch_cluster] + count_eff[Count],
      sigma     = exp(log_sigma) * scale_sd
    )
}

sigma_h_tbl <- make_sigma_lookup(sigma_fixef_height, cluster_levels, count_levels, height_sd)
sigma_s_tbl <- make_sigma_lookup(sigma_fixef_side,   cluster_levels, count_levels, side_sd)

sigma_join <- sigma_h_tbl %>%
  select(pitch_cluster, Count, sigma_height = sigma) %>%
  left_join(sigma_s_tbl %>% select(pitch_cluster, Count, sigma_side = sigma),
            by = c("pitch_cluster", "Count"))

message("Sigma lookup built: ", nrow(sigma_join), " cluster x count combos")
message("Sigma height range: [", round(min(sigma_join$sigma_height), 3), ", ",
        round(max(sigma_join$sigma_height), 3), "]")
message("Sigma side range:   [", round(min(sigma_join$sigma_side), 3), ", ",
        round(max(sigma_join$sigma_side), 3), "]")

# ==============================================================================
# 16. GENERATE PREDICTIONS — SCORE ALL 2024 PITCHES
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("GENERATING PREDICTIONS")
message("Started: ", Sys.time())
message(paste(rep("=", 70), collapse = ""))

score_data <- model_data %>%
  filter(
    pitch_cluster %in% common_clusters,
    Count         %in% common_counts,
    PitcherId     %in% common_pitchers
  ) %>%
  mutate(
    pitch_cluster = factor(pitch_cluster, levels = levels(model_data_pruned$pitch_cluster)),
    Count         = factor(Count,         levels = levels(model_data_pruned$Count)),
    BatterSide    = factor(BatterSide,    levels = levels(model_data_pruned$BatterSide)),
    PitcherId     = factor(PitcherId,     levels = levels(model_data_pruned$PitcherId))
  ) %>%
  filter(!is.na(pitch_cluster), !is.na(Count), !is.na(PitcherId))

score_data <- score_data %>%
  mutate(
    cluster_batter_key  = paste0(pitch_cluster, ":", BatterSide),
    pitcher_cluster_key = paste0(PitcherId, ":", pitch_cluster),
    cluster_count_key   = paste0(pitch_cluster, ":", Count)
  )

# Require cluster_x_batter and pitcher_x_cluster (core aim point estimates)
score_data <- score_data %>%
  filter(
    cluster_batter_key  %in% names(cluster_batter_eff_height),
    pitcher_cluster_key %in% names(pitcher_cluster_eff_height)
  )

message("Scoring ", nrow(score_data), " pitches...")

safe_lookup <- function(key, table) {
  result <- table[key]
  result[is.na(result)] <- 0
  result
}

score_data <- score_data %>%
  mutate(
    pred_height_z =
      fixef_height["Intercept"] +
      fixef_height["BatterSideRight"] * (BatterSide == "Right") +
      safe_lookup(cluster_batter_key,  cluster_batter_eff_height) +
      safe_lookup(as.character(Count), count_eff_height) +
      safe_lookup(pitcher_cluster_key, pitcher_cluster_eff_height) +
      safe_lookup(cluster_count_key,   cluster_count_eff_height),

    pred_side_z =
      fixef_side["Intercept"] +
      fixef_side["BatterSideRight"] * (BatterSide == "Right") +
      safe_lookup(cluster_batter_key,  cluster_batter_eff_side) +
      safe_lookup(as.character(Count), count_eff_side) +
      safe_lookup(pitcher_cluster_key, pitcher_cluster_eff_side) +
      safe_lookup(cluster_count_key,   cluster_count_eff_side),

    Aim_Height = pred_height_z * height_sd + height_mean,
    Aim_Side   = pred_side_z   * side_sd   + side_mean,

    Miss_Distance_Ft = sqrt(
      (PlateLocSide   - Aim_Side)^2 +
      (PlateLocHeight - Aim_Height)^2
    )
  )

score_data <- score_data %>%
  left_join(sigma_join, by = c("pitch_cluster", "Count")) %>%
  mutate(
    Miss_Height_Z           = (PlateLocHeight - Aim_Height) / sigma_height,
    Miss_Side_Z             = (PlateLocSide   - Aim_Side)   / sigma_side,
    Miss_Distance_Standardized = sqrt(Miss_Height_Z^2 + Miss_Side_Z^2)
  ) %>%
  select(-pred_height_z, -pred_side_z,
         -cluster_batter_key, -pitcher_cluster_key, -cluster_count_key)

message("Predictions complete.")

# ==============================================================================
# 17. SUMMARY STATISTICS
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("SCORE SUMMARY")
message(paste(rep("=", 70), collapse = ""))

message("\n--- Raw Miss Distance (feet) ---")
message("Mean:   ", round(mean(score_data$Miss_Distance_Ft, na.rm = TRUE), 4))
message("Median: ", round(median(score_data$Miss_Distance_Ft, na.rm = TRUE), 4))
message("SD:     ", round(sd(score_data$Miss_Distance_Ft, na.rm = TRUE), 4))

message("\n--- Standardized Miss Distance ---")
message("Mean:   ", round(mean(score_data$Miss_Distance_Standardized, na.rm = TRUE), 4))
message("Median: ", round(median(score_data$Miss_Distance_Standardized, na.rm = TRUE), 4))
message("SD:     ", round(sd(score_data$Miss_Distance_Standardized, na.rm = TRUE), 4))

message("\n--- Coverage ---")
message("Total pitches scored:    ", nrow(score_data))
message("Pitches not scoreable:   ", nrow(model_data) - nrow(score_data))

message("\n--- Aim Point Sanity Check ---")
message("Aim_Height range: [", round(min(score_data$Aim_Height, na.rm = TRUE), 3),
        ", ", round(max(score_data$Aim_Height, na.rm = TRUE), 3), "]")
message("Aim_Side range:   [", round(min(score_data$Aim_Side, na.rm = TRUE), 3),
        ", ", round(max(score_data$Aim_Side, na.rm = TRUE), 3), "]")

message("\n--- Sigma by Cluster (avg over counts) ---")
sigma_summary <- sigma_join %>%
  group_by(pitch_cluster) %>%
  summarise(avg_sigma_h = mean(sigma_height), avg_sigma_s = mean(sigma_side), .groups = "drop") %>%
  arrange(avg_sigma_h)
print(as.data.frame(sigma_summary))

# ==============================================================================
# 18. SAVE SCORED DATA
# ==============================================================================
saveRDS(score_data, "~/coastal_carolina/output/data_2024_scored_v4.rds")
message("Scored data saved.")

# ==============================================================================
# 19. COMMAND+ LEADERBOARD
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("GENERATING COMMAND+ LEADERBOARD")
message(paste(rep("=", 70), collapse = ""))

pitcher_info <- data_2024 %>%
  select(PitcherId, Pitcher, PitcherTeam) %>%
  distinct() %>%
  group_by(PitcherId) %>%
  slice(1) %>%
  ungroup()

command_plus <- score_data %>%
  group_by(PitcherId) %>%
  summarise(
    avg_miss_raw  = mean(Miss_Distance_Ft,           na.rm = TRUE),
    median_miss_raw = median(Miss_Distance_Ft,       na.rm = TRUE),
    sd_miss_raw   = sd(Miss_Distance_Ft,             na.rm = TRUE),
    avg_miss_std  = mean(Miss_Distance_Standardized, na.rm = TRUE),
    median_miss_std = median(Miss_Distance_Standardized, na.rm = TRUE),
    sd_miss_std   = sd(Miss_Distance_Standardized,   na.rm = TRUE),
    n_pitches     = n(),
    .groups = "drop"
  ) %>%
  mutate(
    Command_Plus_Raw = 100 - (avg_miss_raw - mean(avg_miss_raw)) / sd(avg_miss_raw) * 10,
    Command_Plus_Adj = 100 - (avg_miss_std - mean(avg_miss_std)) / sd(avg_miss_std) * 10
  ) %>%
  left_join(pitcher_info, by = "PitcherId") %>%
  select(PitcherId, Pitcher, PitcherTeam,
         avg_miss_raw, avg_miss_std,
         sd_miss_raw, sd_miss_std,
         n_pitches, Command_Plus_Raw, Command_Plus_Adj) %>%
  arrange(desc(Command_Plus_Adj))

min_pitches <- 300
command_plus_filtered <- command_plus %>% filter(n_pitches >= min_pitches)

message("Qualifying pitchers (>=", min_pitches, " pitches): ", nrow(command_plus_filtered))
message("\nTop 20:")
print(as.data.frame(head(command_plus_filtered, 20)))
message("\nBottom 10:")
print(as.data.frame(tail(command_plus_filtered, 10)))

saveRDS(command_plus,          "~/coastal_carolina/output/command_plus_all_v4.rds")
saveRDS(command_plus_filtered, "~/coastal_carolina/output/command_plus_filtered_v4.rds")
write.csv(command_plus_filtered, "~/coastal_carolina/output/command_plus_leaderboard_v4.csv",
          row.names = FALSE)
message("Leaderboards saved.")

# ==============================================================================
# 20. STABILITY ANALYSIS
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("STABILITY ANALYSIS")
message(paste(rep("=", 70), collapse = ""))

stability_data <- score_data %>%
  group_by(PitcherId) %>%
  mutate(
    pitch_num = row_number(),
    half = ifelse(pitch_num <= n() / 2, "first", "second")
  ) %>%
  ungroup()

command_by_half <- stability_data %>%
  group_by(PitcherId, half) %>%
  summarise(avg_miss = mean(Miss_Distance_Standardized, na.rm = TRUE),
            n_pitches = n(), .groups = "drop") %>%
  pivot_wider(id_cols = PitcherId, names_from = half,
              values_from = c(avg_miss, n_pitches)) %>%
  filter(!is.na(avg_miss_first), !is.na(avg_miss_second))

calc_stability <- function(data, min_half) {
  filtered <- data %>%
    filter(n_pitches_first >= min_half, n_pitches_second >= min_half)
  if (nrow(filtered) < 10)
    return(data.frame(min_pitches = min_half * 2, correlation = NA,
                      n_pitchers = nrow(filtered)))
  data.frame(
    min_pitches = min_half * 2,
    correlation = cor(filtered$avg_miss_first, filtered$avg_miss_second,
                      use = "complete.obs"),
    n_pitchers  = nrow(filtered)
  )
}

thresholds <- c(25, 50, 75, 100, 150, 200, 250, 300, 400, 500, 750, 1000)
stability_results <- bind_rows(lapply(thresholds / 2, calc_stability, data = command_by_half))

message("\nSplit-Half Reliability (Standardized Miss Distance):")
for (i in seq_len(nrow(stability_results))) {
  message(sprintf("Min pitches: %4d | r = %s | N = %4d",
                  stability_results$min_pitches[i],
                  ifelse(is.na(stability_results$correlation[i]), " NA ",
                         sprintf("%.3f", stability_results$correlation[i])),
                  stability_results$n_pitchers[i]))
}

library(ggplot2)
stability_plot <- ggplot(stability_results %>% filter(!is.na(correlation)),
                         aes(x = min_pitches, y = correlation)) +
  geom_line(linewidth = 1.2, color = "steelblue") +
  geom_point(aes(size = n_pitchers), color = "steelblue") +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "red") +
  geom_hline(yintercept = 0.7, linetype = "dashed", color = "darkgreen") +
  scale_size_continuous(name = "N Pitchers", range = c(2, 8)) +
  labs(title = "Command+ V4 Stability Analysis",
       subtitle = "Split-half reliability — Student-t, Meanfield ADVI, Cluster x Count",
       x = "Minimum Total Pitches", y = "Split-Half Correlation (r)") +
  theme_minimal() + ylim(0, 1)

ggsave("~/coastal_carolina/output/command_plus_stability_v4.png",
       stability_plot, width = 10, height = 6, dpi = 300)
message("Stability plot saved.")

# ==============================================================================
# 21. VARIANCE DECOMPOSITION
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("VARIANCE DECOMPOSITION")
message(paste(rep("=", 70), collapse = ""))

message("\n--- Height Model Variance Components ---")
print(VarCorr(model_height))
message("\n--- Side Model Variance Components ---")
print(VarCorr(model_side))

# ==============================================================================
# 22. FINAL SUMMARY
# ==============================================================================
total_elapsed <- difftime(Sys.time(), start_time_height, units = "hours")

message("\n", paste(rep("=", 70), collapse = ""))
message("ITERATION 4 COMPLETE")
message(paste(rep("=", 70), collapse = ""))
message("\nKey changes from V3:")
message("  1. Student-t likelihood (family = student())")
message("  2. (1|cluster_x_count) — pitch type x count interaction in mean structure")
message("  3. Empirically-grounded tau priors from raw between-group SDs")
message("  4. nu ~ gamma(5, 0.9) — informed by kurtosis evidence")
message("  (Meanfield ADVI retained — fullrank infeasible at 12k+ parameters)")
message("\nOutput files saved to ~/coastal_carolina/output/:")
message("  - model_height_v4.rds / model_side_v4.rds")
message("  - data_2024_scored_v4.rds")
message("  - command_plus_leaderboard_v4.csv")
message("  - command_plus_stability_v4.png")
message("  - scaling_params_v4.rds")
message("\nTotal runtime: ", round(total_elapsed, 2), " hours")
message("Job completed: ", Sys.time())
message(paste(rep("=", 70), collapse = ""))
