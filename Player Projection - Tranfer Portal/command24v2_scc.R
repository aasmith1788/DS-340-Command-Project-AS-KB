# ==============================================================================
# BAYESIAN AIM POINT MODEL - ITERATION 2 (SCC VERSION)
# ==============================================================================
# CHANGES FROM V1:
#   1. FULL DATASET (no subsampling)
#   2. HETEROSCEDASTICITY: sigma ~ pitch_cluster (pitch-type-specific variance)
#   3. PITCHER RANDOM EFFECT: (1 | PitcherId) for pitcher-specific aim points
#   4. REMOVED: PitcherThrows fixed effect (now captured by pitcher RE)
#   5. CLUSTER OPTIMIZED: cmdstanr backend, parallel chains
#
# INTERPRETATION SHIFT:
#   - V1 measured deviation from POPULATION-AVERAGE aim points
#   - V2 measures deviation from PITCHER-SPECIFIC aim points
#   - Miss distances are now context-adjusted (can standardize by pitch-type sigma)
#
# SCC MODIFICATIONS:
#   - Uses SLURM environment variables for core detection
#   - All paths use ~/coastal_carolina/ directory structure
#   - Progress messages for log file monitoring
# ==============================================================================

set.seed(42)

# ==============================================================================
# 0. SCC SETUP
# ==============================================================================
# Get number of cores from SGE environment (BU SCC uses SGE, not SLURM)
n_cores <- as.integer(Sys.getenv("NSLOTS", "4"))

message("\n")
message("=================================================================")
message("BAYESIAN COMMAND+ MODEL - ITERATION 2 (SCC VERSION)")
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

if (!require("tidyverse")) install.packages("tidyverse", repos='http://cran.us.r-project.org')
if (!require("brms")) install.packages("brms", repos='http://cran.us.r-project.org')
if (!require("cmdstanr")) install.packages("cmdstanr", repos = c("https://mc-stan.org/r-packages/", getOption("repos")))

library(tidyverse)
library(brms)
library(cmdstanr)

# Use cmdstanr backend for cluster performance
options(brms.backend = "cmdstanr")

# Check cmdstanr is working
cmdstanr::check_cmdstan_toolchain(fix = TRUE, quiet = TRUE)

message("Libraries loaded. Using cmdstanr backend.")

# ==============================================================================
# 2. LOAD FULL DATA
# ==============================================================================
# SCC path - make sure you upload your data here!
data_path <- "~/coastal_carolina/data/data_2024_clustered.rds"

if(!file.exists(data_path)) {
  stop("ERROR: File not found. Please check the path: ", data_path)
}

message("Loading full dataset from: ", data_path)
data_2024 <- readRDS(data_path)
message("Loaded ", nrow(data_2024), " total rows.")

# ==============================================================================
# 3. PREPROCESSING
# ==============================================================================
message("Preprocessing data...")

model_data <- data_2024 %>%
  mutate(
    PlateLocHeight = as.numeric(PlateLocHeight),
    PlateLocSide = as.numeric(PlateLocSide),
    Balls = as.numeric(Balls),
    Strikes = as.numeric(Strikes),
    Count = paste0(Balls, "-", Strikes)
  ) %>%
  # Calculate times through order
  group_by(GameID, PitcherId, BatterId) %>%
  arrange(GameID, PitcherId, Date, Time) %>%
  mutate(is_first_pitch_of_pa = row_number() == 1) %>%
  ungroup() %>%
  group_by(GameID, PitcherId) %>%
  arrange(GameID, PitcherId, Date, Time) %>%
  mutate(
    BattersFaced = cumsum(is_first_pitch_of_pa),
    TimesThrough = ceiling(BattersFaced / 9)
  ) %>%
  ungroup() %>%
  # Convert to factors
  mutate(
    TimesThrough = factor(pmin(TimesThrough, 3)),
    Count = factor(Count),
    BatterSide = factor(BatterSide),
    pitch_cluster = factor(pitch_cluster),
    PitcherId = factor(PitcherId)  # CRITICAL: Pitcher as factor for RE
  ) %>%
  # Filter valid observations
  filter(
    !is.na(PlateLocHeight), !is.na(PlateLocSide), 
    !is.na(pitch_cluster), !is.na(BatterSide), 
    !is.na(PitcherId),
    BatterSide %in% c("Left", "Right"),
    !is.na(Count), !is.na(TimesThrough)
  ) %>%
  select(GameID, PitcherId, Pitcher, PitcherTeam, Date, Time, 
         pitch_cluster, Count, BatterSide, TimesThrough, 
         PlateLocHeight, PlateLocSide)

message("After preprocessing: ", nrow(model_data), " rows.")
message("Unique pitchers: ", n_distinct(model_data$PitcherId))
message("Unique pitch clusters: ", n_distinct(model_data$pitch_cluster))

# ==============================================================================
# 4. PRUNING (Less Aggressive with Full Data)
# ==============================================================================
message("Pruning rare categories...")

# Prune pitch clusters with < 500 observations (more data = higher threshold ok)
cluster_counts <- model_data %>% count(pitch_cluster)
common_clusters <- cluster_counts %>% filter(n >= 500) %>% pull(pitch_cluster)

# Prune counts with < 200 observations
count_counts <- model_data %>% count(Count)
common_counts <- count_counts %>% filter(n >= 200) %>% pull(Count)

# Prune pitchers with < 50 pitches (need enough for RE estimation)
pitcher_counts <- model_data %>% count(PitcherId)
common_pitchers <- pitcher_counts %>% filter(n >= 50) %>% pull(PitcherId)

model_data_pruned <- model_data %>%
  filter(
    pitch_cluster %in% common_clusters,
    Count %in% common_counts,
    PitcherId %in% common_pitchers
  )

# Drop unused factor levels (CRITICAL for brms)
model_data_pruned <- model_data_pruned %>%
  mutate(
    pitch_cluster = droplevels(pitch_cluster),
    Count = droplevels(Count),
    TimesThrough = droplevels(TimesThrough),
    BatterSide = droplevels(BatterSide),
    PitcherId = droplevels(PitcherId)
  )

message("--- Pruning Summary ---")
message("Pitch clusters: ", n_distinct(model_data$pitch_cluster), " -> ", n_distinct(model_data_pruned$pitch_cluster))
message("Counts: ", n_distinct(model_data$Count), " -> ", n_distinct(model_data_pruned$Count))
message("Pitchers: ", n_distinct(model_data$PitcherId), " -> ", n_distinct(model_data_pruned$PitcherId))
message("Total rows: ", nrow(model_data), " -> ", nrow(model_data_pruned))

# ==============================================================================
# 5. STANDARDIZE CONTINUOUS VARIABLES
# ==============================================================================
message("Standardizing response variables...")

height_mean <- mean(model_data_pruned$PlateLocHeight)
height_sd <- sd(model_data_pruned$PlateLocHeight)
side_mean <- mean(model_data_pruned$PlateLocSide)
side_sd <- sd(model_data_pruned$PlateLocSide)

model_data_pruned <- model_data_pruned %>%
  mutate(
    PlateLocHeight_z = (PlateLocHeight - height_mean) / height_sd,
    PlateLocSide_z = (PlateLocSide - side_mean) / side_sd
  )

message("Height: mean = ", round(height_mean, 3), ", sd = ", round(height_sd, 3))
message("Side: mean = ", round(side_mean, 3), ", sd = ", round(side_sd, 3))

# ==============================================================================
# 6. DEFINE PRIORS
# ==============================================================================
# Priors for the heteroscedastic model
# Main model: standard weakly informative
# Sigma submodel: pitch-cluster-specific log(sigma)

priors_height <- c(
  # Main model priors
  prior(normal(0, 1), class = Intercept),
  prior(normal(0, 0.5), class = b),
  prior(exponential(2), class = sd),
  
  # Sigma submodel priors (on log scale)
  # Intercept: log(sigma) ~ 0 means sigma ~ 1, appropriate for standardized data
  prior(normal(0, 0.5), class = Intercept, dpar = sigma),
  # Deviations by pitch cluster: how much each cluster differs from baseline
  prior(normal(0, 0.5), class = b, dpar = sigma)
)

priors_side <- c(
  prior(normal(0, 1), class = Intercept),
  prior(normal(0, 0.5), class = b),
  prior(exponential(2), class = sd),
  prior(normal(0, 0.5), class = Intercept, dpar = sigma),
  prior(normal(0, 0.5), class = b, dpar = sigma)
)

# ==============================================================================
# 7. MODEL SPECIFICATION
# ==============================================================================
# Key changes from V1:
#   - bf() wrapper for distributional regression
#   - sigma ~ pitch_cluster (heteroscedasticity)
#   - (1 | PitcherId) added (pitcher-specific aim points)
#   - PitcherThrows removed (captured by pitcher RE)

formula_height <- bf(
  # Mean model: aim point
  PlateLocHeight_z ~ 1 + BatterSide + 
    (1 | pitch_cluster) + 
    (1 | Count) + 
    (1 | TimesThrough) +
    (1 | PitcherId),
  # Variance model: pitch-type-specific execution variance
  sigma ~ pitch_cluster
)

formula_side <- bf(
  PlateLocSide_z ~ 1 + BatterSide + 
    (1 | pitch_cluster) + 
    (1 | Count) + 
    (1 | TimesThrough) +
    (1 | PitcherId),
  sigma ~ pitch_cluster
)

# ==============================================================================
# 8. FIT MODELS (CLUSTER SETTINGS)
# ==============================================================================
message("Using ", n_cores, " cores for parallel chains.")

message("\n", paste(rep("=", 70), collapse = ""))
message("FITTING HEIGHT MODEL (Iteration 2)")
message("This may take several hours with full data...")
message("Model fitting started: ", Sys.time())
message(paste(rep("=", 70), collapse = ""))

start_time_height <- Sys.time()

model_height <- brm(
  formula = formula_height,
  data = model_data_pruned, 
  family = gaussian(),
  prior = priors_height,
  chains = 4,
  cores = n_cores,  # Use SLURM cores
  iter = 4000,
  warmup = 2000,
  thin = 2,
  seed = 42,
  init = 0,
  refresh = 100,
  control = list(
    adapt_delta = 0.95,
    max_treedepth = 12
  ),
  file = "~/coastal_carolina/output/model_height_v2"
)

elapsed_height <- difftime(Sys.time(), start_time_height, units = "hours")
message("Height model completed in ", round(elapsed_height, 2), " hours.")
message("Finished at: ", Sys.time())

message("\n", paste(rep("=", 70), collapse = ""))
message("FITTING SIDE MODEL (Iteration 2)")
message("Model fitting started: ", Sys.time())
message(paste(rep("=", 70), collapse = ""))

start_time_side <- Sys.time()

model_side <- brm(
  formula = formula_side,
  data = model_data_pruned, 
  family = gaussian(),
  prior = priors_side,
  chains = 4,
  cores = n_cores,  # Use SLURM cores
  iter = 4000,
  warmup = 2000,
  thin = 2,
  seed = 42,
  init = 0,
  refresh = 100,
  control = list(
    adapt_delta = 0.95,
    max_treedepth = 12
  ),
  file = "~/coastal_carolina/output/model_side_v2"
)

elapsed_side <- difftime(Sys.time(), start_time_side, units = "hours")
message("Side model completed in ", round(elapsed_side, 2), " hours.")
message("Finished at: ", Sys.time())

# ==============================================================================
# 9. DIAGNOSTICS
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("MODEL DIAGNOSTICS")
message(paste(rep("=", 70), collapse = ""))

# Function to extract diagnostics
run_diagnostics <- function(model, name) {
  message("\n--- ", name, " ---")
  
  # Divergent transitions
  np <- nuts_params(model)
  divergent <- sum(np$Value[np$Parameter == "divergent__"])
  message("Divergent transitions: ", divergent)
  
  # Rhat
  rhat_vals <- rhat(model)
  max_rhat <- max(rhat_vals, na.rm = TRUE)
  message("Max Rhat: ", round(max_rhat, 4), ifelse(max_rhat > 1.01, " [WARNING]", " [OK]"))
  
  # ESS
  neff <- neff_ratio(model)
  min_ess <- min(neff * 4000, na.rm = TRUE)
  message("Min Bulk ESS: ", round(min_ess, 0), ifelse(min_ess < 400, " [WARNING]", " [OK]"))
  
  return(list(divergent = divergent, max_rhat = max_rhat, min_ess = min_ess))
}

diag_height <- run_diagnostics(model_height, "HEIGHT MODEL")
diag_side <- run_diagnostics(model_side, "SIDE MODEL")

# Print model summaries
message("\n--- HEIGHT MODEL SUMMARY ---")
print(summary(model_height))

message("\n--- SIDE MODEL SUMMARY ---")
print(summary(model_side))

# ==============================================================================
# 10. SAVE MODELS AND INTERMEDIATE OBJECTS
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("SAVING MODELS")
message(paste(rep("=", 70), collapse = ""))

saveRDS(model_height, "~/coastal_carolina/output/model_height_v2.rds")
message("Height model saved!")

saveRDS(model_side, "~/coastal_carolina/output/model_side_v2.rds")
message("Side model saved!")

saveRDS(model_data_pruned, "~/coastal_carolina/output/model_data_pruned_v2.rds")
message("Pruned training data saved!")

saveRDS(model_data, "~/coastal_carolina/output/model_data_full_v2.rds")
message("Full model data saved!")

scaling_params <- list(
  height_mean = height_mean,
  height_sd = height_sd,
  side_mean = side_mean,
  side_sd = side_sd,
  common_clusters = common_clusters,
  common_counts = common_counts,
  common_pitchers = common_pitchers
)
saveRDS(scaling_params, "~/coastal_carolina/output/scaling_params_v2.rds")
message("Scaling parameters saved!")

message("All models and data saved!")

# ==============================================================================
# 11. EXTRACT COEFFICIENTS FOR PREDICTION
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("EXTRACTING MODEL COEFFICIENTS")
message(paste(rep("=", 70), collapse = ""))

# --- HEIGHT MODEL ---
fixef_height <- fixef(model_height)[, "Estimate"]
ranef_height <- ranef(model_height)

# Random effects for mean model
cluster_eff_height <- ranef_height$pitch_cluster[, , "Intercept"][, "Estimate"]
names(cluster_eff_height) <- rownames(ranef_height$pitch_cluster[, , "Intercept"])

count_eff_height <- ranef_height$Count[, , "Intercept"][, "Estimate"]
names(count_eff_height) <- rownames(ranef_height$Count[, , "Intercept"])

times_eff_height <- ranef_height$TimesThrough[, , "Intercept"][, "Estimate"]
names(times_eff_height) <- rownames(ranef_height$TimesThrough[, , "Intercept"])

pitcher_eff_height <- ranef_height$PitcherId[, , "Intercept"][, "Estimate"]
names(pitcher_eff_height) <- rownames(ranef_height$PitcherId[, , "Intercept"])

# Sigma coefficients (for standardized miss distance)
# sigma ~ pitch_cluster means log(sigma) = intercept + beta * cluster
# We need to extract these to compute cluster-specific sigma
sigma_fixef_height <- fixef(model_height, dpar = "sigma")[, "Estimate"]

# --- SIDE MODEL ---
fixef_side <- fixef(model_side)[, "Estimate"]
ranef_side <- ranef(model_side)

cluster_eff_side <- ranef_side$pitch_cluster[, , "Intercept"][, "Estimate"]
names(cluster_eff_side) <- rownames(ranef_side$pitch_cluster[, , "Intercept"])

count_eff_side <- ranef_side$Count[, , "Intercept"][, "Estimate"]
names(count_eff_side) <- rownames(ranef_side$Count[, , "Intercept"])

times_eff_side <- ranef_side$TimesThrough[, , "Intercept"][, "Estimate"]
names(times_eff_side) <- rownames(ranef_side$TimesThrough[, , "Intercept"])

pitcher_eff_side <- ranef_side$PitcherId[, , "Intercept"][, "Estimate"]
names(pitcher_eff_side) <- rownames(ranef_side$PitcherId[, , "Intercept"])

sigma_fixef_side <- fixef(model_side, dpar = "sigma")[, "Estimate"]

message("Coefficients extracted successfully.")

# ==============================================================================
# 12. GENERATE PREDICTIONS
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("GENERATING PREDICTIONS")
message("Started: ", Sys.time())
message(paste(rep("=", 70), collapse = ""))

# Filter to scoreable data (must have all RE levels present)
score_data <- model_data %>%
  filter(
    pitch_cluster %in% common_clusters,
    Count %in% common_counts,
    PitcherId %in% common_pitchers
  ) %>%
  mutate(
    pitch_cluster = factor(pitch_cluster, levels = levels(model_data_pruned$pitch_cluster)),
    Count = factor(Count, levels = levels(model_data_pruned$Count)),
    TimesThrough = factor(TimesThrough, levels = levels(model_data_pruned$TimesThrough)),
    BatterSide = factor(BatterSide, levels = levels(model_data_pruned$BatterSide)),
    PitcherId = factor(PitcherId, levels = levels(model_data_pruned$PitcherId))
  ) %>%
  filter(
    !is.na(pitch_cluster),
    !is.na(Count),
    !is.na(TimesThrough),
    !is.na(PitcherId)
  )

message("Scoring ", nrow(score_data), " pitches...")

# Build design matrix for sigma (to get cluster-specific sigma)
# For sigma ~ pitch_cluster, brms uses treatment coding by default
# Reference level gets intercept only, others get intercept + coefficient
cluster_levels <- levels(model_data_pruned$pitch_cluster)
ref_cluster <- cluster_levels[1]

# Function to compute log(sigma) for each cluster
compute_log_sigma <- function(cluster, sigma_fixef, cluster_levels) {
  ref_cluster <- cluster_levels[1]
  log_sigma <- sigma_fixef["Intercept"]
  
  if (as.character(cluster) != ref_cluster) {
    coef_name <- paste0("pitch_cluster", cluster)
    if (coef_name %in% names(sigma_fixef)) {
      log_sigma <- log_sigma + sigma_fixef[coef_name]
    }
  }
  return(log_sigma)
}

# Vectorized prediction
start_time <- Sys.time()

score_data <- score_data %>%
  mutate(
    # --- HEIGHT PREDICTIONS (z-scale) ---
    pred_height_z = 
      fixef_height["Intercept"] +
      fixef_height["BatterSideRight"] * (BatterSide == "Right") +
      cluster_eff_height[as.character(pitch_cluster)] +
      count_eff_height[as.character(Count)] +
      times_eff_height[as.character(TimesThrough)] +
      pitcher_eff_height[as.character(PitcherId)],
    
    # --- SIDE PREDICTIONS (z-scale) ---
    pred_side_z = 
      fixef_side["Intercept"] +
      fixef_side["BatterSideRight"] * (BatterSide == "Right") +
      cluster_eff_side[as.character(pitch_cluster)] +
      count_eff_side[as.character(Count)] +
      times_eff_side[as.character(TimesThrough)] +
      pitcher_eff_side[as.character(PitcherId)],
    
    # --- BACK-TRANSFORM TO ORIGINAL SCALE ---
    Aim_Height = pred_height_z * height_sd + height_mean,
    Aim_Side = pred_side_z * side_sd + side_mean,
    
    # --- MISS DISTANCE (raw, in feet) ---
    Miss_Distance_Ft = sqrt(
      (PlateLocSide - Aim_Side)^2 + 
      (PlateLocHeight - Aim_Height)^2
    )
  )

# Compute cluster-specific sigma for standardized miss distance
# This is more involved - we need sigma for each dimension
score_data <- score_data %>%
  rowwise() %>%
  mutate(
    log_sigma_height = compute_log_sigma(pitch_cluster, sigma_fixef_height, cluster_levels),
    log_sigma_side = compute_log_sigma(pitch_cluster, sigma_fixef_side, cluster_levels),
    sigma_height_z = exp(log_sigma_height),
    sigma_side_z = exp(log_sigma_side),
    # Back-transform sigma to original scale
    sigma_height = sigma_height_z * height_sd,
    sigma_side = sigma_side_z * side_sd
  ) %>%
  ungroup()

# Compute standardized miss distance (accounts for pitch difficulty)
score_data <- score_data %>%
  mutate(
    # Z-scored miss in each dimension
    Miss_Height_Z = (PlateLocHeight - Aim_Height) / sigma_height,
    Miss_Side_Z = (PlateLocSide - Aim_Side) / sigma_side,
    
    # Combined standardized miss (Mahalanobis-like, assuming independence)
    Miss_Distance_Standardized = sqrt(Miss_Height_Z^2 + Miss_Side_Z^2)
  )

elapsed <- difftime(Sys.time(), start_time, units = "mins")
message("Predictions complete in ", round(elapsed, 2), " minutes.")
message("Finished: ", Sys.time())

# Clean up intermediate columns
score_data <- score_data %>%
  select(-pred_height_z, -pred_side_z, -log_sigma_height, -log_sigma_side,
         -sigma_height_z, -sigma_side_z)

# ==============================================================================
# 13. SUMMARY STATISTICS
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("SCORE SUMMARY")
message(paste(rep("=", 70), collapse = ""))

message("\n--- Raw Miss Distance (feet) ---")
message("Mean: ", round(mean(score_data$Miss_Distance_Ft, na.rm = TRUE), 4))
message("Median: ", round(median(score_data$Miss_Distance_Ft, na.rm = TRUE), 4))
message("SD: ", round(sd(score_data$Miss_Distance_Ft, na.rm = TRUE), 4))

message("\n--- Standardized Miss Distance ---")
message("Mean: ", round(mean(score_data$Miss_Distance_Standardized, na.rm = TRUE), 4))
message("Median: ", round(median(score_data$Miss_Distance_Standardized, na.rm = TRUE), 4))
message("SD: ", round(sd(score_data$Miss_Distance_Standardized, na.rm = TRUE), 4))

message("\n--- Coverage ---")
message("Total pitches scored: ", nrow(score_data))
message("Pitches not scoreable: ", nrow(model_data) - nrow(score_data))

message("\n--- Sanity Checks ---")
message("Aim_Height range: [", round(min(score_data$Aim_Height, na.rm = TRUE), 3), ", ", 
        round(max(score_data$Aim_Height, na.rm = TRUE), 3), "]")
message("Aim_Side range: [", round(min(score_data$Aim_Side, na.rm = TRUE), 3), ", ", 
        round(max(score_data$Aim_Side, na.rm = TRUE), 3), "]")
message("Any NA in predictions: ", any(is.na(score_data$Miss_Distance_Ft)))

# --- Pitch-cluster-specific sigma (interpretable!) ---
message("\n--- Pitch Cluster Execution Variance (sigma in feet) ---")
sigma_by_cluster <- score_data %>%
  group_by(pitch_cluster) %>%
  summarise(
    sigma_height = first(sigma_height),
    sigma_side = first(sigma_side),
    n_pitches = n(),
    .groups = "drop"
  ) %>%
  arrange(sigma_height)

print(as.data.frame(sigma_by_cluster))

# ==============================================================================
# 14. SAVE SCORED DATA
# ==============================================================================
message("\nSaving scored data...")
saveRDS(score_data, "~/coastal_carolina/output/data_2024_scored_v2.rds")
message("Scored data saved!")

# ==============================================================================
# 15. COMPUTE COMMAND+ LEADERBOARD
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("GENERATING COMMAND+ LEADERBOARD")
message(paste(rep("=", 70), collapse = ""))

# Get pitcher info
pitcher_info <- data_2024 %>%
  select(PitcherId, Pitcher, PitcherTeam) %>%
  distinct() %>%
  group_by(PitcherId) %>%
  slice(1) %>%
  ungroup()

# Compute Command+ using BOTH raw and standardized metrics
command_plus <- score_data %>%
  group_by(PitcherId) %>%
  summarise(
    # Raw miss distance stats
    avg_miss_raw = mean(Miss_Distance_Ft, na.rm = TRUE),
    median_miss_raw = median(Miss_Distance_Ft, na.rm = TRUE),
    sd_miss_raw = sd(Miss_Distance_Ft, na.rm = TRUE),
    
    # Standardized miss distance stats (accounts for pitch difficulty)
    avg_miss_std = mean(Miss_Distance_Standardized, na.rm = TRUE),
    median_miss_std = median(Miss_Distance_Standardized, na.rm = TRUE),
    sd_miss_std = sd(Miss_Distance_Standardized, na.rm = TRUE),
    
    n_pitches = n(),
    .groups = "drop"
  ) %>%
  mutate(
    # Command+ based on RAW miss (comparable to V1)
    Command_Plus_Raw = 100 - (avg_miss_raw - mean(avg_miss_raw)) / sd(avg_miss_raw) * 10,
    
    # Command+ based on STANDARDIZED miss (new, accounts for pitch mix difficulty)
    Command_Plus_Adj = 100 - (avg_miss_std - mean(avg_miss_std)) / sd(avg_miss_std) * 10
  ) %>%
  left_join(pitcher_info, by = "PitcherId") %>%
  select(PitcherId, Pitcher, PitcherTeam, 
         avg_miss_raw, avg_miss_std, 
         sd_miss_raw, sd_miss_std,
         n_pitches, Command_Plus_Raw, Command_Plus_Adj) %>%
  arrange(desc(Command_Plus_Adj))

# Filter to minimum pitch threshold
min_pitches <- 300
command_plus_filtered <- command_plus %>%
  filter(n_pitches >= min_pitches)

message("\n--- Command+ Leaderboard (min ", min_pitches, " pitches) ---")
message("Qualifying pitchers: ", nrow(command_plus_filtered))

message("\nTop 20 (by Adjusted Command+):")
print(as.data.frame(head(command_plus_filtered, 20)))

message("\nBottom 10:")
print(as.data.frame(tail(command_plus_filtered, 10)))

# ==============================================================================
# 16. SAVE LEADERBOARDS
# ==============================================================================
saveRDS(command_plus, "~/coastal_carolina/output/command_plus_all_v2.rds")
saveRDS(command_plus_filtered, "~/coastal_carolina/output/command_plus_filtered_v2.rds")
write.csv(command_plus_filtered, "~/coastal_carolina/output/command_plus_leaderboard_v2.csv", row.names = FALSE)

message("\nLeaderboards saved!")

# ==============================================================================
# 17. STABILITY ANALYSIS
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("STABILITY ANALYSIS")
message(paste(rep("=", 70), collapse = ""))

# Split-half reliability
stability_data <- score_data %>%
  group_by(PitcherId) %>%
  mutate(
    pitch_num = row_number(),
    half = ifelse(pitch_num <= n() / 2, "first", "second")
  ) %>%
  ungroup()

command_by_half <- stability_data %>%
  group_by(PitcherId, half) %>%
  summarise(
    avg_miss = mean(Miss_Distance_Standardized, na.rm = TRUE),
    n_pitches = n(),
    .groups = "drop"
  ) %>%
  pivot_wider(
    id_cols = PitcherId,
    names_from = half,
    values_from = c(avg_miss, n_pitches)
  ) %>%
  filter(!is.na(avg_miss_first) & !is.na(avg_miss_second))

# Calculate stability at different thresholds
calc_stability <- function(data, min_pitches_per_half) {
  filtered <- data %>%
    filter(n_pitches_first >= min_pitches_per_half & 
           n_pitches_second >= min_pitches_per_half)
  
  if (nrow(filtered) < 10) {
    return(data.frame(
      min_pitches = min_pitches_per_half * 2,
      correlation = NA,
      n_pitchers = nrow(filtered)
    ))
  }
  
  cor_val <- cor(filtered$avg_miss_first, filtered$avg_miss_second, 
                 use = "complete.obs")
  
  return(data.frame(
    min_pitches = min_pitches_per_half * 2,
    correlation = cor_val,
    n_pitchers = nrow(filtered)
  ))
}

thresholds <- c(25, 50, 75, 100, 150, 200, 250, 300, 400, 500, 750, 1000)
stability_results <- bind_rows(lapply(thresholds / 2, function(x) calc_stability(command_by_half, x)))

message("\nSplit-Half Reliability (Standardized Miss Distance):")
for (i in 1:nrow(stability_results)) {
  message(sprintf("Min pitches: %4d | r = %.3f | N = %4d",
                  stability_results$min_pitches[i],
                  ifelse(is.na(stability_results$correlation[i]), NA, stability_results$correlation[i]),
                  stability_results$n_pitchers[i]))
}

# ==============================================================================
# 18. STABILITY PLOT
# ==============================================================================
library(ggplot2)

stability_plot <- ggplot(stability_results %>% filter(!is.na(correlation)), 
                         aes(x = min_pitches, y = correlation)) +
  geom_line(linewidth = 1.2, color = "steelblue") +
  geom_point(aes(size = n_pitchers), color = "steelblue") +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "red") +
  geom_hline(yintercept = 0.7, linetype = "dashed", color = "darkgreen") +
  scale_size_continuous(name = "N Pitchers", range = c(2, 8)) +
  labs(
    title = "Command+ V2 Stability Analysis",
    subtitle = "Split-half reliability with pitcher-specific aim points & heteroscedasticity",
    x = "Minimum Total Pitches",
    y = "Split-Half Correlation (r)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "gray40")
  ) +
  ylim(0, 1)

ggsave("~/coastal_carolina/output/command_plus_stability_v2.png", stability_plot, width = 10, height = 6, dpi = 300)
message("\nStability plot saved!")

# ==============================================================================
# 19. VARIANCE DECOMPOSITION (NEW IN V2)
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("VARIANCE DECOMPOSITION")
message(paste(rep("=", 70), collapse = ""))

# Extract variance components from height model
vc_height <- VarCorr(model_height)
message("\n--- Height Model Variance Components ---")
print(vc_height)

vc_side <- VarCorr(model_side)
message("\n--- Side Model Variance Components ---")
print(vc_side)

# ==============================================================================
# 20. FINAL SUMMARY
# ==============================================================================
total_elapsed <- difftime(Sys.time(), start_time_height, units = "hours")

message("\n", paste(rep("=", 70), collapse = ""))
message("ITERATION 2 COMPLETE")
message(paste(rep("=", 70), collapse = ""))

message("\nKey improvements over V1:")
message("  1. Pitcher-specific aim points (deviation from PERSONAL intent)")
message("  2. Pitch-type-specific variance (accounts for command difficulty)")
message("  3. Full dataset (no subsampling)")
message("  4. Two Command+ metrics: Raw and Adjusted")

message("\nOutput files saved to ~/coastal_carolina/output/:")
message("  - model_height_v2.rds / model_side_v2.rds")
message("  - data_2024_scored_v2.rds")
message("  - command_plus_leaderboard_v2.csv")
message("  - command_plus_stability_v2.png")
message("  - scaling_params_v2.rds")

message("\nTotal runtime: ", round(total_elapsed, 2), " hours")
message("Job completed: ", Sys.time())
message(paste(rep("=", 70), collapse = ""))
