# ==============================================================================
# BAYESIAN AIM POINT MODEL - ITERATION 3 (SCC VERSION)
# ==============================================================================
# CHANGES FROM V2:
#   1. REMOVED: TimesThrough (noisy, minimal contribution)
#   2. CONTEXT-DEPENDENT PITCH CLUSTERS: (1 | cluster_x_batter)
#      - Pitch type aim points now vary by batter handedness
#   3. PITCHER-BY-PITCH-TYPE AIM: (1 | pitcher_x_cluster)
#      - Each pitcher gets a unique aim adjustment per pitch type
#      - Replaces V2's single global (1 | PitcherId) intercept
#   4. EXPANDED SIGMA MODEL: sigma ~ pitch_cluster + Count
#      - Execution variance now varies by count state too
#
# INTERPRETATION SHIFT:
#   - V2 measured deviation from pitcher's GLOBAL aim point
#   - V3 measures deviation from pitcher's PITCH-TYPE-SPECIFIC aim point
#   - Aim points are now context-aware (batter handedness x pitch type)
#
# ESTIMATION: Meanfield ADVI (same as V2)
# ==============================================================================

.libPaths(c(Sys.getenv("R_LIBS_USER"), .libPaths()))
set.seed(42)

# ==============================================================================
# 0. SCC SETUP
# ==============================================================================
n_cores <- as.integer(Sys.getenv("NSLOTS", "4"))

message("\n")
message("=================================================================")
message("BAYESIAN COMMAND+ MODEL - ITERATION 3 (SCC VERSION)")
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

options(brms.backend = "cmdstanr")
cmdstanr::check_cmdstan_toolchain(fix = TRUE, quiet = TRUE)

message("Libraries loaded. Using cmdstanr backend.")

# ==============================================================================
# 2. LOAD FULL DATA
# ==============================================================================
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
  mutate(
    Count = factor(Count),
    BatterSide = factor(BatterSide),
    pitch_cluster = factor(pitch_cluster),
    PitcherId = factor(PitcherId)
  ) %>%
  filter(
    !is.na(PlateLocHeight), !is.na(PlateLocSide),
    !is.na(pitch_cluster), !is.na(BatterSide),
    !is.na(PitcherId),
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
# 4. PRUNING
# ==============================================================================
message("Pruning rare categories...")

# Prune pitch clusters with < 500 observations
cluster_counts <- model_data %>% count(pitch_cluster)
common_clusters <- cluster_counts %>% filter(n >= 500) %>% pull(pitch_cluster)

# Prune counts with < 200 observations
count_counts <- model_data %>% count(Count)
common_counts <- count_counts %>% filter(n >= 200) %>% pull(Count)

# Prune pitchers with < 700 pitches
pitcher_counts <- model_data %>% count(PitcherId)
common_pitchers <- pitcher_counts %>% filter(n >= 700) %>% pull(PitcherId)

model_data_pruned <- model_data %>%
  filter(
    pitch_cluster %in% common_clusters,
    Count %in% common_counts,
    PitcherId %in% common_pitchers
  )

# Prune pitcher-cluster combos with < 20 pitches
# (needed for stable PitcherId:pitch_cluster RE estimation)
pitcher_cluster_counts <- model_data_pruned %>%
  count(PitcherId, pitch_cluster)
valid_pitcher_clusters <- pitcher_cluster_counts %>%
  filter(n >= 20) %>%
  mutate(key = paste0(PitcherId, ":", pitch_cluster))

model_data_pruned <- model_data_pruned %>%
  mutate(pc_key = paste0(PitcherId, ":", pitch_cluster)) %>%
  filter(pc_key %in% valid_pitcher_clusters$key) %>%
  select(-pc_key)

# Drop unused factor levels
model_data_pruned <- model_data_pruned %>%
  mutate(
    pitch_cluster = droplevels(pitch_cluster),
    Count = droplevels(Count),
    BatterSide = droplevels(BatterSide),
    PitcherId = droplevels(PitcherId)
  )

message("--- Pruning Summary ---")
message("Pitch clusters: ", n_distinct(model_data$pitch_cluster), " -> ", n_distinct(model_data_pruned$pitch_cluster))
message("Counts: ", n_distinct(model_data$Count), " -> ", n_distinct(model_data_pruned$Count))
message("Pitchers: ", n_distinct(model_data$PitcherId), " -> ", n_distinct(model_data_pruned$PitcherId))
message("Total rows: ", nrow(model_data), " -> ", nrow(model_data_pruned))

n_pitcher_cluster <- n_distinct(paste0(model_data_pruned$PitcherId, ":", model_data_pruned$pitch_cluster))
n_cluster_batter <- n_distinct(paste0(model_data_pruned$pitch_cluster, ":", model_data_pruned$BatterSide))
message("PitcherId:pitch_cluster levels: ", n_pitcher_cluster)
message("pitch_cluster:BatterSide levels: ", n_cluster_batter)

# ==============================================================================
# 5. SAMPLING AND CAPPING
# ==============================================================================
message("Applying sampling and caps...")
message("Rows before: ", nrow(model_data_pruned))

set.seed(42)
model_data_pruned <- model_data_pruned %>%
  group_by(PitcherId, pitch_cluster, Count) %>%
  slice_sample(n = 100, replace = FALSE) %>%
  ungroup()

message("After cap: ", nrow(model_data_pruned))

model_data_pruned <- model_data_pruned %>%
  slice_sample(prop = 0.5)

message("After 50% sampling: ", nrow(model_data_pruned))
message("Final unique pitchers: ", n_distinct(model_data_pruned$PitcherId))

# Re-drop unused levels after sampling
model_data_pruned <- model_data_pruned %>%
  mutate(
    pitch_cluster = droplevels(pitch_cluster),
    Count = droplevels(Count),
    BatterSide = droplevels(BatterSide),
    PitcherId = droplevels(PitcherId)
  )

# ==============================================================================
# 6. CREATE INTERACTION COLUMNS
# ==============================================================================
message("Creating interaction factors...")

model_data_pruned <- model_data_pruned %>%
  mutate(
    pitcher_x_cluster = interaction(PitcherId, pitch_cluster, drop = TRUE, sep = ":"),
    cluster_x_batter = interaction(pitch_cluster, BatterSide, drop = TRUE, sep = ":")
  )

message("pitcher_x_cluster levels: ", n_distinct(model_data_pruned$pitcher_x_cluster))
message("cluster_x_batter levels: ", n_distinct(model_data_pruned$cluster_x_batter))

# ==============================================================================
# 7. STANDARDIZE CONTINUOUS VARIABLES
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
# 8. DEFINE PRIORS
# ==============================================================================
priors_height <- c(
  prior(normal(0, 1), class = Intercept),
  prior(normal(0, 0.5), class = b),
  prior(exponential(2), class = sd),
  prior(normal(0, 0.5), class = Intercept, dpar = sigma),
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
# 9. MODEL SPECIFICATION
# ==============================================================================
# V3 CHANGES:
#   - TimesThrough REMOVED
#   - (1 | pitch_cluster) -> (1 | cluster_x_batter) [context-dependent]
#   - (1 | PitcherId) -> (1 | pitcher_x_cluster) [pitch-type-specific aim]
#   - sigma ~ pitch_cluster + Count [count added to variance model]

formula_height <- bf(
  PlateLocHeight_z ~ 1 + BatterSide +
    (1 | cluster_x_batter) +
    (1 | Count) +
    (1 | pitcher_x_cluster),
  sigma ~ pitch_cluster + Count
)

formula_side <- bf(
  PlateLocSide_z ~ 1 + BatterSide +
    (1 | cluster_x_batter) +
    (1 | Count) +
    (1 | pitcher_x_cluster),
  sigma ~ pitch_cluster + Count
)

# ==============================================================================
# 10. FIT MODELS (MEANFIELD ADVI)
# ==============================================================================
message("Using ", n_cores, " cores.")

message("\n", paste(rep("=", 70), collapse = ""))
message("FITTING HEIGHT MODEL (Iteration 3)")
message("Model fitting started: ", Sys.time())
message(paste(rep("=", 70), collapse = ""))

start_time_height <- Sys.time()

model_height <- brm(
  formula = formula_height,
  data = model_data_pruned,
  family = gaussian(),
  prior = priors_height,
  algorithm = "meanfield",
  seed = 42,
  file = "~/coastal_carolina/output/model_height_v3"
)

elapsed_height <- difftime(Sys.time(), start_time_height, units = "hours")
message("Height model completed in ", round(elapsed_height, 2), " hours.")
message("Finished at: ", Sys.time())

message("\n", paste(rep("=", 70), collapse = ""))
message("FITTING SIDE MODEL (Iteration 3)")
message("Model fitting started: ", Sys.time())
message(paste(rep("=", 70), collapse = ""))

start_time_side <- Sys.time()

model_side <- brm(
  formula = formula_side,
  data = model_data_pruned,
  family = gaussian(),
  prior = priors_side,
  algorithm = "meanfield",
  seed = 42,
  file = "~/coastal_carolina/output/model_side_v3"
)

elapsed_side <- difftime(Sys.time(), start_time_side, units = "hours")
message("Side model completed in ", round(elapsed_side, 2), " hours.")
message("Finished at: ", Sys.time())

# ==============================================================================
# 11. DIAGNOSTICS
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("MODEL DIAGNOSTICS")
message(paste(rep("=", 70), collapse = ""))

message("\n--- HEIGHT MODEL SUMMARY ---")
print(summary(model_height))

message("\n--- SIDE MODEL SUMMARY ---")
print(summary(model_side))

# ==============================================================================
# 12. SAVE MODELS AND INTERMEDIATE OBJECTS
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("SAVING MODELS")
message(paste(rep("=", 70), collapse = ""))

saveRDS(model_height, "~/coastal_carolina/output/model_height_v3.rds")
message("Height model saved!")

saveRDS(model_side, "~/coastal_carolina/output/model_side_v3.rds")
message("Side model saved!")

saveRDS(model_data_pruned, "~/coastal_carolina/output/model_data_pruned_v3.rds")
message("Pruned training data saved!")

saveRDS(model_data, "~/coastal_carolina/output/model_data_full_v3.rds")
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
saveRDS(scaling_params, "~/coastal_carolina/output/scaling_params_v3.rds")
message("Scaling parameters saved!")

message("All models and data saved!")

# ==============================================================================
# 13. EXTRACT COEFFICIENTS FOR PREDICTION
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("EXTRACTING MODEL COEFFICIENTS")
message(paste(rep("=", 70), collapse = ""))

# --- HEIGHT MODEL ---
fixef_height <- fixef(model_height)[, "Estimate"]
ranef_height <- ranef(model_height)

cluster_batter_eff_height <- ranef_height$cluster_x_batter[, , "Intercept"][, "Estimate"]
names(cluster_batter_eff_height) <- rownames(ranef_height$cluster_x_batter[, , "Intercept"])

count_eff_height <- ranef_height$Count[, , "Intercept"][, "Estimate"]
names(count_eff_height) <- rownames(ranef_height$Count[, , "Intercept"])

pitcher_cluster_eff_height <- ranef_height$pitcher_x_cluster[, , "Intercept"][, "Estimate"]
names(pitcher_cluster_eff_height) <- rownames(ranef_height$pitcher_x_cluster[, , "Intercept"])

sigma_fixef_height <- fixef(model_height, dpar = "sigma")[, "Estimate"]

# --- SIDE MODEL ---
fixef_side <- fixef(model_side)[, "Estimate"]
ranef_side <- ranef(model_side)

cluster_batter_eff_side <- ranef_side$cluster_x_batter[, , "Intercept"][, "Estimate"]
names(cluster_batter_eff_side) <- rownames(ranef_side$cluster_x_batter[, , "Intercept"])

count_eff_side <- ranef_side$Count[, , "Intercept"][, "Estimate"]
names(count_eff_side) <- rownames(ranef_side$Count[, , "Intercept"])

pitcher_cluster_eff_side <- ranef_side$pitcher_x_cluster[, , "Intercept"][, "Estimate"]
names(pitcher_cluster_eff_side) <- rownames(ranef_side$pitcher_x_cluster[, , "Intercept"])

sigma_fixef_side <- fixef(model_side, dpar = "sigma")[, "Estimate"]

message("Coefficients extracted successfully.")

# ==============================================================================
# 14. BUILD SIGMA LOOKUP TABLE
# ==============================================================================
message("Building sigma lookup tables...")

cluster_levels <- levels(model_data_pruned$pitch_cluster)
count_levels <- levels(model_data_pruned$Count)

sigma_lookup <- expand.grid(
  pitch_cluster = cluster_levels,
  Count = count_levels,
  stringsAsFactors = FALSE
)

compute_log_sigma <- function(cluster, count, sigma_fixef, cluster_levels, count_levels) {
  log_sigma <- sigma_fixef["Intercept"]

  if (as.character(cluster) != cluster_levels[1]) {
    coef_name <- paste0("pitch_cluster", cluster)
    if (coef_name %in% names(sigma_fixef)) {
      log_sigma <- log_sigma + sigma_fixef[coef_name]
    }
  }

  if (as.character(count) != count_levels[1]) {
    coef_name <- paste0("Count", count)
    if (coef_name %in% names(sigma_fixef)) {
      log_sigma <- log_sigma + sigma_fixef[coef_name]
    }
  }

  return(log_sigma)
}

sigma_lookup$log_sigma_height <- mapply(
  compute_log_sigma,
  sigma_lookup$pitch_cluster, sigma_lookup$Count,
  MoreArgs = list(sigma_fixef = sigma_fixef_height,
                  cluster_levels = cluster_levels,
                  count_levels = count_levels)
)
sigma_lookup$sigma_height_z <- exp(sigma_lookup$log_sigma_height)
sigma_lookup$sigma_height <- sigma_lookup$sigma_height_z * height_sd

sigma_lookup$log_sigma_side <- mapply(
  compute_log_sigma,
  sigma_lookup$pitch_cluster, sigma_lookup$Count,
  MoreArgs = list(sigma_fixef = sigma_fixef_side,
                  cluster_levels = cluster_levels,
                  count_levels = count_levels)
)
sigma_lookup$sigma_side_z <- exp(sigma_lookup$log_sigma_side)
sigma_lookup$sigma_side <- sigma_lookup$sigma_side_z * side_sd

# Clean lookup for join
sigma_join <- sigma_lookup %>%
  select(pitch_cluster, Count, sigma_height, sigma_side)

message("Sigma lookup built: ", nrow(sigma_lookup), " cluster x count combos")

# ==============================================================================
# 15. GENERATE PREDICTIONS
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("GENERATING PREDICTIONS")
message("Started: ", Sys.time())
message(paste(rep("=", 70), collapse = ""))

score_data <- model_data %>%
  filter(
    pitch_cluster %in% common_clusters,
    Count %in% common_counts,
    PitcherId %in% common_pitchers
  ) %>%
  mutate(
    pitch_cluster = factor(pitch_cluster, levels = levels(model_data_pruned$pitch_cluster)),
    Count = factor(Count, levels = levels(model_data_pruned$Count)),
    BatterSide = factor(BatterSide, levels = levels(model_data_pruned$BatterSide)),
    PitcherId = factor(PitcherId, levels = levels(model_data_pruned$PitcherId))
  ) %>%
  filter(
    !is.na(pitch_cluster),
    !is.na(Count),
    !is.na(PitcherId)
  )

# Create interaction keys for lookup
score_data <- score_data %>%
  mutate(
    cluster_batter_key = paste0(pitch_cluster, ":", BatterSide),
    pitcher_cluster_key = paste0(PitcherId, ":", pitch_cluster)
  )

# Filter to observations where we have the required random effects
score_data <- score_data %>%
  filter(
    cluster_batter_key %in% names(cluster_batter_eff_height),
    pitcher_cluster_key %in% names(pitcher_cluster_eff_height)
  )

message("Scoring ", nrow(score_data), " pitches...")

start_time <- Sys.time()

score_data <- score_data %>%
  mutate(
    pred_height_z =
      fixef_height["Intercept"] +
      fixef_height["BatterSideRight"] * (BatterSide == "Right") +
      cluster_batter_eff_height[cluster_batter_key] +
      count_eff_height[as.character(Count)] +
      pitcher_cluster_eff_height[pitcher_cluster_key],

    pred_side_z =
      fixef_side["Intercept"] +
      fixef_side["BatterSideRight"] * (BatterSide == "Right") +
      cluster_batter_eff_side[cluster_batter_key] +
      count_eff_side[as.character(Count)] +
      pitcher_cluster_eff_side[pitcher_cluster_key],

    Aim_Height = pred_height_z * height_sd + height_mean,
    Aim_Side = pred_side_z * side_sd + side_mean,

    Miss_Distance_Ft = sqrt(
      (PlateLocSide - Aim_Side)^2 +
      (PlateLocHeight - Aim_Height)^2
    )
  )

# Join sigma lookup
score_data <- score_data %>%
  left_join(sigma_join, by = c("pitch_cluster", "Count"))

# Compute standardized miss distance
score_data <- score_data %>%
  mutate(
    Miss_Height_Z = (PlateLocHeight - Aim_Height) / sigma_height,
    Miss_Side_Z = (PlateLocSide - Aim_Side) / sigma_side,
    Miss_Distance_Standardized = sqrt(Miss_Height_Z^2 + Miss_Side_Z^2)
  )

elapsed <- difftime(Sys.time(), start_time, units = "mins")
message("Predictions complete in ", round(elapsed, 2), " minutes.")
message("Finished: ", Sys.time())

# Clean up intermediate columns
score_data <- score_data %>%
  select(-pred_height_z, -pred_side_z, -cluster_batter_key, -pitcher_cluster_key)

# ==============================================================================
# 16. SUMMARY STATISTICS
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

message("\n--- Pitch Cluster Execution Variance (sigma in feet, averaged over counts) ---")
sigma_summary <- sigma_lookup %>%
  group_by(pitch_cluster) %>%
  summarise(
    avg_sigma_height = mean(sigma_height),
    avg_sigma_side = mean(sigma_side),
    .groups = "drop"
  ) %>%
  arrange(avg_sigma_height)

print(as.data.frame(sigma_summary))

# ==============================================================================
# 17. SAVE SCORED DATA
# ==============================================================================
message("\nSaving scored data...")
saveRDS(score_data, "~/coastal_carolina/output/data_2024_scored_v3.rds")
message("Scored data saved!")

# ==============================================================================
# 18. COMPUTE COMMAND+ LEADERBOARD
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
    avg_miss_raw = mean(Miss_Distance_Ft, na.rm = TRUE),
    median_miss_raw = median(Miss_Distance_Ft, na.rm = TRUE),
    sd_miss_raw = sd(Miss_Distance_Ft, na.rm = TRUE),
    avg_miss_std = mean(Miss_Distance_Standardized, na.rm = TRUE),
    median_miss_std = median(Miss_Distance_Standardized, na.rm = TRUE),
    sd_miss_std = sd(Miss_Distance_Standardized, na.rm = TRUE),
    n_pitches = n(),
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
command_plus_filtered <- command_plus %>%
  filter(n_pitches >= min_pitches)

message("\n--- Command+ Leaderboard (min ", min_pitches, " pitches) ---")
message("Qualifying pitchers: ", nrow(command_plus_filtered))

message("\nTop 20 (by Adjusted Command+):")
print(as.data.frame(head(command_plus_filtered, 20)))

message("\nBottom 10:")
print(as.data.frame(tail(command_plus_filtered, 10)))

# ==============================================================================
# 19. SAVE LEADERBOARDS
# ==============================================================================
saveRDS(command_plus, "~/coastal_carolina/output/command_plus_all_v3.rds")
saveRDS(command_plus_filtered, "~/coastal_carolina/output/command_plus_filtered_v3.rds")
write.csv(command_plus_filtered, "~/coastal_carolina/output/command_plus_leaderboard_v3.csv", row.names = FALSE)

message("\nLeaderboards saved!")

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
# 21. STABILITY PLOT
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
    title = "Command+ V3 Stability Analysis",
    subtitle = "Split-half reliability with pitcher-by-pitch-type aim & context-dependent clusters",
    x = "Minimum Total Pitches",
    y = "Split-Half Correlation (r)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "gray40")
  ) +
  ylim(0, 1)

ggsave("~/coastal_carolina/output/command_plus_stability_v3.png", stability_plot, width = 10, height = 6, dpi = 300)
message("\nStability plot saved!")

# ==============================================================================
# 22. VARIANCE DECOMPOSITION
# ==============================================================================
message("\n", paste(rep("=", 70), collapse = ""))
message("VARIANCE DECOMPOSITION")
message(paste(rep("=", 70), collapse = ""))

vc_height <- VarCorr(model_height)
message("\n--- Height Model Variance Components ---")
print(vc_height)

vc_side <- VarCorr(model_side)
message("\n--- Side Model Variance Components ---")
print(vc_side)

# ==============================================================================
# 23. FINAL SUMMARY
# ==============================================================================
total_elapsed <- difftime(Sys.time(), start_time_height, units = "hours")

message("\n", paste(rep("=", 70), collapse = ""))
message("ITERATION 3 COMPLETE")
message(paste(rep("=", 70), collapse = ""))

message("\nKey changes from V2:")
message("  1. Removed TimesThrough (noisy, minimal contribution)")
message("  2. pitch_cluster:BatterSide interaction (context-dependent aim)")
message("  3. PitcherId:pitch_cluster interaction (pitch-type-specific aim per pitcher)")
message("  4. sigma ~ pitch_cluster + Count (execution variance varies by count)")

message("\nOutput files saved to ~/coastal_carolina/output/:")
message("  - model_height_v3.rds / model_side_v3.rds")
message("  - data_2024_scored_v3.rds")
message("  - command_plus_leaderboard_v3.csv")
message("  - command_plus_stability_v3.png")
message("  - scaling_params_v3.rds")

message("\nTotal runtime: ", round(total_elapsed, 2), " hours")
message("Job completed: ", Sys.time())
message(paste(rep("=", 70), collapse = ""))
