# ==============================================================================
# BAYESIAN AIM POINT MODEL (PRODUCTION VERSION)
# FIXES: Divergent Transitions, Low ESS, Improved Convergence
# STRATEGY: Non-centered parameterization, more iterations, tighter adapt_delta
# OUTPUT: A "Location+" style command score for every pitch.
# ==============================================================================

set.seed(42)

# 1. LIBRARIES
# ==============================================================================
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("brms")) install.packages("brms")
if (!require("cmdstanr")) install.packages("cmdstanr", repos = c("https://mc-stan.org/r-packages/", getOption("repos")))

library(tidyverse)
library(brms)

# Use cmdstanr backend for better performance and diagnostics (recommended)
# Uncomment below if cmdstanr is installed and configured:
# options(brms.backend = "cmdstanr")

# 2. LOAD DATA
# ==============================================================================
data_path <- "C:/Users/aasmi/Costal Carolina/data_2024_clustered.rds"

if(!file.exists(data_path)) {
  stop("ERROR: File not found. Please check the path: ", data_path)
}

message("Loading data...")
data_2024 <- readRDS(data_path)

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
  mutate(
    TimesThrough = factor(pmin(TimesThrough, 3)),
    Count = factor(Count),
    BatterSide = factor(BatterSide),
    pitch_cluster = factor(pitch_cluster),
    PitcherThrows = factor(PitcherThrows)
  ) %>%
  filter(
    !is.na(PlateLocHeight), !is.na(PlateLocSide), 
    !is.na(pitch_cluster), !is.na(BatterSide), 
    !is.na(PitcherThrows), 
    BatterSide %in% c("Left", "Right"),
    PitcherThrows %in% c("Left", "Right"),
    !is.na(Count), !is.na(TimesThrough)
  ) %>%
  select(GameID, PitcherId, Date, Time, PitcherThrows, pitch_cluster, 
         Count, BatterSide, TimesThrough, PlateLocHeight, PlateLocSide)

# 4. SAMPLING & PRUNING (More Aggressive for Clean Geometry)
# ==============================================================================
# Increase sample size for better posterior exploration
TARGET_SIZE <- 75000  # Increased from 50k

message("Step 1: Stratified sampling of ", TARGET_SIZE, " rows...")
set.seed(42)

# More balanced stratified sampling
model_data_run <- model_data %>%
  group_by(pitch_cluster, Count, BatterSide, PitcherThrows) %>%
  slice_sample(n = 30) %>%  # Increased from 20
  
  ungroup()

if(nrow(model_data_run) > TARGET_SIZE) {
  model_data_run <- model_data_run %>% slice_sample(n = TARGET_SIZE)
} else {
  remaining_rows <- TARGET_SIZE - nrow(model_data_run)
  extra_data <- model_data %>% 
    filter(!paste(GameID, PitcherId, Date, Time) %in% 
             paste(model_data_run$GameID, model_data_run$PitcherId, 
                   model_data_run$Date, model_data_run$Time)) %>%
    slice_sample(n = remaining_rows)
  model_data_run <- bind_rows(model_data_run, extra_data)
}

# --- MORE AGGRESSIVE PRUNING ---
# Increase threshold to 100 observations per cluster
message("Step 2: Pruning rare clusters (threshold = 100)...")
common_clusters <- model_data_run %>%
  count(pitch_cluster) %>%
  filter(n >= 100) %>%  # Increased from 50
  
  pull(pitch_cluster)

model_data_pruned <- model_data_run %>%
  filter(pitch_cluster %in% common_clusters)

# Also prune rare count combinations
common_counts <- model_data_pruned %>%
  count(Count) %>%
  filter(n >= 50) %>%
  pull(Count)

model_data_pruned <- model_data_pruned %>%
  filter(Count %in% common_counts)

# Drop unused factor levels (CRITICAL for brms)
model_data_pruned <- model_data_pruned %>%
  mutate(
    pitch_cluster = droplevels(pitch_cluster),
    Count = droplevels(Count),
    TimesThrough = droplevels(TimesThrough),
    BatterSide = droplevels(BatterSide),
    PitcherThrows = droplevels(PitcherThrows)
  )

message("Original Clusters: ", n_distinct(model_data_run$pitch_cluster))
message("Final Clusters:    ", n_distinct(model_data_pruned$pitch_cluster))
message("Final Training Rows: ", nrow(model_data_pruned))

# 5. STANDARDIZE CONTINUOUS VARIABLES (Helps Sampling)
# ==============================================================================
message("Standardizing response variables...")

# Store original means and SDs for back-transformation
height_mean <- mean(model_data_pruned$PlateLocHeight)
height_sd <- sd(model_data_pruned$PlateLocHeight)
side_mean <- mean(model_data_pruned$PlateLocSide)
side_sd <- sd(model_data_pruned$PlateLocSide)

model_data_pruned <- model_data_pruned %>%
  mutate(
    PlateLocHeight_z = (PlateLocHeight - height_mean) / height_sd,
    PlateLocSide_z = (PlateLocSide - side_mean) / side_sd
  )

# 6. DEFINE PRIORS (Weakly Informative on Standardized Scale)
# ==============================================================================
# Priors calibrated for z-scored outcomes
priors_height <- c(
  prior(normal(0, 1), class = Intercept),
  prior(normal(0, 0.5), class = b),
  prior(exponential(2), class = sd),  # Tighter prior on random effect SDs
  prior(exponential(2), class = sigma)
)

priors_side <- c(
  prior(normal(0, 1), class = Intercept),
  prior(normal(0, 0.5), class = b),
  prior(exponential(2), class = sd),
  prior(exponential(2), class = sigma)
)

# 7. RUN MODELS (PRODUCTION SETTINGS)
# ==============================================================================
# KEY FIXES:
# - adapt_delta = 0.99 (much more careful step size adaptation)
# - max_treedepth = 12 (reasonable, avoids unnecessary computation)
# - iter = 4000 (more samples for better ESS)
# - warmup = 2000 (longer warmup for better adaptation)
# - thin = 2 (reduces autocorrelation in final samples)
# - cores = 4 (parallel chains - faster)
# - init = 0 (stable initialization)

# --- HEIGHT MODEL ---
message("="
)
message("Fitting Aim Point Model (Height)...")
message("This will take ~30-60 minutes with production settings.")
message("="
)

model_height <- brm(
  # Simplified formula - remove interaction if it causes issues
  # The interaction might create near-collinearity in some strata
  PlateLocHeight_z ~ 1 + PitcherThrows + BatterSide + 
    (1 | pitch_cluster) + 
    (1 | Count) + 
    (1 | TimesThrough),
  
  data = model_data_pruned, 
  family = gaussian(),
  prior = priors_height,
  chains = 4,
  cores = 1,              # Sequential for visible progress
  iter = 4000,            # More iterations
  warmup = 2000,          # Longer warmup
  thin = 2,               # Reduce autocorrelation
  seed = 42,
  init = 0,               # Stable initialization at 0
  refresh = 10,           # Print every 10 iterations
  control = list(
    adapt_delta = 0.99,   # Much more careful (was 0.98)
    max_treedepth = 12,
    stepsize = 0.01       # Smaller initial step size
  ),
  file = "C:/Users/aasmi/Costal Carolina/model_height_aim_production"
)

# Check for warnings
message("\n--- HEIGHT MODEL DIAGNOSTICS ---")
print(summary(model_height))

# --- SIDE MODEL ---
message("="
)
message("Fitting Aim Point Model (Side)...")
message("="
)

model_side <- brm(
  PlateLocSide_z ~ 1 + PitcherThrows + BatterSide + 
    (1 | pitch_cluster) + 
    (1 | Count) + 
    (1 | TimesThrough),
  
  data = model_data_pruned, 
  family = gaussian(),
  prior = priors_side,
  chains = 4,
  cores = 1,              # Sequential for visible progress
  iter = 4000,
  warmup = 2000,
  thin = 2,
  seed = 42,
  init = 0,
  refresh = 10,           # Print every 10 iterations
  control = list(
    adapt_delta = 0.99,
    max_treedepth = 12,
    stepsize = 0.01
  ),
  file = "C:/Users/aasmi/Costal Carolina/model_side_aim_production"
)

message("\n--- SIDE MODEL DIAGNOSTICS ---")
print(summary(model_side))

# 8. DIAGNOSTIC CHECKS
# ==============================================================================
message("\n")
message("="
)
message("RUNNING DIAGNOSTIC CHECKS")
message("="
)

# Check for divergent transitions
height_divergent <- sum(nuts_params(model_height)$Value[nuts_params(model_height)$Parameter == "divergent__"])
side_divergent <- sum(nuts_params(model_side)$Value[nuts_params(model_side)$Parameter == "divergent__"])

message("Height Model - Divergent Transitions: ", height_divergent)
message("Side Model - Divergent Transitions: ", side_divergent)

if (height_divergent > 0 | side_divergent > 0) {
  warning("DIVERGENT TRANSITIONS DETECTED. Consider:")
  warning("  1. Increasing adapt_delta to 0.995 or 0.999")
  warning("  2. Further simplifying the model")
  warning("  3. More aggressive pruning of rare categories")
}

# Check Rhat (should be < 1.01 for all parameters)
height_rhat <- max(rhat(model_height), na.rm = TRUE)
side_rhat <- max(rhat(model_side), na.rm = TRUE)

message("Height Model - Max Rhat: ", round(height_rhat, 4))
message("Side Model - Max Rhat: ", round(side_rhat, 4))

if (height_rhat > 1.01 | side_rhat > 1.01) {
  warning("HIGH RHAT DETECTED. Chains may not have converged.")
}

# Check ESS
message("Height Model - Min Bulk ESS: ", min(neff_ratio(model_height) * 4000, na.rm = TRUE))
message("Side Model - Min Bulk ESS: ", min(neff_ratio(model_side) * 4000, na.rm = TRUE))

message("\nModels fitted. Review diagnostics above before proceeding.")

# 8.5 SAVE MODELS AND INTERMEDIATE OBJECTS (BEFORE PREDICTION)
# ==============================================================================
message("\n")
message("=")
message("SAVING MODELS (BEFORE PREDICTION)")
message("=")

# Save model objects FIRST - these took days to train!
saveRDS(model_height, "C:/Users/aasmi/Costal Carolina/model_height_production.rds")
message("Height model saved!")

saveRDS(model_side, "C:/Users/aasmi/Costal Carolina/model_side_production.rds")
message("Side model saved!")

# Save pruned training data
saveRDS(model_data_pruned, "C:/Users/aasmi/Costal Carolina/model_data_pruned.rds")
message("Pruned training data saved!")

# Save full model_data (needed for scoring)
saveRDS(model_data, "C:/Users/aasmi/Costal Carolina/model_data_full.rds")
message("Full model data saved!")

# Save scaling parameters
scaling_params <- list(
  height_mean = height_mean,
  height_sd = height_sd,
  side_mean = side_mean,
  side_sd = side_sd,
  common_clusters = common_clusters,
  common_counts = common_counts
)
saveRDS(scaling_params, "C:/Users/aasmi/Costal Carolina/scaling_params_production.rds")
message("Scaling parameters saved!")

message("\n")
message("All critical objects saved! Safe to proceed with prediction.")
message("If prediction crashes, reload with:")
message("  model_height <- readRDS('C:/Users/aasmi/Costal Carolina/model_height_production.rds')")
message("  model_side <- readRDS('C:/Users/aasmi/Costal Carolina/model_side_production.rds')")
message("  model_data <- readRDS('C:/Users/aasmi/Costal Carolina/model_data_full.rds')")
message("  model_data_pruned <- readRDS('C:/Users/aasmi/Costal Carolina/model_data_pruned.rds')")
message("  scaling_params <- readRDS('C:/Users/aasmi/Costal Carolina/scaling_params_production.rds')")
message("  # Then extract scaling params:")
message("  height_mean <- scaling_params$height_mean")
message("  height_sd <- scaling_params$height_sd")
message("  side_mean <- scaling_params$side_mean")
message("  side_sd <- scaling_params$side_sd")
message("  common_clusters <- scaling_params$common_clusters")
message("  common_counts <- scaling_params$common_counts")
message("\n")

# 9. GENERATE SCORES (FULL DATASET) - FAST VERSION
# ==============================================================================
message("\n")
message("=")
message("GENERATING PREDICTIONS (FAST METHOD)")
message("=")

# Filter to scoreable data
score_data <- model_data %>%
  filter(
    pitch_cluster %in% common_clusters,
    Count %in% common_counts
  ) %>%
  mutate(
    pitch_cluster = droplevels(factor(pitch_cluster, levels = levels(model_data_pruned$pitch_cluster))),
    Count = droplevels(factor(Count, levels = levels(model_data_pruned$Count))),
    TimesThrough = factor(TimesThrough, levels = levels(model_data_pruned$TimesThrough)),
    BatterSide = factor(BatterSide, levels = levels(model_data_pruned$BatterSide)),
    PitcherThrows = factor(PitcherThrows, levels = levels(model_data_pruned$PitcherThrows))
  )

# Handle any remaining level mismatches
score_data <- score_data %>%
  filter(
    !is.na(pitch_cluster),
    !is.na(Count),
    !is.na(TimesThrough)
  )

message("Scoring ", nrow(score_data), " pitches...")

# ===========================================
# EXTRACT POSTERIOR MEANS (FAST APPROACH)
# ===========================================
message("Extracting model coefficients...")

# Extract fixed effects (posterior means)
fixef_height <- fixef(model_height)[, "Estimate"]
fixef_side <- fixef(model_side)[, "Estimate"]

# Extract random effects (posterior means)
ranef_height <- ranef(model_height)
ranef_side <- ranef(model_side)

# Convert random effects to named vectors for fast lookup
# Height model random effects
cluster_eff_height <- ranef_height$pitch_cluster[, , "Intercept"][, "Estimate"]
names(cluster_eff_height) <- rownames(ranef_height$pitch_cluster[, , "Intercept"])

count_eff_height <- ranef_height$Count[, , "Intercept"][, "Estimate"]
names(count_eff_height) <- rownames(ranef_height$Count[, , "Intercept"])

times_eff_height <- ranef_height$TimesThrough[, , "Intercept"][, "Estimate"]
names(times_eff_height) <- rownames(ranef_height$TimesThrough[, , "Intercept"])

# Side model random effects
cluster_eff_side <- ranef_side$pitch_cluster[, , "Intercept"][, "Estimate"]
names(cluster_eff_side) <- rownames(ranef_side$pitch_cluster[, , "Intercept"])

count_eff_side <- ranef_side$Count[, , "Intercept"][, "Estimate"]
names(count_eff_side) <- rownames(ranef_side$Count[, , "Intercept"])

times_eff_side <- ranef_side$TimesThrough[, , "Intercept"][, "Estimate"]
names(times_eff_side) <- rownames(ranef_side$TimesThrough[, , "Intercept"])

message("Coefficients extracted. Computing predictions...")

# ===========================================
# COMPUTE PREDICTIONS USING VECTORIZED OPERATIONS
# ===========================================
start_time <- Sys.time()

score_data <- score_data %>%
  mutate(
    # Height prediction (z-scale)
    pred_height_z = fixef_height["Intercept"] +
      fixef_height["PitcherThrowsRight"] * (PitcherThrows == "Right") +
      fixef_height["BatterSideRight"] * (BatterSide == "Right") +
      cluster_eff_height[as.character(pitch_cluster)] +
      count_eff_height[as.character(Count)] +
      times_eff_height[as.character(TimesThrough)],
    
    # Side prediction (z-scale)
    pred_side_z = fixef_side["Intercept"] +
      fixef_side["PitcherThrowsRight"] * (PitcherThrows == "Right") +
      fixef_side["BatterSideRight"] * (BatterSide == "Right") +
      cluster_eff_side[as.character(pitch_cluster)] +
      count_eff_side[as.character(Count)] +
      times_eff_side[as.character(TimesThrough)],
    
    # Back-transform to original scale
    Aim_Height = pred_height_z * height_sd + height_mean,
    Aim_Side = pred_side_z * side_sd + side_mean
  )

elapsed <- Sys.time() - start_time
message("Predictions complete in ", round(elapsed, 2), " ", units(elapsed), "!")

# Calculate Command Score (Euclidean Distance from Aim Point)
score_data <- score_data %>%
  mutate(
    Miss_Distance_Ft = sqrt(
      (PlateLocSide - Aim_Side)^2 + 
        (PlateLocHeight - Aim_Height)^2
    ),
    # Also calculate squared miss for certain analyses
    Miss_Distance_Sq = (PlateLocSide - Aim_Side)^2 + (PlateLocHeight - Aim_Height)^2
  )

# Clean up intermediate columns if desired
score_data <- score_data %>%
  select(-pred_height_z, -pred_side_z)

# 10. SUMMARY STATISTICS
# ==============================================================================
message("\n")
message("=")
message("SCORE SUMMARY")
message("=")

message("Mean Miss Distance: ", round(mean(score_data$Miss_Distance_Ft, na.rm = TRUE), 3), " ft")
message("Median Miss Distance: ", round(median(score_data$Miss_Distance_Ft, na.rm = TRUE), 3), " ft")
message("SD Miss Distance: ", round(sd(score_data$Miss_Distance_Ft, na.rm = TRUE), 3), " ft")
message("Total Pitches Scored: ", nrow(score_data))
message("Pitches Not Scoreable (rare clusters): ", nrow(model_data) - nrow(score_data))

# Quick sanity check
message("\n--- Sanity Check ---")
message("Aim_Height range: [", round(min(score_data$Aim_Height, na.rm = TRUE), 2), ", ", 
        round(max(score_data$Aim_Height, na.rm = TRUE), 2), "] ft")
message("Aim_Side range: [", round(min(score_data$Aim_Side, na.rm = TRUE), 2), ", ", 
        round(max(score_data$Aim_Side, na.rm = TRUE), 2), "] ft")
message("Any NA in Aim_Height: ", any(is.na(score_data$Aim_Height)))
message("Any NA in Aim_Side: ", any(is.na(score_data$Aim_Side)))

# 11. SAVE OUTPUTS
# ==============================================================================
message("\nSaving final scored data...")

# Save scored data
saveRDS(score_data, "C:/Users/aasmi/Costal Carolina/data_2024_scored_production.rds")

message("\n")
message("=")
message("COMPLETE")
message("=")
message("Outputs saved to: C:/Users/aasmi/Costal Carolina/")
message("  - data_2024_scored_production.rds")
message("  - model_height_production.rds")
message("  - model_side_production.rds")
message("  - scaling_params_production.rds")
message("  - model_data_pruned.rds")
message("  - model_data_full.rds")

# ===========================================
# 12. COMPUTE COMMAND+ LEADERBOARD
# ===========================================
message("\n")
message("=")
message("GENERATING COMMAND+ LEADERBOARD")
message("=")

command_plus <- score_data %>%
  group_by(PitcherId) %>%
  summarise(
    avg_miss = mean(Miss_Distance_Ft, na.rm = TRUE),
    median_miss = median(Miss_Distance_Ft, na.rm = TRUE),
    sd_miss = sd(Miss_Distance_Ft, na.rm = TRUE),
    n_pitches = n(),
    .groups = "drop"
  ) %>%
  mutate(
    # Scale to plus stat (100 = average, higher = better)
    Command_Plus = 100 - (avg_miss - mean(avg_miss)) / sd(avg_miss) * 10
  ) %>%
  arrange(desc(Command_Plus))

message("Command+ Leaderboard (Top 20):")
print(head(command_plus, 20))

message("\nCommand+ Leaderboard (Bottom 10):")
print(tail(command_plus, 10))

# Save leaderboard
saveRDS(command_plus, "C:/Users/aasmi/Costal Carolina/command_plus_leaderboard.rds")
message("\nLeaderboard saved to: C:/Users/aasmi/Costal Carolina/command_plus_leaderboard.rds")





# ===========================================
# COMMAND+ STABILITY ANALYSIS
# ===========================================
message("\n")
message("=")
message("COMMAND+ STABILITY ANALYSIS")
message("=")

# Split each pitcher's pitches into odd/even (or first half/second half)
stability_data <- score_data %>%
  group_by(PitcherId) %>%
  mutate(
    pitch_num = row_number(),
    half = ifelse(pitch_num <= n() / 2, "first", "second")
  ) %>%
  ungroup()

# Calculate Command+ for each half separately
command_by_half <- stability_data %>%
  group_by(PitcherId, half) %>%
  summarise(
    avg_miss = mean(Miss_Distance_Ft, na.rm = TRUE),
    n_pitches = n(),
    .groups = "drop"
  ) %>%
  pivot_wider(
    id_cols = PitcherId,
    names_from = half,
    values_from = c(avg_miss, n_pitches)
  ) %>%
  filter(!is.na(avg_miss_first) & !is.na(avg_miss_second))

# Function to calculate split-half correlation at different thresholds
calc_stability <- function(data, min_pitches_per_half) {
  filtered <- data %>%
    filter(n_pitches_first >= min_pitches_per_half & 
             n_pitches_second >= min_pitches_per_half)
  
  if (nrow(filtered) < 10) {
    return(data.frame(
      min_pitches = min_pitches_per_half * 2,  # total pitches
      correlation = NA,
      n_pitchers = nrow(filtered)
    ))
  }
  
  cor_val <- cor(filtered$avg_miss_first, filtered$avg_miss_second, 
                 use = "complete.obs")
  
  return(data.frame(
    min_pitches = min_pitches_per_half * 2,  # total pitches
    correlation = cor_val,
    n_pitchers = nrow(filtered)
  ))
}

# Test across range of thresholds
thresholds <- c(10, 25, 50, 75, 100, 150, 200, 250, 300, 400, 500, 600, 750, 1000, 1250, 1500)
stability_results <- bind_rows(lapply(thresholds / 2, function(x) calc_stability(command_by_half, x)))

message("\nSplit-Half Reliability by Minimum Pitch Count:")
message("(Correlation between 1st half and 2nd half Command+)")
message("")

# Print results row by row to avoid print issues
for (i in 1:nrow(stability_results)) {
  message(
    sprintf("Min pitches: %4d | Correlation: %5.3f | N pitchers: %4d",
            stability_results$min_pitches[i],
            ifelse(is.na(stability_results$correlation[i]), NA, stability_results$correlation[i]),
            stability_results$n_pitchers[i])
  )
}

# Find where correlation exceeds common thresholds
r_50 <- stability_results %>% filter(correlation >= 0.5) %>% slice(1) %>% pull(min_pitches)
r_70 <- stability_results %>% filter(correlation >= 0.7) %>% slice(1) %>% pull(min_pitches)

message("\n--- Stability Thresholds ---")
message("Correlation reaches 0.50 at: ", ifelse(length(r_50) > 0, paste0(r_50, " pitches"), "Not reached"))
message("Correlation reaches 0.70 at: ", ifelse(length(r_70) > 0, paste0(r_70, " pitches"), "Not reached"))

# Recommendation
recommended <- stability_results %>% 
  filter(correlation >= 0.5 & n_pitchers >= 50) %>% 
  slice(1) %>% 
  pull(min_pitches)

message("\nRecommended minimum: ", 
        ifelse(length(recommended) > 0, paste0(recommended, " pitches"), "Needs more data"))




# ===========================================
# STABILITY PLOT
# ===========================================
library(ggplot2)

stability_plot <- ggplot(stability_results, aes(x = min_pitches, y = correlation)) +
  geom_line(size = 1.2, color = "steelblue") +
  geom_point(aes(size = n_pitchers), color = "steelblue") +
  geom_hline(yintercept = 0.5, linetype = "dashed", color = "red", size = 0.8) +
  geom_hline(yintercept = 0.7, linetype = "dashed", color = "darkgreen", size = 0.8) +
  geom_vline(xintercept = 75, linetype = "dotted", color = "orange", size = 1) +
  annotate("text", x = 85, y = 0.35, label = "Recommended\n(75 pitches)", 
           hjust = 0, size = 3, color = "orange") +
  annotate("text", x = max(stability_results$min_pitches) - 100, y = 0.52, 
           label = "r = 0.50", color = "red", size = 3) +
  annotate("text", x = max(stability_results$min_pitches) - 100, y = 0.72, 
           label = "r = 0.70", color = "darkgreen", size = 3) +
  scale_size_continuous(name = "N Pitchers", range = c(2, 8)) +
  labs(
    title = "Command+ Stability Analysis",
    subtitle = "Split-half reliability by minimum pitch count threshold",
    x = "Minimum Total Pitches",
    y = "Split-Half Correlation (r)",
    caption = "Higher correlation = more stable/reliable metric"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "gray40"),
    axis.title = element_text(size = 11),
    legend.position = "right"
  ) +
  ylim(0, 1)

print(stability_plot)

# Save the plot
ggsave("C:/Users/aasmi/Costal Carolina/command_plus_stability_plot.png", 
       stability_plot, width = 10, height = 6, dpi = 300)
message("Plot saved to: C:/Users/aasmi/Costal Carolina/command_plus_stability_plot.png")
# ===========================================
# LEADERBOARD WITH NAMES
# ===========================================

# First create the filtered leaderboard
command_plus_filtered <- command_plus %>%
  filter(n_pitches >= 300) %>%
  arrange(desc(Command_Plus))

# Check what columns exist for pitcher names
message("Columns in score_data:")
print(names(score_data))
# ===========================================
# LEADERBOARD WITH NAMES AND TEAMS
# ===========================================

# Get unique pitcher info from data_2024 (already in environment)
pitcher_info <- data_2024 %>%
  select(PitcherId, Pitcher, PitcherTeam) %>%
  distinct() %>%
  group_by(PitcherId) %>%
  slice(1) %>%
  ungroup()

# Create filtered leaderboard with 300 pitch minimum
command_plus_filtered <- command_plus %>%
  filter(n_pitches >= 300) %>%
  left_join(pitcher_info, by = "PitcherId") %>%
  select(PitcherId, Pitcher, PitcherTeam, avg_miss, median_miss, sd_miss, n_pitches, Command_Plus) %>%
  arrange(desc(Command_Plus))

message("\n--- Command+ Leaderboard (min 300 pitches) ---")
message("N pitchers qualifying: ", nrow(command_plus_filtered))

message("\nTop 20:")
print(as.data.frame(head(command_plus_filtered, 20)))

message("\nBottom 10:")
print(as.data.frame(tail(command_plus_filtered, 10)))

# Save
saveRDS(command_plus_filtered, "C:/Users/aasmi/Costal Carolina/command_plus_leaderboard_filtered.rds")
write.csv(command_plus_filtered, "C:/Users/aasmi/Costal Carolina/command_plus_leaderboard.csv", row.names = FALSE)
message("\nLeaderboard saved as .rds and .csv")


# ===========================================
# COMMAND+ STABILIZATION (Correlation with Final Rating)
# ===========================================
message("\n")
message("=")
message("COMMAND+ STABILIZATION ANALYSIS")
message("=")

# Calculate final Command+ for each pitcher (using ALL their pitches)
final_command <- score_data %>%
  group_by(PitcherId) %>%
  summarise(
    final_avg_miss = mean(Miss_Distance_Ft, na.rm = TRUE),
    total_pitches = n(),
    .groups = "drop"
  )

# Function to calculate Command+ at a given pitch count
calc_command_at_n <- function(data, n_pitches) {
  early_command <- data %>%
    group_by(PitcherId) %>%
    slice_head(n = n_pitches) %>%
    summarise(
      early_avg_miss = mean(Miss_Distance_Ft, na.rm = TRUE),
      pitches_used = n(),
      .groups = "drop"
    ) %>%
    filter(pitches_used >= n_pitches)  # Only include pitchers with enough pitches
  
  return(early_command)
}

# Test across range of pitch counts
pitch_thresholds <- c(25, 50, 75, 100, 150, 200, 250, 300, 400, 500)

stabilization_results <- data.frame(
  n_pitches = integer(),
  correlation = numeric(),
  n_pitchers = integer()
)

for (n in pitch_thresholds) {
  early <- calc_command_at_n(score_data, n)
  
  # Join with final and calculate correlation
  combined <- early %>%
    inner_join(final_command %>% filter(total_pitches >= 300), by = "PitcherId")  # Only pitchers with 300+ total
  
  if (nrow(combined) >= 10) {
    cor_val <- cor(combined$early_avg_miss, combined$final_avg_miss, use = "complete.obs")
    
    stabilization_results <- bind_rows(stabilization_results, data.frame(
      n_pitches = n,
      correlation = cor_val,
      n_pitchers = nrow(combined)
    ))
  }
}

message("\nCorrelation with Final Season Command+ by Pitch Count:")
message("")

for (i in 1:nrow(stabilization_results)) {
  pct <- round(stabilization_results$correlation[i] * 100, 1)
  message(
    sprintf("Pitches: %4d | Correlation: %.1f%% | N pitchers: %4d",
            stabilization_results$n_pitches[i],
            pct,
            stabilization_results$n_pitchers[i])
  )
}

# Find key thresholds
r_80 <- stabilization_results %>% filter(correlation >= 0.80) %>% slice(1) %>% pull(n_pitches)
r_90 <- stabilization_results %>% filter(correlation >= 0.90) %>% slice(1) %>% pull(n_pitches)

message("\n--- Stabilization Thresholds ---")
message("Reaches 80% correlation at: ", ifelse(length(r_80) > 0, paste0(r_80, " pitches"), "Not reached"))
message("Reaches 90% correlation at: ", ifelse(length(r_90) > 0, paste0(r_90, " pitches"), "Not reached"))

# ===========================================
# STABILIZATION PLOT
# ===========================================
stabilization_plot <- ggplot(stabilization_results, aes(x = n_pitches, y = correlation * 100)) +
  geom_line(size = 1.2, color = "steelblue") +
  geom_point(aes(size = n_pitchers), color = "steelblue") +
  geom_hline(yintercept = 80, linetype = "dashed", color = "gray50", size = 0.8) +
  geom_hline(yintercept = 90, linetype = "dashed", color = "gray50", size = 0.8) +
  annotate("text", x = max(stabilization_results$n_pitches) - 30, y = 82, 
           label = "80%", color = "gray40", size = 3) +
  annotate("text", x = max(stabilization_results$n_pitches) - 30, y = 92, 
           label = "90%", color = "gray40", size = 3) +
  scale_size_continuous(name = "N Pitchers", range = c(2, 8)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(50, 100)) +
  labs(
    title = "Overall Command+ Stabilization",
    subtitle = "How many total pitches are needed for a reliable overall rating?",
    x = "Number of Pitches",
    y = "Correlation with Final Season Rating",
    caption = "Dashed lines show 80% and 90% correlation thresholds"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 10, color = "gray40"),
    axis.title = element_text(size = 11),
    legend.position = "right"
  )

print(stabilization_plot)

# Save the plot
ggsave("C:/Users/aasmi/Costal Carolina/command_plus_stabilization_plot.png", 
       stabilization_plot, width = 10, height = 6, dpi = 300)
message("\nPlot saved to: C:/Users/aasmi/Costal Carolina/command_plus_stabilization_plot.png")



# Get Coastal Carolina pitchers
coastal_pitchers <- command_plus_filtered %>%
  filter(grepl("Coastal", PitcherTeam, ignore.case = TRUE)) %>%
  arrange(desc(Command_Plus))

message("\n--- Coastal Carolina Command+ Leaderboard ---")
message("N pitchers: ", nrow(coastal_pitchers))
print(as.data.frame(coastal_pitchers))


# Coastal Carolina pitchers
coastal_names <- c(
  "Flukey, Cameron",
  "Kane, Connor",
  "Horn, Darin",
  "Carbone, Dominick",
  "Johnson, Hayden",
  "Appelman, Jaxon",
  "Jones, Luke"
)

coastal_pitchers <- command_plus_filtered %>%
  filter(Pitcher %in% coastal_names) %>%
  arrange(desc(Command_Plus))

message("\n--- Coastal Carolina Command+ ---")
print(as.data.frame(coastal_pitchers))

# If some are missing, check if they didn't meet 300 pitch minimum
missing <- coastal_names[!coastal_names %in% coastal_pitchers$Pitcher]
if (length(missing) > 0) {
  message("\nBelow 300 pitch threshold:")
  command_plus %>%
    left_join(pitcher_info, by = "PitcherId") %>%
    filter(Pitcher %in% missing) %>%
    select(Pitcher, avg_miss, n_pitches, Command_Plus) %>%
    print()
}