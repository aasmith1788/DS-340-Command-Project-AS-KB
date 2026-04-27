# ==============================================================================
# COMMAND+ V5 — STAGE 2: PER-PITCHER AIM ESTIMATION (LOCAL)
# ==============================================================================
# Runs locally in RStudio after downloading Stage 1 outputs from SCC.
#
# For each pitcher, fits a small Bayesian model (via cmdstanr) to estimate
# their aim deviation per pitch_cluster x BatterSide combination.
# Each pitcher model has at most 14 parameters — NUTS converges in seconds.
#
# Workflow:
#   1. Load Stage 1 population coefficients and sigma lookup
#   2. For each qualifying pitcher, compute their residuals from the
#      population aim (mu_pop = Stage 1 prediction without pitcher RE)
#   3. Run Stan model to estimate aim deviations (delta) per cluster x batter
#   4. aim_point = mu_pop + delta — truly pitcher-specific
#   5. miss = actual - aim_point, then Command+
#
# Before running: download from SCC ~/coastal_carolina/output/ to STAGE1_DIR:
#   scaling_params_v5.rds
#   sigma_lookup_v5.rds
#   pop_coef_height_v5.rds
#   pop_coef_side_v5.rds
# ==============================================================================

library(tidyverse)
library(cmdstanr)

# ==============================================================================
# PATHS
# ==============================================================================
STAGE1_DIR  <- "C:/Users/aasmi/Costal Carolina/Iteration 5"   # where Stage 1 outputs land
DATA_PATH   <- "C:/Users/aasmi/Costal Carolina/initial results/data_2024_clustered.rds"
STAN_MODEL  <- "C:/Users/aasmi/Costal Carolina/Player Projection - Tranfer Portal/V5/pitcher_aim_stage2.stan"
OUT_DIR     <- "C:/Users/aasmi/Costal Carolina/Iteration 5"

# ==============================================================================
# 1. LOAD STAGE 1 OUTPUTS
# ==============================================================================
message("Loading Stage 1 outputs...")

scaling  <- readRDS(file.path(STAGE1_DIR, "scaling_params_v5.rds"))
sigma_lk <- readRDS(file.path(STAGE1_DIR, "sigma_lookup_v5.rds"))
pop_h    <- readRDS(file.path(STAGE1_DIR, "pop_coef_height_v5.rds"))
pop_s    <- readRDS(file.path(STAGE1_DIR, "pop_coef_side_v5.rds"))

height_mean     <- scaling$height_mean
height_sd       <- scaling$height_sd
side_mean       <- scaling$side_mean
side_sd         <- scaling$side_sd
common_clusters <- scaling$common_clusters
common_counts   <- scaling$common_counts
nu_h            <- scaling$nu_h
nu_s            <- scaling$nu_s

message("Stage 1 nu estimates — height: ", round(nu_h, 3), "  side: ", round(nu_s, 3))

# ==============================================================================
# 2. LOAD AND PREP FULL 2024 DATA
# ==============================================================================
message("Loading full 2024 data...")
data_2024 <- readRDS(DATA_PATH)

model_data <- data_2024 %>%
  mutate(
    PlateLocHeight = as.numeric(PlateLocHeight),
    PlateLocSide   = as.numeric(PlateLocSide),
    Balls          = as.numeric(Balls),
    Strikes        = as.numeric(Strikes),
    Count          = paste0(Balls, "-", Strikes),
    BatterSide     = as.character(BatterSide),
    pitch_cluster  = as.character(pitch_cluster),
    PitcherId      = as.character(PitcherId)
  ) %>%
  filter(
    !is.na(PlateLocHeight), !is.na(PlateLocSide),
    !is.na(pitch_cluster),  !is.na(BatterSide),
    !is.na(PitcherId),      !is.na(GameID),
    BatterSide %in% c("Left", "Right"),
    !is.na(Count),
    pitch_cluster %in% common_clusters,
    Count         %in% common_counts
  ) %>%
  select(GameID, PitcherId, Pitcher, PitcherTeam, Date, Time,
         pitch_cluster, Count, BatterSide,
         PlateLocHeight, PlateLocSide)

# Pitcher-level pruning (same thresholds as V4)
pitcher_counts <- model_data %>% count(PitcherId)
common_pitchers <- pitcher_counts %>% filter(n >= 700) %>% pull(PitcherId)

pitcher_cluster_counts <- model_data %>%
  filter(PitcherId %in% common_pitchers) %>%
  count(PitcherId, pitch_cluster)
valid_pc <- pitcher_cluster_counts %>%
  filter(n >= 20) %>%
  mutate(key = paste0(PitcherId, ":", pitch_cluster))

model_data <- model_data %>%
  filter(PitcherId %in% common_pitchers) %>%
  mutate(pc_key = paste0(PitcherId, ":", pitch_cluster)) %>%
  filter(pc_key %in% valid_pc$key) %>%
  select(-pc_key)

message("Qualifying pitchers: ", n_distinct(model_data$PitcherId))
message("Total pitches to score: ", nrow(model_data))

# ==============================================================================
# 3. POPULATION AIM POINT FUNCTION
# Computes mu_pop (feet) for each pitch using Stage 1 coefficients.
# ==============================================================================
safe_lookup <- function(key, table) {
  result <- table[key]
  result[is.na(result)] <- 0
  unname(result)
}

compute_mu_pop <- function(df, pop_coef, scale_mean, scale_sd) {
  cxb_key <- paste0(df$pitch_cluster, ":", df$BatterSide)
  cxc_key <- paste0(df$pitch_cluster, ":", df$Count)

  mu_z <- pop_coef$fixef["Intercept"] +
    pop_coef$fixef["BatterSideRight"] * (df$BatterSide == "Right") +
    safe_lookup(cxb_key,               pop_coef$cluster_batter) +
    safe_lookup(df$Count,              pop_coef$count) +
    safe_lookup(cxc_key,               pop_coef$cluster_count)

  mu_z * scale_sd + scale_mean
}

# ==============================================================================
# 4. COMPILE STAN MODEL (once)
# ==============================================================================
message("Compiling Stan model...")
stan_model <- cmdstan_model(STAN_MODEL)
message("Stan model compiled.")

# Empirical tau prior: ~0.3 ft between-pitcher SD of aim deviations
# exponential(3) => mean = 0.33 ft, consistent with V4 empirical tau
TAU_RATE <- 3.0

# ==============================================================================
# 5. PER-PITCHER STAGE 2 LOOP
# ==============================================================================
pitcher_ids <- sort(unique(model_data$PitcherId))
n_pitchers  <- length(pitcher_ids)
message("Running Stage 2 for ", n_pitchers, " pitchers...")

# Collect aim deviations: pitcher x cluster x batter -> delta_h, delta_s
aim_deviations <- vector("list", n_pitchers)

for (i in seq_along(pitcher_ids)) {
  pid  <- pitcher_ids[i]
  pdat <- model_data %>% filter(PitcherId == pid)

  # Join sigma lookup
  pdat <- pdat %>%
    left_join(sigma_lk, by = c("pitch_cluster", "Count")) %>%
    filter(!is.na(sigma_height), !is.na(sigma_side))

  if (nrow(pdat) == 0) next

  # Population predictions
  pdat$mu_pop_h <- compute_mu_pop(pdat, pop_h, height_mean, height_sd)
  pdat$mu_pop_s <- compute_mu_pop(pdat, pop_s, side_mean,   side_sd)

  # Residuals from population
  pdat$resid_h <- pdat$PlateLocHeight - pdat$mu_pop_h
  pdat$resid_s <- pdat$PlateLocSide   - pdat$mu_pop_s

  # Group index: cluster x batter combos for this pitcher
  pdat$group_key <- paste0(pdat$pitch_cluster, ":", pdat$BatterSide)
  group_levels   <- sort(unique(pdat$group_key))
  K              <- length(group_levels)

  if (K == 0) next

  pdat$g <- match(pdat$group_key, group_levels)

  # --- Height model ---
  stan_data_h <- list(
    N        = nrow(pdat),
    K        = K,
    y_resid  = pdat$resid_h,
    g        = pdat$g,
    sigma    = pdat$sigma_height,
    nu       = nu_h,
    tau_rate = TAU_RATE
  )

  fit_h <- tryCatch(
    stan_model$sample(
      data            = stan_data_h,
      chains          = 2,
      iter_warmup     = 500,
      iter_sampling   = 500,
      refresh         = 0,
      show_messages   = FALSE,
      seed            = 42
    ),
    error = function(e) { message("  [", pid, "] height model failed: ", e$message); NULL }
  )

  # --- Side model ---
  stan_data_s <- list(
    N        = nrow(pdat),
    K        = K,
    y_resid  = pdat$resid_s,
    g        = pdat$g,
    sigma    = pdat$sigma_side,
    nu       = nu_s,
    tau_rate = TAU_RATE
  )

  fit_s <- tryCatch(
    stan_model$sample(
      data            = stan_data_s,
      chains          = 2,
      iter_warmup     = 500,
      iter_sampling   = 500,
      refresh         = 0,
      show_messages   = FALSE,
      seed            = 42
    ),
    error = function(e) { message("  [", pid, "] side model failed: ", e$message); NULL }
  )

  if (is.null(fit_h) || is.null(fit_s)) next

  # Extract posterior means of delta
  draws_h <- fit_h$draws("delta", format = "matrix")
  draws_s <- fit_s$draws("delta", format = "matrix")

  delta_h <- colMeans(draws_h)
  delta_s <- colMeans(draws_s)

  aim_deviations[[i]] <- tibble(
    PitcherId  = pid,
    group_key  = group_levels,
    delta_h    = delta_h,
    delta_s    = delta_s
  )

  if (i %% 25 == 0 || i == n_pitchers) {
    message(sprintf("  [%d / %d] pitcher %s done", i, n_pitchers, pid))
  }
}

aim_dev_tbl <- bind_rows(aim_deviations) %>%
  separate(group_key, into = c("pitch_cluster", "BatterSide"), sep = ":", extra = "merge")

message("Stage 2 complete. Aim deviations estimated for ",
        n_distinct(aim_dev_tbl$PitcherId), " pitchers.")

# ==============================================================================
# 6. SCORE ALL PITCHES
# aim_h = mu_pop_h + delta_h[pitcher x cluster x batter]
# ==============================================================================
message("Scoring all pitches...")

score_data <- model_data %>%
  left_join(sigma_lk, by = c("pitch_cluster", "Count")) %>%
  filter(!is.na(sigma_height), !is.na(sigma_side))

score_data$mu_pop_h <- compute_mu_pop(score_data, pop_h, height_mean, height_sd)
score_data$mu_pop_s <- compute_mu_pop(score_data, pop_s, side_mean,   side_sd)

score_data <- score_data %>%
  left_join(aim_dev_tbl, by = c("PitcherId", "pitch_cluster", "BatterSide")) %>%
  mutate(
    delta_h = replace_na(delta_h, 0),
    delta_s = replace_na(delta_s, 0),

    Aim_Height = mu_pop_h + delta_h,
    Aim_Side   = mu_pop_s + delta_s,

    Miss_Distance_Ft = sqrt(
      (PlateLocHeight - Aim_Height)^2 +
      (PlateLocSide   - Aim_Side)^2
    ),

    Miss_Height_Z = (PlateLocHeight - Aim_Height) / sigma_height,
    Miss_Side_Z   = (PlateLocSide   - Aim_Side)   / sigma_side,

    Miss_Distance_Standardized = sqrt(Miss_Height_Z^2 + Miss_Side_Z^2)
  )

message("Scored ", nrow(score_data), " pitches.")

# ==============================================================================
# 7. COMMAND+ LEADERBOARD
# ==============================================================================
message("Building Command+ leaderboard...")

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
    avg_miss_std  = mean(Miss_Distance_Standardized, na.rm = TRUE),
    sd_miss_raw   = sd(Miss_Distance_Ft,             na.rm = TRUE),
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
         avg_miss_raw, avg_miss_std, sd_miss_raw, sd_miss_std,
         n_pitches, Command_Plus_Raw, Command_Plus_Adj) %>%
  arrange(desc(Command_Plus_Adj))

command_plus_filtered <- command_plus %>% filter(n_pitches >= 300)

message("Qualifying pitchers (>=300 pitches): ", nrow(command_plus_filtered))
message("\nTop 10:")
print(as.data.frame(head(command_plus_filtered %>%
  select(Pitcher, PitcherTeam, n_pitches, Command_Plus_Raw, Command_Plus_Adj), 10)))

# ==============================================================================
# 8. SAVE
# ==============================================================================
saveRDS(score_data,              file.path(OUT_DIR, "data_2024_scored_v5.rds"))
saveRDS(command_plus,            file.path(OUT_DIR, "command_plus_all_v5.rds"))
saveRDS(command_plus_filtered,   file.path(OUT_DIR, "command_plus_filtered_v5.rds"))
saveRDS(aim_dev_tbl,             file.path(OUT_DIR, "pitcher_aim_deviations_v5.rds"))
write.csv(command_plus_filtered, file.path(OUT_DIR, "command_plus_leaderboard_v5.csv"),
          row.names = FALSE)

message("All outputs saved to: ", OUT_DIR)
message("Stage 2 complete: ", Sys.time())
