# ==============================================================================
# COMMAND+ V5 — STAGE 2: PER-PITCHER AIM ESTIMATION (LOCAL) — 2023 SEASON
# ==============================================================================
# Same architecture as 2024 V5 Stage 2.
# Runs locally after downloading Stage 1 outputs from SCC.
#
# Before running — download these from SCC ~/coastal_carolina/output_2023/
# to your local "2023 Results/" folder:
#   scaling_params_2023_v5.rds
#   sigma_lookup_2023_v5.rds
#   pop_coef_height_2023_v5.rds
#   pop_coef_side_2023_v5.rds
# ==============================================================================

library(tidyverse)
library(cmdstanr)

# ==============================================================================
# PATHS
# ==============================================================================
STAGE1_DIR <- "C:/Users/aasmi/Costal Carolina/2023 Results"
DATA_PATH  <- "C:/Users/aasmi/Costal Carolina/initial results/data_2023_clustered.rds"
STAN_MODEL <- "C:/Users/aasmi/Costal Carolina/Player Projection - Tranfer Portal/V5/pitcher_aim_stage2.stan"
OUT_DIR    <- "C:/Users/aasmi/Costal Carolina/2023 Results"

dir.create(OUT_DIR,                           showWarnings = FALSE, recursive = TRUE)
dir.create(file.path(OUT_DIR, "diagnostics"), showWarnings = FALSE)

# ==============================================================================
# 1. LOAD STAGE 1 OUTPUTS
# ==============================================================================
message("Loading Stage 1 outputs...")

scaling  <- readRDS(file.path(STAGE1_DIR, "scaling_params_2023_v5.rds"))
sigma_lk <- readRDS(file.path(STAGE1_DIR, "sigma_lookup_2023_v5.rds"))
pop_h    <- readRDS(file.path(STAGE1_DIR, "pop_coef_height_2023_v5.rds"))
pop_s    <- readRDS(file.path(STAGE1_DIR, "pop_coef_side_2023_v5.rds"))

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
# 2. LOAD AND PREP FULL 2023 DATA
# ==============================================================================
message("Loading full 2023 data...")
data_2023 <- readRDS(DATA_PATH)

model_data <- data_2023 %>%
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

# Pitcher-level pruning
pitcher_counts  <- model_data %>% count(PitcherId)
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
    safe_lookup(cxb_key,      pop_coef$cluster_batter) +
    safe_lookup(df$Count,     pop_coef$count) +
    safe_lookup(cxc_key,      pop_coef$cluster_count)

  mu_z * scale_sd + scale_mean
}

# ==============================================================================
# 4. COMPILE STAN MODEL (once)
# ==============================================================================
message("Compiling Stan model...")
stan_model <- cmdstan_model(STAN_MODEL)
message("Stan model compiled.")

TAU_RATE <- 3.0  # exponential(3) => prior mean 0.33 ft

# ==============================================================================
# 5. PER-PITCHER STAGE 2 LOOP
# ==============================================================================
pitcher_ids <- sort(unique(model_data$PitcherId))
n_pitchers  <- length(pitcher_ids)
message("Running Stage 2 for ", n_pitchers, " pitchers...")

aim_deviations <- vector("list", n_pitchers)

for (i in seq_along(pitcher_ids)) {
  pid  <- pitcher_ids[i]
  pdat <- model_data %>% filter(PitcherId == pid)

  pdat <- pdat %>%
    left_join(sigma_lk, by = c("pitch_cluster", "Count")) %>%
    filter(!is.na(sigma_height), !is.na(sigma_side))

  if (nrow(pdat) == 0) next

  pdat$mu_pop_h <- compute_mu_pop(pdat, pop_h, height_mean, height_sd)
  pdat$mu_pop_s <- compute_mu_pop(pdat, pop_s, side_mean,   side_sd)

  pdat$resid_h <- pdat$PlateLocHeight - pdat$mu_pop_h
  pdat$resid_s <- pdat$PlateLocSide   - pdat$mu_pop_s

  pdat$group_key <- paste0(pdat$pitch_cluster, ":", pdat$BatterSide)
  group_levels   <- sort(unique(pdat$group_key))
  K              <- length(group_levels)

  if (K == 0) next

  pdat$g <- match(pdat$group_key, group_levels)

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
      data          = stan_data_h,
      chains        = 2,
      iter_warmup   = 500,
      iter_sampling = 500,
      refresh       = 0,
      show_messages = FALSE,
      seed          = 42
    ),
    error = function(e) { message("  [", pid, "] height model failed: ", e$message); NULL }
  )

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
      data          = stan_data_s,
      chains        = 2,
      iter_warmup   = 500,
      iter_sampling = 500,
      refresh       = 0,
      show_messages = FALSE,
      seed          = 42
    ),
    error = function(e) { message("  [", pid, "] side model failed: ", e$message); NULL }
  )

  if (is.null(fit_h) || is.null(fit_s)) next

  draws_h <- fit_h$draws("delta", format = "matrix")
  draws_s <- fit_s$draws("delta", format = "matrix")

  aim_deviations[[i]] <- tibble(
    PitcherId = pid,
    group_key = group_levels,
    delta_h   = colMeans(draws_h),
    delta_s   = colMeans(draws_s)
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

pitcher_info <- data_2023 %>%
  select(PitcherId, Pitcher, PitcherTeam) %>%
  distinct() %>%
  group_by(PitcherId) %>%
  slice(1) %>%
  ungroup()

command_plus <- score_data %>%
  group_by(PitcherId) %>%
  summarise(
    avg_miss_raw = mean(Miss_Distance_Ft,           na.rm = TRUE),
    avg_miss_std = mean(Miss_Distance_Standardized, na.rm = TRUE),
    sd_miss_raw  = sd(Miss_Distance_Ft,             na.rm = TRUE),
    sd_miss_std  = sd(Miss_Distance_Standardized,   na.rm = TRUE),
    n_pitches    = n(),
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
saveRDS(score_data,            file.path(OUT_DIR, "data_2023_scored_v5.rds"))
saveRDS(command_plus,          file.path(OUT_DIR, "command_plus_all_2023_v5.rds"))
saveRDS(command_plus_filtered, file.path(OUT_DIR, "command_plus_filtered_2023_v5.rds"))
saveRDS(aim_dev_tbl,           file.path(OUT_DIR, "pitcher_aim_deviations_2023_v5.rds"))
write.csv(command_plus_filtered, file.path(OUT_DIR, "command_plus_leaderboard_2023_v5.csv"),
          row.names = FALSE)

message("All outputs saved to: ", OUT_DIR)
message("Stage 2 complete: ", Sys.time())
