# ==============================================================================
# COMMAND+ V5 — STAGE 1: POPULATION MODEL (SCC)
# ==============================================================================
# Stage 1 fits a population-level model with NO pitcher random effects.
# This gives us:
#   - sigma estimates per pitch cluster x count (in feet)
#   - Population aim points per cluster x batter x count combination
#   - nu (Student-t degrees of freedom) posterior mean
#
# Stage 2 (run locally) takes these as fixed inputs and estimates each
# pitcher's individual aim deviation via per-pitcher MCMC.
#
# CHANGES FROM V4:
#   - Removed (1|pitcher_x_cluster) — handled in Stage 2
#   - MCMC (NUTS) instead of meanfield ADVI — feasible now (~400 params)
#   - Sampling strategy: cap per cluster x count x batter (no pitcher cap)
# ==============================================================================

.libPaths(c(Sys.getenv("R_LIBS_USER"), .libPaths()))
set.seed(42)

n_cores <- as.integer(Sys.getenv("NSLOTS", "4"))

message("=================================================================")
message("COMMAND+ V5 — STAGE 1 POPULATION MODEL (SCC)")
message("Job started: ", Sys.time())
message("Node: ", Sys.info()["nodename"])
message("Cores: ", n_cores)
message("=================================================================")

# ==============================================================================
# 1. LIBRARIES
# ==============================================================================
if (!require("tidyverse"))  install.packages("tidyverse",  repos = "http://cran.us.r-project.org")
if (!require("brms"))       install.packages("brms",       repos = "http://cran.us.r-project.org")
if (!require("cmdstanr"))   install.packages("cmdstanr",   repos = c("https://mc-stan.org/r-packages/", getOption("repos")))

library(tidyverse)
library(brms)
library(cmdstanr)

options(brms.backend = "cmdstanr")
cmdstanr::check_cmdstan_toolchain(fix = TRUE, quiet = TRUE)

# ==============================================================================
# 2. LOAD DATA
# ==============================================================================
data_path <- "~/coastal_carolina/data/data_2024_clustered.rds"
if (!file.exists(data_path)) stop("Data not found: ", data_path)

message("Loading data...")
data_2024 <- readRDS(data_path)
message("Rows: ", nrow(data_2024))

# ==============================================================================
# 3. PREPROCESSING
# ==============================================================================
message("Preprocessing...")

model_data <- data_2024 %>%
  mutate(
    PlateLocHeight = as.numeric(PlateLocHeight),
    PlateLocSide   = as.numeric(PlateLocSide),
    Balls          = as.numeric(Balls),
    Strikes        = as.numeric(Strikes),
    Count          = factor(paste0(Balls, "-", Strikes)),
    BatterSide     = factor(BatterSide),
    pitch_cluster  = factor(pitch_cluster),
    PitcherId      = factor(PitcherId)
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

# ==============================================================================
# 4. PRUNING — clusters and counts only (no pitcher threshold for Stage 1)
# ==============================================================================
message("Pruning clusters and counts...")

cluster_counts  <- model_data %>% count(pitch_cluster)
common_clusters <- cluster_counts %>% filter(n >= 500) %>% pull(pitch_cluster)

count_counts  <- model_data %>% count(Count)
common_counts <- count_counts %>% filter(n >= 200) %>% pull(Count)

model_data_pruned <- model_data %>%
  filter(
    pitch_cluster %in% common_clusters,
    Count         %in% common_counts
  ) %>%
  mutate(
    pitch_cluster = droplevels(pitch_cluster),
    Count         = droplevels(Count),
    BatterSide    = droplevels(BatterSide)
  )

message("Clusters: ", n_distinct(model_data$pitch_cluster), " -> ", n_distinct(model_data_pruned$pitch_cluster))
message("Counts:   ", n_distinct(model_data$Count),         " -> ", n_distinct(model_data_pruned$Count))
message("Rows:     ", nrow(model_data), " -> ", nrow(model_data_pruned))

# ==============================================================================
# 5. SAMPLING — cap per cluster x count x batter, no pitcher cap
# Stage 1 only needs to estimate population effects, so balance groups.
# ==============================================================================
message("Sampling: cap 30 per cluster x count x batter...")
set.seed(42)

model_data_pruned <- model_data_pruned %>%
  group_by(pitch_cluster, Count, BatterSide) %>%
  slice_sample(n = 30, replace = FALSE) %>%
  ungroup()

message("After cap: ", nrow(model_data_pruned), " rows.")

# ==============================================================================
# 6. INTERACTION COLUMNS
# ==============================================================================
model_data_pruned <- model_data_pruned %>%
  mutate(
    cluster_x_batter = interaction(pitch_cluster, BatterSide, drop = TRUE, sep = ":"),
    cluster_x_count  = interaction(pitch_cluster, Count,       drop = TRUE, sep = ":")
  )

message("cluster_x_batter levels: ", n_distinct(model_data_pruned$cluster_x_batter))
message("cluster_x_count levels:  ", n_distinct(model_data_pruned$cluster_x_count))

# ==============================================================================
# 7. STANDARDIZE
# ==============================================================================
height_mean <- mean(model_data_pruned$PlateLocHeight)
height_sd   <- sd(model_data_pruned$PlateLocHeight)
side_mean   <- mean(model_data_pruned$PlateLocSide)
side_sd     <- sd(model_data_pruned$PlateLocSide)

model_data_pruned <- model_data_pruned %>%
  mutate(
    PlateLocHeight_z = (PlateLocHeight - height_mean) / height_sd,
    PlateLocSide_z   = (PlateLocSide   - side_mean)   / side_sd
  )

message("Height: mean=", round(height_mean, 3), " sd=", round(height_sd, 3))
message("Side:   mean=", round(side_mean,   3), " sd=", round(side_sd,   3))

# ==============================================================================
# 8. PRIORS
# Same empirical taus as V4, minus pitcher_x_cluster prior.
# ==============================================================================
priors_height <- c(
  prior(normal(0, 0.2),    class = Intercept),
  prior(normal(0, 0.5),    class = b),
  prior(normal(0, 0.3),    class = b,         dpar = sigma),
  prior(normal(0, 0.3),    class = Intercept, dpar = sigma),
  prior(exponential(2.54), class = sd, group = cluster_x_batter),
  prior(exponential(9.80), class = sd, group = Count),
  prior(exponential(10.0), class = sd, group = cluster_x_count),
  prior(gamma(5, 0.9),     class = nu)
)

priors_side <- c(
  prior(normal(0, 0.2),     class = Intercept),
  prior(normal(0, 0.5),     class = b),
  prior(normal(0, 0.3),     class = b,         dpar = sigma),
  prior(normal(0, 0.3),     class = Intercept, dpar = sigma),
  prior(exponential(1.89),  class = sd, group = cluster_x_batter),
  prior(exponential(10.75), class = sd, group = Count),
  prior(exponential(10.0),  class = sd, group = cluster_x_count),
  prior(gamma(5, 0.9),      class = nu)
)

# ==============================================================================
# 9. FORMULA — no pitcher_x_cluster
# ==============================================================================
formula_height <- bf(
  PlateLocHeight_z ~ 1 + BatterSide +
    (1 | cluster_x_batter) +
    (1 | Count)             +
    (1 | cluster_x_count),
  sigma ~ pitch_cluster + Count
)

formula_side <- bf(
  PlateLocSide_z ~ 1 + BatterSide +
    (1 | cluster_x_batter) +
    (1 | Count)             +
    (1 | cluster_x_count),
  sigma ~ pitch_cluster + Count
)

# ==============================================================================
# 10. FIT MODELS — MCMC (NUTS)
# ~400 params, feasible without pitcher RE
# ==============================================================================
message("=================================================================")
message("FITTING HEIGHT MODEL — MCMC")
message("Started: ", Sys.time())

t0 <- Sys.time()
model_height <- brm(
  formula   = formula_height,
  data      = model_data_pruned,
  family    = student(),
  prior     = priors_height,
  chains    = 4,
  iter      = 2000,
  warmup    = 1000,
  cores     = min(4, n_cores),
  adapt_delta = 0.95,
  seed      = 42,
  file      = "~/coastal_carolina/output/model_height_v5"
)
message("Height model done in ", round(difftime(Sys.time(), t0, units = "hours"), 2), " hours.")

message("=================================================================")
message("FITTING SIDE MODEL — MCMC")
message("Started: ", Sys.time())

t0 <- Sys.time()
model_side <- brm(
  formula   = formula_side,
  data      = model_data_pruned,
  family    = student(),
  prior     = priors_side,
  chains    = 4,
  iter      = 2000,
  warmup    = 1000,
  cores     = min(4, n_cores),
  adapt_delta = 0.95,
  seed      = 42,
  file      = "~/coastal_carolina/output/model_side_v5"
)
message("Side model done in ", round(difftime(Sys.time(), t0, units = "hours"), 2), " hours.")

# ==============================================================================
# 11. DIAGNOSTICS
# ==============================================================================
message("--- HEIGHT MODEL SUMMARY ---")
tryCatch(print(summary(model_height)), error = function(e) message(e$message))
message("--- SIDE MODEL SUMMARY ---")
tryCatch(print(summary(model_side)), error = function(e) message(e$message))

# ==============================================================================
# 12. EXTRACT POPULATION COEFFICIENTS
# ==============================================================================
message("Extracting population coefficients...")

extract_ranef <- function(model, group) {
  re <- ranef(model)[[group]]
  if (is.null(re)) return(setNames(numeric(0), character(0)))
  vals <- re[, , "Intercept"][, "Estimate"]
  names(vals) <- rownames(re[, , "Intercept"])
  vals
}

# Height
fixef_h           <- fixef(model_height)[, "Estimate"]
cxb_eff_h         <- extract_ranef(model_height, "cluster_x_batter")
count_eff_h       <- extract_ranef(model_height, "Count")
cxc_eff_h         <- extract_ranef(model_height, "cluster_x_count")
sigma_fixef_h     <- fixef(model_height, dpar = "sigma")[, "Estimate"]

# Side
fixef_s           <- fixef(model_side)[, "Estimate"]
cxb_eff_s         <- extract_ranef(model_side, "cluster_x_batter")
count_eff_s       <- extract_ranef(model_side, "Count")
cxc_eff_s         <- extract_ranef(model_side, "cluster_x_count")
sigma_fixef_s     <- fixef(model_side, dpar = "sigma")[, "Estimate"]

# nu posterior means
nu_h <- mean(as_draws_df(model_height)$nu)
nu_s <- mean(as_draws_df(model_side)$nu)
message("nu posterior mean — height: ", round(nu_h, 3), "  side: ", round(nu_s, 3))

# ==============================================================================
# 13. BUILD SIGMA LOOKUP TABLE (feet)
# ==============================================================================
message("Building sigma lookup...")

cluster_levels <- levels(model_data_pruned$pitch_cluster)
count_levels   <- levels(model_data_pruned$Count)

make_sigma_lookup <- function(sigma_fixef, cluster_levels, count_levels, scale_sd) {
  sigma_only <- sigma_fixef[grepl("^sigma_", names(sigma_fixef))]
  names(sigma_only) <- sub("^sigma_", "", names(sigma_only))
  sigma_fixef <- sigma_only

  intercept <- unname(sigma_fixef["Intercept"])
  if (is.na(intercept)) { warning("Intercept missing"); intercept <- 0 }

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

sigma_h_tbl <- make_sigma_lookup(sigma_fixef_h, cluster_levels, count_levels, height_sd)
sigma_s_tbl <- make_sigma_lookup(sigma_fixef_s, cluster_levels, count_levels, side_sd)

sigma_lookup <- sigma_h_tbl %>%
  select(pitch_cluster, Count, sigma_height = sigma) %>%
  left_join(sigma_s_tbl %>% select(pitch_cluster, Count, sigma_side = sigma),
            by = c("pitch_cluster", "Count"))

message("Sigma lookup: ", nrow(sigma_lookup), " cells")
message("sigma_height range: [", round(min(sigma_lookup$sigma_height), 3),
        ", ", round(max(sigma_lookup$sigma_height), 3), "]")
message("sigma_side range:   [", round(min(sigma_lookup$sigma_side), 3),
        ", ", round(max(sigma_lookup$sigma_side), 3), "]")

# ==============================================================================
# 14. SAVE ALL OUTPUTS FOR STAGE 2
# ==============================================================================
message("Saving Stage 1 outputs...")

saveRDS(model_height,      "~/coastal_carolina/output/model_height_v5.rds")
saveRDS(model_side,        "~/coastal_carolina/output/model_side_v5.rds")
saveRDS(model_data_pruned, "~/coastal_carolina/output/model_data_pruned_v5.rds")
saveRDS(model_data,        "~/coastal_carolina/output/model_data_full_v5.rds")
saveRDS(sigma_lookup,      "~/coastal_carolina/output/sigma_lookup_v5.rds")

# Population coefficients needed by Stage 2 to compute mu_pop per pitch
pop_coef_h <- list(
  fixef         = fixef_h,
  cluster_batter = cxb_eff_h,
  count          = count_eff_h,
  cluster_count  = cxc_eff_h
)
pop_coef_s <- list(
  fixef          = fixef_s,
  cluster_batter = cxb_eff_s,
  count          = count_eff_s,
  cluster_count  = cxc_eff_s
)
saveRDS(pop_coef_h, "~/coastal_carolina/output/pop_coef_height_v5.rds")
saveRDS(pop_coef_s, "~/coastal_carolina/output/pop_coef_side_v5.rds")

scaling_params <- list(
  height_mean     = height_mean,
  height_sd       = height_sd,
  side_mean       = side_mean,
  side_sd         = side_sd,
  common_clusters = common_clusters,
  common_counts   = common_counts,
  nu_h            = nu_h,
  nu_s            = nu_s
)
saveRDS(scaling_params, "~/coastal_carolina/output/scaling_params_v5.rds")

message("All Stage 1 outputs saved to ~/coastal_carolina/output/")
message("Files needed by Stage 2:")
message("  scaling_params_v5.rds")
message("  sigma_lookup_v5.rds")
message("  pop_coef_height_v5.rds")
message("  pop_coef_side_v5.rds")
message("Job completed: ", Sys.time())
