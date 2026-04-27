# ==============================================================================
# COMMAND+ V5 VALIDATION SCRIPT
# ==============================================================================
# Validates V5 Command+ scores against actual performance metrics.
#
# METRICS:
#   - K% (strikeout rate)
#   - BB% (walk rate)
#   - RV/100 (run value per 100 pitches)
#   - ERA / FIP (from TruMedia)
#
# ANALYSIS:
#   - Descriptive: 2024 Command+ vs 2024 metrics (same-year)
#   - Predictive:  2024 Command+ vs 2025 metrics (year-over-year)
#   - Baselines:   BB%, K-BB%, RV/100, ERA, FIP year-to-year stability
# ==============================================================================

set.seed(42)

library(DBI)
library(RSQLite)
library(tidyverse)

# ==============================================================================
# PATHS
# ==============================================================================
db_path           <- "C:/Users/aasmi/Costal Carolina/initial results/trackman.db"
command_plus_path <- "C:/Users/aasmi/Costal Carolina/Iteration 5/command_plus_filtered_v5.rds"
output_path       <- "C:/Users/aasmi/Costal Carolina/Iteration 5/"

STATS_2024 <- file.path(output_path, "pitcher_stats_2024_v5.rds")
STATS_2025 <- file.path(output_path, "pitcher_stats_2025_v5.rds")

# ==============================================================================
# LOAD DATA FROM SQLITE
# ==============================================================================
message("Connecting to database...")
con <- dbConnect(SQLite(), db_path)

message("Loading 2024 data...")
data_2024 <- dbGetQuery(con, "SELECT * FROM pitches WHERE Date LIKE '2024%'")
message("  Loaded ", nrow(data_2024), " pitches")

message("Loading 2025 data...")
data_2025 <- dbGetQuery(con, "SELECT * FROM pitches WHERE Date LIKE '2025%'")
message("  Loaded ", nrow(data_2025), " pitches")

dbDisconnect(con)

data_2024 <- data_2024 %>%
  filter(!is.na(PitcherTeam), !is.na(BatterTeam),
         PitcherTeam != "", BatterTeam != "",
         PitcherTeam != BatterTeam)

data_2025 <- data_2025 %>%
  filter(!is.na(PitcherTeam), !is.na(BatterTeam),
         PitcherTeam != "", BatterTeam != "",
         PitcherTeam != BatterTeam)

message("After filtering: 2024 = ", nrow(data_2024), " | 2025 = ", nrow(data_2025))

# ==============================================================================
# RUN VALUE CALCULATION
# ==============================================================================
calculate_run_values <- function(df, year_label = "") {
  message("Calculating run values for ", year_label, "...")
  df <- df %>%
    mutate(
      Balls      = as.integer(Balls),
      Strikes    = as.integer(Strikes),
      Outs       = as.integer(Outs),
      RunsScored = as.numeric(RunsScored),
      RunsScored = ifelse(is.na(RunsScored), 0, RunsScored),
      begin_Ball   = Balls,   begin_Strike = Strikes, begin_Outs = Outs,
      end_Ball     = Balls,   end_Strike   = Strikes, end_Outs   = Outs
    )

  simple_RE <- df %>%
    filter(!is.na(GameID), !is.na(Inning), !is.na(`Top/Bottom`)) %>%
    group_by(GameID, Inning, `Top/Bottom`) %>%
    mutate(cumulative_runs = cumsum(RunsScored),
           total_runs      = max(cumulative_runs),
           runs_remaining  = total_runs - cumulative_runs) %>%
    ungroup() %>%
    filter(begin_Ball < 4, begin_Strike < 3, begin_Outs < 3) %>%
    group_by(begin_Ball, begin_Strike, begin_Outs) %>%
    summarise(run_expectancy = round(mean(runs_remaining, na.rm = TRUE), 4), .groups = "drop")

  message("  Built RE matrix with ", nrow(simple_RE), " count states")

  df <- df %>%
    mutate(
      end_Outs = case_when(
        !is.na(OutsOnPlay) & OutsOnPlay >= 1 ~ begin_Outs + as.integer(OutsOnPlay),
        TRUE ~ end_Outs),
      end_Strike = case_when(
        PitchCall == "StrikeCalled" ~ begin_Strike + 1L,
        PitchCall == "StrikeSwinging" ~ begin_Strike + 1L,
        PitchCall %in% c("FoulBall","FoulBallFieldable","FoulBallNotFieldable") & begin_Strike < 2 ~ begin_Strike + 1L,
        PitchCall %in% c("HitByPitch","InPlay","BattersInterference") ~ 0L,
        TRUE ~ end_Strike),
      end_Ball = case_when(
        PitchCall %in% c("BallCalled","BallinDirt","BallIntentional") ~ begin_Ball + 1L,
        PitchCall %in% c("HitByPitch","InPlay","BattersInterference") ~ 0L,
        TRUE ~ end_Ball)
    ) %>%
    mutate(
      end_Outs   = ifelse(end_Strike >= 3, end_Outs + 1L, end_Outs),
      end_Strike = ifelse(end_Strike >= 3, 0L, end_Strike),
      end_Ball   = ifelse(end_Ball   >= 4, 0L, end_Ball)
    ) %>%
    left_join(simple_RE, by = c("begin_Strike","begin_Ball","begin_Outs")) %>%
    left_join(
      simple_RE %>% rename(end_Strike=begin_Strike, end_Ball=begin_Ball,
                            end_Outs=begin_Outs, run_expectancy_end=run_expectancy),
      by = c("end_Strike","end_Ball","end_Outs")
    ) %>%
    mutate(
      run_expectancy_end = ifelse(end_Outs >= 3, 0, run_expectancy_end),
      delta_RE = run_expectancy_end - run_expectancy + RunsScored
    )

  message("  Calculated delta_RE for ", sum(!is.na(df$delta_RE)), " pitches")
  df
}

data_2024_rv <- calculate_run_values(data_2024, "2024")
data_2025_rv <- calculate_run_values(data_2025, "2025")

# ==============================================================================
# AGGREGATE PITCHER-LEVEL METRICS
# ==============================================================================
aggregate_pitcher_metrics <- function(df, year_label = "") {
  message("Aggregating pitcher metrics for ", year_label, "...")
  df <- df %>%
    group_by(GameID, PitcherId, BatterId) %>%
    arrange(Date, Time, PitchNo) %>%
    mutate(
      is_first_pitch_of_pa = row_number() == 1,
      is_strikeout = any(KorBB == "Strikeout", na.rm = TRUE),
      is_walk      = any(KorBB == "Walk",       na.rm = TRUE)
    ) %>%
    ungroup()

  pitcher_stats <- df %>%
    filter(!is.na(PitcherId), PitcherId != "") %>%
    group_by(PitcherId) %>%
    summarise(
      Pitcher     = first(Pitcher[!is.na(Pitcher) & Pitcher != ""]),
      PitcherTeam = first(PitcherTeam[!is.na(PitcherTeam) & PitcherTeam != ""]),
      n_pitches   = n(),
      n_pa        = sum(is_first_pitch_of_pa, na.rm = TRUE),
      n_strikeouts = n_distinct(paste(GameID, BatterId)[is_first_pitch_of_pa & is_strikeout]),
      n_walks      = n_distinct(paste(GameID, BatterId)[is_first_pitch_of_pa & is_walk]),
      total_rv    = sum(delta_RE, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      K_pct  = n_strikeouts / n_pa * 100,
      BB_pct = n_walks      / n_pa * 100,
      K_BB   = K_pct - BB_pct,
      RV_100 = total_rv / n_pitches * 100
    )

  message("  Aggregated ", nrow(pitcher_stats), " pitchers")
  message("  Mean RV/100: ", round(mean(pitcher_stats$RV_100, na.rm = TRUE), 4))
  message("  Mean K%: ", round(mean(pitcher_stats$K_pct, na.rm = TRUE), 2))
  message("  Mean BB%: ", round(mean(pitcher_stats$BB_pct, na.rm = TRUE), 2))
  message("  Mean K-BB%: ", round(mean(pitcher_stats$K_BB, na.rm = TRUE), 2))
  pitcher_stats
}

pitcher_2024 <- aggregate_pitcher_metrics(data_2024_rv, "2024")
pitcher_2025 <- aggregate_pitcher_metrics(data_2025_rv, "2025")

# Save for reuse
saveRDS(pitcher_2024, STATS_2024)
saveRDS(pitcher_2025, STATS_2025)

# ==============================================================================
# LOAD COMMAND+ V5 SCORES
# ==============================================================================
message("\nLoading Command+ V5 scores...")
command_plus <- readRDS(command_plus_path)
message("  Loaded ", nrow(command_plus), " pitchers")

# ==============================================================================
# JOIN DATA
# ==============================================================================
message("Joining datasets...")

data_descriptive <- command_plus %>%
  inner_join(pitcher_2024, by = "PitcherId", suffix = c("_cmd", "_stats")) %>%
  filter(n_pitches_cmd >= 300, n_pa >= 30)
message("Descriptive (2024-2024): ", nrow(data_descriptive), " pitchers")

data_predictive <- command_plus %>%
  inner_join(pitcher_2025, by = "PitcherId", suffix = c("_cmd", "_stats")) %>%
  filter(n_pitches_cmd >= 300, n_pa >= 30)
message("Predictive (2024-2025): ", nrow(data_predictive), " pitchers")

data_y2y <- pitcher_2024 %>%
  inner_join(pitcher_2025, by = "PitcherId", suffix = c("_24", "_25")) %>%
  filter(n_pitches_24 >= 300, n_pitches_25 >= 180)
message("Year-to-Year stability: ", nrow(data_y2y), " pitchers")

# ==============================================================================
# ADD ERA/FIP FROM TRUMEDIA
# ==============================================================================
message("\nAdding ERA/FIP from TruMedia...")

trad_24 <- read.csv("C:/Users/aasmi/Downloads/Traditional (1).csv")
trad_25 <- read.csv("C:/Users/aasmi/Downloads/Traditional.csv")

clean_trad <- function(df) {
  df %>%
    filter(!duplicated(playerFullName)) %>%
    mutate(
      across(c(ERA, FIP), ~ as.numeric(as.character(.))),
      Pitcher_Match = sub("^(.*) (.*)$", "\\2, \\1", playerFullName)
    ) %>%
    select(Pitcher_Match, ERA, FIP, IP)
}

trad_24_clean <- clean_trad(trad_24)
trad_25_clean <- clean_trad(trad_25)

data_descriptive <- data_descriptive %>%
  left_join(trad_24_clean, by = c("Pitcher_cmd" = "Pitcher_Match"))
data_predictive  <- data_predictive %>%
  left_join(trad_25_clean, by = c("Pitcher_cmd" = "Pitcher_Match"))
data_y2y <- data_y2y %>%
  mutate(Pitcher_Match = Pitcher_24) %>%
  left_join(trad_24_clean %>% rename(ERA_24=ERA, FIP_24=FIP, IP_trad_24=IP), by = "Pitcher_Match") %>%
  left_join(trad_25_clean %>% rename(ERA_25=ERA, FIP_25=FIP, IP_trad_25=IP), by = "Pitcher_Match")

n_y2y_era <- sum(!is.na(data_y2y$ERA_24) & !is.na(data_y2y$ERA_25))
message("Descriptive with ERA: ", sum(!is.na(data_descriptive$ERA)), " / ", nrow(data_descriptive))
message("Predictive with ERA:  ", sum(!is.na(data_predictive$ERA)),  " / ", nrow(data_predictive))

# ==============================================================================
# CORRELATION TABLE
# ==============================================================================
message("\n", paste(rep("=", 60), collapse = ""))
message("BUILDING CORRELATION TABLE")
message(paste(rep("=", 60), collapse = ""))

correlation_table <- data.frame(
  Predictor = c(
    "Command+ Adj", "Command+ Raw", "BB%", "K-BB%",
    "Command+ Adj", "Command+ Raw", "BB%", "K-BB%", "RV/100", "ERA", "FIP"
  ),
  Type = c(rep("Descriptive (2024)", 4), rep("Predictive (2024->2025)", 7)),
  N = c(
    rep(nrow(data_descriptive), 4),
    nrow(data_predictive), nrow(data_predictive),
    nrow(data_y2y), nrow(data_y2y), nrow(data_y2y), n_y2y_era, n_y2y_era
  ),
  vs_RV_100 = c(
    cor(data_descriptive$Command_Plus_Adj, data_descriptive$RV_100, use = "pairwise.complete.obs"),
    cor(data_descriptive$Command_Plus_Raw, data_descriptive$RV_100, use = "pairwise.complete.obs"),
    cor(data_descriptive$BB_pct,           data_descriptive$RV_100, use = "pairwise.complete.obs"),
    cor(data_descriptive$K_BB,             data_descriptive$RV_100, use = "pairwise.complete.obs"),
    cor(data_predictive$Command_Plus_Adj,  data_predictive$RV_100,  use = "pairwise.complete.obs"),
    cor(data_predictive$Command_Plus_Raw,  data_predictive$RV_100,  use = "pairwise.complete.obs"),
    cor(data_y2y$BB_pct_24,  data_y2y$RV_100_25, use = "pairwise.complete.obs"),
    cor(data_y2y$K_BB_24,    data_y2y$RV_100_25, use = "pairwise.complete.obs"),
    cor(data_y2y$RV_100_24,  data_y2y$RV_100_25, use = "pairwise.complete.obs"),
    cor(data_y2y$ERA_24,     data_y2y$RV_100_25, use = "pairwise.complete.obs"),
    cor(data_y2y$FIP_24,     data_y2y$RV_100_25, use = "pairwise.complete.obs")
  ),
  vs_K_pct = c(
    cor(data_descriptive$Command_Plus_Adj, data_descriptive$K_pct, use = "pairwise.complete.obs"),
    cor(data_descriptive$Command_Plus_Raw, data_descriptive$K_pct, use = "pairwise.complete.obs"),
    cor(data_descriptive$BB_pct,           data_descriptive$K_pct, use = "pairwise.complete.obs"),
    cor(data_descriptive$K_BB,             data_descriptive$K_pct, use = "pairwise.complete.obs"),
    cor(data_predictive$Command_Plus_Adj,  data_predictive$K_pct,  use = "pairwise.complete.obs"),
    cor(data_predictive$Command_Plus_Raw,  data_predictive$K_pct,  use = "pairwise.complete.obs"),
    cor(data_y2y$BB_pct_24, data_y2y$K_pct_25, use = "pairwise.complete.obs"),
    cor(data_y2y$K_BB_24,   data_y2y$K_pct_25, use = "pairwise.complete.obs"),
    cor(data_y2y$RV_100_24, data_y2y$K_pct_25, use = "pairwise.complete.obs"),
    cor(data_y2y$ERA_24,    data_y2y$K_pct_25, use = "pairwise.complete.obs"),
    cor(data_y2y$FIP_24,    data_y2y$K_pct_25, use = "pairwise.complete.obs")
  ),
  vs_BB_pct = c(
    cor(data_descriptive$Command_Plus_Adj, data_descriptive$BB_pct, use = "pairwise.complete.obs"),
    cor(data_descriptive$Command_Plus_Raw, data_descriptive$BB_pct, use = "pairwise.complete.obs"),
    NA,
    cor(data_descriptive$K_BB,            data_descriptive$BB_pct, use = "pairwise.complete.obs"),
    cor(data_predictive$Command_Plus_Adj,  data_predictive$BB_pct,  use = "pairwise.complete.obs"),
    cor(data_predictive$Command_Plus_Raw,  data_predictive$BB_pct,  use = "pairwise.complete.obs"),
    cor(data_y2y$BB_pct_24, data_y2y$BB_pct_25, use = "pairwise.complete.obs"),
    cor(data_y2y$K_BB_24,   data_y2y$BB_pct_25, use = "pairwise.complete.obs"),
    cor(data_y2y$RV_100_24, data_y2y$BB_pct_25, use = "pairwise.complete.obs"),
    cor(data_y2y$ERA_24,    data_y2y$BB_pct_25, use = "pairwise.complete.obs"),
    cor(data_y2y$FIP_24,    data_y2y$BB_pct_25, use = "pairwise.complete.obs")
  ),
  vs_K_BB = c(
    cor(data_descriptive$Command_Plus_Adj, data_descriptive$K_BB, use = "pairwise.complete.obs"),
    cor(data_descriptive$Command_Plus_Raw, data_descriptive$K_BB, use = "pairwise.complete.obs"),
    cor(data_descriptive$BB_pct,           data_descriptive$K_BB, use = "pairwise.complete.obs"),
    NA,
    cor(data_predictive$Command_Plus_Adj,  data_predictive$K_BB,  use = "pairwise.complete.obs"),
    cor(data_predictive$Command_Plus_Raw,  data_predictive$K_BB,  use = "pairwise.complete.obs"),
    cor(data_y2y$BB_pct_24, data_y2y$K_BB_25, use = "pairwise.complete.obs"),
    cor(data_y2y$K_BB_24,   data_y2y$K_BB_25, use = "pairwise.complete.obs"),
    cor(data_y2y$RV_100_24, data_y2y$K_BB_25, use = "pairwise.complete.obs"),
    cor(data_y2y$ERA_24,    data_y2y$K_BB_25, use = "pairwise.complete.obs"),
    cor(data_y2y$FIP_24,    data_y2y$K_BB_25, use = "pairwise.complete.obs")
  ),
  vs_ERA = c(
    cor(data_descriptive$Command_Plus_Adj, data_descriptive$ERA, use = "pairwise.complete.obs"),
    cor(data_descriptive$Command_Plus_Raw, data_descriptive$ERA, use = "pairwise.complete.obs"),
    cor(data_descriptive$BB_pct,           data_descriptive$ERA, use = "pairwise.complete.obs"),
    cor(data_descriptive$K_BB,             data_descriptive$ERA, use = "pairwise.complete.obs"),
    cor(data_predictive$Command_Plus_Adj,  data_predictive$ERA,  use = "pairwise.complete.obs"),
    cor(data_predictive$Command_Plus_Raw,  data_predictive$ERA,  use = "pairwise.complete.obs"),
    cor(data_y2y$BB_pct_24, data_y2y$ERA_25, use = "pairwise.complete.obs"),
    cor(data_y2y$K_BB_24,   data_y2y$ERA_25, use = "pairwise.complete.obs"),
    cor(data_y2y$RV_100_24, data_y2y$ERA_25, use = "pairwise.complete.obs"),
    cor(data_y2y$ERA_24,    data_y2y$ERA_25, use = "pairwise.complete.obs"),
    cor(data_y2y$FIP_24,    data_y2y$ERA_25, use = "pairwise.complete.obs")
  ),
  vs_FIP = c(
    cor(data_descriptive$Command_Plus_Adj, data_descriptive$FIP, use = "pairwise.complete.obs"),
    cor(data_descriptive$Command_Plus_Raw, data_descriptive$FIP, use = "pairwise.complete.obs"),
    cor(data_descriptive$BB_pct,           data_descriptive$FIP, use = "pairwise.complete.obs"),
    cor(data_descriptive$K_BB,             data_descriptive$FIP, use = "pairwise.complete.obs"),
    cor(data_predictive$Command_Plus_Adj,  data_predictive$FIP,  use = "pairwise.complete.obs"),
    cor(data_predictive$Command_Plus_Raw,  data_predictive$FIP,  use = "pairwise.complete.obs"),
    cor(data_y2y$BB_pct_24, data_y2y$FIP_25, use = "pairwise.complete.obs"),
    cor(data_y2y$K_BB_24,   data_y2y$FIP_25, use = "pairwise.complete.obs"),
    cor(data_y2y$RV_100_24, data_y2y$FIP_25, use = "pairwise.complete.obs"),
    cor(data_y2y$ERA_24,    data_y2y$FIP_25, use = "pairwise.complete.obs"),
    cor(data_y2y$FIP_24,    data_y2y$FIP_25, use = "pairwise.complete.obs")
  )
) %>%
  mutate(across(where(is.numeric) & !matches("^N$"), ~ round(., 3)))

print(correlation_table)

# ==============================================================================
# SAVE OUTPUTS
# ==============================================================================
message("\nSaving outputs...")

write.csv(correlation_table,
          paste0(output_path, "validation_correlation_table.csv"), row.names = FALSE)

saveRDS(data_descriptive, paste0(output_path, "validation_data_descriptive.rds"))
saveRDS(data_predictive,  paste0(output_path, "validation_data_predictive.rds"))
saveRDS(data_y2y,         paste0(output_path, "validation_data_y2y.rds"))

message("All outputs saved to: ", output_path)

message("\n=================================================================")
message("VALIDATION RESULTS — V5")
message("=================================================================")
message("\n--- V4 BENCHMARKS TO BEAT (predictive) ---")
message("  BB%:  Adj -0.344 | Raw -0.388 | ceiling -0.398")
message("  K-BB: Adj  0.283 | Raw  0.321 | ceiling  0.407")
message("  RV:   Adj -0.203 | Raw -0.195")
message("\n--- KEY QUESTION ---")
message("  Does Adj now beat Raw? (fixes the over-shrinkage signal)")
message("  If Adj > Raw on K-BB and BB%, two-stage aim estimation worked.")
message("\nScript complete!")
