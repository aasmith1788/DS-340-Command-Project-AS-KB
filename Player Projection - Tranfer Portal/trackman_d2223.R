set.seed(42)

library(DBI)
library(RSQLite)
library(tidyverse)
library(cluster)

find_elbow <- function(k_values, wss_values) {
  k_norm   <- (k_values   - min(k_values))   / (max(k_values)   - min(k_values))
  wss_norm <- (wss_values - min(wss_values)) / (max(wss_values) - min(wss_values))
  p1 <- c(k_norm[1],              wss_norm[1])
  p2 <- c(k_norm[length(k_norm)], wss_norm[length(wss_norm)])
  distances <- sapply(seq_along(k_norm), function(i) {
    p <- c(k_norm[i], wss_norm[i])
    abs((p2[2]-p1[2])*p[1] - (p2[1]-p1[1])*p[2] + p2[1]*p1[2] - p2[2]*p1[1]) /
      sqrt((p2[2]-p1[2])^2 + (p2[1]-p1[1])^2)
  })
  k_values[which.max(distances)]
}

cluster_year <- function(data, year) {
  pitch_summary <- data %>%
    mutate(across(c(HorzBreak, InducedVertBreak, RelSpeed, SpinRate, SpinAxis, RelHeight, RelSide), as.numeric)) %>%
    group_by(PitcherId, PitcherThrows, TaggedPitchType) %>%
    summarise(
      HorzBreak        = mean(HorzBreak,        na.rm = TRUE),
      InducedVertBreak = mean(InducedVertBreak, na.rm = TRUE),
      RelSpeed         = mean(RelSpeed,         na.rm = TRUE),
      SpinRate         = mean(SpinRate,         na.rm = TRUE),
      SpinAxis         = mean(SpinAxis,         na.rm = TRUE),
      RelHeight        = mean(RelHeight,        na.rm = TRUE),
      RelSide          = mean(RelSide,          na.rm = TRUE),
      .groups = "drop"
    )

  pitch_summary_clean <- pitch_summary %>%
    filter(
      !is.na(HorzBreak), !is.na(InducedVertBreak), !is.na(RelSpeed),
      !is.na(SpinRate),  !is.na(SpinAxis),          !is.na(RelHeight), !is.na(RelSide),
      !is.na(PitcherThrows), PitcherThrows %in% c("Left", "Right"),
      !is.na(TaggedPitchType)
    ) %>%
    mutate(pitch_cluster = NA_character_)

  combos <- pitch_summary_clean %>% distinct(PitcherThrows, TaggedPitchType)

  for (i in 1:nrow(combos)) {
    hand  <- combos$PitcherThrows[i]
    pitch <- combos$TaggedPitchType[i]
    message(year, " - Processing: ", hand, " ", pitch)

    idx <- which(pitch_summary_clean$PitcherThrows == hand &
                   pitch_summary_clean$TaggedPitchType == pitch)

    if (length(idx) < 50) { message("  Skipping - too few rows (", length(idx), ")"); next }

    cluster_cols   <- as.data.frame(lapply(pitch_summary_clean[idx, c("HorzBreak", "InducedVertBreak",
                                                                        "RelSpeed", "SpinRate", "SpinAxis",
                                                                        "RelHeight", "RelSide")], as.numeric))
    cluster_scaled <- scale(cluster_cols)
    max_k <- min(20, floor(nrow(cluster_cols) / 10))
    if (max_k < 3) { message("  Skipping - max_k too small"); next }

    set.seed(42)
    wss <- map_dbl(2:max_k, function(k) kmeans(cluster_scaled, centers = k, nstart = 10, iter.max = 50)$tot.withinss)
    optimal_k <- find_elbow(2:max_k, wss)
    message("  Optimal k: ", optimal_k)

    set.seed(42)
    km <- kmeans(cluster_scaled, centers = optimal_k, nstart = 25, iter.max = 100)
    pitch_summary_clean$pitch_cluster[idx] <- paste0(pitch, "_", ifelse(hand == "Right", "R", "L"), "_", km$cluster)
  }

  data %>%
    left_join(
      pitch_summary_clean %>% select(PitcherId, PitcherThrows, TaggedPitchType, pitch_cluster),
      by = c("PitcherId", "PitcherThrows", "TaggedPitchType")
    )
}

# ==============================================================================
# LOAD FROM DB
# ==============================================================================
con <- dbConnect(SQLite(), "C:/Users/aasmi/Costal Carolina/initial results/trackman.db")

message("=== Loading 2022 ===")
months_22 <- dbGetQuery(con, "SELECT DISTINCT SUBSTR(Date, 1, 7) as month FROM pitches WHERE Date LIKE '2022%' ORDER BY month")$month
data_2022  <- map_df(months_22, function(m) { message("Loading: ", m); dbGetQuery(con, paste0("SELECT * FROM pitches WHERE Date LIKE '", m, "%'")) })

message("=== Loading 2023 ===")
months_23 <- dbGetQuery(con, "SELECT DISTINCT SUBSTR(Date, 1, 7) as month FROM pitches WHERE Date LIKE '2023%' ORDER BY month")$month
data_2023  <- map_df(months_23, function(m) { message("Loading: ", m); dbGetQuery(con, paste0("SELECT * FROM pitches WHERE Date LIKE '", m, "%'")) })

dbDisconnect(con)

# ==============================================================================
# FILTER
# ==============================================================================
data_2022 <- data_2022 %>% filter(!is.na(PitcherTeam), !is.na(BatterTeam), PitcherTeam != "", BatterTeam != "", PitcherTeam != BatterTeam)
data_2023 <- data_2023 %>% filter(!is.na(PitcherTeam), !is.na(BatterTeam), PitcherTeam != "", BatterTeam != "", PitcherTeam != BatterTeam)
message("2022 rows: ", nrow(data_2022))
message("2023 rows: ", nrow(data_2023))

# ==============================================================================
# CLUSTER AND SAVE
# ==============================================================================
message("=== Clustering 2022 ===")
data_2022 <- cluster_year(data_2022, 2022)
message("2022 cluster counts:"); print(data_2022 %>% count(pitch_cluster) %>% arrange(desc(n)))
saveRDS(data_2022, "C:/Users/aasmi/Costal Carolina/initial results/data_2022_clustered.rds")
message("Saved data_2022_clustered.rds")

message("=== Clustering 2023 ===")
data_2023 <- cluster_year(data_2023, 2023)
message("2023 cluster counts:"); print(data_2023 %>% count(pitch_cluster) %>% arrange(desc(n)))
saveRDS(data_2023, "C:/Users/aasmi/Costal Carolina/initial results/data_2023_clustered.rds")
message("Saved data_2023_clustered.rds")

message("Done.")
