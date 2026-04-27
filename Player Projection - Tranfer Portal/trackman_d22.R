# Complete script with seeds set for reproducibility
set.seed(42)

library(DBI)
library(RSQLite)
library(tidyverse)
library(cluster)

# Load 2022 data from database
con <- dbConnect(SQLite(), "C:/Users/aasmi/Costal Carolina/trackman.db")

months <- dbGetQuery(con, "SELECT DISTINCT SUBSTR(Date, 1, 7) as month FROM pitches WHERE Date LIKE '2022%' ORDER BY month")$month

data_2022 <- map_df(months, function(m) {
  message("Loading: ", m)
  dbGetQuery(con, paste0("SELECT * FROM pitches WHERE Date LIKE '", m, "%'"))
})

dbDisconnect(con)

# Filter out invalid rows
data_2022 <- data_2022 %>%
  filter(!is.na(PitcherTeam), !is.na(BatterTeam), PitcherTeam != "", BatterTeam != "", PitcherTeam != BatterTeam)

original_2022_rows <- nrow(data_2022)
message("Loaded ", original_2022_rows, " rows for 2022.")

# 2022 pitch type summary
pitch_summary_2022 <- data_2022 %>%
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

# Find elbow function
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

# =====================
# CLUSTER 2022
# =====================
pitch_summary_2022_clean <- pitch_summary_2022 %>%
  filter(
    !is.na(HorzBreak), !is.na(InducedVertBreak), !is.na(RelSpeed),
    !is.na(SpinRate),  !is.na(SpinAxis),          !is.na(RelHeight), !is.na(RelSide),
    !is.na(PitcherThrows), PitcherThrows %in% c("Left", "Right"),
    !is.na(TaggedPitchType)
  ) %>%
  mutate(pitch_cluster = NA_character_)

combos_2022 <- pitch_summary_2022_clean %>%
  distinct(PitcherThrows, TaggedPitchType)

for (i in 1:nrow(combos_2022)) {
  hand  <- combos_2022$PitcherThrows[i]
  pitch <- combos_2022$TaggedPitchType[i]

  message("2022 - Processing: ", hand, " ", pitch)

  idx <- which(pitch_summary_2022_clean$PitcherThrows == hand &
                 pitch_summary_2022_clean$TaggedPitchType == pitch)

  if (length(idx) < 50) {
    message("  Skipping - too few rows (", length(idx), ")")
    next
  }

  cluster_cols <- pitch_summary_2022_clean[idx, c("HorzBreak", "InducedVertBreak", "RelSpeed",
                                                   "SpinRate", "SpinAxis", "RelHeight", "RelSide")]
  cluster_cols   <- as.data.frame(lapply(cluster_cols, as.numeric))
  cluster_scaled <- scale(cluster_cols)

  max_k <- min(20, floor(nrow(cluster_cols) / 10))
  if (max_k < 3) {
    message("  Skipping - max_k too small")
    next
  }

  set.seed(42)
  wss <- map_dbl(2:max_k, function(k) {
    kmeans(cluster_scaled, centers = k, nstart = 10, iter.max = 50)$tot.withinss
  })

  optimal_k <- find_elbow(2:max_k, wss)
  message("  Optimal k: ", optimal_k)

  set.seed(42)
  km <- kmeans(cluster_scaled, centers = optimal_k, nstart = 25, iter.max = 100)

  hand_abbrev <- ifelse(hand == "Right", "R", "L")
  pitch_summary_2022_clean$pitch_cluster[idx] <- paste0(pitch, "_", hand_abbrev, "_", km$cluster)
}

# =====================
# JOIN CLUSTERS TO PBP DATA
# =====================
data_2022 <- data_2022 %>%
  left_join(
    pitch_summary_2022_clean %>% select(PitcherId, PitcherThrows, TaggedPitchType, pitch_cluster),
    by = c("PitcherId", "PitcherThrows", "TaggedPitchType")
  )

message("2022 cluster counts:")
print(data_2022 %>% count(pitch_cluster) %>% arrange(desc(n)))

message("Original 2022 rows: ", original_2022_rows, " | After join: ", nrow(data_2022))

# =====================
# SAVE
# =====================
saveRDS(data_2022, "C:/Users/aasmi/Costal Carolina/initial results/data_2022_clustered.rds")
message("Saved data_2022_clustered.rds")
