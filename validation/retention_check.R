library(dplyr)

trad <- read.csv("C:/Users/aasmi/Costal Carolina/validation/Traditional (2).csv")

years <- sort(unique(trad[["season"]]))
ids_by_year <- lapply(setNames(years, years), function(y) {
  unique(trad[trad[["season"]] == y, "playerId"])
})

pairs <- lapply(seq_len(length(years) - 1), function(i) c(years[i], years[i+1]))

cat("\n=== Pitcher Retention Year-to-Year ===\n\n")
cat(sprintf("%-12s %8s %8s %8s %8s %8s %10s\n",
            "Pair", "N_yr1", "N_yr2", "Retained", "Churned", "New", "Ret_Rate"))
cat(strrep("-", 68), "\n")

for (pair in pairs) {
  y1 <- as.character(pair[1]); y2 <- as.character(pair[2])
  ids1 <- ids_by_year[[y1]]; ids2 <- ids_by_year[[y2]]

  retained <- length(intersect(ids1, ids2))
  churned  <- length(setdiff(ids1, ids2))
  new_in   <- length(setdiff(ids2, ids1))
  ret_rate <- retained / length(ids1)

  cat(sprintf("%-12s %8d %8d %8d %8d %8d %9.1f%%\n",
              paste0(y1, "->", y2),
              length(ids1), length(ids2),
              retained, churned, new_in,
              ret_rate * 100))
}

cat("\n")
cat("N_yr1    = pitchers in year 1\n")
cat("N_yr2    = pitchers in year 2\n")
cat("Retained = appeared in both years\n")
cat("Churned  = in year 1 only (left D1, went pro, etc.)\n")
cat("New      = in year 2 only (freshmen, transfers, JUCOs)\n")
cat("Ret_Rate = Retained / N_yr1\n")
