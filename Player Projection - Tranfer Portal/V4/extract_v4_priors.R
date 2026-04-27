# ==============================================================================
# V4 POSTERIOR EXTRACTION — RUN LOCALLY AFTER DOWNLOADING FROM SCC
# ==============================================================================
# Downloads needed from SCC ~/coastal_carolina/output/:
#   model_height_v4.rds
#   model_side_v4.rds
#
# Run this script first, then if building a V5 use the CSV as informed priors.
# ==============================================================================

if (!requireNamespace("brms", quietly = TRUE))
  install.packages("brms", repos = "https://cloud.r-project.org")
library(brms)

RESULTS_DIR  <- "C:/Users/aasmi/Costal Carolina/Iteration 4"
MODEL_HEIGHT <- file.path(RESULTS_DIR, "model_height_v4.rds")
MODEL_SIDE   <- file.path(RESULTS_DIR, "model_side_v4.rds")
OUT_FILE     <- file.path(RESULTS_DIR, "v4_posterior_estimates.csv")

message("Loading models...")
model_height <- readRDS(MODEL_HEIGHT)
model_side   <- readRDS(MODEL_SIDE)
message("Models loaded.")

extract_fixef <- function(model, model_name, dpar = NULL) {
  fe <- if (is.null(dpar)) fixef(model) else fixef(model, dpar = dpar)
  fe <- as.data.frame(fe)
  data.frame(
    model     = model_name,
    class     = "b",
    dpar      = ifelse(is.null(dpar), "mu", dpar),
    group     = NA_character_,
    parameter = rownames(fe),
    estimate  = fe$Estimate,
    est_error = fe$Est.Error,
    q2_5      = fe$Q2.5,
    q97_5     = fe$Q97.5,
    stringsAsFactors = FALSE
  )
}

extract_varcor <- function(model, model_name) {
  vc <- VarCorr(model)
  rows <- lapply(names(vc), function(grp) {
    sd_mat <- vc[[grp]]$sd
    data.frame(
      model     = model_name,
      class     = "sd",
      dpar      = "mu",
      group     = grp,
      parameter = rownames(sd_mat),
      estimate  = sd_mat[, "Estimate"],
      est_error = sd_mat[, "Est.Error"],
      q2_5      = sd_mat[, "Q2.5"],
      q97_5     = sd_mat[, "Q97.5"],
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

message("Extracting height model parameters...")
h_fixef       <- extract_fixef(model_height, "height")
h_fixef_sigma <- extract_fixef(model_height, "height", dpar = "sigma")
h_varcor      <- extract_varcor(model_height, "height")

message("Extracting side model parameters...")
s_fixef       <- extract_fixef(model_side, "side")
s_fixef_sigma <- extract_fixef(model_side, "side", dpar = "sigma")
s_varcor      <- extract_varcor(model_side, "side")

all_params <- rbind(
  h_fixef, h_fixef_sigma, h_varcor,
  s_fixef, s_fixef_sigma, s_varcor
)

write.csv(all_params, OUT_FILE, row.names = FALSE)
message("Saved: ", OUT_FILE)
message("\nPreview:")
print(all_params)
