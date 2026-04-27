# ==============================================================================
# V3 POSTERIOR EXTRACTION — RUN ON SCC
# ==============================================================================
# Loads the fitted V3 models and dumps all posterior parameter estimates
# to a CSV. That CSV is the source of truth for V4 informed priors.
#
# Run locally in RStudio — source this script first, then source
# prior_predictive_check.R which will auto-detect the CSV and use Mode 2.
# ==============================================================================

if (!requireNamespace("brms", quietly = TRUE))
  install.packages("brms", repos = "https://cloud.r-project.org")
library(brms)

RESULTS_DIR  <- "C:/Users/aasmi/Costal Carolina/Iteration 3 results"
MODEL_HEIGHT <- file.path(RESULTS_DIR, "model_height_v3.rds")
MODEL_SIDE   <- file.path(RESULTS_DIR, "model_side_v3.rds")
OUT_FILE     <- file.path(RESULTS_DIR, "v3_posterior_estimates.csv")

message("Loading models...")
model_height <- readRDS(MODEL_HEIGHT)
model_side   <- readRDS(MODEL_SIDE)
message("Models loaded.")

# ------------------------------------------------------------------------------
# Helper: extract fixed effects (mu or sigma submodel)
# ------------------------------------------------------------------------------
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

# ------------------------------------------------------------------------------
# Helper: extract random effect SDs from VarCorr
# ------------------------------------------------------------------------------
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

# ------------------------------------------------------------------------------
# Extract everything
# ------------------------------------------------------------------------------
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

# ------------------------------------------------------------------------------
# Save
# ------------------------------------------------------------------------------
write.csv(all_params, OUT_FILE, row.names = FALSE)
message("Saved: ", OUT_FILE)
message("\nPreview:")
print(all_params)
