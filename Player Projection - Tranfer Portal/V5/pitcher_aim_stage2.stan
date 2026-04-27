// ==============================================================================
// COMMAND+ V5 — STAGE 2 PER-PITCHER AIM ESTIMATION
// ==============================================================================
// For each pitcher, estimate their aim deviation (delta) per pitch_cluster x
// BatterSide combination, given residuals from the Stage 1 population model.
//
// Model:
//   resid[n] ~ student_t(nu, delta[g[n]], sigma[n])
//   delta[k] ~ normal(0, tau)
//   tau      ~ exponential(tau_rate)
//
// resid  = PlateLocHeight (or Side) minus Stage 1 population prediction (feet)
// sigma  = per-pitch SD from Stage 1 sigma lookup (feet)
// nu     = degrees of freedom fixed from Stage 1 posterior mean
// delta  = pitcher's aim deviation per cluster x batter combo (feet)
// tau    = SD of aim deviations — estimated per pitcher, exponential prior
// ==============================================================================

data {
  int<lower=0>              N;          // number of pitches
  int<lower=1>              K;          // number of cluster x batter combos
  vector[N]                 y_resid;    // resid from population model (feet)
  array[N] int<lower=1, upper=K> g;    // group index for each pitch
  vector<lower=0>[N]        sigma;      // per-pitch sigma from Stage 1 (feet)
  real<lower=1>             nu;         // fixed from Stage 1 posterior mean
  real<lower=0>             tau_rate;   // prior rate: tau ~ exponential(tau_rate)
}

parameters {
  vector[K] delta;          // aim deviation per cluster x batter (feet)
  real<lower=0> tau;        // SD of aim deviations
}

model {
  tau   ~ exponential(tau_rate);
  delta ~ normal(0, tau);
  for (n in 1:N)
    y_resid[n] ~ student_t(nu, delta[g[n]], sigma[n]);
}
