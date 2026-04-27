# Command+ : Bayesian Pitcher Command Metric
### Coastal Carolina University Baseball Analytics

---

## Table of Contents

1. [Project Overview](#1-project-overview)
2. [Directory Structure](#2-directory-structure)
3. [Data Sources & Ingestion](#3-data-sources--ingestion)
4. [Pitch Clustering](#4-pitch-clustering)
5. [Stage 1 — Population Aim Model](#5-stage-1--population-aim-model)
6. [Stage 2 — Per-Pitcher Aim Deviation](#6-stage-2--per-pitcher-aim-deviation)
7. [Stan Model](#7-stan-model)
8. [Scoring & Command+](#8-scoring--command)
9. [Run Value](#9-run-value)
10. [Validation Pipeline](#10-validation-pipeline)
11. [Diagnostics](#11-diagnostics)
12. [Version History (V3 → V5)](#12-version-history-v3--v5)
13. [HPC / Cluster Execution](#13-hpc--cluster-execution)
14. [Output Files Reference](#14-output-files-reference)
15. [Full Data Flow](#15-full-data-flow)
16. [Technical Stack](#16-technical-stack)
17. [Key Results & Benchmarks](#17-key-results--benchmarks)

---

## 1. Project Overview

**Command+** is a Bayesian pitcher command metric that estimates how precisely a pitcher throws to his intended location. Rather than measuring the actual pitch location against a fixed zone, Command+ estimates where the pitcher was *aiming* — accounting for pitch type, batter handedness, and count — and measures the Euclidean distance between that estimated aim and where the ball actually crossed the plate.

The metric is:
- Scaled to **mean 100**, SD 10 (like ERA+/OPS+)
- **Higher = better command**
- Adjusted for pitch type, count, and batter handedness
- Validated against BB%, K%, FIP, RV/100, and pitch profile metrics

The system runs on **four seasons (2022–2025)** of NCAA Division I pitch-by-pitch Trackman data collected for Coastal Carolina University baseball.

---

## 2. Directory Structure

```
Costal Carolina/
│
├── trackman.db                          # SQLite: all raw pitch-by-pitch data
├── command_plus_paper.tex               # Full academic paper (~20 pages)
├── command_plus_paper_short.tex         # 12-page submission version
│
├── Trackman Data/
│   └── PBP/
│       └── YYYY/MM/DD/                  # Raw Trackman CSVs from FTP
│
├── initial results/                     # Large clustered datasets (4+ GB)
│   ├── data_2022_clustered.rds          # 270 MB
│   ├── data_2023_clustered.rds          # 632 MB
│   ├── data_2024_clustered.rds          # 844 MB
│   ├── data_2025_clustered.rds          # 1.1 GB
│   └── [other exploratory outputs]
│
├── 2022 Results/                        # V5 outputs for 2022 season
├── 2023 Results/                        # V5 outputs for 2023 season
├── 2025 Results/                        # V5 outputs for 2025 season
│
├── Iteration 3 results/                 # V3 model outputs + diagnostics
├── Iteration 4/                         # V4 model outputs + diagnostics
├── Iteration 5/                         # V5 model outputs + diagnostics (2024)
│
├── Player Projection - Tranfer Portal/  # All production scripts
│   ├── Trackman_Scraper.R
│   ├── trackman_d22.R
│   ├── trackman_d23.R
│   ├── trackman_d2425.R
│   ├── V3/
│   ├── V4/
│   └── V5/                              # Current production version
│
├── Run Value/
│   └── RunValueCreator.R
│
├── validation/
│   ├── validation_master.R              # 7-part master validation
│   ├── retention_check.R
│   ├── Traditional (2).csv             # TruMedia stats: BB/9, K/9, ERA, FIP, IP
│   ├── Pep Pitch Profiles.csv          # Whiff%, chase%, xwOBA, etc.
│   ├── ncaa_pbp_all.parquet            # Consolidated pitch-by-pitch
│   └── output/
│       ├── 2022/
│       ├── 2023/
│       ├── 2024/
│       └── 2025/
│
├── 340 project/
│   ├── last_1000_pitches.R
│   └── last_1000_pitches.csv
│
└── CLuster Instructions/
    └── SCC_Instructions.pdf
```

---

## 3. Data Sources & Ingestion

### `Player Projection - Tranfer Portal/Trackman_Scraper.R`
**242 lines | R (RCurl, DBI, tidyverse)**

The entry point for all raw data. Downloads Trackman pitch-by-pitch CSVs from the Coastal Carolina FTP server and loads them into a local SQLite database.

**Key functions:**

| Function | What it does |
|----------|-------------|
| `scrape_data(dates)` | Downloads CSV files from FTP into `Trackman Data/PBP/YYYY/MM/DD/`, validates verified vs. unverified files |
| `scrape_data_pos(dates)` | Downloads player positioning data from same FTP |
| `combine_csvs(top_folder)` | Recursively merges all CSVs under a directory tree |

**FTP credentials:** Hardcoded as `CoastalCar` / [password] in the script.

**Database setup:**
- Creates `trackman.db` (SQLite) with a `pitches` table
- Indexes on: Pitcher, Batter, Date, GameID, PitchUID
- 60+ columns including all Trackman metrics: RelSpeed, VertBreak, InducedVertBreak, HorzBreak, SpinRate, SpinAxis, RelHeight, RelSide, pfxx, pfxz, PlateLocHeight, PlateLocSide, x0/y0/z0, vx0/vy0/vz0, ax0/ay0/az0, PitchCall, KorBB, RunsScored, etc.

**Outputs:**
- `Trackman Data/PBP/YYYY/MM/DD/*.csv` — raw game files (~100+ GB total, 2020–2025)
- `trackman.db` — unified SQLite database

---

## 4. Pitch Clustering

### `trackman_d2425.R` | `trackman_d22.R` | `trackman_d23.R`
**210+ lines each | R (tidyverse, cluster)**

Before any modeling can happen, pitches must be grouped into types (fastball, slider, curveball, etc.) because Trackman's `TaggedPitchType` and `AutoPitchType` labels are inconsistent across teams and seasons. K-means clustering on physical pitch characteristics produces consistent, data-driven labels.

**Clustering features (7 variables):**
```
HorzBreak, InducedVertBreak, RelSpeed, SpinRate, RelHeight, RelSide, SpinAxis
```

**Process:**
1. Pull raw pitches from `trackman.db` for the target season(s)
2. Z-score normalize all 7 features
3. Run `find_elbow()` to detect optimal K (typically 8–12 clusters)
4. K-means with chosen K; assign each pitch a `pitch_cluster` integer label
5. Label clusters descriptively (Fastball, Slider, Curveball, Changeup, Cutter, etc.)

**Why separate scripts per year?**
- 2022 and 2023 are on their own scripts (`trackman_d22.R`, `trackman_d23.R`) because the cluster solutions were fit independently — pitch characteristics drift year to year
- `trackman_d2425.R` fits 2024 and 2025 jointly for cross-year comparability

**Outputs written to `initial results/`:**
- `data_2022_clustered.rds` — 270 MB
- `data_2023_clustered.rds` — 632 MB
- `data_2024_clustered.rds` — 844 MB
- `data_2025_clustered.rds` — 1.1 GB

These are the largest files in the project. Each is a full pitch-by-pitch dataset with the `pitch_cluster` column appended. Every downstream script reads one of these files.

---

## 5. Stage 1 — Population Aim Model

### `V5/command22v5_stage1_scc.R` | `command23v5_stage1_scc.R` | `command24v5_stage1_scc.R` | `command25v5_stage1_scc.R`
**368 lines each | R (brms, cmdstanr) | Runs on BU SCC cluster**

The core of the method. Fits a Bayesian mixed-effects regression that learns, at the *population level*, where pitchers of each type tend to throw given pitch type, batter handedness, and count. This population aim is what individual pitchers will later be compared against.

### Model Architecture

**Outcome variables (two separate models):**
```
PlateLocHeight_z   ~ standardized plate height (z-score)
PlateLocSide_z     ~ standardized horizontal location (z-score)
```

Each is modeled independently with the same formula structure.

**Likelihood:**
```
Student-t(nu, mu, sigma)
```
Student-t is used rather than Gaussian to handle outlier pitches (bounced balls, wild pitches, catcher framing extremes) without distorting the mean.

**Fixed effects:**
```
~ BatterSide   (Left / Right)
```

**Random effects:**
```
(1 | cluster_x_batter)     # Pitch type × batter handedness (how each pitch type plays to each side)
(1 | Count)                # At-bat count (0-0, 0-1, ... 3-2)
(1 | cluster_x_count)      # Pitch type × count interaction
```

**Heteroscedastic sigma (dispersion model):**
```
sigma ~ pitch_cluster + Count
```
Different pitch types and counts have different natural location variance; this is modeled explicitly.

**Degrees of freedom:**
- `nu` is estimated from data (free parameter)
- Posterior mean typically lands at **5–7** (heavier tails than Gaussian)

### Data Filtering Before Fitting

The model is fit on a *stratified sample* to keep MCMC tractable:

1. Keep only "common" clusters: pitch types with **≥500 pitches** in the season
2. Keep only "common" counts: at-bat counts with **≥200 pitches**
3. Sample at most **30 pitches per (cluster × count × batter)** stratum
4. Final training set: ~10,000–20,000 pitches

### MCMC Settings

```r
chains = 4
iter   = 2000   (1000 warmup + 1000 sampling)
cores  = 8      (parallel chains on SCC)
adapt_delta = 0.95
max_treedepth = 12
```

### Priors

- `tau` (random effect SDs): `exponential(rate)` with empirically tuned rates
- `nu` (Student-t df): `gamma(2, 0.1)` lower-bounded at 1
- Regression coefficients: default brms weakly informative priors

### Outputs (saved to SCC, then downloaded to `YYYY Results/`)

| File | Contents |
|------|----------|
| `model_height_[YY]_v5.rds` | Full brms fitted object (height model) |
| `model_side_[YY]_v5.rds` | Full brms fitted object (side model) |
| `scaling_params_[YY]_v5.rds` | `{height_mean, height_sd, side_mean, side_sd, common_clusters, common_counts, nu_h, nu_s}` |
| `sigma_lookup_[YY]_v5.rds` | Lookup table: (pitch_cluster, Count) → (sigma_height, sigma_side) |
| `pop_coef_height_[YY]_v5.rds` | `{fixef, cluster_batter, count, cluster_count}` — extracted posterior means |
| `pop_coef_side_[YY]_v5.rds` | Same structure for horizontal location |

---

## 6. Stage 2 — Per-Pitcher Aim Deviation

### `V5/command22v5_stage2.R` | `command23v5_stage2.R` | `command24v5_stage2.R` | `command25v5_stage2.R`
**318 lines each | R + Stan | Runs locally**

Uses the Stage 1 population model to compute a *residual* for each pitch (actual location minus population-expected location), then fits a separate Stan model per pitcher to estimate that pitcher's individual aim deviations (`delta`) per (pitch_cluster × BatterSide) combination.

### Pipeline

```
1. Load Stage 1 outputs:
      scaling_params, sigma_lookup, pop_coef_height, pop_coef_side

2. Load full clustered data:
      data_[YY]_clustered.rds

3. Filter pitchers:
      - Pitcher total pitches ≥ 700
      - Pitcher × cluster pitches ≥ 20

4. For each qualifying pitcher (~30–50 per season):

   a. Compute population aim (mu_pop):
      mu_height = fixef[intercept]
                + fixef[BatterSide]
                + RE[cluster_x_batter]
                + RE[Count]
                + RE[cluster_x_count]

   b. Compute residuals:
      resid_height = PlateLocHeight_z - mu_height
      resid_side   = PlateLocSide_z   - mu_side

   c. Fit pitcher_aim_stage2.stan with:
      - resid_height, resid_side as outcomes
      - sigma from sigma_lookup per pitch
      - nu fixed from Stage 1 scaling_params
      - Group indices g[] = (pitch_cluster × BatterSide) combo

   d. Extract posterior mean of delta[k] per group k

5. Compute per-pitch aim:
      Aim_Height = mu_pop_height + delta_height[group]
      Aim_Side   = mu_pop_side   + delta_side[group]

6. Compute miss distances:
      Miss_Height_Z           = (PlateLocHeight_z - Aim_Height) / sigma_height
      Miss_Side_Z             = (PlateLocSide_z   - Aim_Side)   / sigma_side
      Miss_Distance_Ft        = sqrt((actual_h - aim_h)^2 + (actual_s - aim_s)^2)  [feet]
      Miss_Distance_Std       = sqrt(Miss_Height_Z^2 + Miss_Side_Z^2)              [standardized]

7. Aggregate to pitcher level and compute Command+
```

### Command+ Calculation

```r
# Per pitcher
avg_miss_raw = mean(Miss_Distance_Ft)        # average raw miss in feet
avg_miss_std = mean(Miss_Distance_Std)       # average standardized miss

# Population parameters (all qualifying pitchers that season)
pop_mean_raw = mean(avg_miss_raw)
pop_sd_raw   = sd(avg_miss_raw)
pop_mean_std = mean(avg_miss_std)
pop_sd_std   = sd(avg_miss_std)

# Scale to 100 mean, 10 SD (higher = better)
Command_Plus_Raw = 100 - (avg_miss_raw - pop_mean_raw) / pop_sd_raw * 10
Command_Plus_Adj = 100 - (avg_miss_std - pop_mean_std) / pop_sd_std * 10
```

`Command_Plus_Adj` is the primary metric — it uses the standardized miss distance which accounts for natural location variance by pitch type and count.

### Outputs (written to `YYYY Results/`)

| File | Contents |
|------|----------|
| `data_[YY]_scored_v5.rds` | All pitches with Aim_Height, Aim_Side, Miss_Distance_Ft, Miss_Distance_Std, Command+ metrics |
| `pitcher_aim_deviations_[YY]_v5.rds` | Per-pitcher delta estimates by (pitch_cluster × BatterSide) |
| `command_plus_all_[YY]_v5.rds` | Command+ for all pitchers (unfiltered) |
| `command_plus_filtered_[YY]_v5.rds` | Command+ for pitchers with ≥300 pitches |
| `command_plus_leaderboard_[YY]_v5.csv` | CSV export with all columns for reporting |

**Leaderboard columns:** `PitcherId, Pitcher, PitcherTeam, avg_miss_raw, avg_miss_std, sd_miss_raw, sd_miss_std, n_pitches, Command_Plus_Raw, Command_Plus_Adj`

---

## 7. Stan Model

### `V5/pitcher_aim_stage2.stan`
**~40 lines | Stan**

The per-pitcher Bayesian model used in Stage 2. A single pitcher's pitch residuals are modeled with a hierarchical prior over aim deviations across their (cluster × batter side) groups.

```stan
data {
  int<lower=0> N;          // number of pitches for this pitcher
  int<lower=0> K;          // number of (cluster × batter) groups
  vector[N] y_resid;       // residuals from Stage 1 population model
  int g[N];                // group index per pitch
  vector<lower=0>[N] sigma;// known sigma per pitch from sigma_lookup
  real<lower=1> nu;        // fixed Student-t df from Stage 1
  real<lower=0> tau_rate;  // rate parameter for exponential prior on tau
}

parameters {
  vector[K] delta;         // aim deviation per group (feet, standardized)
  real<lower=0> tau;       // SD of aim deviations across groups
}

model {
  tau ~ exponential(tau_rate);
  delta ~ normal(0, tau);

  for (n in 1:N)
    y_resid[n] ~ student_t(nu, delta[g[n]], sigma[n]);
}
```

**Prior intuition:**
- `tau ~ exponential(3)` → prior mean on tau = 0.33 ft (pitchers deviate ~4 inches from population aim on average)
- `delta ~ normal(0, tau)` → partial pooling: pitchers with fewer pitches shrink toward zero
- `nu` is fixed from Stage 1 so Stage 2 is coherent with the population likelihood

**Stan sampling settings (called from Stage 2 R script):**
```r
chains = 2
iter   = 2000
warmup = 500
```

---

## 8. Scoring & Command+

### Summary of the Scoring Formula

| Quantity | Formula | Unit |
|----------|---------|------|
| Population aim | Stage 1 fixed + random effects | z-scores |
| Individual aim | Population aim + Stage 2 delta | z-scores |
| Miss (feet) | `sqrt((h_actual - h_aim)^2 + (s_actual - s_aim)^2)` | feet |
| Miss (std) | `sqrt(Z_height^2 + Z_side^2)` | dimensionless |
| Command+ (raw) | `100 - (avg_miss_raw - pop_mean) / pop_sd * 10` | 0–200+ |
| Command+ (adj) | `100 - (avg_miss_std - pop_mean) / pop_sd * 10` | 0–200+ |

**Interpretation:**
- **100** = league-average command
- **110** = 1 SD above average (excellent)
- **90** = 1 SD below average (poor)
- **130+** = elite (top 2–3% of pitchers)

---

## 9. Run Value

### `Run Value/RunValueCreator.R`
**156 lines | R (tidyverse)**

Calculates run expectancy and the run value (delta_RE) of each pitch, used as an outcome variable in validation.

**Process:**
1. Parse 2025 Trackman data from `trackman.db`
2. Compute SSW (Seam-Shifted Wake effect) if applicable
3. Mirror left-hander horizontal values for consistency (left = right perspective)
4. Build run expectancy matrix indexed by `(begin_Balls, begin_Strikes, begin_Outs)` — average runs scored from that state through end of inning
5. For each pitch, look up RE before and after the count changes
6. `delta_RE = RE_after - RE_before + RunsScored`
   - Positive delta_RE = bad for pitcher (gave up run expectancy)
   - Negative delta_RE = good for pitcher

**Output:** `NCAA25Clean.csv` with `delta_RE` column added to raw pitch data

This file feeds into validation (Part 2) and the pitcher stats aggregation in Stage 2 scripts.

---

## 10. Validation Pipeline

### `validation/validation_master.R`
**700+ lines | R (dplyr, ggplot2, patchwork)**

The comprehensive end-to-end validation of the Command+ metric. Runs 7 distinct validation analyses per season (2022–2025), writing results to `validation/output/[YYYY]/`.

---

### Part 0 — Model ECC (Stage 1 Convergence)

Checks that the Stage 1 MCMC ran correctly:
- Rhat histogram (target: all < 1.01)
- Bulk ESS and Tail ESS for all parameters (target: > 400)
- Divergence count (target: < 1% of post-warmup samples)
- `nu` posterior distribution

---

### Part 1 — Diagnostics

Per-season diagnostic checks:
- Distribution of pitcher delta estimates (should be centered near 0)
- Outlier detection: pitchers with |delta| > 3 SD
- Residual analysis: autocorrelation, Q-Q plot, Breusch-Pagan heteroscedasticity test
- Command+ distribution: should be roughly normal, centered at 100

---

### Part 2 — Descriptive Validity (Same-Season Correlations)

Correlates Command+ with same-season outcomes for qualifying pitchers (≥300 pitches). Uses TruMedia traditional stats from `Traditional (2).csv`.

**Metrics tested:**
- BB/9, BB%
- K/9, K%
- K-BB%
- ERA, FIP
- RV/100 (run value per 100 pitches)
- delta_RE/100

**Expected signs:** Command+ should correlate *negatively* with BB% (more walks = less command) and *positively* with K% and K-BB%.

---

### Part 3 — Block Reliability (Stabilization Analysis)

Tests how many pitches are needed for Command+ to be a stable signal.

**Method:**
- Split each pitcher's season into consecutive blocks of N pitches
- Compute Command+ per block
- Correlate block 1 vs block 2 for increasing N
- Find N* where r > 0.45

**Benchmark result:** Stabilizes at **~200 pitches** (r ≈ 0.46–0.57)

---

### Part 4 — Consecutive-Block Reliability

Similar to Part 3 but uses consecutive (overlapping) blocks to test temporal stickiness of the metric within a season.

---

### Part 5 — Early Predictive Validity

Tests whether Command+ computed on early-season pitches predicts end-of-season outcomes.

**Method:**
- Compute Command+ on first 100, 150, 200, 300 pitches of each pitcher's season
- Correlate against full-season BB%, K%, FIP, ERA
- Reports how early the metric becomes predictive

---

### Part 6 — Score Bands vs Outcomes

Bins pitchers into Command+ score ranges (e.g., <90, 90–100, 100–110, 110–120, >120) and computes mean outcome metrics per band. Should show monotonic relationship: higher command band → lower BB%, higher K%.

---

### Part 7 — Pitch Profile Correlations

Correlates Command+ against `Pep Pitch Profiles.csv` metrics:
- Strike%, First-pitch strike%
- Whiff%, Swinging strike%
- Chase%, Zone contact%
- xBA, xSLG, xwOBA

Better command should correlate with more strikes, more chases, and worse contact quality for hitters.

---

### `validation/retention_check.R`

Pitcher persistence analysis — computes year-over-year (YoY) correlation of Command+.

**Method:**
1. Merge Command+ leaderboards across consecutive seasons (e.g., 2023 → 2024, 2024 → 2025)
2. Filter to pitchers appearing in both seasons with ≥300 pitches each
3. Compute Pearson r between seasons
4. Compare against YoY stability of FIP, ERA, K%, BB% (traditional benchmarks)

**Benchmark:** Command+ YoY r ≈ 0.4–0.55 (comparable to or better than FIP year-over-year)

---

### Validation Output Files (per season under `validation/output/[YYYY]/`)

| File | Contents |
|------|----------|
| `validation_correlation_table.csv` | All correlation coefficients (r, p-value, N) per metric |
| `validation_data_descriptive.rds` | Merged pitcher-level data used in Part 2 |
| `validation_data_predictive.rds` | Early-season vs full-season data (Part 5) |
| `validation_data_y2y.rds` | Year-over-year matched pitcher data |
| `*.png` | Diagnostic, correlation, and band plots |

---

## 11. Diagnostics

### `Iteration 5/diagnostics_v5.R`
**150+ lines | R**

Standalone diagnostic script for deep inspection of the V5 model (complementary to Part 0–1 of validation_master.R).

**Part 1 — MCMC Convergence:**
- Rhat histogram for all parameters
- ESS histograms (bulk + tail)
- Divergence trace plots
- `nu` marginal posterior

**Part 2 — Pitcher Delta Analysis:**
- Distribution of delta estimates across all pitchers
- Caterpillar plots: top/bottom 10 pitchers by delta magnitude
- Outlier flagging

**Part 3 — Residual Analysis:**
- ACF plots for model residuals
- Q-Q plot vs Student-t
- Breusch-Pagan or White heteroscedasticity test
- Residuals vs fitted values

**Outputs:** PNG files: `01_rhat_distribution.png`, `02_divergences.png`, `03_nu_posterior.png`, etc.

**Prior versions:**
- `Iteration 3 results/diagnostics_v3.R` — V3 diagnostics, ADVI-based
- `Iteration 4/diagnostics_v4.R` — V4 diagnostics, Student-t ADVI
- `Iteration 3 results/prior_predictive_check.R` — V3 prior predictive simulation

---

## 12. Version History (V3 → V5)

### V3 — ADVI, Gaussian Likelihood
**Files:** `V3/command24v3_scc.R`, `V3/extract_v3_priors.R`, `Iteration 3 results/`

- Likelihood: **Gaussian** (normal)
- Estimation: **ADVI** (Automatic Differentiation Variational Inference) — fast but approximate
- Architecture: Single-stage; pitcher effects estimated jointly with population
- Problem: Gaussian likelihood was too sensitive to wild pitches; population estimates pulled
- Legacy: V3 posteriors were extracted by `extract_v3_priors.R` and used as informative priors for V4

### V4 — ADVI, Student-t Likelihood
**Files:** `V4/command24v4_scc.R`, `V4/extract_v4_priors.R`, `Iteration 4/`

- Likelihood: **Student-t** (robust)
- Estimation: **ADVI** (still approximate)
- Architecture: Still single-stage; pitcher random effects in the same model
- Improvement: Student-t handled outlier pitches correctly
- Problem: ADVI underestimates posterior variance; per-pitcher estimates overconfident with small N
- Legacy: Established the heteroscedastic sigma model and Student-t framework carried into V5

### V5 — NUTS, Two-Stage Architecture (Current)
**Files:** `V5/command[YY]v5_stage1_scc.R`, `V5/command[YY]v5_stage2.R`, `V5/pitcher_aim_stage2.stan`, `YYYY Results/`

- Likelihood: **Student-t**
- Estimation: **NUTS** (No-U-Turn Sampler) for Stage 1; **NUTS via Stan** for Stage 2
- Architecture: **Two-stage**
  - Stage 1: Population model on stratified sample → exact posteriors
  - Stage 2: Per-pitcher deviation model using Stage 1 as fixed parameters
- Improvements over V4:
  - Full MCMC (not variational) → honest uncertainty
  - Two-stage design allows per-pitcher Stan model with correct partial pooling
  - Runs feasibly on cluster because Stage 1 uses a manageable sample
  - Per-pitcher models run locally (fast, ~30–50 pitchers, 2 chains each)

---

## 13. HPC / Cluster Execution

All Stage 1 models run on the **Boston University Shared Computing Cluster (SCC)** via Sun Grid Engine (SGE).

### SGE Submission Scripts

| Script | Year | Specs |
|--------|------|-------|
| `run_command_v5_sge.sh` | 2024 | 8 cores, 24h, 8 GB/core |
| `run_command_2025_sge.sh` | 2025 | 8 cores, 24h, 8 GB/core |
| `run_command_v5_sge_2022.sh` | 2022 | 8 cores, 24h, 8 GB/core |
| `run_command_v5_sge_2023.sh` | 2023 | 8 cores, 24h, 8 GB/core |

**Example SGE header (`run_command_v5_sge_2022.sh`):**
```bash
#!/bin/bash -l
#$ -pe omp 8
#$ -l h_rt=24:00:00
#$ -l mem_per_core=8G
#$ -j y
#$ -o $HOME/coastal_carolina/logs/command_v5_stage1_2022.log
#$ -M asmith8@bu.edu
#$ -m bea

Rscript ~/coastal_carolina/command22v5_stage1_scc.R
```

### SCC File Structure (on cluster)
```
~/coastal_carolina/
├── command[YY]v5_stage1_scc.R
├── data_[YY]_clustered.rds       (uploaded before job)
└── output_[YY]/                  (created by R script)
    ├── model_height_[YY]_v5.rds
    ├── model_side_[YY]_v5.rds
    ├── scaling_params_[YY]_v5.rds
    ├── sigma_lookup_[YY]_v5.rds
    ├── pop_coef_height_[YY]_v5.rds
    └── pop_coef_side_[YY]_v5.rds
```

After the job completes, these files are downloaded to `YYYY Results/` on the local machine before Stage 2 runs.

**Reference:** `CLuster Instructions/SCC_Instructions.pdf`

---

## 14. Output Files Reference

### Per-Season Outputs (in `YYYY Results/`)

| File | Size | Description |
|------|------|-------------|
| `model_height_[YY]_v5.rds` | ~13 MB | Full brms Stage 1 height model object |
| `model_side_[YY]_v5.rds` | ~14 MB | Full brms Stage 1 side model object |
| `scaling_params_[YY]_v5.rds` | <1 MB | Height/side mean+SD, common clusters/counts, nu estimates |
| `sigma_lookup_[YY]_v5.rds` | <1 MB | (cluster, Count) → (sigma_h, sigma_s) lookup table |
| `pop_coef_height_[YY]_v5.rds` | <1 MB | Stage 1 posterior means: fixef, cluster_batter, count, cluster_count |
| `pop_coef_side_[YY]_v5.rds` | <1 MB | Same for horizontal location |
| `pitcher_aim_deviations_[YY]_v5.rds` | <1 MB | Per-pitcher delta by (cluster × batter) |
| `data_[YY]_scored_v5.rds` | 50–100 MB | All pitches with aim, miss, Command+ columns |
| `command_plus_all_[YY]_v5.rds` | <1 MB | Command+ for all pitchers |
| `command_plus_filtered_[YY]_v5.rds` | <1 MB | Command+ for ≥300 pitch pitchers only |
| `command_plus_leaderboard_[YY]_v5.csv` | <1 MB | Exported leaderboard for reporting |

### Leaderboard CSV Columns

```
PitcherId         — Trackman pitcher ID
Pitcher           — "Last, First" name
PitcherTeam       — Team code (e.g., SOU_GOL, CCU_CHA)
avg_miss_raw      — Mean miss distance in feet
avg_miss_std      — Mean standardized miss distance
sd_miss_raw       — SD of pitch-level miss (feet)
sd_miss_std       — SD of pitch-level miss (standardized)
n_pitches         — Total pitches qualifying
Command_Plus_Raw  — Raw Command+ (based on feet)
Command_Plus_Adj  — Adjusted Command+ (based on standardized distance) [PRIMARY]
```

---

## 15. Full Data Flow

```
Trackman FTP Server
        |
        | [Trackman_Scraper.R]
        v
Trackman Data/PBP/YYYY/MM/DD/*.csv
trackman.db  (SQLite, 60+ columns)
        |
        | [trackman_d[YY].R]
        | K-means on 7 pitch features
        v
initial results/data_[YY]_clustered.rds    (270 MB – 1.1 GB)
        |
        | [Upload to BU SCC]
        | [command[YY]v5_stage1_scc.R via run_command_v5_sge_[YY].sh]
        | MCMC (4 chains × 1000 post-warmup samples, 8 cores, ~12–20 hrs)
        v
SCC ~/coastal_carolina/output_[YY]/
   model_height/side, scaling_params, sigma_lookup, pop_coefs
        |
        | [Download to local YYYY Results/]
        v
YYYY Results/   (Stage 1 outputs)
        |
        | [command[YY]v5_stage2.R + pitcher_aim_stage2.stan]
        | Stan per-pitcher models (~30–50 pitchers)
        v
YYYY Results/   (Stage 2 outputs)
   data_[YY]_scored_v5.rds
   pitcher_aim_deviations_[YY]_v5.rds
   command_plus_leaderboard_[YY]_v5.csv
        |
        +---> [validation_master.R]
        |     7-part validation, outputs to validation/output/YYYY/
        |
        +---> [retention_check.R]
              Year-over-year stability
```

---

## 16. Technical Stack

| Component | Tools |
|-----------|-------|
| Language | R 4.3.1+ |
| Bayesian modeling (Stage 1) | `brms` (formula interface to Stan) + `cmdstanr` backend |
| Bayesian modeling (Stage 2) | `rstan` or `cmdstanr` direct Stan interface |
| Stan language | CmdStan (via cmdstanr) |
| Database | SQLite via `DBI` + `RSQLite` |
| Data manipulation | `tidyverse` (dplyr, tidyr, purrr, readr, stringr) |
| Visualization | `ggplot2` + `patchwork` |
| Clustering | `cluster` (k-means), `factoextra` (elbow detection) |
| Statistics | `moments`, `posterior`, `bayesplot` |
| FTP download | `RCurl` |
| Large data | `arrow` (parquet files in validation) |
| HPC | BU SCC, Sun Grid Engine (SGE), bash submission scripts |

---

## 17. Key Results & Benchmarks

### Convergence (Stage 1, V5)
- All Rhat < 1.01
- Bulk ESS > 400 for all parameters
- Divergences < 1% of post-warmup samples
- nu posterior mean: **5–7** (confirming fat-tailed pitch location distribution)

### Reliability (Block Analysis, Validation Part 3)
- Stabilizes at ~**200 pitches** (r > 0.45)
- Full-season inter-block r: **0.46–0.57**

### Same-Season Validity (Validation Part 2)
| Outcome | r with Command+ Adj |
|---------|-------------------|
| BB% | −0.40 to −0.47 |
| K% | +0.35 to +0.42 |
| K-BB% | +0.41 to +0.50 |
| FIP | −0.26 to −0.35 |
| RV/100 | −0.30 to −0.38 |

### Year-over-Year Stability (Retention Check)
- Command+ YoY r ≈ **0.40–0.55**
- Comparable to or better than FIP year-over-year stability in this sample

### Example Leaderboard Entries (2025)
- **Allen Colby (SOU_GOL):** 1,533 pitches, Command+ Adj = **131.1** (elite)
- Population average: **100**, SD ≈ **10**

---

## Appendix — Script Quick Reference

| Script | Location | Purpose | Runs On |
|--------|----------|---------|---------|
| `Trackman_Scraper.R` | `Player Projection - Tranfer Portal/` | FTP download + SQLite load | Local |
| `trackman_d22.R` | same | 2022 K-means clustering | Local |
| `trackman_d23.R` | same | 2023 K-means clustering | Local |
| `trackman_d2425.R` | same | 2024–2025 K-means clustering | Local |
| `command22v5_stage1_scc.R` | `V5/` | 2022 population aim model (MCMC) | SCC |
| `command23v5_stage1_scc.R` | `V5/` | 2023 population aim model (MCMC) | SCC |
| `command24v5_stage1_scc.R` | `V5/` | 2024 population aim model (MCMC) | SCC |
| `command25v5_stage1_scc.R` | `V5/` | 2025 population aim model (MCMC) | SCC |
| `command22v5_stage2.R` | `V5/` | 2022 per-pitcher deviation + scoring | Local |
| `command23v5_stage2.R` | `V5/` | 2023 per-pitcher deviation + scoring | Local |
| `command24v5_stage2.R` | `V5/` | 2024 per-pitcher deviation + scoring | Local |
| `command25v5_stage2.R` | `V5/` | 2025 per-pitcher deviation + scoring | Local |
| `pitcher_aim_stage2.stan` | `V5/` | Stan model for Stage 2 | (compiled locally) |
| `run_command_v5_sge_[YY].sh` | `V5/` | SGE job submission | SCC login node |
| `RunValueCreator.R` | `Run Value/` | Compute delta_RE per pitch | Local |
| `validation_master.R` | `validation/` | 7-part validation pipeline | Local |
| `retention_check.R` | `validation/` | Year-over-year Command+ stability | Local |
| `diagnostics_v5.R` | `Iteration 5/` | MCMC convergence + residual plots | Local |
| `last_1000_pitches.R` | `340 project/` | Query recent pitches from DB | Local |
