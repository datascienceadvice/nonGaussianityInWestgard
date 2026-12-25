# Step 2 data dictionary

## Scope

This directory contains the calculation package for the second step of the
Westgard finite-sample study. No article text is written here. Old step 1
outputs are preserved in `archive/step1/` and in the original `results/` files.

## Simulation design

- `n`: number of Phase I observations per control level.
- `N`: number of independent control levels in a run. `N = 2` gives each level
  its own Phase I sample and its own Phase II stream. A run triggers if any
  level triggers.
- `B`: number of laboratories in a batch. Main groups use two independent
  batches of 1000 (pooled `B = 2000`); sensitivity groups use one batch of 1000.
- `M`: number of Phase II runs/observations after Phase I. `M = 2000`.
- `seed`: group seed; laboratory `b` uses `seed + b`.
- RNG kind is fixed in `R/step2_core.R`:
  `Mersenne-Twister` / `Inversion` / `Rejection`.

## Threshold policies

For `L = k_TI(n, P = 1 - target_pfr, conf = 0.95)` and `c = L / 3`:

| policy | k1 | k2 | k3 | k4 |
|---|---:|---:|---:|---:|
| Classic | 1 | 2 | 3 | 4 |
| Tol_only3 | 1 | 2 | L | 4 |
| Tol_scale2 | 1 | 2c | L | 4 |
| Tol_scale_all | c | 2c | L | 4c |

- `k1` is the threshold for `4_1s`; `k2` for `1_2s` and `2_2s`; `k3` for
  `1_3s`; `k4` for `R_4s` and for the cross-level `R_4s` sensitivity.
- `10_xbar` has no amplitude threshold and is unchanged by these policies.
- `1_2s` is a warning rule and is not part of the rejection union `multi`.
- `multi = 1_3s | 2_2s | R_4s | 4_1s | 10_xbar`.

For `N = 1`, the primary `R_4s` is the range of two consecutive observations
at the single level. For `N = 2`, primary `R_4s` remains within-level; the
separate `R_4s_cross` is `|z₁ - z₂| > k4` within a run, and `multi_cross` adds
it to the primary `multi`. `N = 1` has `R_4s_cross = FALSE` and
`multi_cross = multi`.

## Conditions

- `null`: `delta = 0`, `lambda = 1`.
- `S3_165`, ..., `S6_165`: `delta = Sigma - 1.65`, `lambda = 1`.
- `S3_196`, ..., `S6_196`: `delta = Sigma - 1.96`, `lambda = 1`.
  This is the sensitivity for the definition used in the step 1
  `six_sigma.R` script.
- Systematic shift is positive; both levels receive the same standardized
  shift when `N = 2`.

## Raw group RDS

Each file `results/step2/raw/<group_id>.rds` contains:

- `meta`: `group_id`, `suite`, `n`, `N`, `dist`, `skew`, `excess`, `B`, `M`,
  `batch`, `seed`, the exact `policies` and `conditions` data frames, rule
  names and R version.
- `est_mu`, `est_sd`: `B × N` matrices of the Phase I estimates per level.
- `level_rate`: `B × N × policy × condition × 7`, per-level fraction of
  triggered observations for the seven level rules.
- `level_first`: same dimensions, first trigger time per level (`M + 1` means
  no trigger).
- `run_rate`: `B × policy × condition × 9`, run-level fraction of triggered
  runs. The extra rules are `R_4s_cross` and `multi_cross`.
- `run_first`: same dimensions, first run-level trigger (`M + 1` means no
  trigger within the stream).
- `run_lag1`: same dimensions, per-laboratory estimate of
  `P(trigger at t+1 | trigger at t)`; `NA` if a rule never triggered.
- All arrays carry policy, condition and rule dimnames. The first dimension is
  the laboratory.

`level_rate`/`level_first` have only the seven level rules; `run_rate` and
`run_first` have the run-level rules. For `N = 1`, the run-level rules equal
the level rules for the seven base rules.

Representative full run-level flag matrices are saved separately as
`results/step2/raw/flags_<group_id>.rds`. Their `colMeans` and first-trigger
times were checked against the corresponding group files.

## Summary columns

`results/step2/tables/step2_run_summary.csv` contains, per
`suite × n × distribution × N × policy × condition × rule`:

- `mean_rate`, `se_rate`, 95% CI of the mean across laboratories;
- `median_rate`, `p95_rate`, `p99_rate`, `share_gt_0.01`,
  `share_gt_0.015`, `share_gt_0.02`;
- `n_ok`, `B`, `M`, batch count;
- `p_any_by_M = 1 - censor_share`: fraction of laboratories with at least one
  trigger by `M`;
- `p_first_inv_mean = 1 / arl_mean_trunc` and
  `p_first_inv_median = 1 / arl_median_km`: reciprocal ARL scales. These are
  **not** the same as `mean_rate` or `median_rate`; they are reported so that
  the `P_fr_point` vs first-trigger arithmetic can be checked explicitly;
- `arl_mean_trunc`: mean of `min(first, M)`;
- `arl_mean_trunc_se`: standard error across laboratories (naive; right
  censoring is visible via `arl_censor_share`);
- `arl_median_km`: Kaplan–Meier median of the first-trigger time (`NA` if
  survival stays above 0.5 through `M`);
- `arl_rmst_M`: restricted mean survival time to `M`;
- `arl_q25`, `arl_q75`, `arl_censor_share`;
- `lag1_mean`: mean of the per-laboratory conditional next-trigger
  probabilities (clustering diagnostic);
- `inv_mean_rate`, `inv_median_rate`, `mean_inv_rate_positive`,
  `n_zero_rate`: reciprocal and heterogeneity diagnostics;
- `P_ed` in power tables is `mean_rate` under the shifted condition. It is
  a stationary per-run trigger probability, not the probability of at least
  one trigger by `M`;
- `P_fr_point` in the step 2 discussion is `mean_rate` under `null`.

These are different quantities: `P_fr_point`, `P_any_by_M`, ARL and
`1 / ARL` must not be substituted for one another.

## Important reproducibility notes

- The step 1 `null_grid` was launched with `future::multisession`; future
  switches worker RNG to `L'Ecuyer-CMRG`. The RNG audit in
  `tables/rng_audit_old_null_grid.csv` reproduces the old value exactly with
  that kind and not with `Mersenne-Twister`. The step 2 engine deliberately
  fixes `Mersenne-Twister`; the two generations must not be mixed when
  comparing bit-for-bit.
- Step 1 bridge arrays were produced in a single-worker run and are reproduced
  exactly by the old bridge code with `Mersenne-Twister`; see
  `tables/old_bridge_reproduction.csv`. Their raw arrays are read by the audit
  script; no overwrite is performed.
- All raw files and seeds are listed in `manifest.csv`; code hashes and
  package versions are in `manifest.json`.
