# Stage 3 data dictionary

## Rule architecture

This stage follows `plan_step3.txt`, not the stage 2 rule set:

- `N = 1`: rules `1_3s`, `2_2s`, `4_1s`, optional `m_xbar`; no `R_4s`.
- `N = 2`: the same rules per level plus cross-level
  `R_4s = |z1 - z2| > 4*lambda` in the same run.
- `1_2s` remains a warning rule and is not in the rejection union.
- The stage 2 engine used within-level `R_4s` for `N = 1`. Stage 2 and stage 3
  must not be compared directly without accounting for that difference.

For a multiplier `lambda`:

- `1_3s`: `|z| > 3*lambda`
- `2_2s`: two consecutive `|z| > 2*lambda` with the same sign
- `4_1s`: four consecutive `z > lambda` or four `z < -lambda`
- `R_4s`: `|z1 - z2| > 4*lambda` (N=2 only)
- `m_xbar`: `m` consecutive `z > 0` or `z < 0`; independent of `lambda`

## Calibration files

`results/step3/raw/union_calibration_n<n>_N<N>.rds` contains one data frame
`rows`, with columns:

- `n`, `N`, `architecture` (`No10x`, `Full_m10`, `Full_m12`, `Full_m14`,
  `Full_m16`), `xbar_m`, `target_metric` (`q95` or `mean`), `alpha`
  (`0.01` or `0.02`)
- `lambda`: minimal multiplier found by bisection; `NA` if infeasible
- `feasible`: whether the target metric can be reached
- `cal_q95`, `cal_mean`: null P_fr metrics on the calibration sample
- `val_q95`, `val_mean`: metrics on the independent validation sample
- `B`, `M`, `seed_cal`, `seed_val`.

`union_calibration.csv` combines all 160 rows. `union_calibration_primary.csv`
keeps primary alpha (1% for N=1, 2% for N=2). `union_winning_policy.csv` is the
chosen working protocol (`Full_m12` for n<50, `No10x/Full_m10` for n>=50);
`union_min_lambda_policy.csv` is the alternative selection by smallest lambda.

`No10x` means "no xbar rule for n<50, 10_xbar for n>=50". For n>=50 the labels
`No10x` and `Full_m10` denote the same rule set.

## P_ed and ARL1

`p_ed_grid.csv` (`results/step3/raw/p_ed_evaluation.rds` stores the same
objects) has one row per candidate policy and condition:

- `condition`: `null`, `SE3`, `SE4`, `SE5`, `SE6`, `RE1.5`, `RE2.0`
- `type`: `null`, `SE` (systematic shift), `RE` (pure random error)
- `sigma_level`: 3-6 for SE, otherwise NA
- `delta`: `Sigma - 1.65` for SE, 0 for null/RE
- `scale`: 1 for null/SE, 1.5 or 2.0 for RE
- `P_ed_mean`, `P_ed_q05`, `P_ed_q95`: mean and 5th/95th percentiles of the
  per-laboratory run-trigger frequency
- `ARL1_mean_trunc`, `ARL1_median_km`, `ARL1_rmst_M`,
  `ARL1_censor_share`: first-trigger-time summaries.
- `B`, `M`, `eval_seed`.

`union_reliability_matrix.csv` is the compact Sigma 3-6 table for the
recommended policy. `union_re_detection.csv` gives the pure random-error results.
`union_decision_matrix_all.csv` includes all condition types.

## Rule attribution

`rule_attribution_tol_scale_all.csv`: exclusive shares of union alarms under
`Tol_scale_all` thresholds (`lambda = k_TI/3`, `m_xbar = 10`) for the stage 3
rule set. `R_4s` is zero for N=1 by construction. Columns include rule name,
exclusive share/count, total union count, n, N, B, M, seed.

## Skew_Fix

- `skew_oracle_calibration_N1.csv` / `_N2.csv`: direct MC calibration with
  the true Pearson law, B=1000.
- `skew_bootstrap_calibration_N1.csv` / `_N2.csv`: empirical-bootstrap
  calibration from pooled training Phase I (B_train=2000, B_boot=1000,
  validation B=2000).
- `skew_union_summary.csv`: both methods combined.

The transform variant (Box-Cox/log) is not included; it needs an explicit
positive shift and a definition of power after transformation.

## Files

- raw: `results/step3/raw/`
- tables: `results/step3/tables/`
- figures: `results/step3/figures/`
- logs: `results/step3/logs/`
- manifest: `results/step3/manifest.json`, `manifest.csv`
- technical report: `REPORT_STEP3.md`
