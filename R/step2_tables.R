# Derived article-facing tables from the step 2 summary. Run after
# R/step2_summarize.R and R/step2_decision.R.

s <- read.csv("results/step2/tables/step2_run_summary.csv")

# Null calibration, multi-rule variants only.
write.csv(
  s[s$condition == "null" & s$rule %in% c("multi", "multi_cross"), ],
  "results/step2/tables/tolerance_multi_null.csv", row.names = FALSE
)

# Power table for the multirule (primary within-level R4s).
power <- s[s$condition != "null" & s$rule %in% c("multi", "multi_cross", "1_3s"), ]
# Join the null row of the same design key to each power row. definition196
# has no null condition, so its p_fr fields remain NA.
null <- s[s$condition == "null",
          c("suite", "n", "distribution", "N", "policy", "target_pfr",
            "rule", "mean_rate", "median_rate", "p95_rate", "share_gt_0.01",
            "arl_mean_trunc", "arl_median_km", "arl_censor_share")]
names(null)[names(null) %in% c("mean_rate", "median_rate", "p95_rate",
                               "share_gt_0.01", "arl_mean_trunc",
                               "arl_median_km", "arl_censor_share")] <-
  c("p_fr_null_mean", "p_fr_null_median", "p_fr_null_p95",
    "p_fr_null_share_gt_1pct", "arl0_null_mean", "arl0_null_median_km",
    "arl0_null_censor_share")
power <- merge(
  power, null,
  by = c("suite", "n", "distribution", "N", "policy", "target_pfr", "rule"),
  all.x = TRUE
)
power$P_ed <- power$mean_rate
write.csv(power, "results/step2/tables/power_tidy.csv", row.names = FALSE)
write.csv(power[power$rule == "multi", ],
          "results/step2/tables/tolerance_multi_power.csv", row.names = FALSE)
write.csv(power[power$rule == "1_3s", ],
          "results/step2/tables/single_1_3s_power.csv", row.names = FALSE)

# Full single-rule null calibration (for the supplementary table).
write.csv(
  s[s$condition == "null", ],
  "results/step2/tables/null_all_rules.csv", row.names = FALSE
)
cat("derived tables written\n")
