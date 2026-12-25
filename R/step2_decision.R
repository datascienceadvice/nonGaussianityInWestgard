# Decision matrix from the step 2 summary:
# false-alarm control at null and P_ed at Sigma levels, for N=1 and N=2.
# Run after R/step2_summarize.R.

s <- read.csv("results/step2/tables/step2_run_summary.csv")
suites <- c("main", "target027", "nonnormal")
s <- s[s$suite %in% suites, ]
s$criterion_pfr <- ifelse(s$suite == "target027", 0.0027, 0.01)

null <- s[s$condition == "null" & s$rule %in% c("multi", "multi_cross"), ]
null$pfr_ok <- null$p95_rate <= null$criterion_pfr
null$n_labs_exceed <- round(null$B * null$share_gt_0.01)

sigma_levels <- c(3, 4, 5, 6)
rows <- list(); idx <- 1L
for (sig in sigma_levels) {
  cond_name <- paste0("S", sig, "_165")
  pow <- s[s$condition == cond_name & s$rule %in% c("multi", "multi_cross"), ]
  if (!nrow(pow)) next
  # Join on the design key; P_fr always comes from the same suite/policy null.
  z <- merge(
    pow, null[, c("suite", "n", "distribution", "N", "policy", "target_pfr",
                  "rule", "B", "M", "criterion_pfr", "p95_rate", "mean_rate",
                  "share_gt_0.01", "pfr_ok")],
    by = c("suite", "n", "distribution", "N", "policy", "target_pfr", "rule"),
    suffixes = c("", "_null")
  )
  if (!nrow(z)) next
  z$sigma_level <- sig
  z$delta_definition <- 1.65
  z$P_ed <- z$mean_rate
  z$P_ed_threshold <- 0.90
  z$ped_ok <- z$P_ed >= 0.90
  z$decision <- z$pfr_ok & z$ped_ok
  rows[[idx]] <- z
  idx <- idx + 1L
}
dec <- do.call(rbind, rows)
write.csv(dec[dec$rule == "multi", ],
          "results/step2/tables/decision_matrix_multi.csv", row.names = FALSE)
write.csv(dec[dec$rule == "multi_cross" & dec$N == 2, ],
          "results/step2/tables/decision_matrix_multi_crosslevel.csv",
          row.names = FALSE)
print(dec[dec$rule == "multi" & dec$sigma_level %in% c(5, 6) & dec$N <= 2,
          c("suite", "n", "distribution", "N", "policy", "sigma_level",
            "p95_rate_null", "P_ed", "pfr_ok", "ped_ok", "decision")])
