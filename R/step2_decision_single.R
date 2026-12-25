# Decision matrix for the single 1_3s rule (for comparison with the multirule).
s <- read.csv("results/step2/tables/step2_run_summary.csv")
suites <- c("main", "target027", "nonnormal")
s <- s[s$suite %in% suites, ]
s$criterion_pfr <- ifelse(s$suite == "target027", 0.0027, 0.01)
null <- s[s$condition == "null" & s$rule == "1_3s", ]
null$pfr_ok <- null$p95_rate <= null$criterion_pfr
rows <- list(); idx <- 1L
for (sig in 3:6) {
  pow <- s[s$condition == paste0("S", sig, "_165") & s$rule == "1_3s", ]
  if (!nrow(pow)) next
  z <- merge(
    pow, null[, c("suite", "n", "distribution", "N", "policy", "target_pfr",
                  "B", "M", "criterion_pfr", "p95_rate", "mean_rate",
                  "share_gt_0.01", "pfr_ok")],
    by = c("suite", "n", "distribution", "N", "policy", "target_pfr"),
    suffixes = c("", "_null")
  )
  if (!nrow(z)) next
  z$sigma_level <- sig
  z$P_ed <- z$mean_rate
  z$ped_ok <- z$P_ed >= 0.90
  z$decision <- z$pfr_ok & z$ped_ok
  rows[[idx]] <- z
  idx <- idx + 1L
}
out <- do.call(rbind, rows)
write.csv(out, "results/step2/tables/decision_matrix_single_1_3s.csv",
          row.names = FALSE)
cat("single 1_3s decision rows:", nrow(out), "\n")
print(out[out$sigma_level == 6 & out$distribution == "normal" &
            out$n %in% c(20, 100), c("n", "N", "policy", "p95_rate_null",
                                     "P_ed", "pfr_ok", "ped_ok")], row.names = FALSE)
