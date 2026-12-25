# Known-parameter Six-Sigma checks for the single 1_3s rule.
# Delta = Sigma - 1.65 is the definition in plan_step2.txt; -1.96 is retained
# as the sensitivity used in the step 1 script. Run from project root.

tol <- read.csv("results/tolerance_factors.csv")
k_for <- function(n, target, conf = 0.95) {
  tol$k_tolerance[tol$n == n & abs(tol$target_pfr - target) < 1e-12 &
                    abs(tol$confidence - conf) < 1e-12]
}
rows <- list(); idx <- 1L
for (definition in c(1.65, 1.96)) {
  for (sig in 3:6) {
    delta <- sig - definition
    # Classic 3s at every n; tolerance k_TI at all four n and both targets.
    kset <- list(Classic = list(k = 3, n = NA, target = NA))
    for (n in c(20, 30, 50, 100)) {
      kset[[sprintf("TI_1pct_n%d", n)]] <- list(k = k_for(n, 0.01), n = n, target = 0.01)
      kset[[sprintf("TI_0.27pct_n%d", n)]] <- list(k = k_for(n, 0.0027), n = n, target = 0.0027)
    }
    for (label in names(kset)) {
      k <- kset[[label]]$k
      # For a positive shift delta, upper-tail detection and lower-tail term.
      p_up <- pnorm(delta - k)
      p_lo <- pnorm(-delta - k)
      rows[[idx]] <- data.frame(
        delta_definition = definition, sigma_level = sig, delta = delta,
        threshold = label, k = k,
        target_pfr = kset[[label]]$target, n = kset[[label]]$n,
        p_ed_one_sided = p_up, p_ed_two_sided = p_up + p_lo,
        stringsAsFactors = FALSE
      )
      idx <- idx + 1L
    }
  }
}
out <- do.call(rbind, rows)
write.csv(out, "results/step2/tables/six_sigma_known_parameter.csv", row.names = FALSE)
print(out[out$delta_definition == 1.65 & out$threshold %in% c("Classic", "TI_1pct_n20", "TI_1pct_n100") &
          out$sigma_level %in% c(4, 5, 6), ])
