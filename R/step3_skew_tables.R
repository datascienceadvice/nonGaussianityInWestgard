# Combine the Skew_Fix calibration tables.
o_files <- list.files("results/step3/tables",
                      pattern = "^skew_oracle_calibration_N[12]\\.csv$",
                      full.names = TRUE)
b_files <- list.files("results/step3/tables",
                      pattern = "^skew_bootstrap_calibration_N[12]\\.csv$",
                      full.names = TRUE)
o <- do.call(rbind, lapply(o_files, read.csv))
o$method <- "oracle_MC"
o$val_q95 <- NA_real_; o$val_mean <- NA_real_
b <- do.call(rbind, lapply(b_files, read.csv))
b$method <- "empirical_bootstrap"
keep <- c("method", "distribution", "n", "N", "architecture", "xbar_m",
          "lambda", "feasible", "target_alpha", "cal_q95", "cal_mean",
          "val_q95", "val_mean")
o$cal_q95 <- o$cal_q95; o$cal_mean <- o$cal_mean
b$cal_q95 <- b$boot_q95; b$cal_mean <- b$boot_mean
out <- rbind(o[, keep], b[, keep])
write.csv(out, "results/step3/tables/skew_union_summary.csv", row.names = FALSE)
cat("skew rows:", nrow(out), "\n")
