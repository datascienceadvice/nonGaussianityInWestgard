# Verify stage 3 outputs.
files <- list.files("results/step3/raw", pattern = "^union_calibration_n.*\\.rds$",
                    full.names = TRUE)
if (length(files) != 8L) stop("expected 8 normal calibration raw files; got ", length(files))
cal <- do.call(rbind, lapply(files, function(f) readRDS(f)$rows))
if (nrow(cal) != 160L) stop("expected 160 normal calibration rows; got ", nrow(cal))
primary <- cal[cal$feasible & cal$target_metric == "q95" &
                 abs(cal$alpha - ifelse(cal$N == 1, 0.01, 0.02)) < 1e-12, ]
if (any(primary$cal_q95 > primary$alpha + 1e-12))
  stop("some feasible primary calibration misses its in-sample target")
if (!file.exists("results/step3/tables/p_ed_grid.csv"))
  stop("p_ed_grid.csv missing")
p <- read.csv("results/step3/tables/p_ed_grid.csv")
if (nrow(p) != 224L) stop("expected 224 P_ed rows; got ", nrow(p))
b5 <- read.csv("results/step3/tables/union_recommended_B5000.csv")
if (nrow(b5) != 8L) stop("expected 8 B=5000 rows; got ", nrow(b5))
if (any(is.na(b5$lambda)) || any(!b5$ci_ok))
  stop("B=5000 strict calibration has a failed/infeasible cell")
if (any(b5$val_q95_ci_low > b5$val_q95 + 1e-12) ||
      any(b5$val_q95 > b5$val_q95_ci_high + 1e-12))
  stop("B=5000 point estimate lies outside its CI")
p5 <- read.csv("results/step3/tables/p_ed_grid_B5000.csv")
if (nrow(p5) != 56L) stop("expected 56 strict P_ed rows; got ", nrow(p5))
w <- read.csv("results/step3/tables/union_winning_policy.csv")
if (nrow(w) != 8L) stop("expected 8 winning policies; got ", nrow(w))
if (!all(table(p$n, p$N) == 28L)) stop("unexpected candidate x condition balance")
for (f in c("results/step3/tables/union_calibration.csv",
            "results/step3/tables/union_decision_matrix_all.csv",
            "results/step3/tables/union_recommended_B5000.csv",
            "results/step3/tables/skew_union_summary.csv",
            "results/step3/manifest.json")) {
  if (!file.exists(f)) stop("missing output: ", f)
}
cat("Stage 3 verification passed; calibration rows:", nrow(cal),
    "P_ed rows:", nrow(p), "winning policies:", nrow(w), "\n")
