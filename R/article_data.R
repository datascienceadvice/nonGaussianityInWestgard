#!/usr/bin/env Rscript
# Build the shared, article-ready data store used by both:
#   - R/make_article_figures.R
#   - scripts/make_article_tables_xlsx.py
# The stage results under results/step2 and results/step3 remain the source
# of truth; this script only takes curated snapshots for manuscript assets.

script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
root <- if (length(script_arg) > 0L) {
  normalizePath(dirname(sub("^--file=", "", script_arg[[1L]])))
} else {
  normalizePath(getwd())
}
if (!dir.exists(file.path(root, "results"))) {
  parent <- dirname(root)
  if (dir.exists(file.path(parent, "results"))) {
    root <- parent
  } else {
    stop("Cannot locate the project's results/ directory from: ", root)
  }
}
if (!dir.exists(file.path(root, "results"))) stop("Missing results/ directory")

results_dir <- file.path(root, "results")
data_dir <- file.path(results_dir, "article", "data")
dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)

manifest_rows <- list()

read_source <- function(relative) {
  path <- file.path(root, relative)
  if (!file.exists(path)) stop("Missing source result: ", path)
  read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
}

record <- function(file, source, n, description) {
  manifest_rows[[length(manifest_rows) + 1L]] <<- data.frame(
    file = file,
    source = source,
    rows = n,
    description = description,
    stringsAsFactors = FALSE
  )
}

write_snapshot <- function(relative_source, target, x, description) {
  write.csv(x, file.path(data_dir, target), row.names = FALSE, na = "")
  record(target, relative_source, nrow(x), description)
  message("wrote ", target, " (", nrow(x), " rows)")
}

# Plain copies of curated result tables.
write_snapshot(
  "results/step2/tables/estimator_audit.csv",
  "estimator_audit.csv",
  read_source("results/step2/tables/estimator_audit.csv"),
  "Estimator audit (used for Figure 1B)"
)
write_snapshot(
  "results/step2/tables/qn_efficiency.csv",
  "qn_efficiency.csv",
  read_source("results/step2/tables/qn_efficiency.csv"),
  "Finite-sample Qn efficiency (Table 1)"
)
write_snapshot(
  "results/null_grid.csv",
  "null_grid.csv",
  read_source("results/null_grid.csv"),
  "Stage 1 null grid (Table 1)"
)
write_snapshot(
  "results/table1.csv",
  "table1_thresholds.csv",
  read_source("results/table1.csv"),
  "Analytical and tolerance thresholds (Table 1)"
)
write_snapshot(
  "results/step2/tables/decision_matrix_multi.csv",
  "decision_matrix_multi.csv",
  read_source("results/step2/tables/decision_matrix_multi.csv"),
  "Stage 2 tolerance-multi-rule decision matrix (Table 2)"
)
write_snapshot(
  "results/step3/tables/rule_attribution_tol_scale_all.csv",
  "rule_attribution_tol_scale_all.csv",
  read_source("results/step3/tables/rule_attribution_tol_scale_all.csv"),
  "Stage 3 rule attribution (Figure 2)"
)
write_snapshot(
  "results/step3/tables/union_recommended_B5000.csv",
  "union_recommended_B5000.csv",
  read_source("results/step3/tables/union_recommended_B5000.csv"),
  "Final union calibration (Table 3 and graphical abstract)"
)
write_snapshot(
  "results/step3/tables/p_ed_grid_B5000.csv",
  "p_ed_grid_B5000.csv",
  read_source("results/step3/tables/p_ed_grid_B5000.csv"),
  "Final detection grid (Figure 3 and Table 4)"
)

# Aggregated stage 2 null rows needed by the graphical abstract.
step2 <- read_source("results/step2/tables/step2_run_summary.csv")
step2_ga <- step2[
  step2$suite == "main" &
    step2$rule == "multi" &
    step2$n == 20 & step2$N == 1 &
    step2$distribution == "normal" &
    step2$policy %in% c("Classic", "Tol_scale_all") &
    step2$condition == "null",
  ,
  drop = FALSE
]
write_snapshot(
  "results/step2/tables/step2_run_summary.csv (subset: main, normal, n=20, N=1, null; Classic/Tol_scale_all)",
  "stage2_null_ga.csv",
  step2_ga,
  "Stage 2 null summary rows used by the graphical abstract"
)

# Per-laboratory P_fr for the normal 1_3s panel of Figure 1.
lab <- readRDS(file.path(root, "results", "fig1_lab_pfr.rds"))
lab_rows <- lapply(lab, function(z) {
  if (!identical(z$meta$distribution[1], "normal")) return(NULL)
  data.frame(
    n = as.numeric(z$meta$n[1]),
    pfr_pct = 100 * as.numeric(z$probs[, "1_3s"]),
    stringsAsFactors = FALSE
  )
})
lab_df <- do.call(rbind, lab_rows)
write_snapshot(
  "results/fig1_lab_pfr.rds (normal scenarios, rule 1_3s, percent scale)",
  "figure1_lab_pfr.csv",
  lab_df,
  "Per-laboratory conditional P_fr for Figure 1A"
)

manifest <- do.call(rbind, manifest_rows)
write.csv(manifest, file.path(data_dir, "manifest.csv"), row.names = FALSE)
message("Shared article data written to ", data_dir)
