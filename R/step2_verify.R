# Verify step 2 raw outputs, manifest integrity and summary dimensions.
# Run from project root after step2_manifest.R and step2_summarize.R.

specs <- readRDS("results/step2/config/groups.rds")
manifest <- read.csv("results/step2/manifest.csv")
if (nrow(manifest) != length(specs)) stop("manifest/spec length mismatch")
if (!all(manifest$exists)) stop("missing raw files: ",
                                paste(manifest$group_id[!manifest$exists], collapse = ", "))
raw_dir <- "results/step2/raw"
for (i in seq_along(specs)) {
  s <- specs[[i]]
  f <- file.path(raw_dir, paste0(s$group_id, ".rds"))
  md5 <- unname(tools::md5sum(f))
  if (!identical(md5, manifest$md5[i])) stop("md5 mismatch: ", s$group_id)
  r <- readRDS(f)
  if (r$meta$B != s$B || r$meta$M != s$M || r$meta$seed != s$seed ||
        r$meta$n != s$n || r$meta$N != s$N) stop("metadata mismatch: ", s$group_id)
  if (any(!is.finite(r$est_mu)) || any(!is.finite(r$est_sd)) ||
        any(r$est_sd <= 0)) stop("invalid estimates: ", s$group_id)
  if (any(!is.finite(r$run_rate)) || any(!is.finite(r$run_first)))
    stop("non-finite run output: ", s$group_id)
  if (any(r$run_first < 1L) || any(r$run_first > s$M + 1L))
    stop("first-trigger range: ", s$group_id)
  if (any(r$run_rate < 0 | r$run_rate > 1)) stop("rate range: ", s$group_id)
  if (s$N == 1L && any(r$run_rate[, , , "R_4s_cross"] != 0))
    stop("N=1 cross-level flag is not FALSE: ", s$group_id)
  if (s$N == 2L) {
    lv <- r$run_rate[, , , "multi_cross"] - r$run_rate[, , , "multi"]
    if (any(lv < -1e-12)) stop("multi_cross < multi: ", s$group_id)
  }
  if (i %% 10L == 0L) cat("verified", i, "/", length(specs), "\n")
}
summary <- read.csv("results/step2/tables/step2_run_summary.csv")
if (any(!is.finite(summary$mean_rate)) ||
      any(summary$mean_rate < 0 | summary$mean_rate > 1))
  stop("invalid summary rates")
cat("Step 2 verification passed for", length(specs), "groups;",
    "summary rows:", nrow(summary), "\n")
