# Run configured step 2 simulation groups and persist raw RDS files.
# Usage from project root:
#   Rscript R/step2_run.R
# Optional environment variables:
#   WG_STEP2_SUITE=main|target027|definition196|nonnormal
#   WG_STEP2_GROUP=<comma-separated group ids>
#   WG_STEP2_WORKERS=1|2
#   WG_STEP2_B_OVERRIDE / WG_STEP2_M_OVERRIDE (pilot only)
#   WG_STEP2_FORCE=1 (overwrite existing raw files)
#   WG_STEP2_RAW_DIR=results/step2/raw

source("R/step2_core.R")

specs <- readRDS("results/step2/config/groups.rds")
suite_filter <- Sys.getenv("WG_STEP2_SUITE", "")
group_filter <- Sys.getenv("WG_STEP2_GROUP", "")
raw_dir <- Sys.getenv("WG_STEP2_RAW_DIR", "results/step2/raw")
workers <- as.integer(Sys.getenv("WG_STEP2_WORKERS", "2"))
force <- identical(Sys.getenv("WG_STEP2_FORCE", "0"), "1")
B_override <- suppressWarnings(as.integer(Sys.getenv("WG_STEP2_B_OVERRIDE", "")))
M_override <- suppressWarnings(as.integer(Sys.getenv("WG_STEP2_M_OVERRIDE", "")))
dir.create(raw_dir, showWarnings = FALSE, recursive = TRUE)

if (nzchar(suite_filter)) {
  suites <- strsplit(suite_filter, ",", fixed = TRUE)[[1L]]
  specs <- Filter(function(s) s$suite %in% suites, specs)
}
if (nzchar(group_filter)) {
  ids <- trimws(strsplit(group_filter, ",", fixed = TRUE)[[1L]])
  specs <- Filter(function(s) s$group_id %in% ids, specs)
}
if (!length(specs)) stop("no groups selected")
if (!is.na(B_override) && B_override > 0L) specs <- lapply(specs, function(s) { s$B <- B_override; s })
if (!is.na(M_override) && M_override > 1L) specs <- lapply(specs, function(s) { s$M <- M_override; s })

run_one <- function(spec) {
  outfile <- file.path(raw_dir, paste0(spec$group_id, ".rds"))
  if (file.exists(outfile) && !force) {
    return(data.frame(group_id = spec$group_id, status = "skipped_exists",
                      seconds = NA_real_, stringsAsFactors = FALSE))
  }
  t0 <- proc.time()[["elapsed"]]
  ans <- step2_run_group(spec)
  tmp <- paste0(outfile, ".tmp.", Sys.getpid())
  saveRDS(ans, tmp, compress = "gzip")
  if (file.exists(outfile)) unlink(outfile)
  ok <- file.rename(tmp, outfile)
  if (!ok) stop("could not rename ", tmp, " to ", outfile)
  data.frame(group_id = spec$group_id, status = "completed",
             seconds = proc.time()[["elapsed"]] - t0, stringsAsFactors = FALSE)
}

cat(sprintf("Selected %d group(s); workers=%d; B override=%s; M override=%s\n",
            length(specs), workers, as.character(B_override), as.character(M_override)))
t_all <- proc.time()[["elapsed"]]
if (workers > 1L) {
  old_plan <- future::plan()
  on.exit(future::plan(old_plan), add = TRUE)
  future::plan(future::multisession, workers = workers)
  status <- future.apply::future_lapply(specs, run_one, future.seed = TRUE)
} else {
  status <- lapply(specs, run_one)
}
status <- do.call(rbind, status)
status$elapsed_total_sec <- proc.time()[["elapsed"]] - t_all
write.csv(status,
          file.path("results/step2/logs",
                    sprintf("run_status_%s.csv", format(Sys.time(), "%Y%m%d_%H%M%S"))),
          row.names = FALSE)
print(status)
cat("done; total_sec:", round(status$elapsed_total_sec[1L], 1), "\n")
