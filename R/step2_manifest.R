# Build the step 2 manifest and environment record. Run after simulations.

specs <- readRDS("results/step2/config/groups.rds")
raw_dir <- "results/step2/raw"
rows <- lapply(specs, function(s) {
  f <- file.path(raw_dir, paste0(s$group_id, ".rds"))
  ok <- file.exists(f)
  data.frame(
    group_id = s$group_id, suite = s$suite, n = s$n, N = s$N,
    dist = s$dist_label, batch = s$batch, B = s$B, M = s$M,
    seed = s$seed, raw_file = f, exists = ok,
    bytes = if (ok) file.info(f)$size else NA_real_,
    md5 = if (ok) unname(tools::md5sum(f)) else NA_character_,
    stringsAsFactors = FALSE
  )
})
manifest <- do.call(rbind, rows)
write.csv(manifest, "results/step2/manifest.csv", row.names = FALSE)

# Auxiliary raw files, tables and figures (including step 2 flags and audits).
raw_all <- list.files(raw_dir, full.names = TRUE)
aux_raw <- raw_all[!basename(raw_all) %in% paste0(manifest$group_id, ".rds")]
file_table <- function(files) {
  if (!length(files)) return(data.frame())
  data.frame(file = files, bytes = file.info(files)$size,
             md5 = unname(tools::md5sum(files)), stringsAsFactors = FALSE)
}
aux_raw_tbl <- file_table(aux_raw)
config_files <- c("results/step2/config/groups.rds",
                  "results/step2/config/groups.csv")
config_tbl <- file_table(config_files)
tab_files <- list.files("results/step2/tables", full.names = TRUE)
tables_tbl <- file_table(tab_files)
fig_files <- list.files("results/step2/figures", full.names = TRUE)
figures_tbl <- file_table(fig_files)

pkgs <- c("PearsonDS", "tolerance", "robustbase", "future", "future.apply",
          "abind", "survival", "jsonlite", "ggplot2")
ip <- installed.packages()
pkg_versions <- setNames(ip[pkgs, "Version"], pkgs)
lean <- tryCatch(system2("D:/lean/bin/lean.exe", "--version", stdout = TRUE,
                         stderr = TRUE), error = function(e) NA_character_)
code_files <- sort(list.files(c("R", "lean/Westgard"), pattern = "\\.(R|lean)$",
                              recursive = TRUE, full.names = TRUE))
code_md5 <- setNames(unname(tools::md5sum(code_files)), code_files)

meta <- list(
  generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
  r_version = R.version.string,
  rng_kind = RNGkind(),
  lean_version = lean,
  package_versions = as.list(pkg_versions),
  groups = manifest,
  config = config_tbl,
  auxiliary_raw = aux_raw_tbl,
  tables = tables_tbl,
  figures = figures_tbl,
  code_md5 = as.list(code_md5),
  step1_rng_note = paste(
    "The step 1 null grid was run with future::multisession and thus used",
    "L'Ecuyer-CMRG in workers; the step 2 engine explicitly fixes RNGkind",
    "to Mersenne-Twister/Inversion/Rejection. The archived step 1 outputs",
    "remain reproducible with the old worker kind, not with the new engine."
  )
)
jsonlite::write_json(meta, "results/step2/manifest.json",
                     pretty = TRUE, auto_unbox = TRUE, na = "null")
writeLines(capture.output(sessionInfo()), "results/step2/environment_sessionInfo.txt")
writeLines(c(
  sprintf("R: %s", R.version.string),
  sprintf("RNGkind: %s", paste(RNGkind(), collapse = " / ")),
  sprintf("Lean: %s", paste(lean, collapse = " ")),
  sprintf("packages: %s", paste(names(pkg_versions), pkg_versions, sep = "=", collapse = "; "))
), "results/step2/environment.txt")
cat("manifest rows:", nrow(manifest), "existing:", sum(manifest$exists), "\n")
