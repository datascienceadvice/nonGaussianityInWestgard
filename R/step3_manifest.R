# Stage 3 manifest.
suppressPackageStartupMessages(library(jsonlite))
dir.create("results/step3", showWarnings = FALSE, recursive = TRUE)
file_table <- function(files) {
  if (!length(files)) return(data.frame())
  data.frame(file = files, bytes = file.info(files)$size,
             md5 = unname(tools::md5sum(files)), stringsAsFactors = FALSE)
}
raw <- list.files("results/step3/raw", full.names = TRUE)
tables <- list.files("results/step3/tables", full.names = TRUE)
figures <- list.files("results/step3/figures", full.names = TRUE)
manifest <- file_table(raw)
write.csv(manifest, "results/step3/manifest.csv", row.names = FALSE)

code_files <- list.files(c("R", "lean/Westgard"), recursive = TRUE,
                         full.names = TRUE)
code_files <- code_files[grepl("\\.(R|r|lean)$", code_files)]
code_md5 <- tools::md5sum(code_files)
names(code_md5) <- code_files

lean_bin <- Sys.which("lean")
lean_version <- tryCatch(
  system2("lean", "--version", stdout = TRUE, stderr = TRUE),
  error = function(e) NA_character_
)
if (length(lean_version) > 1L) lean_version <- paste(lean_version, collapse = " | ")

meta <- list(
  generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
  r_version = R.version.string,
  rng_kind = RNGkind(),
  lean_version = lean_version,
  package_versions = list(
    PearsonDS = as.character(packageVersion("PearsonDS")),
    tolerance = as.character(packageVersion("tolerance")),
    matrixStats = as.character(packageVersion("matrixStats")),
    robustbase = as.character(packageVersion("robustbase"))
  ),
  raw = manifest,
  tables = file_table(tables),
  figures = file_table(figures),
  code_md5 = as.list(code_md5),
  architecture_note = paste(
    "Stage 3 uses the plan_step3 rule set: R_4s only for N=2 (cross-level).",
    "Stage 2 used within-level R_4s for N=1, so stage 2 and stage 3 are not",
    "directly comparable without accounting for that difference."
  ),
  calibration_note = paste(
    "Normal union calibration: B=2000, M=2000, MT RNG. Primary L95 target",
    "is 1% for N=1 and 2% for N=2; both 1% and 2% targets were stored.",
    "Skew oracle uses B=1000; skew bootstrap uses B_train=2000, B_boot=1000,",
    "B_val=2000."
  )
)
write_json(meta, "results/step3/manifest.json", pretty = TRUE, auto_unbox = TRUE)
cat("manifest rows:", nrow(manifest), "tables:", nrow(meta$tables),
    "figures:", nrow(meta$figures), "\n")
