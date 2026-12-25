# Full null grid (conditional P_fr distribution across virtual laboratories).
source("R/null_sim.R")

B <- as.integer(Sys.getenv("WG_NULL_B", "10000"))
workers <- as.integer(Sys.getenv("WG_WORKERS", "1"))
tol <- read.csv("results/tolerance_factors.csv")

t0 <- proc.time()[["elapsed"]]
res <- run_null_grid(B = B, tol_factors = tol,
                     workers = workers, include_r4s = TRUE,
                     include_tol = TRUE)
write.csv(res, "results/null_grid.csv", row.names = FALSE)
writeLines(capture.output(sessionInfo()), "results/sessionInfo_null.txt")
cat("null grid rows:", nrow(res), "B:", B, "workers:", workers,
    "elapsed_sec:", round(proc.time()[["elapsed"]] - t0, 1), "\n")
