# Stream study for multirule P_fr, P_ed and truncated ARL.
source("R/bridge_sim.R")

B <- as.integer(Sys.getenv("WG_BRIDGE_B", "1000"))
M <- as.integer(Sys.getenv("WG_BRIDGE_M", "2000"))
workers <- as.integer(Sys.getenv("WG_WORKERS", "1"))

t0 <- proc.time()[["elapsed"]]
res <- run_bridge(B = B, M = M, workers = workers, keep_arrays = TRUE)
summary <- do.call(rbind, lapply(res$results, function(x) x$summary))
write.csv(summary, "results/bridge_summary.csv", row.names = FALSE)
array_list <- lapply(res$results, function(x) list(rate = x$rate, first = x$first,
                                                    gost_ok = x$gost_ok))
saveRDS(list(grid = res$grid, arrays = array_list),
        "results/bridge_arrays.rds")
writeLines(capture.output(sessionInfo()), "results/sessionInfo_bridge.txt")
cat("bridge rows:", nrow(summary), "B:", B, "M:", M, "workers:", workers,
    "elapsed_sec:", round(proc.time()[["elapsed"]] - t0, 1), "\n")
