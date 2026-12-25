# Check whether the archived step 1 bridge arrays are reproduced by the old
# bridge code with the default Mersenne-Twister RNG (they were run with one
# worker). This is an audit, not a step 2 simulation.

source("R/bridge_sim.R")
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
old <- readRDS("results/bridge_arrays.rds")
z <- old$arrays[[1L]]
re <- run_bridge_one(B = 1000L, M = 2000L, n = 20L, dist = make_normal(),
                     dist_index = 1L, base_seed = 20261224L,
                     keep_arrays = TRUE)
out <- data.frame(
  object = c("rate", "first"),
  max_abs_difference = c(
    max(abs(z$rate - re$rate), na.rm = TRUE),
    max(abs(z$first - re$first), na.rm = TRUE)
  ),
  identical = c(identical(z$rate, re$rate), identical(z$first, re$first)),
  rng_kind = RNGkind()[1L]
)
write.csv(out, "results/step2/tables/old_bridge_reproduction.csv", row.names = FALSE)
print(out)
