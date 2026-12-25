# Step 2 configuration: all scenarios, policies, conditions and seeds.
# Run from the project root: Rscript R/step2_config.R

source("R/step2_core.R")

step2_dist <- function(label) {
  switch(
    label,
    normal = make_normal(),
    "pearson_s1.0_k3.0" = make_pearson(1.0, 3.0),
    "pearson_s1.5_k3.0" = make_pearson(1.5, 3.0),
    "mixture_0.05_n3" = make_mixture(),
    stop("unknown distribution label: ", label)
  )
}

step2_conditions_165 <- function() {
  data.frame(
    condition = c("null", "S3_165", "S4_165", "S5_165", "S6_165"),
    delta = c(0, 3 - 1.65, 4 - 1.65, 5 - 1.65, 6 - 1.65),
    lambda = 1,
    stringsAsFactors = FALSE
  )
}

step2_conditions_196 <- function() {
  data.frame(
    condition = c("S3_196", "S4_196", "S5_196", "S6_196"),
    delta = c(3 - 1.96, 4 - 1.96, 5 - 1.96, 6 - 1.96),
    lambda = 1,
    stringsAsFactors = FALSE
  )
}

build_step2_groups <- function() {
  tol <- read.csv("results/tolerance_factors.csv")
  specs <- list()
  add <- function(suite, n, dist_label, N, batch, B, target, policy_names,
                  conditions, seed) {
    policies <- step2_policy_table(n, target, 0.95, tol, include = policy_names)
    id <- sprintf("%s_n%d_%s_N%d_b%d", suite, n, dist_label, N, batch)
    specs[[length(specs) + 1L]] <<- list(
      group_id = id, suite = suite, n = as.integer(n), N = as.integer(N),
      dist_label = dist_label, dist = step2_dist(dist_label),
      batch = as.integer(batch), B = as.integer(B), M = 2000L,
      seed = as.integer(seed), policies = policies,
      conditions = conditions
    )
  }

  idx <- 0L
  next_seed <- function() {
    idx <<- idx + 1L
    20261224L + idx * 20000L
  }

  # Main: normal + moderate skewed/heavy Pearson, two independent batches.
  main_policies <- c("Classic", "Tol_only3", "Tol_scale2", "Tol_scale_all")
  for (batch in 1:2) for (n in c(20, 30, 50, 100)) {
    for (d in c("normal", "pearson_s1.0_k3.0")) for (N in 1:2) {
      add("main", n, d, N, batch, 1000, 0.01, main_policies,
          step2_conditions_165(), next_seed())
    }
  }

  # Tolerance target 0.27%: key n and both distributions.
  for (n in c(20, 100)) for (d in c("normal", "pearson_s1.0_k3.0")) for (N in 1:2) {
    add("target027", n, d, N, 1, 1000, 0.0027,
        c("Classic", "Tol_only3", "Tol_scale_all"),
        step2_conditions_165(), next_seed())
  }

  # Six-Sigma definition sensitivity: Delta = Sigma - 1.96 instead of -1.65.
  for (n in c(20, 100)) for (d in c("normal", "pearson_s1.0_k3.0")) for (N in 1:2) {
    add("definition196", n, d, N, 1, 1000, 0.01,
        c("Classic", "Tol_only3"), step2_conditions_196(), next_seed())
  }

  # Non-Gaussian sensitivity: mixture and a more extreme Pearson distribution.
  for (n in c(20, 50)) for (d in c("mixture_0.05_n3", "pearson_s1.5_k3.0")) for (N in 1:2) {
    add("nonnormal", n, d, N, 1, 1000, 0.01,
        c("Classic", "Tol_only3", "Tol_scale_all"),
        step2_conditions_165(), next_seed())
  }

  specs
}

if (sys.nframe() == 0L) {
  dir.create("results/step2/config", showWarnings = FALSE, recursive = TRUE)
  specs <- build_step2_groups()
  saveRDS(specs, "results/step2/config/groups.rds")
  rows <- do.call(rbind, lapply(specs, function(s) {
    data.frame(
      group_id = s$group_id, suite = s$suite, n = s$n, N = s$N,
      dist = s$dist_label, batch = s$batch, B = s$B, M = s$M,
      seed = s$seed,
      policies = paste(s$policies$policy, collapse = ";"),
      conditions = paste(s$conditions$condition, collapse = ";"),
      stringsAsFactors = FALSE
    )
  }))
  write.csv(rows, "results/step2/config/groups.csv", row.names = FALSE)
  cat("groups:", length(specs), "\n")
  print(table(rows$suite))
}
