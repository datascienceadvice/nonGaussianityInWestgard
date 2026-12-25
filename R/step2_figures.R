# Step 2 figures. Run after R/step2_summarize.R and raw group files exist.

suppressPackageStartupMessages(library(ggplot2))
dir.create("results/step2/figures", showWarnings = FALSE, recursive = TRUE)

s <- read.csv("results/step2/tables/step2_run_summary.csv")

# Figure 1: null multirule P_fr distribution under the main policies (normal).
rows <- list(); idx <- 1L
for (n in c(20, 30, 50, 100)) for (N in 1:2) {
  for (pol in c("Classic", "Tol_only3", "Tol_scale2", "Tol_scale_all")) {
    fs <- sprintf("results/step2/raw/main_n%d_normal_N%d_b%d.rds", n, N, 1:2)
    rr <- lapply(fs, function(f) readRDS(f)$run_rate[, pol, "null", "multi"])
    v <- unlist(rr)
    rows[[idx]] <- data.frame(
      n = n, N = N, policy = pol,
      pfr = pmax(v, 1e-5), stringsAsFactors = FALSE
    )
    idx <- idx + 1L
  }
}
d1 <- do.call(rbind, rows)
d1$policy <- factor(d1$policy, levels = c("Classic", "Tol_only3", "Tol_scale2",
                                          "Tol_scale_all"))
p1 <- ggplot(d1, aes(x = factor(n), y = pfr, fill = policy)) +
  geom_boxplot(outlier.size = 0.15, outlier.alpha = 0.15, linewidth = 0.3) +
  geom_hline(yintercept = 0.01, linetype = 2, linewidth = 0.4) +
  facet_wrap(~ N, labeller = labeller(N = function(x) paste0("N = ", x))) +
  scale_y_log10(breaks = c(1e-4, 1e-3, 1e-2, 1e-1)) +
  coord_cartesian(ylim = c(1e-5, 0.5)) +
  labs(x = "Phase I sample size n", y = "Null multirule P_fr (log scale)",
       fill = "Policy", title = "Null multirule false-alarm rate across laboratories",
       subtitle = "Normal model; dashed line = 1%; B = 2000 laboratories") +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave("results/step2/figures/step2_null_multirule.png", p1,
       width = 12, height = 6.5, dpi = 150)

# Figure 2: multirule power under the main policies (normal).
d2 <- s[s$suite == "main" & s$distribution == "normal" &
           s$n %in% c(20, 100) & s$rule == "multi" &
           s$sigma_level %in% 3:6, ]
d2$policy <- factor(d2$policy, levels = c("Classic", "Tol_only3", "Tol_scale2",
                                          "Tol_scale_all"))
p2 <- ggplot(d2, aes(x = sigma_level, y = mean_rate, colour = policy,
                     linetype = factor(N))) +
  geom_line(linewidth = 0.8) + geom_point(size = 1.5) +
  geom_hline(yintercept = 0.9, linetype = 3, linewidth = 0.4) +
  facet_wrap(~ n, labeller = labeller(n = function(x) paste0("n = ", x))) +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
  labs(x = "Sigma level", y = "P_ed (multirule)",
       colour = "Threshold policy", linetype = "N",
       title = "Multirule detection probability in the normal model",
       subtitle = "Delta = Sigma - 1.65; positive systematic shift; B = 2000") +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave("results/step2/figures/step2_power_multirule.png", p2,
       width = 10, height = 6.5, dpi = 150)

# Figure 3: Six-Sigma sensitivity to the shift definition, single 1_3s rule.
d3 <- s[s$suite %in% c("main", "definition196") &
          s$distribution == "normal" & s$N == 1 & s$rule == "1_3s" &
          s$n %in% c(20, 100) & s$policy %in% c("Classic", "Tol_only3") &
          s$sigma_level %in% 3:6, ]
d3$definition <- ifelse(d3$suite == "definition196", "Delta = Sigma - 1.96",
                        "Delta = Sigma - 1.65")
p3 <- ggplot(d3, aes(x = sigma_level, y = mean_rate, colour = policy,
                     linetype = definition)) +
  geom_line(linewidth = 0.8) + geom_point(size = 1.5) +
  facet_wrap(~ n, labeller = labeller(n = function(x) paste0("n = ", x))) +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
  labs(x = "Sigma level", y = "P_ed (single 1_3s)",
       colour = "Policy", linetype = "Shift definition",
       title = "Single-rule power and the definition of the critical shift",
       subtitle = "Normal model, N = 1; 1.65 is the primary definition") +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave("results/step2/figures/step2_six_sigma_definition.png", p3,
       width = 10, height = 6.5, dpi = 150)

cat("step 2 figures written\n")
