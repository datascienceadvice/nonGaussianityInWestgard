# Stage 3 figures.
suppressPackageStartupMessages(library(ggplot2))
dir.create("results/step3/figures", showWarnings = FALSE, recursive = TRUE)

cal <- read.csv("results/step3/tables/union_calibration.csv")
prim <- cal[cal$target_metric == "q95" &
              abs(cal$alpha - ifelse(cal$N == 1, 0.01, 0.02)) < 1e-12 &
              cal$feasible, ]
prim$architecture <- factor(prim$architecture,
                            levels = c("No10x", "Full_m10", "Full_m12",
                                       "Full_m14", "Full_m16"))
p1 <- ggplot(prim, aes(x = n, y = lambda, colour = architecture)) +
  geom_line(linewidth = 0.8) + geom_point(size = 1.7) +
  facet_wrap(~ N, labeller = labeller(N = function(x) paste0("N = ", x))) +
  labs(x = "Phase I sample size n", y = "Union-calibrated lambda*",
       colour = "Architecture",
       title = "Minimal union-calibration multiplier",
       subtitle = "Primary L95 target: 1% for N=1, 2% for N=2; normal model") +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave("results/step3/figures/step3_lambda.png", p1,
       width = 10, height = 6, dpi = 150)

att <- read.csv("results/step3/tables/rule_attribution_tol_scale_all.csv")
p2 <- ggplot(att, aes(x = factor(n), y = exclusive_share, fill = rule)) +
  geom_col(position = "fill") +
  facet_wrap(~ N, labeller = labeller(N = function(x) paste0("N = ", x))) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Phase I sample size n", y = "Share of union alarms",
       fill = "Rule", title = "Exclusive attribution of multirule alarms",
       subtitle = "Tol_scale_all thresholds; R_4s only for N=2") +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave("results/step3/figures/step3_attribution.png", p2,
       width = 10, height = 6, dpi = 150)

rel <- read.csv("results/step3/tables/union_reliability_matrix.csv")
p3 <- ggplot(rel, aes(x = sigma_level, y = P_ed_mean, colour = factor(n),
                      linetype = factor(N))) +
  geom_line(linewidth = 0.8) + geom_point(size = 1.6) +
  geom_hline(yintercept = 0.9, linetype = 3, linewidth = 0.4) +
  facet_wrap(~ N, labeller = labeller(N = function(x) paste0("N = ", x))) +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
  labs(x = "Sigma level", y = "P_ed (mean across laboratories)",
       colour = "n", linetype = "N",
       title = "Detection of the union-calibrated recommended policy",
       subtitle = "Delta = Sigma - 1.65; normal model; recommended protocol") +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave("results/step3/figures/step3_ped.png", p3,
       width = 10, height = 6, dpi = 150)

cat("step 3 figures written\n")
