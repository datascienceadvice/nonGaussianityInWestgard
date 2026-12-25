suppressPackageStartupMessages(library(ggplot2))
dir.create("results/figures", showWarnings = FALSE, recursive = TRUE)

# Figure 1: between-laboratory spread of conditional P_fr.
fig1 <- readRDS("results/fig1_lab_pfr.rds")
long1 <- do.call(rbind, lapply(fig1, function(z) {
  data.frame(
    n = z$meta$n,
    distribution = z$meta$distribution,
    rule = rep(colnames(z$probs), each = nrow(z$probs)),
    pfr = as.vector(z$probs)
  )
}))
long1 <- subset(long1, rule %in% c("1_2s", "1_3s", "10_xbar", "2_2s"))
long1$pfr_plot <- pmax(long1$pfr, 1e-6)
long1$distribution <- factor(long1$distribution,
  levels = c("normal", "pearson_s1.0_k3.0"),
  labels = c("Нормальное", "Пирсон: skew=1, excess=3"))
long1$rule <- factor(long1$rule, levels = c("1_3s", "2_2s", "10_xbar", "1_2s"),
                     labels = c("1_3s", "2_2s", "10_xbar", "1_2s"))
p1 <- ggplot(long1, aes(x = factor(n), y = pfr_plot, fill = rule)) +
  geom_boxplot(outlier.size = 0.15, linewidth = 0.3, width = 0.72,
               outlier.alpha = 0.15) +
  facet_wrap(~ distribution, scales = "free_y") +
  scale_y_log10(breaks = c(1e-4, 1e-3, 1e-2, 1e-1),
                labels = scales::label_number(drop0trailing = TRUE)) +
  coord_cartesian(ylim = c(1e-5, 0.5)) +
  labs(x = "Объём установочной серии n", y = "Условный P_fr на точку (лог. шкала)",
       fill = "Правило",
       title = "Лотерея установочной серии: условный P_fr по 10 000 виртуальным КДЛ",
       subtitle = "Классические пороги; показаны 5–95% и выбросы") +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave("results/figures/fig1_lab_pfr.png", p1, width = 12, height = 7, dpi = 150)

# Figure 2: fraction of laboratories with P_fr > 1% over the Pearson grid.
ng <- read.csv("results/null_grid.csv")
share_col <- grep("^share_gt_0\\.01$", names(ng), value = TRUE)
stopifnot(length(share_col) == 1L)
d2 <- subset(ng, method %in% c("Classic", "GOST_Trim") & rule == "1_3s" &
               n %in% c(20L, 50L) & kind == "pearson")
names(d2)[names(d2) == share_col] <- "share_gt_1pct"
d2$method <- factor(d2$method, levels = c("Classic", "GOST_Trim"),
                    labels = c("Классика", "ГОСТ-усечение"))
p2 <- ggplot(d2, aes(x = factor(skew), y = factor(excess), fill = share_gt_1pct)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_text(aes(label = sprintf("%.0f%%", 100 * share_gt_1pct)), size = 2.8) +
  facet_grid(n ~ method, labeller = labeller(n = function(x) paste0("n=", x))) +
  scale_fill_gradient(low = "#f7fbff", high = "#b2182b", limits = c(0, 1),
                      labels = scales::percent, name = "Доля КДЛ") +
  labs(x = "Асимметрия γ₁", y = "Избыточный эксцесс γ₂",
       title = "Доля лабораторий с условным P_fr > 1% для правила 1_3s",
       subtitle = "Сетка распределений Пирсона; B = 10 000 на сценарий") +
  theme_bw(base_size = 11) +
  theme(panel.grid = element_blank())
ggsave("results/figures/fig2_heatmap.png", p2, width = 9, height = 6, dpi = 150)

# Figure 3: six-sigma tradeoff between tolerance-calibrated limits and P_ed.
ss <- read.csv("results/six_sigma_tradeoff.csv")
ss <- subset(ss, threshold %in% c("Classic", "TI_1pct"))
ss$threshold <- factor(ss$threshold, levels = c("Classic", "TI_1pct"),
                       labels = c("Классический порог 3s",
                                  "Толерантный порог (99%, 95%)"))
ss$n <- factor(ss$n, labels = paste0("n=", sort(unique(ss$n))))
p3 <- ggplot(ss, aes(x = sigma_level, y = p_ed, colour = threshold,
                     linetype = n)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  geom_hline(yintercept = 0.9, colour = "grey45", linewidth = 0.4,
             linetype = "dotted") +
  scale_y_continuous(limits = c(0, 1), labels = scales::percent) +
  labs(x = "Sigma-level аналита", y = "P_ed при критическом сдвиге δ = S − 1.96",
       colour = "Порог", linetype = "Объём Phase I",
       title = "Компромисс P_fr–P_ed в координатах Six Sigma",
       subtitle = "Нормальная модель; P_ed — вероятность сигнала 1_3s при критическом систематическом сдвиге") +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave("results/figures/fig3_six_sigma.png", p3, width = 9, height = 6, dpi = 150)

cat("Figures written to results/figures.\n")
