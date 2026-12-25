# ==============================================================================
# Publication-grade figures for Biochemia Medica
# Packages: ggplot2, dplyr, tidyr, readr, patchwork, scales, ggrepel
#
# Every plotted value is read from an existing result file.  This script only
# chooses scenarios, visual encodings and labels; it does not simulate data.
# ==============================================================================
suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(patchwork)
  library(scales)
  library(ggrepel)
})

# Resolve the project root so the script works from the repository root, from
# R/, or from the ignored article/ directory.
script_arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
root <- if (length(script_arg) > 0L) {
  normalizePath(dirname(sub("^--file=", "", script_arg[[1L]])))
} else {
  normalizePath(getwd())
}
if (!dir.exists(file.path(root, "results"))) {
  parent <- dirname(root)
  if (dir.exists(file.path(parent, "results"))) {
    root <- parent
  } else {
    stop("Cannot locate the project's results/ directory from: ", root)
  }
}
if (!dir.exists(file.path(root, "results"))) {
  stop("Cannot locate the project's results/ directory from: ", root)
}
results_dir <- file.path(root, "results")
data_dir <- file.path(results_dir, "article", "data")
out_dir <- file.path(results_dir, "article", "figures")
if (!dir.exists(data_dir)) {
  stop("Shared article data not found; run R/article_data.R first: ", data_dir)
}
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# 0. Editorial Theme & Palette (Colorblind-safe)
# ------------------------------------------------------------------------------
pal_main <- c(
  "N=1" = "#1B365D",
  "N=2" = "#008080",
  "Classic" = "#A61C3C",
  "GOST ±3S" = "#D55E00",
  "Robust Qn" = "#E69F00",
  "Union" = "#0072B2"
)

pal_rules <- c(
  "10_xbar" = "#A61C3C",
  "4_1s"    = "#D55E00",
  "2_2s"    = "#E69F00",
  "R_4s"    = "#009E73",
  "1_3s"    = "#1B365D",
  "1_ks"    = "#1B365D"
)

theme_bm <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      text = element_text(color = "#1A1A1A"),
      plot.title = element_text(face = "bold", size = base_size + 1.5, margin = margin(b = 4)),
      plot.subtitle = element_text(color = "#4A4A4A", size = base_size - 0.5, margin = margin(b = 8)),
      plot.caption = element_text(color = "#666666", size = base_size - 2, hjust = 0),
      axis.title = element_text(face = "bold", size = base_size),
      axis.text = element_text(color = "#2B2B2B", size = base_size - 1),
      strip.text = element_text(face = "bold", size = base_size, color = "#1B365D"),
      strip.background = element_rect(fill = "#F0F4F8", color = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_line(color = "#E8ECF0", linewidth = 0.35),
      panel.grid.major.y = element_line(color = "#E8ECF0", linewidth = 0.35),
      legend.position = "top",
      legend.title = element_text(face = "bold", size = base_size - 0.5),
      legend.text = element_text(size = base_size - 1),
      plot.margin = margin(10, 12, 10, 12)
    )
}

# Helper to match flexible column names
pick_col <- function(df, candidates) {
  hit <- intersect(candidates, names(df))
  if (length(hit) == 0) {
    stop("None of columns found: ", paste(candidates, collapse = ", "),
         "\nAvailable columns: ", paste(names(df), collapse = ", "))
  }
  hit[1]
}

save_pub <- function(plot_obj, name, width = 10, height = 5.2) {
  ggsave(
    filename = file.path(out_dir, paste0(name, ".pdf")),
    plot = plot_obj, width = width, height = height, device = cairo_pdf
  )
  ggsave(
    filename = file.path(out_dir, paste0(name, ".png")),
    plot = plot_obj, width = width, height = height, dpi = 300, bg = "white"
  )
}

as_percent <- function(x) {
  if (max(x, na.rm = TRUE) <= 1.01) x * 100 else x
}

fmt_number <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

# ------------------------------------------------------------------------------
# FIGURE 1: Laboratory-level P_fr heterogeneity + sigma-hat shrinkage
# ------------------------------------------------------------------------------
# Panel A: per-laboratory conditional P_fr from the shared stage-1 snapshot
lab_path <- file.path(data_dir, "figure1_lab_pfr.csv")
if (!file.exists(lab_path)) stop("Missing shared article data: ", lab_path)
lab_raw <- read_csv(lab_path, show_col_types = FALSE)
if (!all(c("n", "pfr_pct") %in% names(lab_raw))) {
  stop("figure1_lab_pfr.csv must contain n and pfr_pct")
}
message("Loaded ", basename(lab_path), "; rows = ", nrow(lab_raw))

df_f1a <- lab_raw %>%
  transmute(n = as.numeric(n), pfr_pct = as.numeric(pfr_pct)) %>%
  mutate(n = factor(paste0("n = ", n), levels = paste0("n = ", sort(unique(n)))))

if (nrow(df_f1a) == 0) stop("No rows found in figure1_lab_pfr.csv")

df_f1a_stats <- df_f1a %>%
  group_by(n) %>%
  summarise(
    mean_v = mean(pfr_pct),
    q95_v  = quantile(pfr_pct, 0.95),
    frac15 = mean(pfr_pct > 1.5) * 100,
    n_labs = n(),
    .groups = "drop"
  )

nominal_pfr <- 2 * pnorm(-3) * 100

p1a <- ggplot(df_f1a, aes(x = pfr_pct, y = after_stat(density))) +
  annotate("rect", xmin = 1.5, xmax = Inf, ymin = 0, ymax = Inf,
           fill = "#A61C3C", alpha = 0.08) +
  geom_histogram(bins = 60, fill = "#1B365D", alpha = 0.78, color = "white", linewidth = 0.15) +
  geom_vline(xintercept = nominal_pfr, linetype = "dashed", color = "#008080", linewidth = 0.75) +
  geom_vline(data = df_f1a_stats, aes(xintercept = mean_v),
             linetype = "solid", color = "#D55E00", linewidth = 0.8) +
  geom_vline(data = df_f1a_stats, aes(xintercept = q95_v),
             linetype = "dotted", color = "#A61C3C", linewidth = 0.9) +
  geom_text(
    data = df_f1a_stats,
    aes(x = 3.2, y = Inf,
        label = sprintf("Mean: %.2f%%\np95: %.2f%%\nP(>1.5%%): %.1f%%", mean_v, q95_v, frac15)),
    vjust = 1.25, hjust = 0, size = 3.1, fontface = "bold", color = "#2B2B2B"
  ) +
  facet_wrap(~n, ncol = 1, scales = "free_y") +
  coord_cartesian(xlim = c(0, 5.5)) +
  labs(
    title = expression("Laboratory-level " * P[fr] * " dispersion (" * 1[3*s] * ", normal)"),
    subtitle = sprintf(
      "Teal dashed: nominal %.2f%%; orange solid: mean; red dotted: 95th percentile; shaded: >1.5%%",
      nominal_pfr
    ),
    caption = sprintf("Stage 1 simulation; %s laboratories per n.", fmt_number(unique(df_f1a_stats$n_labs)[1])),
    x = expression("Individual laboratory " * P[fr] * " (%)"),
    y = "Density"
  ) +
  theme_bm(10.5)

# Panel B: verified E[sigma_hat / sigma] shrinkage from the stage 2 audit
est_path <- file.path(data_dir, "estimator_audit.csv")
if (!file.exists(est_path)) stop("Missing shared article data: ", est_path)
est_raw <- read_csv(est_path, show_col_types = FALSE)

df_f1b <- est_raw %>%
  filter(
    (distribution == "normal" & n == 20 & method == "GOST_Trim") |
      (distribution == "pearson_s1.0_k3.0" & method %in% c("GOST_Trim", "Robust_Qn") & n %in% c(20, 100))
  ) %>%
  transmute(
    Distribution = recode(
      distribution,
      normal = "Normal (0, 0)",
      pearson_s1.0_k3.0 = "Pearson (1, 3)"
    ),
    n = factor(paste0("n = ", n), levels = c("n = 20", "n = 100")),
    Estimator = recode(method, GOST_Trim = "GOST ±3S", Robust_Qn = "Robust Qn"),
    Ratio = as.numeric(mean_scale)
  ) %>%
  arrange(Distribution, n, Estimator) %>%
  mutate(
    Scenario = paste(Distribution, n, sep = " · "),
    Scenario = factor(Scenario, levels = rev(unique(Scenario)))
  )

if (nrow(df_f1b) == 0) stop("No rows selected from estimator_audit.csv")

p1b <- ggplot(df_f1b, aes(x = Ratio, y = Scenario, color = Estimator)) +
  geom_vline(xintercept = 1.000, linetype = "dashed", color = "#008080", linewidth = 0.8) +
  geom_segment(aes(x = 1.000, xend = Ratio, y = Scenario, yend = Scenario),
               linewidth = 1.1, alpha = 0.75) +
  geom_point(size = 4.2) +
  geom_text_repel(
    aes(label = sprintf("%.3f", Ratio)),
    nudge_x = -0.012, direction = "y", hjust = 1,
    size = 3.3, fontface = "bold", show.legend = FALSE,
    seed = 1, min.segment.length = 0.1, box.padding = 0.35, segment.size = 0.25
  ) +
  scale_color_manual(values = c("GOST ±3S" = "#D55E00", "Robust Qn" = "#A61C3C")) +
  scale_x_continuous(
    limits = c(
      min(0.88, min(df_f1b$Ratio, na.rm = TRUE) - 0.02),
      max(1.01, max(df_f1b$Ratio, na.rm = TRUE) + 0.01)
    ),
    breaks = seq(0.88, 1.00, 0.02)
  ) +
  labs(
    title = expression("Systematic scale underestimation: " * E * "[" * hat(sigma) / sigma * "]"),
    subtitle = "Phase-I scale estimates on normal and skewed heavy tails",
    caption = "Stage 2 estimator audit; mean estimated-to-true scale ratio.",
    x = expression("Mean estimated-to-true scale ratio (" * E * "[" * hat(sigma) / sigma * "])"),
    y = NULL,
    color = "Phase I estimator"
  ) +
  theme_bm(10.5)

fig1 <- (p1a | p1b) +
  plot_layout(widths = c(1.15, 1)) +
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 14, color = "#1B365D"))

save_pub(fig1, "Fig1_heterogeneity_and_shrinkage", width = 11.5, height = 7.4)

# ------------------------------------------------------------------------------
# FIGURE 2: Rule Attribution (Tol_scale_all) + Final Union Calibration CI Plot
# ------------------------------------------------------------------------------
attr_path <- file.path(data_dir, "rule_attribution_tol_scale_all.csv")
if (!file.exists(attr_path)) stop("Missing shared article data: ", attr_path)
attr_raw <- read_csv(attr_path, show_col_types = FALSE)
message("Attribution columns: ", paste(names(attr_raw), collapse = ", "))

col_n    <- pick_col(attr_raw, c("n", "n_phase1", "N_phase1"))
col_N    <- pick_col(attr_raw, c("N", "n_levels", "levels"))
col_rule <- pick_col(attr_raw, c("rule", "Rule", "component"))
col_sh   <- pick_col(attr_raw, c("exclusive_share", "share", "excl_share", "pct", "prop"))

df_attr <- attr_raw %>%
  transmute(
    n_num = as.numeric(.data[[col_n]]),
    N_num = as.numeric(.data[[col_N]]),
    rule = sub("^exclusive\\.", "", as.character(.data[[col_rule]])),
    share = as.numeric(.data[[col_sh]])
  ) %>%
  mutate(
    share_pct = as_percent(share),
    n = factor(n_num, levels = sort(unique(n_num))),
    N = factor(paste0("N = ", N_num), levels = paste0("N = ", sort(unique(N_num))))
  )

rule_levels <- intersect(c("10_xbar", "4_1s", "2_2s", "R_4s", "1_3s", "1_ks"), unique(df_attr$rule))
df_attr <- df_attr %>%
  mutate(rule = factor(rule, levels = rule_levels))

p2a <- ggplot(df_attr, aes(x = n, y = share_pct, fill = rule)) +
  geom_col(width = 0.68, color = "white", linewidth = 0.35) +
  geom_text(
    aes(label = ifelse(share_pct >= 7, sprintf("%.1f%%", share_pct), "")),
    position = position_stack(vjust = 0.5),
    color = "white", fontface = "bold", size = 3.0
  ) +
  facet_wrap(~N) +
  scale_fill_manual(
    values = pal_rules, na.value = "#7F8C8D",
    breaks = rule_levels,
    labels = c(
      "10_xbar" = expression(10[bar(x)]),
      "4_1s" = expression(4[1*s]),
      "2_2s" = expression(2[2*s]),
      "R_4s" = expression(R[4*s]),
      "1_3s" = expression(1[3*s]),
      "1_ks" = expression(1[ks])
    )[rule_levels]
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.03)), labels = function(x) paste0(x, "%")) +
  labs(
    title = "Exclusive false-rejection attribution by rule",
    subtitle = expression("Unthresholded " * 10[bar(x)] * " dominates small-n alarms, defeating component scaling"),
    x = "Phase I sample size (n)",
    y = "Share of exclusive false rejections",
    fill = "Rule"
  ) +
  theme_bm(10.5)

# Final B=5000 validation table (used by the graphical abstract).
rec_path <- file.path(data_dir, "union_recommended_B5000.csv")
if (!file.exists(rec_path)) stop("Missing shared article data: ", rec_path)
rec_raw <- read_csv(rec_path, show_col_types = FALSE)
message("Recommended B5000 columns: ", paste(names(rec_raw), collapse = ", "))

c_n      <- pick_col(rec_raw, c("n"))
c_N      <- pick_col(rec_raw, c("N"))
c_pol    <- pick_col(rec_raw, c("policy", "Policy"))
c_lam    <- pick_col(rec_raw, c("lambda", "lambda_star", "lam"))
c_q95    <- pick_col(rec_raw, c("val_q95", "validation_q95", "q95_val", "q95"))
c_lo     <- pick_col(rec_raw, c("val_q95_ci_low", "ci_low", "q95_ci_low", "ci_lower", "lwr"))
c_hi     <- pick_col(rec_raw, c("val_q95_ci_high", "ci_high", "q95_ci_high", "ci_upper", "upr"))
c_target <- pick_col(rec_raw, c("target_q95", "target", "margin_q95"))
c_budget <- pick_col(rec_raw, c("budget_q95", "budget"))

raw_q95 <- as.numeric(rec_raw[[c_q95]])
raw_lo  <- as.numeric(rec_raw[[c_lo]])
raw_hi  <- as.numeric(rec_raw[[c_hi]])
pct_mult <- if (max(c(raw_q95, raw_lo, raw_hi), na.rm = TRUE) <= 0.2) 100 else 1

df_rec <- tibble(
  n_num = as.numeric(rec_raw[[c_n]]),
  N_num = as.numeric(rec_raw[[c_N]]),
  policy = sub("^No10x/", "", as.character(rec_raw[[c_pol]])),
  lambda = as.numeric(rec_raw[[c_lam]]),
  q95 = raw_q95 * pct_mult,
  ci_lo = raw_lo * pct_mult,
  ci_hi = raw_hi * pct_mult,
  margin = as.numeric(rec_raw[[c_target]]) * pct_mult,
  budget = as.numeric(rec_raw[[c_budget]]) * pct_mult
) %>%
  arrange(N_num, n_num)

df_rec <- df_rec %>%
  mutate(
    n = factor(n_num, levels = sort(unique(n_num))),
    N = factor(
      sprintf("N = %d (budget %.2f%%)", N_num, budget),
      levels = unique(sprintf("N = %d (budget %.2f%%)", N_num, budget))
    )
  )

# Figure 2 now contains only the attribution panel (the former panel A).
# df_rec / rec_raw remain available for the graphical abstract.
fig2 <- p2a

save_pub(fig2, "Fig2_attribution", width = 10.5, height = 5.4)

# ------------------------------------------------------------------------------
# FIGURE 3: Six Sigma Reliability Heatmap + Random-Error Blind Spot
# ------------------------------------------------------------------------------
ped_path <- file.path(data_dir, "p_ed_grid_B5000.csv")
if (!file.exists(ped_path)) stop("Missing shared article data: ", ped_path)
ped_raw <- read_csv(ped_path, show_col_types = FALSE)
message("p_ed_grid_B5000 columns: ", paste(names(ped_raw), collapse = ", "))

c_pn     <- pick_col(ped_raw, c("n"))
c_pN     <- pick_col(ped_raw, c("N"))
c_cond   <- pick_col(ped_raw, c("condition", "scenario", "shift", "error_type", "err"))
c_type   <- pick_col(ped_raw, c("type"))
c_sigma  <- pick_col(ped_raw, c("sigma_level"))
c_scale  <- pick_col(ped_raw, c("scale"))
c_pmn    <- pick_col(ped_raw, c("P_ed_mean", "p_ed_mean", "mean_p_ed", "Ped_mean", "mean"))
c_pq05   <- pick_col(ped_raw, c("P_ed_q05", "p_ed_q05", "q05_p_ed", "Ped_q05", "q05", "p05"))

df_ped <- ped_raw %>%
  transmute(
    n_num = as.numeric(.data[[c_pn]]),
    N_num = as.numeric(.data[[c_pN]]),
    condition = as.character(.data[[c_cond]]),
    type = as.character(.data[[c_type]]),
    sigma_level = suppressWarnings(as.numeric(.data[[c_sigma]])),
    scale = suppressWarnings(as.numeric(.data[[c_scale]])),
    ped_mean = as.numeric(.data[[c_pmn]]),
    ped_q05 = as.numeric(.data[[c_pq05]])
  )

# Systematic shifts (3σ–6σ) are defined by the type/sigma columns, not by
# pattern-matching scenario names.
df_se <- df_ped %>%
  filter(type == "SE", !is.na(sigma_level)) %>%
  mutate(
    tier = factor(
      paste0(sigma_level, "σ"),
      levels = paste0(sort(unique(sigma_level)), "σ")
    ),
    pass90 = ped_q05 >= 0.90,
    label_txt = sprintf("%.1f%%\n(p05: %.1f%%)", ped_mean * 100, ped_q05 * 100)
  )

if (nrow(df_se) == 0) stop("No systematic-shift rows found in p_ed_grid_B5000.csv")

p3a <- ggplot(df_se, aes(x = factor(n_num), y = tier, fill = ped_q05 * 100)) +
  geom_tile(color = "white", linewidth = 1.0) +
  geom_tile(
    data = filter(df_se, pass90),
    fill = NA, color = "#1B365D", linewidth = 1.3
  ) +
  geom_text(
    aes(label = label_txt, color = ped_q05 < 0.72),
    size = 2.9, fontface = "bold", lineheight = 0.95, show.legend = FALSE
  ) +
  facet_wrap(~N_num, labeller = labeller(N_num = function(x) paste0("N = ", x))) +
  scale_fill_gradientn(
    colours = c("#A61C3C", "#E69F00", "#88CCEE", "#009E73"),
    values = rescale(c(20, 75, 90, 100)),
    limits = c(min(20, min(df_se$ped_q05 * 100)), 100),
    name = "5th-pct guaranteed\nP_ed (%)"
  ) +
  scale_color_manual(values = c("TRUE" = "white", "FALSE" = "#1A1A1A")) +
  labs(
    title = "Reliability map for systematic shifts (Six Sigma tiers)",
    subtitle = "Dark blue borders mark configurations with guaranteed 5th-percentile P_ed ≥ 90%",
    x = "Phase I sample size (n)",
    y = "Assay Sigma quality"
  ) +
  theme_bm(10.5) +
  theme(panel.grid = element_blank())

# Panel B: systematic shift vs pure random-error blind spot
df_re <- df_ped %>%
  filter(
    type == "RE" | (type == "SE" & sigma_level %in% c(4, 6)),
    n_num %in% c(20, 100)
  ) %>%
  mutate(
    err_label = case_when(
      type == "RE" ~ sprintf("RE %.1f×", scale),
      type == "SE" ~ sprintf("SE (%dσ)", as.integer(sigma_level)),
      TRUE ~ condition
    )
  )
re_levels <- c(
  df_re %>% filter(type == "RE") %>% distinct(scale) %>% arrange(scale) %>% transmute(l = sprintf("RE %.1f×", scale)) %>% pull(l),
  df_re %>% filter(type == "SE") %>% distinct(sigma_level) %>% arrange(sigma_level) %>% transmute(l = sprintf("SE (%dσ)", as.integer(sigma_level))) %>% pull(l)
)
df_re <- df_re %>%
  mutate(
    err_label = factor(err_label, levels = unique(re_levels)),
    n_lbl = factor(paste0("n = ", n_num), levels = paste0("n = ", sort(unique(n_num))))
  )

if (nrow(df_re) == 0) stop("No random-error / 4σ-6σ rows found in p_ed_grid_B5000.csv")

re2_at_100_N2 <- df_ped %>%
  filter(type == "RE", scale == 2, n_num == 100, N_num == 2) %>%
  pull(ped_mean)
re2_txt <- if (length(re2_at_100_N2) == 1L) {
  sprintf("Even at n = 100 and N = 2, mean P_ed for pure RE 2.0× is %.1f%%; dashed line: 90%%.",
          re2_at_100_N2 * 100)
} else {
  "Dashed line: 90% P_ed."
}

p3b <- ggplot(df_re, aes(x = err_label, y = ped_mean * 100, fill = factor(N_num))) +
  geom_hline(yintercept = 90, linetype = "dashed", color = "#008080", linewidth = 0.75) +
  geom_col(position = position_dodge(width = 0.72), width = 0.64) +
  geom_text(
    aes(label = sprintf("%.1f%%", ped_mean * 100)),
    position = position_dodge(width = 0.72), vjust = -0.35, size = 2.8, fontface = "bold"
  ) +
  facet_wrap(~n_lbl) +
  scale_fill_manual(
    values = c("1" = "#1B365D", "2" = "#008080"),
    labels = function(x) paste0("N = ", x)
  ) +
  scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 20), labels = function(x) paste0(x, "%")) +
  labs(
    title = "Systematic error detection vs. pure random-error blind spot",
    subtitle = re2_txt,
    x = "Error regime",
    y = expression("Mean " * P[ed] * " (%)"),
    fill = "Control levels"
  ) +
  theme_bm(10.5)

fig3 <- (p3a / p3b) +
  plot_layout(heights = c(1.15, 0.95)) +
  plot_annotation(tag_levels = "A") &
  theme(plot.tag = element_text(face = "bold", size = 14, color = "#1B365D"))

save_pub(fig3, "Fig3_six_sigma_and_random_error", width = 10.5, height = 8.6)

# ------------------------------------------------------------------------------
# BONUS: Graphical Abstract (3-Step Horizontal Visual Summary for Biochemia Medica)
# ------------------------------------------------------------------------------
step2_path <- file.path(data_dir, "stage2_null_ga.csv")
if (!file.exists(step2_path)) stop("Missing shared article data: ", step2_path)
step2_raw <- read_csv(step2_path, show_col_types = FALSE)

ga_classic <- step2_raw %>%
  filter(
    suite == "main", rule == "multi", n == 20, N == 1,
    distribution == "normal", policy == "Classic", condition == "null"
  )
ga_tolerance <- step2_raw %>%
  filter(
    suite == "main", rule == "multi", n == 20, N == 1,
    distribution == "normal", policy == "Tol_scale_all", condition == "null"
  )
ga_union <- df_rec %>% filter(n_num == 20, N_num == 1)

if (nrow(ga_classic) != 1L || nrow(ga_tolerance) != 1L || nrow(ga_union) != 1L) {
  stop("Graphical-abstract rows are not unique: classic=", nrow(ga_classic),
       ", tolerance=", nrow(ga_tolerance), ", union=", nrow(ga_union))
}

ga_budget <- ga_union$budget
ga_values <- c(
  ga_classic$p95_rate * 100,
  ga_tolerance$p95_rate * 100,
  ga_union$q95
)

df_ga <- tibble(
  Step = factor(
    c(
      sprintf("1. Classic\n(n=%d, N=%d)", 20, 1),
      sprintf("2. Failed fixes\n(n=%d, N=%d)", 20, 1),
      sprintf("3. Union calibration\n(n=%d, N=%d)", 20, 1)
    ),
    levels = c(
      sprintf("1. Classic\n(n=%d, N=%d)", 20, 1),
      sprintf("2. Failed fixes\n(n=%d, N=%d)", 20, 1),
      sprintf("3. Union calibration\n(n=%d, N=%d)", 20, 1)
    )
  ),
  Label = c(
    "Classic\nmulti-rule",
    "Tol_scale_all\n(component scaling)",
    sprintf("Union %s\n(λ*=%.3f)", ga_union$policy, ga_union$lambda)
  ),
  q95 = ga_values,
  Fill = c("#A61C3C", "#D55E00", "#008080"),
  B = c(ga_classic$B, ga_tolerance$B, NA_real_)
)

y_max_ga <- max(10, max(df_ga$q95) * 1.25)

p_ga <- ggplot(df_ga, aes(x = Step, y = q95, fill = Fill)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 0, ymax = ga_budget,
           fill = "#008080", alpha = 0.10) +
  geom_hline(yintercept = ga_budget, linetype = "dashed", color = "#008080", linewidth = 0.9) +
  geom_col(width = 0.52) +
  geom_text(
    aes(label = sprintf("q95 = %.2f%%\n(%s)", q95, Label)),
    vjust = -0.25, size = 3.5, fontface = "bold", color = "#1A1A1A"
  ) +
  scale_fill_identity() +
  scale_y_continuous(limits = c(0, y_max_ga), labels = function(x) paste0(x, "%")) +
  labs(
    title = sprintf("Revision of Phase I Westgard QC Limits (n = %d, N = %d)", 20, 1),
    subtitle = sprintf(
      "95th-percentile laboratory false-rejection rate vs. %.2f%% target budget (shaded green)",
      ga_budget
    ),
    x = NULL,
    y = expression("95th-percentile " * P[fr] * " (%)"),
    caption = sprintf(
      "Classic and component-scaled limits: B = %s; union calibration: B = %s. Union %s reaches q95 = %.2f%% [%.2f–%.2f%%] (exact 95%% CI).",
      fmt_number(ga_classic$B), fmt_number(unique(rec_raw$B)), ga_union$policy,
      ga_union$q95, ga_union$ci_lo, ga_union$ci_hi
    )
  ) +
  theme_bm(11.5)

save_pub(p_ga, "Graphical_Abstract", width = 9.5, height = 4.8)
message("Done! All figures saved in ", out_dir)
