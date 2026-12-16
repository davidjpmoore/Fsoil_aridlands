# R/119_Fig6_Residuals_combined.R -----------------------------------------------
# Publication Figure 6 (combined): model residuals (predicted minus observed),
# grouped boxplots under non-pulse and pulse conditions.
#   (a) Reco  — eddy covariance 2013–2020 (07 / 07b predictions)
#   (b) Rsoil — automated chambers 2017–2020 (14 predictions, bounds style "12")
# One legend, shared y-axis scale (combined 5th–95th percentile of all residuals).
# Replaces the pair Fig6_Reco_residuals / Fig7_Rsoil_residuals (kept for now).
#
# Inputs:  out/derived/RECO_predictions_15.csv, RECO_predictions_PNP.csv,
#          out/derived/Chamber_model_predictions_14.csv, years_sum1_DM.csv
# Outputs: final/figures/Fig6_Residuals_combined.png (+ _caption.txt)
# Run standalone from the project root. Not in run_all.R until approved.
# -----------------------------------------------------------------------------

style_path <- if (file.exists("R/000_figure_style.R")) "R/000_figure_style.R" else "000_figure_style.R"
source(style_path)
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(ggplot2); library(gridExtra); library(grid)
})
dir.create("final/figures", recursive = TRUE, showWarnings = FALSE)

MODEL_LEVELS <- c("Mean", "P-NP switch", "Moisture threshold switch")
PAL_MODEL    <- c("Mean" = "white", "P-NP switch" = "grey70", "Moisture threshold switch" = "grey30")
CLASS_LEVELS <- c("Non-pulse time", "Pulse time")

# --- 1. Reco residuals ----------------------------------------------------------
pred15  <- read_csv("out/derived/RECO_predictions_15.csv",  show_col_types = FALSE) %>% mutate(date = as.Date(date))
predPNP <- read_csv("out/derived/RECO_predictions_PNP.csv", show_col_types = FALSE) %>% mutate(date = as.Date(date))
reco <- pred15 %>%
  select(date, obs = meanRECO, Mean = MeanM_15, Thr = Reco_Combined, PulseFlag) %>%
  left_join(select(predPNP, date, PNP = Reco_PNP), by = "date") %>%
  filter(!is.na(obs), !is.na(Mean), !is.na(Thr), !is.na(PNP)) %>%
  mutate(Flux = "Reco", PulseFlag = as.integer(PulseFlag))

# --- 2. Rsoil residuals ---------------------------------------------------------
pred14 <- read_csv("out/derived/Chamber_model_predictions_14.csv", show_col_types = FALSE) %>%
  filter(Bounds == "12") %>% mutate(date = as.Date(date))   # one row per day
ys1 <- read_csv("out/derived/years_sum1_DM.csv", show_col_types = FALSE) %>% mutate(date = as.Date(date))
thr_rsoil <- unique(pred14$Thr_used)
reco_thr <- readr::read_csv("out/derived/reco_threshold_selected.csv", show_col_types = FALSE)$cutoff   # Rule 2: data-selected Reco cutoff
rsoil <- pred14 %>%
  left_join(select(ys1, date, max_pulse_duration), by = "date") %>%
  transmute(date, obs = meanRsoil, Mean = Pred_All, PNP = Pred_PN, Thr = Pred_Thr,
            PulseFlag = as.integer(max_pulse_duration > 0)) %>%
  filter(!is.na(obs), !is.na(Mean), !is.na(PNP), !is.na(Thr), !is.na(PulseFlag)) %>%
  mutate(Flux = "Rsoil")

long <- bind_rows(reco, rsoil) %>%
  mutate(PulseClass = factor(ifelse(PulseFlag == 1, "Pulse time", "Non-pulse time"), levels = CLASS_LEVELS)) %>%
  pivot_longer(c(Mean, PNP, Thr), names_to = "Model", values_to = "pred") %>%
  mutate(Residual = pred - obs,
         Model = factor(c(Mean = "Mean", PNP = "P-NP switch", Thr = "Moisture threshold switch")[Model], levels = MODEL_LEVELS))

q <- quantile(long$Residual, c(0.05, 0.95), na.rm = TRUE)
n_tab <- long %>% filter(Model == "Mean") %>% count(Flux, PulseClass)
message(sprintf("Shared y limits %.3f to %.3f", q[1], q[2])); print(n_tab)

# --- 3. Panels ------------------------------------------------------------------
LABEL_RESID <- expression("Model residual (" * mu * "mol CO"[2] * " m"^{-2} * " s"^{-1} * ")")
panel <- function(flux, lab, title, first) {
  ggplot(filter(long, Flux == flux), aes(PulseClass, Residual, fill = Model)) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50", linewidth = 0.6) +
    geom_boxplot(outlier.shape = NA, colour = "black", linewidth = 0.4,
                 position = position_dodge(width = 0.8), width = 0.65) +
    scale_fill_manual(values = PAL_MODEL, name = NULL, drop = FALSE) +
    scale_y_continuous(expand = expansion(mult = c(0.02, 0.02)), sec.axis = dup_axis(labels = NULL, name = NULL)) +
    coord_cartesian(ylim = q) +
    labs(x = NULL, y = if (first) LABEL_RESID else NULL, title = title) +
    annotate("text", x = -Inf, y = Inf, label = lab, hjust = -0.5, vjust = 1.3, fontface = "bold", size = 5) +
    theme_pub() +
    theme(plot.title = element_text(size = 10, hjust = 0.5),
          axis.text.y.right = element_blank(),
          axis.text.y = if (first) element_text(margin = margin(r = 6)) else element_blank(),
          plot.margin = if (first) margin(5, 2, 5, 5) else margin(5, 5, 5, 2),
          legend.position = "none")
}
p_a <- panel("Reco",  "a", "Reco (eddy covariance, 2013–2020)", TRUE)
p_b <- panel("Rsoil", "b", "Rsoil (chambers, 2017–2020)", FALSE)

# One legend in a strip below both panels. Style Rule 4 puts it inside the
# rightmost panel, but whiskers reach every corner of panel b, so any inside
# position would cover data.
leg_src <- p_b + theme(legend.position = "bottom", legend.direction = "horizontal",
                       legend.text = element_text(size = 9), legend.key.size = unit(0.9, "lines"))
gt  <- ggplotGrob(leg_src)
leg <- gt$grobs[[which(sapply(gt$grobs, function(x) x$name) == "guide-box")]]
fig <- arrangeGrob(arrangeGrob(p_a, p_b, ncol = 2, widths = unit(c(1.08, 1), "null")), leg,
                   nrow = 2, heights = unit(c(1, 0.08), "null"))
out_png <- "final/figures/Fig6_Residuals_combined.png"
png(out_png, width = SAVE_DOUBLE_COL_W, height = 4.3, units = "in", res = SAVE_DPI_PUB, bg = BG_WHITE)
grid.draw(fig); dev.off()
message("Saved: ", out_png)

# --- 4. Caption -----------------------------------------------------------------
nn <- function(f, c) n_tab$n[n_tab$Flux == f & n_tab$PulseClass == c]
caption <- paste0(
  "Figure 6. Residuals (predicted minus observed) of three respiration models under non-pulse and ",
  "pulse conditions at US-Wkg (Walnut Gulch Kendall): (a) ecosystem respiration (Reco, eddy ",
  "covariance, 2013–2020) and (b) soil respiration (Rsoil, automated chambers, 2017–2020).\n\n",
  "Boxes show the interquartile range (IQR); the line in each box is the median; whiskers extend to ",
  "1.5 × IQR; outliers are omitted for clarity. Both panels share one y-axis scale, clipped to the ",
  sprintf("5th–95th percentile of all residuals (%.2f to %.2f µmol CO₂ m⁻² s⁻¹). ", q[1], q[2]),
  "The dashed line at zero marks unbiased prediction.\n\n",
  "Models: Mean (white) — one model fitted to all days; P-NP switch (light grey) — separate models ",
  "for pulse and non-pulse days defined by rainfall-event windows; Moisture threshold switch (dark grey) — ",
  sprintf("separate models below and above a soil-moisture threshold (Reco: two-probe 5 cm index H ≥ %.2f, dimensionless; Rsoil: port-paired chamber VWC ≥ %.0f%%; both chosen by grid search). ", reco_thr, 100 * thr_rsoil),
  "Pulse time is the rainfall-event window in both panels.\n\n",
  "Sample sizes: Reco non-pulse n = ", nn("Reco", "Non-pulse time"), " days, pulse n = ", nn("Reco", "Pulse time"),
  " days; Rsoil non-pulse n = ", nn("Rsoil", "Non-pulse time"), " days, pulse n = ", nn("Rsoil", "Pulse time"),
  " days (", sum(n_tab$n[n_tab$Flux == "Rsoil"]), " chamber days in total). 2012 is excluded (sparse coverage)."
)
writeLines(caption, "final/figures/Fig6_Residuals_combined_caption.txt")
message("Saved: final/figures/Fig6_Residuals_combined_caption.txt")
