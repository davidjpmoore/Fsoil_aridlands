# R/120_Fig8_ModelPerformance_combined.R ---------------------------------------
# Publication Figure 8 (combined, 2 x 2): model performance for Reco (top row)
# and Rsoil (bottom row).
#   (a, c) observed vs predicted daily flux, three models, 1:1 line
#   (b, d) cumulative residual (predicted minus observed) in g C m-2
# Unit conversion: daily mean flux in umol CO2 m-2 s-1 x 1.0368 = g C m-2 d-1
#   (12 g C mol-1 x 86400 s d-1 x 1e-6 mol umol-1).
# One legend, outside the plotting area (strip below the panels), so it covers
# no data. Replaces the pair Fig8a / Fig8b (kept for now).
#
# Inputs:  out/derived/RECO_predictions_15.csv, RECO_predictions_PNP.csv,
#          out/derived/Chamber_model_predictions_14.csv
# Outputs: final/figures/Fig8_ModelPerformance_combined.png (+ _caption.txt)
# Run standalone from the project root. Not in run_all.R until approved.
# -----------------------------------------------------------------------------

style_path <- if (file.exists("R/000_figure_style.R")) "R/000_figure_style.R" else "000_figure_style.R"
source(style_path)
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(ggplot2); library(gridExtra); library(grid)
})
dir.create("final/figures", recursive = TRUE, showWarnings = FALSE)

GC_PER_UMOL_DAY <- 1.0368   # g C m-2 d-1 per (umol CO2 m-2 s-1) of daily mean flux
MODEL_LEVELS <- c("Mean", "P-NP switch", "Moisture threshold switch")
PAL_FILL  <- c("Mean" = "white", "P-NP switch" = "grey60", "Moisture threshold switch" = "black")
LTY_MODEL <- c("Mean" = "solid", "P-NP switch" = "dashed", "Moisture threshold switch" = "dotted")

# --- 1. Data ------------------------------------------------------------------------
pred15  <- read_csv("out/derived/RECO_predictions_15.csv",  show_col_types = FALSE) %>% mutate(date = as.Date(date))
predPNP <- read_csv("out/derived/RECO_predictions_PNP.csv", show_col_types = FALSE) %>% mutate(date = as.Date(date))
reco <- pred15 %>% select(date, obs = meanRECO, Mean = MeanM_15, Thr = Reco_Combined) %>%
  left_join(select(predPNP, date, PNP = Reco_PNP), by = "date") %>%
  filter(!is.na(obs), !is.na(Mean), !is.na(Thr), !is.na(PNP)) %>% arrange(date)
pred14 <- read_csv("out/derived/Chamber_model_predictions_14.csv", show_col_types = FALSE) %>%
  filter(Bounds == "12") %>% mutate(date = as.Date(date))   # one row per day
thr_rsoil <- unique(pred14$Thr_used)
reco_thr <- readr::read_csv("out/derived/reco_threshold_selected.csv", show_col_types = FALSE)$cutoff   # Rule 2: data-selected Reco cutoff
rsoil <- pred14 %>% transmute(date, obs = meanRsoil, Mean = Pred_All, PNP = Pred_PN, Thr = Pred_Thr) %>%
  filter(!is.na(obs), !is.na(Mean), !is.na(PNP), !is.na(Thr)) %>% arrange(date)

to_long <- function(d) d %>% pivot_longer(c(Mean, PNP, Thr), names_to = "m", values_to = "Predicted") %>%
  mutate(Model = factor(c(Mean = "Mean", PNP = "P-NP switch", Thr = "Moisture threshold switch")[m], levels = MODEL_LEVELS))
cumul <- function(d) to_long(d) %>% group_by(Model) %>% arrange(date, .by_group = TRUE) %>%
  mutate(CumResid = cumsum((Predicted - obs) * GC_PER_UMOL_DAY)) %>% ungroup()

# --- 2. Panels ----------------------------------------------------------------------
LBL <- function(l) annotate("text", x = -Inf, y = Inf, label = l, hjust = -0.3, vjust = 1.3, fontface = "bold", size = 5)
scatter_panel <- function(d, flux, l) {
  rng <- range(d$obs); ax <- rng + c(-1, 1) * diff(rng) * 0.03
  ggplot(to_long(d), aes(obs, Predicted, fill = Model)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", linewidth = 0.5) +
    geom_point(shape = 21, size = 1.2, alpha = 0.4, stroke = 0.3, colour = "black") +
    scale_fill_manual(values = PAL_FILL, drop = FALSE) +
    coord_cartesian(xlim = ax, ylim = ax) +
    scale_x_continuous(expand = c(0, 0)) + scale_y_continuous(expand = c(0, 0)) +
    labs(x = bquote("Observed" ~ .(flux) ~ "(" * mu * "mol CO"[2] ~ "m"^-2 ~ "s"^-1 * ")"),
         y = bquote("Predicted" ~ .(flux) ~ "(" * mu * "mol CO"[2] ~ "m"^-2 ~ "s"^-1 * ")")) +
    LBL(l) + theme_pub(base_size = 10) + theme(legend.position = "none", plot.margin = margin(5, 8, 5, 5))
}
cum_panel <- function(d, flux, l, breaks) {
  ggplot(cumul(d), aes(date, CumResid, linetype = Model)) +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.4) +
    geom_line(colour = "black", linewidth = 0.6) +
    scale_linetype_manual(values = LTY_MODEL, drop = FALSE) +
    scale_x_date(date_breaks = breaks, date_labels = "%Y") +
    scale_y_continuous(expand = expansion(mult = 0.05)) +
    labs(x = NULL, y = bquote("Cumulative" ~ .(flux) ~ "residual (g C m"^-2 * ")")) +
    LBL(l) + theme_pub(base_size = 10) + theme(legend.position = "none", plot.margin = margin(5, 5, 5, 8))
}
p_a <- scatter_panel(reco,  "Reco",  "a"); p_b <- cum_panel(reco,  "Reco",  "b", "2 years")
p_c <- scatter_panel(rsoil, "Rsoil", "c"); p_d <- cum_panel(rsoil, "Rsoil", "d", "1 year")

# One merged legend (point fill + line type) built from a key-only plot
key_df <- tibble(x = 1:3, y = 1:3, Model = factor(MODEL_LEVELS, levels = MODEL_LEVELS))
key_plot <- ggplot(key_df, aes(x, y, fill = Model, linetype = Model)) +
  geom_line(colour = "black") + geom_point(shape = 21, size = 3, colour = "black") +
  scale_fill_manual(values = PAL_FILL, name = NULL) + scale_linetype_manual(values = LTY_MODEL, name = NULL) +
  theme_pub(base_size = 10) +
  theme(legend.position = "bottom", legend.key.width = unit(2.2, "lines"), legend.text = element_text(size = 9))
gt  <- ggplotGrob(key_plot)
leg <- gt$grobs[[which(sapply(gt$grobs, function(x) x$name) == "guide-box")]]

fig <- arrangeGrob(arrangeGrob(p_a, p_b, p_c, p_d, ncol = 2, widths = unit(c(1, 1.25), "null")), leg,
                   nrow = 2, heights = unit(c(1, 0.05), "null"))
out_png <- "final/figures/Fig8_ModelPerformance_combined.png"
png(out_png, width = SAVE_DOUBLE_COL_W, height = 7.0, units = "in", res = SAVE_DPI_PUB, bg = BG_WHITE)
grid.draw(fig); dev.off()
message("Saved: ", out_png)

# --- 3. Caption ---------------------------------------------------------------------
end_vals <- bind_rows(mutate(cumul(reco), Flux = "Reco"), mutate(cumul(rsoil), Flux = "Rsoil")) %>%
  group_by(Flux, Model) %>% summarise(end = last(CumResid), .groups = "drop")
ev <- function(f, m) sprintf("%+.0f", end_vals$end[end_vals$Flux == f & end_vals$Model == m])
caption <- paste0(
  "Figure 8. Performance of three respiration models at US-Wkg (Walnut Gulch Kendall). Top row: ",
  "ecosystem respiration (Reco, eddy covariance, 2013–2020, n = ", nrow(reco), " days). Bottom row: ",
  "soil respiration (Rsoil, automated chambers, 2017–2020, n = ", nrow(rsoil), " days).\n\n",
  "Panels (a) and (c): observed against predicted daily mean flux; each point is one day; the dashed ",
  "line is 1:1; axis limits span the observed range. Panels (b) and (d): cumulative residual ",
  "(predicted minus observed) through time, in g C m⁻², from daily means converted with ",
  "1 µmol CO₂ m⁻² s⁻¹ = 1.0368 g C m⁻² d⁻¹ and summed over days with observations only ",
  "(gaps are not filled, so lines join across them). The grey line at zero marks unbiased ",
  "cumulative prediction. Final cumulative residuals: Reco Mean ", ev("Reco", "Mean"),
  ", P-NP switch ", ev("Reco", "P-NP switch"), ", Moisture threshold switch ", ev("Reco", "Moisture threshold switch"),
  " g C m⁻²; Rsoil Mean ", ev("Rsoil", "Mean"), ", P-NP switch ", ev("Rsoil", "P-NP switch"),
  ", Moisture threshold switch ", ev("Rsoil", "Moisture threshold switch"), " g C m⁻².\n\n",
  "Models: Mean (white points, solid line) — one model fitted to all days; P-NP switch (grey points, ",
  "dashed line) — separate pulse and non-pulse models, rainfall-event classification; Moisture threshold ",
  "switch (black points, dotted line) — separate models below and above a soil-moisture threshold ",
  sprintf("(Reco: two-probe 5 cm index H ≥ %.2f, dimensionless; Rsoil: port-paired chamber VWC ≥ %.0f%%; both chosen by grid search). ", reco_thr, 100 * thr_rsoil),
  "Chamber days with Rsoil from fewer than 2 paired ports are excluded (Rule 13; this removes ",
  paste(format(as.Date(read_csv("out/derived/chamber_days_dropped_min_ports.csv", show_col_types = FALSE)$date), "%d %b %Y"), collapse = ", "), ")."
)
writeLines(caption, "final/figures/Fig8_ModelPerformance_combined_caption.txt")
message("Saved: final/figures/Fig8_ModelPerformance_combined_caption.txt")
