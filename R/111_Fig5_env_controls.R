# R/111_Fig5_env_controls.R ---------------------------------------------------
# Publication Figure 5: Environmental controls — 2×2 bubble grid.
#
# Rows:  Reco (top), Rsoil (bottom)
# Cols:  Pulse time (left), Non-pulse time (right)
# x: the moisture each model uses (D1/D2, PI decisions 2026-12-15):
#    Reco row: two-probe index H (dimensionless); Rsoil row: port-paired chamber VWC (%)
# y: Soil temperature 5 cm (°C, eddy tower), all panels
# Grey band: below each row's threshold-model cutoff (Reco on H; Rsoil on chamber VWC)
# Bubble area: flux magnitude (µmol CO₂ m⁻² s⁻¹), shared scale, clamped at 4
#
# Data sources:
#   out/derived/years_sum_Pulse1_DM.csv  — Reco pulse days
#   out/derived/years_sum_Pulse0_DM.csv  — Reco non-pulse days
#   out/derived/years_sum1_DM.csv        — all eddy days (ST5 for the Rsoil join)
#   out/derived/All_summary_chamber.csv  — observed Rsoil, paired chamber VWC, max_pulse_duration
#   out/derived/Chamber_model_predictions_14.csv — Rsoil cutoff (Thr_used)
#   review/MoistureFunction/06_swc_flat_run_days.csv — flat SWC5 run days
#       (from R/32_data_checks_swc_outliers.R); open symbols in the Reco row
#
# Outputs:
#   final/figures/Fig5_EnvControls.png
#   final/figures/Fig5_EnvControls_caption.txt
#
# Run standalone from project root:
#   source("R/111_Fig5_env_controls.R")
# Do NOT add to run_all.R until the PI approves the figure.
# -----------------------------------------------------------------------------

style_path <- if (file.exists("R/000_figure_style.R")) "R/000_figure_style.R" else "000_figure_style.R"
source(style_path)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(gridExtra)
  library(grid)
})

dir.create("final/figures", recursive = TRUE, showWarnings = FALSE)

# --- 1. Read data -------------------------------------------------------------
p1 <- read_csv("out/derived/years_sum_Pulse1_DM.csv", show_col_types = FALSE) %>%
  mutate(date = as.Date(date))
p0 <- read_csv("out/derived/years_sum_Pulse0_DM.csv", show_col_types = FALSE) %>%
  mutate(date = as.Date(date))
reco_thr <- readr::read_csv("out/derived/reco_threshold_selected.csv", show_col_types = FALSE)$cutoff   # Rule 2: data-selected Reco cutoff on H
thr_rsoil <- unique(read_csv("out/derived/Chamber_model_predictions_14.csv", show_col_types = FALSE)$Thr_used)  # Rsoil cutoff on chamber VWC
ys1 <- read_csv("out/derived/years_sum1_DM.csv", show_col_types = FALSE) %>%
  mutate(date = as.Date(date))
ch_all <- read_csv("out/derived/All_summary_chamber.csv", show_col_types = FALSE) %>%
  mutate(date = as.Date(date))

# Flat SWC5 runs (>= 5 days with daily change < 0.1 pp), from R/32
flat_path <- "review/MoistureFunction/06_swc_flat_run_days.csv"
flat_dates <- if (file.exists(flat_path)) {
  as.Date(read_csv(flat_path, show_col_types = FALSE)$date)
} else {
  warning("Flat-run file not found (run R/32_data_checks_swc_outliers.R); no days marked.")
  as.Date(character())
}
FLAT_LEVELS <- c("Other days", "Flat tower SWC5 run (>= 5 d)")
flag_flat <- function(d, mark = TRUE) mutate(d, flat = factor(ifelse(mark & date %in% flat_dates, FLAT_LEVELS[2], FLAT_LEVELS[1]),
                                                           levels = FLAT_LEVELS))

# --- 2. Prepare Reco panels (x = H) --------------------------------------------
reco_p <- p1 %>% mutate(xval = meanH) %>%
  filter(!is.na(meanRECO), !is.na(xval), !is.na(meanST5), meanRECO > 0) %>% flag_flat()
reco_np <- p0 %>% mutate(xval = meanH) %>%
  filter(!is.na(meanRECO), !is.na(xval), !is.na(meanST5), meanRECO > 0) %>% flag_flat()

# --- 3. Prepare Rsoil panels (x = paired chamber VWC, %; y = tower ST5) ------
ch_joined <- ch_all %>%
  left_join(select(ys1, date, meanST5), by = "date") %>%
  mutate(xval = 100 * meanSWC) %>%
  filter(!is.na(meanRsoil), !is.na(xval), !is.na(meanST5), meanRsoil > 0) %>% flag_flat(mark = FALSE)

rsoil_p  <- ch_joined %>% filter(max_pulse_duration > 0)
rsoil_np <- ch_joined %>% filter(max_pulse_duration == 0)

message("Reco  pulse: ", nrow(reco_p),   "  non-pulse: ", nrow(reco_np))
message("Rsoil pulse: ", nrow(rsoil_p),  "  non-pulse: ", nrow(rsoil_np))

# --- 4. Shared size scale constants ------------------------------------------
FLUX_MAX    <- PT_BUBBLE$reco_clamp_max   # 4 µmol m⁻² s⁻¹
SIZE_MAX    <- max(PT_BUBBLE$size_range)  # 6
SIZE_BREAKS <- c(1, 2, 4)
H_LIM       <- c(-0.05, 1.15)  # Reco x-axis (H)
H_BREAKS    <- seq(0, 1, by = 0.25)
VWC_LIM     <- c(0, 29)        # Rsoil x-axis (chamber VWC, %; max observed 28.2)
VWC_BREAKS  <- c(0, 10, 20)
TSOIL_CAP   <- 39   # y-axis upper limit (°C) — prevents text/border collision

# --- 5. Panel constructor ----------------------------------------------------
bubble_panel <- function(dat, flux_col, show_ytext, title, xlim, xbreaks, band_to) {
  dat <- arrange(dat, flat)   # draw open (flat-run) symbols on top
  ggplot(dat, aes(
    x    = xval,
    y    = meanST5,
    size = pmax(0, pmin(.data[[flux_col]], FLUX_MAX)),
    fill = flat
  )) +
    annotate("rect",
      xmin = -Inf, xmax = band_to, ymin = -Inf, ymax = Inf,
      fill = "grey90", alpha = 0.8
    ) +
    geom_point(
      shape  = PT_BUBBLE$shape,
      color  = PT_BUBBLE$color,
      alpha  = PT_BUBBLE$alpha,
      stroke = 0.35
    ) +
    scale_fill_manual(values = setNames(c("black", "white"), FLAT_LEVELS), name = NULL, drop = FALSE) +
    scale_size_area(
      max_size = SIZE_MAX,
      limits   = c(0, FLUX_MAX),
      breaks   = SIZE_BREAKS,
      name     = expression(mu * "mol CO"[2] * " m"^{-2} * " s"^{-1})
    ) +
    coord_cartesian(xlim = xlim, ylim = c(0, TSOIL_CAP)) +
    scale_x_continuous(breaks = xbreaks, expand = expansion(mult = c(0.02, 0.02))) +
    scale_y_continuous(expand = expansion(mult = c(0.02, 0.02))) +
    labs(x = NULL, y = NULL, title = title) +
    theme_pub() +
    theme(
      legend.position = "none",
      plot.title  = element_text(size = 9, face = "bold", hjust = 0.5, margin = margin(b = 2)),
      axis.text.x = element_text(margin = margin(t = 6)),
      axis.text.y = if (show_ytext) element_text(margin = margin(r = 6)) else element_blank(),
      axis.ticks.y = element_line(color = "black", linewidth = 0.4)  # keep marks always
    )
}

# --- 6. Build the four panels ------------------------------------------------
LBL <- function(label) {
  annotate("text", x = -Inf, y = Inf, label = label,
           hjust = -0.3, vjust = 1.3, fontface = "bold", size = 5)
}

p_a <- bubble_panel(reco_p,   "meanRECO",  show_ytext = TRUE,  title = "Reco, pulse time",
                    xlim = H_LIM, xbreaks = H_BREAKS, band_to = reco_thr) +
  theme(plot.margin = margin(t = 5, r = 0, b = 0, l = 5, unit = "pt")) +
  LBL("a")

p_b <- bubble_panel(reco_np,  "meanRECO",  show_ytext = FALSE, title = "Reco, non-pulse time",
                    xlim = H_LIM, xbreaks = H_BREAKS, band_to = reco_thr) +
  theme(
    plot.margin           = margin(t = 5, r = 5, b = 0, l = 0, unit = "pt"),
    legend.position       = c(0.97, 0.97),        # flat-run key: wet, warm corner has no data
    legend.justification  = c("right", "top"),
    legend.background     = element_blank(),
    legend.box.background = element_blank(),
    legend.text           = element_text(size = 8),
    legend.key.size       = unit(1.0, "lines")
  ) +
  guides(size = "none", fill = guide_legend(override.aes = list(size = 3, alpha = 1))) +
  LBL("b")

p_c <- bubble_panel(rsoil_p,  "meanRsoil", show_ytext = TRUE,  title = "Rsoil, pulse time",
                    xlim = VWC_LIM, xbreaks = VWC_BREAKS, band_to = 100 * thr_rsoil) +
  theme(plot.margin = margin(t = 0, r = 0, b = 5, l = 5, unit = "pt")) +
  LBL("c")

# Size key in panel (d): its upper right (wet and warm) has no data
p_d <- bubble_panel(rsoil_np, "meanRsoil", show_ytext = FALSE, title = "Rsoil, non-pulse time",
                    xlim = VWC_LIM, xbreaks = VWC_BREAKS, band_to = 100 * thr_rsoil) +
  theme(
    plot.margin           = margin(t = 0, r = 5, b = 5, l = 0, unit = "pt"),
    legend.position       = c(0.97, 0.97),
    legend.justification  = c("right", "top"),
    legend.background     = element_blank(),
    legend.box.background = element_blank(),
    legend.text           = element_text(size = 8),
    legend.key.size       = unit(1.0, "lines"),
    legend.title          = element_text(size = 8)
  ) +
  guides(size = guide_legend(override.aes = list(fill = "black")), fill = "none") +
  LBL("d")

# --- 7. Assemble layout ------------------------------------------------------
gp_bold <- gpar(fontsize = 10, fontface = "bold")
gp_reg  <- gpar(fontsize = 10)

xlab_reco  <- textGrob("Soil-moisture index H (two 5 cm probes, dimensionless)", gp = gp_reg)
xlab_rsoil <- textGrob("Chamber soil water content (VWC, %, port-paired)", gp = gp_reg)
ylab_grob  <- textGrob("Soil temperature (5 cm, °C)", rot = 90, gp = gp_reg)

# Inner grid: 2 panel columns x 2 panel rows, each row with its own x-axis label.
inner <- arrangeGrob(
  grobs = list(p_a, p_b, xlab_reco, p_c, p_d, xlab_rsoil),
  layout_matrix = rbind(c(1, 2), c(3, 3), c(4, 5), c(6, 6)),
  widths  = unit(c(1, 1), "null"),
  heights = unit(c(1, 0.08, 1, 0.08), "null")
)

# Outer: y-axis label on far left + inner
fig5 <- arrangeGrob(
  ylab_grob, inner,
  ncol   = 2,
  widths = unit(c(0.08, 1), "null")
)

# --- 8. Save -----------------------------------------------------------------
out_png <- "final/figures/Fig5_EnvControls.png"
png(out_png,
    width  = SAVE_DOUBLE_COL_W,
    height = 5.5,
    units  = "in",
    res    = SAVE_DPI_PUB,
    bg     = BG_WHITE)
grid.draw(fig5)
dev.off()
message("Saved: ", out_png)

# --- 9. Caption --------------------------------------------------------------
n_rp  <- nrow(reco_p)
n_rnp <- nrow(reco_np)
n_sp  <- nrow(rsoil_p)
n_snp <- nrow(rsoil_np)

caption <- paste0(
  "Figure 5. Environmental controls on ecosystem respiration (Reco, top row) and ",
  "soil respiration (Rsoil, bottom row) under pulse (left column) and non-pulse ",
  "(right column) conditions at US-Wkg (Walnut Gulch Kendall).\n\n",
  "Bubble position: x-axis, the soil moisture each model uses. Reco (a, b): the two-probe ",
  "5 cm soil-moisture index H (dimensionless; mean of the tower and met-station 5 cm probes, ",
  "each scaled to its 1st-99th percentile range over 2013-2020, so 0 = dry, 1 = wet; values can ",
  "fall slightly outside 0-1). Rsoil (c, d): chamber volumetric soil water content (VWC, %), ",
  "averaged over the chamber ports with Rsoil, VWC and Tsoil all present (ports 1-3 and 5-7). ",
  "y-axis, soil temperature at 5 cm depth (eddy tower, °C, capped at 39°C), all panels. ",
  "Bubble area is proportional to flux magnitude ",
  "(µmol CO₂ m⁻² s⁻¹); size legend in panel (d), flat-run key in panel (b); scale shared ",
  "across all four panels; values clamped at ", FLUX_MAX, " µmol CO₂ m⁻² s⁻¹.\n\n",
  "Panel (a): Reco, pulse days (n = ", n_rp,  " days; eddy covariance 2013–2020). ",
  "Panel (b): Reco, non-pulse days (n = ", n_rnp, " days). ",
  "Panel (c): Rsoil, pulse days (n = ", n_sp,  " days; automated chambers 2017–2020). ",
  "Panel (d): Rsoil, non-pulse days (n = ", n_snp, " days).\n\n",
  "Pulse days are defined as days within a rainfall-event window triggered by ",
  "precipitation > 5 mm d⁻¹ (window duration 8–20 days depending on event size). ",
  sprintf("The grey band marks moisture below each threshold model's cutoff, selected from the data: H < %.2f (Reco) and chamber VWC < %.0f%% (Rsoil). ", reco_thr, 100 * thr_rsoil),
  "Open symbols in panels (a, b) mark days inside flat tower SWC5 runs (>= 5 consecutive days with a daily ",
  "change < 0.1 percentage points; n = ", sum(c(reco_p$flat, reco_np$flat) == FLAT_LEVELS[2]),
  " panel points), which mostly reflect 1-percentage-point ",
  "sensor resolution in 2013–2018 (R/32_data_checks_swc_outliers.R). ",
  "Only days with positive flux values are shown.\n\n",
  "Tower SWC5 (one of the two probes in H) is corrected for the +8 percentage-point offset of 2017-03-01 to 2018-12-31 ",
  "(CLAUDE.md Rule 11)."
)
out_cap <- "final/figures/Fig5_EnvControls_caption.txt"
writeLines(caption, out_cap)
message("Saved: ", out_cap)
