# 33_sensitivity_data_mask.R ----------------------------------------------------
# SENSITIVITY ANALYSIS (exploratory; not called by run_all.R). Do the main results
# hold when suspect data are dropped? No data value is corrected or adjusted, and
# no production script, figure script or final/figures file is touched. Dropping
# days departs from the fixed analysis period (Scientific Rule 7); that is
# acceptable here only because this is an exploratory sensitivity test.
#
# Variants
#   V0 baseline   : current data (must reproduce the existing metrics, else stop)
#   V1 Rsoil rule : drop chamber days with fewer than 3 ports reporting
#   V2 SWC5 mask  : drop the suspected tower SWC5 offset period from every fit that
#                   uses tower SWC5 (all Reco fits: moisture term and 15% switch).
#                   Rainfall-event pulse labels are unchanged.
#   V3 combined   : V1 + V2 (main test)
# Reco fits depend only on V2 and Rsoil fits only on V1, so each data version is
# fitted once: Reco {V0, V2}, Rsoil {V0, V1}; V1 and V3 reuse them.
#
# Engine: R/30 (data, forms a/b/c, bounds, multi-start, evaluate()) is evaluated
# unchanged from its code above "# --- Item 8 runs"; the binned-multiplier and
# curve functions of R/31 and the label placement of R/116 are taken from those
# scripts by evaluating only their function and constant definitions.
#
# Outputs: review/Sensitivity_DataMask/ (tables, sensitivity_summary.csv/.md,
#          figures 01-03). No .meta.json here: written at commit time.
# -----------------------------------------------------------------------------

lines30 <- readLines("R/30_explore_moisture_and_threshold.R")
stop_at <- grep("^# --- Item 8 runs", lines30); stopifnot(length(stop_at) == 1)
eval(parse(text = lines30[seq_len(stop_at - 1)]), envir = globalenv())

pick_defs <- function(path, names) {          # evaluate only selected top-level assignments
  ex <- parse(path)
  keep <- vapply(ex, function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                   as.character(e[[2]])[1] %in% names, logical(1))
  for (e in ex[keep]) eval(e, envir = globalenv())
  missing <- setdiff(names, ls(globalenv())); if (length(missing)) stop("Not found in ", path, ": ", paste(missing, collapse = ", "))
}
pick_defs("R/31_moisture_function_diagnostics.R",
          c("FORM_LAB", "FORM_COL", "make_bins", "fit_binned", "form_curves", "subset_data"))
source("R/000_figure_style.R")
pick_defs("R/116_Fig9_model_pulse_contribution.R", c("label_side"))
suppressPackageStartupMessages({ library(gridExtra); library(grid) })

OUT <- "review/Sensitivity_DataMask"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
MIN_PORTS <- 3
OFFSET_DIFF_PP <- 2   # month flagged when tower SWC5 min exceeds chamber SWC min by > 2 pp

# ---- 1. Masks ----------------------------------------------------------------------
# Ports per day: a port reports on a day if any record that day has finite Rsoil
raw <- read_csv("out/derived/Chamber_data_clean.csv", show_col_types = FALSE) %>% mutate(date = as.Date(date))
port_cols <- grep("^Port\\.[0-9].*(Resp|resp)", names(raw), value = TRUE)
fin <- sapply(port_cols, function(cn) is.finite(suppressWarnings(as.numeric(raw[[cn]]))))
ports <- bind_cols(tibble(date = raw$date), as_tibble(fin)) %>% group_by(date) %>%
  summarise(across(everything(), any), n_records = n(), .groups = "drop")
ports$ports <- rowSums(ports[, port_cols])
rs_ports <- RSOIL$d %>% left_join(select(ports, date, ports), by = "date")
stopifnot(!any(is.na(rs_ports$ports)))
ports_tab <- rs_ports %>% count(ports, name = "days")
ports_drop <- tibble(min_ports = 2:4,
                     days_dropped = sapply(2:4, function(k) sum(rs_ports$ports < k)),
                     days_kept    = sapply(2:4, function(k) sum(rs_ports$ports >= k)),
                     dates_dropped = sapply(2:4, function(k) if (k <= 3) paste(rs_ports$date[rs_ports$ports < k], collapse = " ") else ""))
write_csv(ports_tab,  file.path(OUT, "00_ports_per_day.csv"))
write_csv(ports_drop, file.path(OUT, "00_ports_rule_drops.csv"))

# Offset period from the monthly minima table of R/32
mm <- read_csv("review/MoistureFunction/06_swc_monthly_minimum_2016_2019.csv", show_col_types = FALSE) %>%
  mutate(diff_pp = SWC5_min - chamber_SWC_min, flagged = is.finite(diff_pp) & diff_pp > OFFSET_DIFF_PP)
fl <- mm$month[mm$flagged]
OFFSET_START <- as.Date(paste0(min(fl), "-01"))
OFFSET_END   <- seq(as.Date(paste0(max(fl), "-01")), by = "month", length.out = 2)[2] - 1
end_alt <- mm$month[mm$flagged & mm$diff_pp > 3.5]
write_csv(mm, file.path(OUT, "00_offset_months.csv"))
message(sprintf("Offset period: %s to %s (months flagged: %d); with a 3.5 pp rule it would end %s",
                OFFSET_START, OFFSET_END, length(fl), max(end_alt)))

# Data versions
RECO_V2 <- RECO;  RECO_V2$d  <- filter(RECO$d,  date < OFFSET_START | date > OFFSET_END)
RSOIL_V1 <- RSOIL; RSOIL_V1$d <- filter(RSOIL$d, date %in% rs_ports$date[rs_ports$ports >= MIN_PORTS])
versions <- list(Reco_V0 = RECO, Reco_V2 = RECO_V2, Rsoil_V0 = RSOIL, Rsoil_V1 = RSOIL_V1)
VARIANTS <- list(V0 = c(Reco = "Reco_V0", Rsoil = "Rsoil_V0"), V1 = c(Reco = "Reco_V0", Rsoil = "Rsoil_V1"),
                 V2 = c(Reco = "Reco_V2", Rsoil = "Rsoil_V0"), V3 = c(Reco = "Reco_V2", Rsoil = "Rsoil_V1"))
FIXED_CUT <- c(Reco = 0.15, Rsoil = 0.13)

# ---- 2. Fits: every data version x form x structure -----------------------------------
runs <- list()
for (vn in names(versions)) {
  ds <- versions[[vn]]; flux <- ds$name
  for (fm in names(FORM_LAB)) for (st in c("All", "PNP", "THR_fixed", "THR_grid")) {
    message(format(Sys.time(), "%H:%M:%S"), "  ", vn, " ", st, " ", fm)
    r <- evaluate(ds, if (grepl("^THR", st)) "THR" else st, fm,
                  cutoff = if (st == "THR_fixed") FIXED_CUT[[flux]] else NA)
    r$key <- list(version = vn, structure = st, form = fm)
    runs[[paste(vn, st, fm)]] <- r
  }
}
saveRDS(runs, file.path(tempdir(), "runs33.rds"))

# ---- 3. V0 must reproduce the existing metrics -----------------------------------------
get_m <- function(vn, st, fm) runs[[paste(vn, st, fm)]]$metrics
p3 <- read_csv("out/model_eval/phase3/phase3_metrics.csv", show_col_types = FALSE)
p14 <- read_csv("out/model_eval/chamber/14/params_metrics.csv", show_col_types = FALSE)
m15 <- read_csv("out/derived/metrics_RECO_15.csv", show_col_types = FALSE)
mpn <- read_csv("out/derived/metrics_RECO_PNP.csv", show_col_types = FALSE)
chk <- list()
add_chk <- function(what, ours, ref, tol) chk[[length(chk) + 1]] <<- tibble(check = what, V0 = ours, reference = ref, pass = abs(ours - ref) <= tol)
for (fm in names(FORM_LAB)) {
  for (st in c("All", "PNP")) for (fx in c("Reco", "Rsoil")) {
    ref <- filter(p3, dataset == fx, structure == st, form == fm)
    m <- get_m(paste0(fx, "_V0"), st, fm)
    add_chk(paste(fx, st, fm, "RMSE"), m$RMSE, ref$RMSE, 1e-4)
    add_chk(paste(fx, st, fm, "AIC"), m$AIC, ref$AIC, 0.05)
    add_chk(paste(fx, st, fm, "CV_RMSE"), m$CV_RMSE, ref$CV_RMSE, 1e-4)
  }
  ref <- filter(p3, dataset == "Reco", structure == "THR", form == fm, cutoff_mode == "fixed")
  m <- get_m("Reco_V0", "THR_fixed", fm)
  add_chk(paste("Reco THR 0.15", fm, "CV_RMSE"), m$CV_RMSE, ref$CV_RMSE, 1e-4)
  ref <- filter(p3, dataset == "Rsoil", structure == "THR", form == fm)
  m <- get_m("Rsoil_V0", "THR_grid", fm)
  add_chk(paste("Rsoil THR grid", fm, "CV_RMSE"), m$CV_RMSE, ref$CV_RMSE, 1e-4)
}
ref <- filter(p3, dataset == "Reco", structure == "THR", cutoff_mode != "fixed")
add_chk("Reco THR grid a CV_RMSE (item 9)", get_m("Reco_V0", "THR_grid", "a_fixed_0.10")$CV_RMSE, ref$CV_RMSE, 1e-4)
# production scripts (07, 07b, 14)
add_chk("07 MeanAll RMSE",      get_m("Reco_V0", "All", "a_fixed_0.10")$RMSE, m15$RMSE[m15$model == "MeanAll"], 1e-4)
add_chk("07 Combined15 RMSE",   get_m("Reco_V0", "THR_fixed", "a_fixed_0.10")$RMSE, m15$RMSE[m15$model == "Combined15"], 1e-4)
add_chk("07b PNP RMSE",         get_m("Reco_V0", "PNP", "a_fixed_0.10")$RMSE, mpn$RMSE[mpn$model == "PNP_Combined"], 1e-4)
add_chk("07b PNP R2",           get_m("Reco_V0", "PNP", "a_fixed_0.10")$R2, mpn$R2[mpn$model == "PNP_Combined"], 1e-4)
add_chk("14 All RMSE",          get_m("Rsoil_V0", "All", "a_fixed_0.10")$RMSE, p14$RMSE[p14$model == "All_12"], 1e-4)
add_chk("14 PNP RMSE",          get_m("Rsoil_V0", "PNP", "a_fixed_0.10")$RMSE, p14$RMSE[p14$model == "PNP_Switch_12"], 1e-4)
add_chk("14 Thr(0.13) RMSE",    get_m("Rsoil_V0", "THR_fixed", "a_fixed_0.10")$RMSE, p14$RMSE[grepl("^ThresholdSwitch_12", p14$model)], 1e-4)
add_chk("14 Thr nested CV",     get_m("Rsoil_V0", "THR_grid", "a_fixed_0.10")$CV_RMSE, p14$CV_RMSE_YearBlock[grepl("^ThresholdSwitch_12", p14$model)], 1e-3)
chk <- bind_rows(chk)
write_csv(chk, file.path(OUT, "00_V0_reproduction_check.csv"))
if (!all(chk$pass)) {
  print(filter(chk, !pass))
  stop("V0 does not reproduce the existing metrics; see 00_V0_reproduction_check.csv. Stopping.")
}
message("V0 reproduction check passed (", nrow(chk), " checks).")

# ---- 4. Comparison table ---------------------------------------------------------------
STRUCT_LAB <- c(All = "Mean", PNP = "P-NP switch", THR_fixed = "SWC switch, fixed cutoff", THR_grid = "SWC switch, nested-CV cutoff")
summ <- bind_rows(lapply(names(VARIANTS), function(v) bind_rows(lapply(c("Reco", "Rsoil"), function(fx) {
  vn <- VARIANTS[[v]][[fx]]
  bind_rows(lapply(runs[startsWith(names(runs), paste0(vn, " "))], function(r) {
    m <- r$metrics; p <- r$params; f <- r$folds
    tibble(variant = v, flux = fx, data_version = vn, model = STRUCT_LAB[[r$key$structure]], structure = r$key$structure,
           form = FORM_LAB[[r$key$form]], N = m$N, k = m$k,
           cutoff = m$cutoff, fold_cutoffs = if (r$key$structure == "THR_grid") paste(sprintf("%d:%.2f", f$year, f$cutoff), collapse = " ") else NA_character_,
           AIC = m$AIC, RMSE = m$RMSE, R2 = m$R2, MBE = m$MBE, CV_RMSE = m$CV_RMSE, CV_MBE = m$CV_MBE, CV_R2 = m$CV_R2,
           pulse_share_obs = m$pulse_share_obs, pulse_share_pred = m$pulse_share_pred,
           theta_b = if ("th" %in% names(p)) paste(sprintf("%s:%.3f", p$component, p$th), collapse = " ") else NA_character_,
           params_at_bound = m$params_at_bound)
  }))
}))))
summ <- summ %>%
  group_by(variant, flux, form) %>%
  mutate(cv_rank_among_models = rank(ifelse(structure == "THR_fixed", NA, CV_RMSE), na.last = "keep")) %>%   # Mean, P-NP, nested switch
  ungroup() %>%
  group_by(variant, flux, structure) %>%
  mutate(dAIC_vs_form_a = AIC - AIC[form == FORM_LAB[["a_fixed_0.10"]]],
         cv_rank_among_forms = rank(CV_RMSE)) %>% ungroup() %>%
  left_join(summ %>% filter(variant == "V0") %>% select(flux, structure, form, CV_RMSE_V0 = CV_RMSE, R2_V0 = R2,
                                                         pulse_share_pred_V0 = pulse_share_pred),
            by = c("flux", "structure", "form")) %>%
  mutate(dCV_RMSE_vs_V0 = CV_RMSE - CV_RMSE_V0, dR2_vs_V0 = R2 - R2_V0)
write_csv(summ, file.path(OUT, "sensitivity_summary.csv"))
write_csv(bind_rows(lapply(runs, function(r) mutate(r$params, data_version = r$key$version, structure_run = r$key$structure, .before = 1))),
          file.path(OUT, "sensitivity_params.csv"))
write_csv(bind_rows(lapply(runs, function(r) mutate(r$folds, data_version = r$key$version, structure_run = r$key$structure, .before = 1))),
          file.path(OUT, "sensitivity_cv_folds.csv"))

# ---- 5. Pulse share within season (V0 check, V2 = V3) --------------------------------------
ys_all <- read_csv("out/derived/years_sum1_DM.csv", show_col_types = FALSE) %>%
  mutate(date = as.Date(date), year = year(date), DOY = yday(date)) %>%
  filter(year >= 2013, year <= 2020, is.finite(meanRECO), !is.na(max_pulse_duration)) %>%
  mutate(season = factor(case_when(DOY >= 60 & DOY <= 181 ~ "Spring", DOY >= 182 & DOY <= 304 ~ "Summer", TRUE ~ "Winter"),
                         levels = c("Winter", "Spring", "Summer")), pulse = max_pulse_duration > 0)
season_share <- function(d) {
  one <- function(x) tibble(n_days = nrow(x), frac_days = mean(x$pulse), frac_reco = sum(x$meanRECO[x$pulse]) / sum(x$meanRECO),
                            rate_ratio = mean(x$meanRECO[x$pulse]) / mean(x$meanRECO[!x$pulse])) %>% mutate(ratio = frac_reco / frac_days)
  bind_rows(lapply(c("Winter", "Spring", "Summer", "Annual"), function(s)
    mutate(one(if (s == "Annual") d else filter(d, season == s)), season = s, .before = 1)))
}
by_year_timing <- function(d) {   # share of annual Reco expected from season timing alone
  d %>% group_by(year, season) %>% summarise(n = n(), fd = mean(pulse), tot = sum(meanRECO), pr = sum(meanRECO[pulse]), .groups = "drop") %>%
    group_by(year) %>% summarise(obs = sum(pr) / sum(tot), timing = sum(fd * tot) / sum(tot), fdays = sum(fd * n) / sum(n), .groups = "drop") %>%
    summarise(frac_days = mean(fdays), frac_reco_obs = mean(obs), frac_reco_timing = mean(timing))
}
ss <- bind_rows(mutate(season_share(ys_all), variant = "V0"),
                mutate(season_share(filter(ys_all, date < OFFSET_START | date > OFFSET_END)), variant = "V2 (= V3)"))
tim <- bind_rows(mutate(by_year_timing(ys_all), variant = "V0"),
                 mutate(by_year_timing(filter(ys_all, date < OFFSET_START | date > OFFSET_END)), variant = "V2 (= V3)"))
# V0 must match the committed Phase 2 output (R/19)
ref19 <- read_csv("out/derived/pulse_share_by_season_pooled.csv", show_col_types = FALSE)
c19 <- ss %>% filter(variant == "V0") %>% left_join(select(ref19, season, ratio_ref = ratio, frac_days_ref = frac_days), by = "season")
if (any(abs(c19$ratio - c19$ratio_ref) > 1e-9 | abs(c19$frac_days - c19$frac_days_ref) > 1e-9))
  stop("V0 within-season pulse share does not reproduce out/derived/pulse_share_by_season_pooled.csv. Stopping.")
write_csv(ss,  file.path(OUT, "pulse_share_within_season.csv"))
write_csv(tim, file.path(OUT, "pulse_share_timing.csv"))
yrs_left <- ys_all %>% filter(date < OFFSET_START | date > OFFSET_END) %>% count(year, name = "days_V2") %>%
  right_join(tibble(year = 2013:2020), by = "year") %>% mutate(days_V2 = coalesce(days_V2, 0L)) %>% arrange(year)
short_years <- yrs_left$year[yrs_left$days_V2 < 180]

# ---- 6. Figures for V3 ---------------------------------------------------------------------
V3 <- list(Reco = RECO_V2, Rsoil = RSOIL_V1)

# 01 binned moisture effect (as MoistureFunction/01)
b1 <- lapply(list(list("Reco", "All"), list("Reco", "NonPulse"), list("Reco", "Pulse"),
                  list("Rsoil", "All"), list("Rsoil", "NonPulse"), list("Rsoil", "Pulse")), function(s) {
  ds <- V3[[s[[1]]]]; d <- subset_data(ds, s[[2]])
  list(bins = mutate(fit_binned(d, ds), panel = paste(s[[1]], s[[2]], sep = ": ")),
       curves = mutate(form_curves(d, ds), panel = paste(s[[1]], s[[2]], sep = ": ")))
})
bins01 <- bind_rows(lapply(b1, `[[`, "bins")); curves01 <- bind_rows(lapply(b1, `[[`, "curves"))
lev <- c("Reco: All", "Reco: NonPulse", "Reco: Pulse", "Rsoil: All", "Rsoil: NonPulse", "Rsoil: Pulse")
bins01$panel <- factor(bins01$panel, lev); curves01$panel <- factor(curves01$panel, lev)
fit_lab <- curves01 %>% group_by(panel, form) %>%
  summarise(lab = first(case_when(grepl("^\\(b", form) ~ sprintf("th = %.3f", th), grepl("^\\(c", form) ~ sprintf("a = %.2f", a), TRUE ~ "")), .groups = "drop") %>%
  group_by(panel) %>% summarise(lab = paste(lab[lab != ""], collapse = "; "), .groups = "drop")
p1 <- ggplot() +
  geom_hline(yintercept = 1, colour = "grey60", linetype = "dashed") +
  geom_errorbar(data = bins01, aes(SWC_mid, ymin = lo95, ymax = hi95), width = 0.004, colour = "grey30") +
  geom_point(data = bins01, aes(SWC_mid, mult, shape = ref), size = 2, fill = "white") +
  geom_line(data = curves01, aes(SWC, mult, colour = form), linewidth = 0.8) +
  geom_text(data = fit_lab, aes(x = -Inf, y = Inf, label = lab), hjust = -0.05, vjust = 1.5, size = 3) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), labels = c("binned multiplier (95% CI)", "reference bin (fixed at 1)")) +
  scale_colour_manual(values = FORM_COL) + facet_wrap(~ panel, ncol = 3, scales = "free") +
  labs(x = "SWC (fraction): tower SWC5 for Reco, chamber SWC for Rsoil", y = "Moisture multiplier (1 at SWC = 0.10)",
       colour = NULL, shape = NULL,
       title = "V3 (SWC5 offset period and chamber days with < 3 ports removed): shape-free moisture effect",
       subtitle = sprintf("Reco without %s to %s (N = %d); Rsoil without days with < %d ports (N = %d)",
                          OFFSET_START, OFFSET_END, nrow(RECO_V2$d), MIN_PORTS, nrow(RSOIL_V1$d))) +
  theme_bw(base_size = 10) + theme(panel.grid = element_blank(), legend.position = "bottom", legend.box = "vertical")
ggsave(file.path(OUT, "01_binned_moisture_effect_V3.png"), p1, width = 11, height = 7.5, dpi = 150, bg = "white")
write_csv(bins01, file.path(OUT, "01_binned_moisture_effect_V3.csv"))

# 02 Fig 9 layout (Reco, form a = production form), V3
MIN_DAYS_YEAR <- 180
pr <- function(st) runs[[paste("Reco_V2", st, "a_fixed_0.10")]]$pred
yr_frac <- function(d, col) d %>% mutate(year = year(date)) %>% group_by(year) %>%
  summarise(n = n(), pulse_day_pct = 100 * mean(pulse), pulse_reco_pct = 100 * sum(.data[[col]][pulse]) / sum(.data[[col]]), .groups = "drop") %>%
  filter(n >= MIN_DAYS_YEAR)
obs_f <- yr_frac(pr("All"), "obs")
mod_f <- list(Mean = yr_frac(pr("All"), "pred"), "P-NP switch" = yr_frac(pr("PNP"), "pred"), "15% threshold" = yr_frac(pr("THR_fixed"), "pred"))
allv <- c(obs_f$pulse_day_pct, obs_f$pulse_reco_pct, unlist(lapply(mod_f, `[[`, "pulse_reco_pct")))
lim_max <- ceiling(max(allv) / 5) * 5 + 10; lim_min <- floor(min(allv) / 10) * 10 - 5
LEGEND_BOX <- c(lim_max - 0.45 * (lim_max - lim_min), lim_max, lim_max - 0.2 * (lim_max - lim_min), lim_max)
panel9 <- function(mf, lab, title, show_y, show_legend) {
  df_all <- bind_rows(mutate(obs_f, group = "Observed"), mutate(mf, group = "Modelled")) %>%
    mutate(group = factor(group, levels = c("Modelled", "Observed")))
  lab_df <- label_side(mutate(mf, group = "Modelled"), df_all, block = if (show_legend) LEGEND_BOX else NULL)
  p <- ggplot(df_all, aes(pulse_day_pct, pulse_reco_pct, fill = group)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey40", linewidth = 0.5) +
    geom_point(shape = 21, size = 2, colour = "black", stroke = 0.2) +
    geom_text(data = lab_df, aes(x = lx, y = ly, label = sprintf("'%02d", year %% 100), hjust = hj, vjust = vj),
              inherit.aes = FALSE, size = 2.2) +
    scale_fill_manual(values = c(Modelled = "black", Observed = "grey60"), name = NULL) +
    scale_x_continuous(limits = c(lim_min, lim_max), labels = function(x) paste0(x, "%")) +
    scale_y_continuous(limits = c(lim_min, lim_max), labels = function(x) paste0(x, "%")) +
    ggtitle(title) + labs(x = NULL, y = NULL) +
    annotate("text", x = -Inf, y = Inf, label = lab, hjust = -0.3, vjust = 1.3, fontface = "bold", size = 4) +
    theme_pub() + theme(plot.title = element_text(hjust = 0.5, size = 10))
  if (!show_y) p <- p + theme(axis.text.y = element_blank())
  if (show_legend) p + theme(legend.position = c(0.97, 0.97), legend.justification = c("right", "top"),
                             legend.background = element_blank(), legend.text = element_text(size = 9)) else p + theme(legend.position = "none")
}
row9 <- arrangeGrob(panel9(mod_f[[1]], "a", "Mean", TRUE, FALSE), panel9(mod_f[[2]], "b", "P-NP switch", FALSE, TRUE),
                    panel9(mod_f[[3]], "c", "15% threshold", FALSE, FALSE), ncol = 3)
fig9 <- arrangeGrob(arrangeGrob(textGrob("Pulse fraction of annual RECO (%)", rot = 90, gp = gpar(fontsize = 10)), row9,
                                ncol = 2, widths = unit(c(0.07, 1), "null")),
                    textGrob("Pulse-day fraction of year (%)", gp = gpar(fontsize = 10)),
                    textGrob(sprintf("V3: Reco without %s to %s; years with < %d remaining days omitted (%s).", OFFSET_START, OFFSET_END,
                                     MIN_DAYS_YEAR, paste(short_years, collapse = ", ")),
                             gp = gpar(fontsize = 8, col = "grey30")),
                    nrow = 3, heights = unit(c(1, 0.07, 0.06), "null"))
png(file.path(OUT, "02_Fig9_pulse_share_V3.png"), width = SAVE_DOUBLE_COL_W, height = 3.8, units = "in", res = 200, bg = "white")
grid.draw(fig9); dev.off()

# 03 Fig 6 combined layout (form a), V3
res_long <- bind_rows(
  bind_rows(lapply(names(c(All = 1, PNP = 1, THR_fixed = 1)), function(st)
    runs[[paste("Reco_V2", st, "a_fixed_0.10")]]$pred %>% mutate(Flux = "Reco", Model = c(All = "Mean", PNP = "P-NP switch", THR_fixed = "SWC threshold switch")[[st]]))),
  bind_rows(lapply(names(c(All = 1, PNP = 1, THR_grid = 1)), function(st)
    runs[[paste("Rsoil_V1", st, "a_fixed_0.10")]]$pred %>% mutate(Flux = "Rsoil", Model = c(All = "Mean", PNP = "P-NP switch", THR_grid = "SWC threshold switch")[[st]])))
) %>% mutate(Residual = pred - obs,
             PulseClass = factor(ifelse(pulse, "Pulse time", "Non-pulse time"), levels = c("Non-pulse time", "Pulse time")),
             Model = factor(Model, levels = c("Mean", "P-NP switch", "SWC threshold switch")))
q <- quantile(res_long$Residual, c(0.05, 0.95))
thr_v3 <- runs[["Rsoil_V1 THR_grid a_fixed_0.10"]]$metrics$cutoff
panel6 <- function(fx, lab, title, first) {
  ggplot(filter(res_long, Flux == fx), aes(PulseClass, Residual, fill = Model)) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
    geom_boxplot(outlier.shape = NA, colour = "black", linewidth = 0.4, position = position_dodge(0.8), width = 0.65) +
    scale_fill_manual(values = c("Mean" = "white", "P-NP switch" = "grey70", "SWC threshold switch" = "grey30"), name = NULL) +
    coord_cartesian(ylim = q) + labs(x = NULL, y = if (first) expression("Model residual (" * mu * "mol CO"[2] * " m"^{-2} * " s"^{-1} * ")") else NULL, title = title) +
    annotate("text", x = -Inf, y = Inf, label = lab, hjust = -0.5, vjust = 1.3, fontface = "bold", size = 5) +
    theme_pub() + theme(plot.title = element_text(size = 10, hjust = 0.5), legend.position = "none",
                        axis.text.y = if (first) element_text() else element_blank())
}
pa <- panel6("Reco", "a", sprintf("Reco, V3 (n = %d)", nrow(RECO_V2$d)), TRUE)
pb <- panel6("Rsoil", "b", sprintf("Rsoil, V3 (n = %d; cutoff %.2f)", nrow(RSOIL_V1$d), thr_v3), FALSE)
gt <- ggplotGrob(pb + theme(legend.position = "bottom")); leg <- gt$grobs[[which(sapply(gt$grobs, function(x) x$name) == "guide-box")]]
png(file.path(OUT, "03_Fig6_residuals_V3.png"), width = SAVE_DOUBLE_COL_W, height = 4.3, units = "in", res = 200, bg = "white")
grid.draw(arrangeGrob(arrangeGrob(pa, pb, ncol = 2, widths = unit(c(1.08, 1), "null")), leg, nrow = 2, heights = unit(c(1, 0.08), "null")))
dev.off()
write_csv(res_long %>% group_by(Flux, Model, PulseClass) %>%
            summarise(n = n(), median = median(Residual), q25 = quantile(Residual, 0.25), q75 = quantile(Residual, 0.75), .groups = "drop"),
          file.path(OUT, "03_Fig6_residuals_V3_summary.csv"))

# ---- 7. Markdown summary ---------------------------------------------------------------------
f3 <- function(x) sprintf("%.3f", x); f0 <- function(x) sprintf("%.0f", x); pc <- function(x) sprintf("%.1f%%", 100 * x)
fa <- FORM_LAB[["a_fixed_0.10"]]
t1 <- summ %>% filter(form == fa) %>% arrange(flux, structure, variant) %>%
  transmute(row = sprintf("| %s | %s | %s | %d | %s | %s | %s | %s | %s | %s |", flux, model, variant, N,
                          ifelse(is.na(cutoff), "–", sprintf("%.2f", cutoff)), f0(AIC), f3(R2), f3(MBE), f3(CV_RMSE),
                          ifelse(is.na(fold_cutoffs), "", fold_cutoffs)))
t2 <- summ %>% filter(structure != "THR_fixed" | flux == "Reco") %>% arrange(flux, structure, form, variant) %>%
  transmute(row = sprintf("| %s | %s | %s | %s | %s | %s | %s | %s |", flux, model, form, variant, f0(dAIC_vs_form_a), f3(CV_RMSE),
                          ifelse(is.na(theta_b), "", theta_b), ifelse(params_at_bound == "", "–", params_at_bound)))
t3 <- summ %>% filter(flux == "Reco", structure %in% c("All", "PNP", "THR_fixed"), form == fa) %>% arrange(variant, structure) %>%
  transmute(row = sprintf("| %s | %s | %s | %s |", variant, model, pc(pulse_share_obs), pc(pulse_share_pred)))
t4 <- ss %>% transmute(row = sprintf("| %s | %s | %d | %s | %s | %.2f | %.2f |", variant, season, n_days, pc(frac_days), pc(frac_reco), ratio, rate_ratio))
md <- c("# Sensitivity of the main results to suspect data (V0–V3)", "",
        "Generated by `R/33_sensitivity_data_mask.R`. Exploratory: dropping days departs from the fixed",
        "analysis period (Rule 7). No data values are changed.", "",
        sprintf("- **V1:** chamber days with fewer than %d ports dropped (%d days: %s). Ports per day: %s.",
                MIN_PORTS, sum(rs_ports$ports < MIN_PORTS), paste(rs_ports$date[rs_ports$ports < MIN_PORTS], collapse = ", "),
                paste(sprintf("%d ports = %d days", ports_tab$ports, ports_tab$days), collapse = "; ")),
        sprintf("  Days dropped by a minimum of 2 / 3 / 4 ports: %s.", paste(ports_drop$days_dropped, collapse = " / ")),
        sprintf("- **V2:** tower SWC5 offset period %s to %s dropped from all Reco fits (%d of %d days remain).",
                OFFSET_START, OFFSET_END, nrow(RECO_V2$d), nrow(RECO$d)),
        sprintf("  Rule: months where tower SWC5 minimum exceeds the chamber minimum by > %g pp (%d months flagged: %s).",
                OFFSET_DIFF_PP, length(fl), paste(fl, collapse = ", ")),
        sprintf("  With a 3.5 pp rule the period would end %s instead.", max(end_alt)),
        "- **V3:** V1 + V2. Reco depends only on V2, Rsoil only on V1.", "",
        sprintf("V0 reproduces the existing metrics: %d of %d checks pass (`00_V0_reproduction_check.csv`).", sum(chk$pass), nrow(chk)), "",
        "## 1. Models, production moisture form (a)", "",
        "AIC compares models within one variant only (N differs between variants).", "",
        "| Flux | Model | Variant | N | Cutoff | AIC | R² | MBE | CV RMSE | Fold cutoffs |", "|---|---|---|---|---|---|---|---|---|---|", t1$row, "",
        "## 2. Moisture forms", "", "ΔAIC is against form (a), same model and variant.", "",
        "| Flux | Model | Form | Variant | ΔAIC vs (a) | CV RMSE | θ (b) | At bound |", "|---|---|---|---|---|---|---|---|", t2$row, "",
        "## 3. Reco pulse share (form a)", "", "| Variant | Model | Observed | Predicted |", "|---|---|---|---|", t3$row, "",
        "## 4. Pulse share within season (Reco; V1 does not change Reco, so V3 = V2)", "",
        "| Variant | Season | Days | Pulse share of days | Pulse share of Reco | Share ratio | Rate ratio |", "|---|---|---|---|---|---|---|", t4$row, "",
        sprintf("Timing decomposition (mean over years): V0 days %s, Reco %s, timing-only %s; V2 days %s, Reco %s, timing-only %s.",
                pc(tim$frac_days[1]), pc(tim$frac_reco_obs[1]), pc(tim$frac_reco_timing[1]),
                pc(tim$frac_days[2]), pc(tim$frac_reco_obs[2]), pc(tim$frac_reco_timing[2])),
        sprintf("Days per year left in V2: %s.", paste(sprintf("%d: %d", yrs_left$year, yrs_left$days_V2), collapse = ", ")))
writeLines(md, file.path(OUT, "sensitivity_summary.md"))
message("Done. Outputs in ", OUT)
