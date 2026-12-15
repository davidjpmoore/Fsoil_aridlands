# side_projects/swc5_treatments/01_swc5_treatments.R
#
# EXPLORATORY (Part B of logs/prompts/2026-12-15_decisions-implementation.md). No production
# change. Compares daily tower SWC5 treatments for 2013-2020 and refits the Reco models with
# each, using the Part A production settings (form (c), n uncapped, data-selected SWC cutoff
# with nested leave-one-year-out CV; helpers from R/00_setup.R).
#
#   (1) production : tower SWC5 with the -8.00 pp correction (Rule 11), as in
#                    out/derived/years_sum1_DM.csv
#   (2) rescaled   : tower SWC5 as delivered (no correction); daily values from
#                    2017-03-01 to 2018-12-31 mapped linearly so that their 5th and 95th
#                    percentiles equal those of the other 2013-2020 days
#   (3) met station: NOT AVAILABLE in this run (data/external/met_station/
#                    metsoilmoistureWkg.xlsx is not on this machine)
#
# Run from the project root:
#   Rscript side_projects/swc5_treatments/01_swc5_treatments.R

source("R/00_setup.R")
source("R/000_figure_style.R")

OUT     <- "side_projects/swc5_treatments/results"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
SUSPECT <- as.Date(c("2017-03-01", "2018-12-31"))
YEARS   <- 2013:2020
MET_FILE <- "data/external/met_station/metsoilmoistureWkg.xlsx"
HAS_MET <- file.exists(MET_FILE)
if (!HAS_MET) message("Met-station file not found (", MET_FILE, "): series (3) skipped.")

# --- Series (1): production daily data --------------------------------------------
ys <- read_csv("out/derived/years_sum1_DM.csv", show_col_types = FALSE) %>%
  mutate(date = as.Date(date))

# --- Series (2): tower as delivered, daily mean by TIMESTAMP_START date (as in 01) ----
tower_files <- c(
  "data/AddedPartionedCflux_US-Wkg_HH_201212312330_201812312330.csv",
  "data/Wkg_Ameriflux_2017-2020 with added partitioning/GapfilledPartitionedFluxes_US-Wkg_HH_201812312330_201912312330.csv",
  "data/Wkg_Ameriflux_2017-2020 with added partitioning/GapfilledPartitionedFluxes_US-Wkg_HH_201912312330_202012302330.csv")
raw <- bind_rows(lapply(tower_files, read_csv, na = c("NaN", "-9999"), show_col_types = FALSE,
                        col_types = cols(.default = "c"))) %>%
  transmute(date = as_date(ymd_hm(TIMESTAMP_START)), swc = as.numeric(SWC_1_1_1)) %>%
  group_by(date) %>% summarise(SWC5_delivered = mean(swc, na.rm = TRUE), .groups = "drop") %>%
  mutate(SWC5_delivered = ifelse(is.nan(SWC5_delivered), NA, SWC5_delivered))

daily <- ys %>% select(date, SWC5_production = meanSWC5) %>%
  left_join(raw, by = "date") %>%
  filter(year(date) %in% YEARS) %>%
  mutate(suspect = date >= SUSPECT[1] & date <= SUSPECT[2])

q_rest <- quantile(daily$SWC5_delivered[!daily$suspect], c(0.05, 0.95), na.rm = TRUE)
q_susp <- quantile(daily$SWC5_delivered[daily$suspect],  c(0.05, 0.95), na.rm = TRUE)
slope  <- unname((q_rest[2] - q_rest[1]) / (q_susp[2] - q_susp[1]))
daily <- daily %>%
  mutate(SWC5_rescaled = ifelse(suspect, q_rest[[1]] + (SWC5_delivered - q_susp[[1]]) * slope,
                                SWC5_delivered))
rescale_tab <- tibble(
  quantity = c("p05_rest", "p95_rest", "p05_suspect_delivered", "p95_suspect_delivered",
               "slope", "intercept"),
  value = c(q_rest, q_susp, slope, q_rest[[1]] - q_susp[[1]] * slope))
write_csv(rescale_tab, file.path(OUT, "B1_rescaling_parameters.csv"))
write_csv(daily, file.path(OUT, "B1_daily_series_2013_2020.csv"))   # derived, not committed

# --- B2: comparison -----------------------------------------------------------------
SER <- c(production = "SWC5_production", rescaled = "SWC5_rescaled")
long <- daily %>% select(date, suspect, all_of(unname(SER))) %>%
  pivot_longer(all_of(unname(SER)), names_to = "series", values_to = "SWC5") %>%
  mutate(series = names(SER)[match(series, SER)])

annual <- long %>% mutate(year = year(date), month = month(date)) %>%
  group_by(series, year) %>%
  summarise(n_days = sum(!is.na(SWC5)),
            floor_p05_MayJun = quantile(SWC5[month %in% 5:6], 0.05, na.rm = TRUE),
            median_MayJun    = median(SWC5[month %in% 5:6], na.rm = TRUE),
            median_year      = median(SWC5, na.rm = TRUE),
            .groups = "drop")
write_csv(annual, file.path(OUT, "B2_annual_floors_medians.csv"))

agree <- daily %>% mutate(diff = SWC5_rescaled - SWC5_production,
                          period = ifelse(suspect, "suspect 2017-03-01 to 2018-12-31", "rest of 2013-2020")) %>%
  filter(!is.na(diff)) %>% group_by(period) %>%
  summarise(n_days = n(), n_days_differ = sum(abs(diff) > 1e-9),
            mean_diff = mean(diff), sd_diff = sd(diff),
            p05_diff = quantile(diff, 0.05), p95_diff = quantile(diff, 0.95),
            max_abs_diff = max(abs(diff)), r = cor(SWC5_rescaled, SWC5_production), .groups = "drop")
write_csv(agree, file.path(OUT, "B2_agreement_rescaled_vs_production.csv"))
diff_days_rest <- daily %>% filter(!suspect, abs(SWC5_rescaled - SWC5_production) > 1e-9) %>%
  select(date, SWC5_production, SWC5_rescaled, SWC5_delivered)
write_csv(diff_days_rest, file.path(OUT, "B2_days_differing_outside_suspect.csv"))

COLS <- c(production = "black", rescaled = "#D55E00")
shade <- annotate("rect", xmin = SUSPECT[1], xmax = SUSPECT[2], ymin = -Inf, ymax = Inf,
                  fill = "grey90")
pA <- ggplot(long, aes(date, SWC5, colour = series)) + shade +
  geom_line(linewidth = 0.3) + scale_colour_manual(values = COLS) +
  labs(x = NULL, y = "Daily SWC5 (%)", colour = NULL,
       title = "Daily tower SWC5, 2013-2020: production (-8 pp correction) and rescaled",
       subtitle = "Grey: 2017-03-01 to 2018-12-31. Met-station series not available in this run.") +
  theme_pub() + theme(legend.position = "bottom")
ggsave(file.path(OUT, "B2a_daily_series.png"), pA, width = 10, height = 4.5, dpi = SAVE_DPI_DIAG, bg = "white")
pB <- ggplot(daily, aes(date, SWC5_rescaled - SWC5_production)) + shade +
  geom_hline(yintercept = 0, colour = "grey50") + geom_line(linewidth = 0.3) +
  labs(x = NULL, y = "Rescaled - production (pp)",
       title = "Daily difference, rescaled minus production") + theme_pub()
ggsave(file.path(OUT, "B2b_daily_difference.png"), pB, width = 10, height = 3.5, dpi = SAVE_DPI_DIAG, bg = "white")
pC <- annual %>% pivot_longer(c(floor_p05_MayJun, median_MayJun), names_to = "stat") %>%
  mutate(stat = recode(stat, floor_p05_MayJun = "May-June 5th percentile (floor)",
                       median_MayJun = "May-June median")) %>%
  ggplot(aes(year, value, colour = series)) + geom_line() + geom_point() +
  facet_wrap(~ stat, scales = "free_y") + scale_colour_manual(values = COLS) +
  scale_x_continuous(breaks = YEARS) +
  labs(x = NULL, y = "SWC5 (%)", colour = NULL, title = "Dry-season floor and median by year") +
  theme_pub() + theme(legend.position = "bottom")
ggsave(file.path(OUT, "B2c_annual_floors_medians.png"), pC, width = 9, height = 4, dpi = SAVE_DPI_DIAG, bg = "white")

# --- B3: Reco models with each series (Part A settings) --------------------------------
base <- ys %>% filter(year(date) %in% YEARS) %>%
  transmute(date, year = year(date), meanRECO, GPP = meanGPP, T = meanST5,
            GPPmax = max(ys$meanGPP, na.rm = TRUE),                     # global max (Rule 4)
            pulse = max_pulse_duration > 0)

fit_reco <- function(dd) fit_nlsLM_multistart(reco_formula, dd, reco_draw_start, RECO_LOWER, RECO_UPPER)
pred <- function(f, dd) reco_predict(coef(f), dd)
select_cutoff <- function(dd) {
  best <- NULL
  for (c0 in RECO_THR_GRID) {
    lo <- dd[dd$SWC < c0, ]; hi <- dd[dd$SWC >= c0, ]
    if (nrow(lo) < RECO_THR_MIN_N || nrow(hi) < RECO_THR_MIN_N) next
    f_lo <- try(fit_reco(lo), silent = TRUE); f_hi <- try(fit_reco(hi), silent = TRUE)
    if (inherits(f_lo, "try-error") || inherits(f_hi, "try-error")) next
    r <- rmse(dd$meanRECO, ifelse(dd$SWC >= c0, pred(f_hi, dd), pred(f_lo, dd)))
    if (is.finite(r) && (is.null(best) || r < best$rmse)) best <- list(cutoff = c0, rmse = r, lo = f_lo, hi = f_hi)
  }
  best
}
fit_structure <- function(dd, st) {
  if (st == "Mean") { f <- fit_reco(dd)
    return(list(predict = function(nd) pred(f, nd), k = 4, comps = list(All = f), cutoff = NA)) }
  if (st == "P-NP") { fn <- fit_reco(dd[!dd$pulse, ]); fp <- fit_reco(dd[dd$pulse, ])
    return(list(predict = function(nd) ifelse(nd$pulse, pred(fp, nd), pred(fn, nd)), k = 8,
                comps = list(NonPulse = fn, Pulse = fp), cutoff = NA)) }
  s <- select_cutoff(dd)
  list(predict = function(nd) ifelse(nd$SWC >= s$cutoff, pred(s$hi, nd), pred(s$lo, nd)), k = 9,
       comps = list(Below = s$lo, Above = s$hi), cutoff = s$cutoff)
}

series_cols <- c(production = "SWC5_production", rescaled = "SWC5_rescaled")
metrics <- list(); params <- list(); folds <- list()
for (sn in names(series_cols)) {
  d <- base %>% left_join(select(daily, date, SWC = all_of(series_cols[[sn]])), by = "date") %>%
    mutate(SWC = SWC / 100) %>%
    filter(is.finite(meanRECO), is.finite(GPP), is.finite(T), is.finite(SWC), !is.na(pulse))
  for (st in c("Mean", "P-NP", "SWC threshold")) {
    message(format(Sys.time(), "%H:%M:%S"), "  ", sn, "  ", st)
    full <- fit_structure(d, st); p <- full$predict(d)
    oof <- rep(NA_real_, nrow(d)); fl <- list()
    for (yr in sort(unique(d$year))) {
      te <- d$year == yr; fs <- fit_structure(d[!te, ], st)
      oof[te] <- fs$predict(d[te, ])
      fl[[length(fl) + 1]] <- tibble(series = sn, model = st, year = yr, cutoff = fs$cutoff,
                                     test_rmse = rmse(d$meanRECO[te], oof[te]), n_test = sum(te))
    }
    fl <- bind_rows(fl); folds[[length(folds) + 1]] <- fl
    rss <- sum((d$meanRECO - p)^2)
    pr <- bind_rows(lapply(names(full$comps), function(cn)
      fit_params_row(full$comps[[cn]], cn, RECO_LOWER, RECO_UPPER))) %>%
      mutate(series = sn, structure = st, .before = 1)
    params[[length(params) + 1]] <- pr
    metrics[[length(metrics) + 1]] <- tibble(
      series = sn, model = st, N = nrow(d), k = full$k, cutoff = full$cutoff,
      RMSE = rmse(d$meanRECO, p), R2 = r2_nse(d$meanRECO, p), MBE = mbe(d$meanRECO, p),
      AIC = aic_ls(rss, nrow(d), full$k),
      CV_RMSE = mean(fl$test_rmse), CV_note = if (st == "SWC threshold") "nested (cutoff re-selected per fold)" else "leave-one-year-out",
      fold_cutoffs = if (st == "SWC threshold") paste(sprintf("%d:%.2f", fl$year, fl$cutoff), collapse = " ") else NA_character_,
      pulse_share_obs = sum(d$meanRECO[d$pulse]) / sum(d$meanRECO),
      pulse_share_pred = sum(p[d$pulse]) / sum(p),
      params_at_bound = paste(paste0(pr$model, ":", pr$at_bound)[pr$at_bound != ""], collapse = " "))
  }
}
metrics <- bind_rows(metrics); params <- bind_rows(params); folds <- bind_rows(folds)
write_csv(metrics, file.path(OUT, "B3_reco_metrics_by_series.csv"))
write_csv(params,  file.path(OUT, "B3_reco_params_by_series.csv"))
write_csv(folds,   file.path(OUT, "B3_reco_cv_folds_by_series.csv"))
options(width = 200); print(metrics, width = 200)

# --- .meta.json beside each committed output --------------------------------------------
commit <- system("git rev-parse --short HEAD", intern = TRUE)
for (f in setdiff(list.files(OUT, full.names = TRUE, pattern = "\\.(csv|png)$"),
                  file.path(OUT, "B1_daily_series_2013_2020.csv"))) {
  jsonlite::write_json(list(
    file = f, run_time = format(file.mtime(f), "%Y-%m-%dT%H:%M:%S%z"), commit = commit,
    script = "side_projects/swc5_treatments/01_swc5_treatments.R",
    inputs = c("out/derived/years_sum1_DM.csv (Part A production run)", tower_files),
    notes = paste("Exploratory, Part B. Series (3), met station, not available:", MET_FILE, "missing.")),
    paste0(f, ".meta.json"), auto_unbox = TRUE, pretty = TRUE)
}
message("done")
