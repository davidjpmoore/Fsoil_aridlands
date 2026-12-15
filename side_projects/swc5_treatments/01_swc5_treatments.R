# side_projects/swc5_treatments/01_swc5_treatments.R
#
# EXPLORATORY (Part B of logs/prompts/2026-12-15_decisions-implementation.md, completed by
# logs/prompts/2026-12-15_metstation-series.md). No production change. Compares daily 5 cm
# soil-moisture series for 2013-2020 and refits the Reco models with each, using the Part A
# production settings (form (c), n uncapped, data-selected SWC cutoff with nested
# leave-one-year-out CV; helpers from R/00_setup.R).
#
#   (1) production : tower SWC5 with the -8.00 pp correction (Rule 11), as in
#                    out/derived/years_sum1_DM.csv
#   (2) rescaled   : tower SWC5 as delivered (no correction); daily values from
#                    2017-03-01 to 2018-12-31 mapped linearly so that their 5th and 95th
#                    percentiles equal those of the other 2013-2020 days
#   (3) met station: Russ Scott's Kendall met-station 5 cm series
#                    (data/external/met_station/metsoilmoistureWkg.xlsx; gitignored, not
#                    committed). Stamps are interval ends (B0 below); a stamp belongs to the
#                    day of (stamp - 1 min), as for the SWRC files. Daily mean of the
#                    available half-hours, as in R/01_read_eddy.R.
#
# B3 fits every series twice: on its own available days, and on the days common to all three.
#
# Run from the project root:
#   Rscript side_projects/swc5_treatments/01_swc5_treatments.R

source("R/00_setup.R")
source("R/000_figure_style.R")
suppressPackageStartupMessages(library(readxl))

OUT      <- "side_projects/swc5_treatments/results"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
SUSPECT  <- as.Date(c("2017-03-01", "2018-12-31"))
YEARS    <- 2013:2020
MET_FILE <- "data/external/met_station/metsoilmoistureWkg.xlsx"
SWRC_DIR <- "side_projects/swrc_soil_moisture/data/external/swrc"
stopifnot(file.exists(MET_FILE))

# --- B0: met-station file: read, gaps, sentinels, time convention ----------------------
met_raw <- read_excel(MET_FILE, col_names = c("year", "doy", "decyear", "sm5", "sm15"))
met_hh <- met_raw %>%
  mutate(stamp = make_datetime(year, 1, 1) + round((doy - 1) * 86400),
         SWC5_met = 100 * sm5, SWC15_met = 100 * sm15)              # fraction -> %
steps <- as.numeric(diff(met_hh$stamp), units = "secs")
file_report <- tibble(
  quantity = c("rows", "first stamp", "last stamp", "duplicate stamps", "steps not 30 min",
               "missing 5 cm", "missing 15 cm", "5 cm < 0 or > 100%", "15 cm < 0 or > 100%",
               "5 cm exactly 0", "5 cm below 1%", "5 cm min (%)", "5 cm max (%)",
               "15 cm min (%)", "15 cm max (%)"),
  value = c(nrow(met_hh), format(min(met_hh$stamp)), format(max(met_hh$stamp)),
            sum(duplicated(met_hh$stamp)), sum(steps != 1800),
            sum(is.na(met_hh$sm5)), sum(is.na(met_hh$sm15)),
            sum(met_hh$SWC5_met < 0 | met_hh$SWC5_met > 100, na.rm = TRUE),
            sum(met_hh$SWC15_met < 0 | met_hh$SWC15_met > 100, na.rm = TRUE),
            sum(met_hh$SWC5_met == 0, na.rm = TRUE), sum(met_hh$SWC5_met < 1, na.rm = TRUE),
            round(min(met_hh$SWC5_met, na.rm = TRUE), 3), round(max(met_hh$SWC5_met, na.rm = TRUE), 3),
            round(min(met_hh$SWC15_met, na.rm = TRUE), 3), round(max(met_hh$SWC15_met, na.rm = TRUE), 3)))
write_csv(file_report, file.path(OUT, "B0_met_file_report.csv"))
write_csv(met_hh %>% filter(is.na(sm5) | is.na(sm15)) %>%           # stamps only; no raw values
            transmute(stamp_interval_end = stamp, missing_5cm = is.na(sm5), missing_15cm = is.na(sm15)),
          file.path(OUT, "B0_met_missing_halfhours.csv"))
write_csv(met_hh %>% mutate(year = year(stamp - minutes(1))) %>% group_by(year) %>%
            summarise(n_halfhours = n(), missing_5cm = sum(is.na(sm5)), below_1pct_5cm = sum(SWC5_met < 1, na.rm = TRUE),
                      min_5cm = min(SWC5_met, na.rm = TRUE), max_5cm = max(SWC5_met, na.rm = TRUE), .groups = "drop"),
          file.path(OUT, "B0_met_by_year.csv"))

# Time convention: compare with the SWRC Kendall met (KNMet) 5 cm record, which is stamped at
# interval end and reported in whole percent. Two tests: (i) correlation of 30-min changes at
# lags of -30, 0 and +30 min; (ii) timing of wetting fronts (met rise >= 2 pp in one step, no
# such rise in the previous 6 h) against the first KNMet rise >= 1 pp within +/- 2 h.
src <- readLines("side_projects/swrc_soil_moisture/01_compare_swrc_tower.R")
DSW <- SWRC_DIR; MISSING <- 6999
eval(parse(text = src[grep("^na_code", src):(grep("^read_rg82", src) - 1)]))
ks <- bind_rows(lapply(15:19, read_ks)) %>% group_by(ts_end) %>%
  summarise(k5 = mean(KNMet_5, na.rm = TRUE), .groups = "drop") %>% arrange(ts_end) %>%
  mutate(k5 = ifelse(is.nan(k5), NA, k5), dk = c(NA, diff(k5)))
lag_tab <- bind_rows(lapply(c(-30, 0, 30), function(L) {
  j <- met_hh %>% mutate(te = stamp + minutes(L)) %>% inner_join(ks, by = c("te" = "ts_end")) %>%
    arrange(te) %>% mutate(dm = c(NA, diff(SWC5_met)))
  tibble(lag_min = L, n_pairs = nrow(j), cor_30min_changes = cor(j$dm, j$dk, use = "complete.obs"),
         share_round_equal = mean(round(j$SWC5_met) == j$k5, na.rm = TRUE),
         mean_abs_diff_pp = mean(abs(j$SWC5_met - j$k5), na.rm = TRUE))
}))
m1519 <- met_hh %>% filter(year(stamp) %in% 2015:2019) %>% arrange(stamp) %>% mutate(dm = c(NA, diff(SWC5_met)))
ev <- m1519 %>% filter(dm >= 2) %>% mutate(gap_h = as.numeric(stamp - lag(stamp), units = "hours")) %>%
  filter(is.na(gap_h) | gap_h > 6)
front_off <- vapply(seq_len(nrow(ev)), function(i) {
  t <- ev$stamp[i]; w <- ks %>% filter(ts_end >= t - hours(2), ts_end <= t + hours(2), dk >= 1)
  if (!nrow(w)) NA_real_ else as.numeric(min(w$ts_end) - t, units = "mins")
}, numeric(1))
front_tab <- as.data.frame(table(offset_min = front_off, useNA = "ifany"), responseName = "n_fronts")
write_csv(lag_tab,   file.path(OUT, "B0_time_convention_lag_tests.csv"))
write_csv(front_tab, file.path(OUT, "B0_time_convention_wetting_fronts.csv"))
lvl <- met_hh %>% inner_join(ks, by = c("stamp" = "ts_end")) %>% filter(!is.na(SWC5_met), !is.na(k5))
lvl_fit <- lm(k5 ~ SWC5_met, data = lvl)
write_csv(tibble(n_pairs = nrow(lvl), intercept = coef(lvl_fit)[[1]], slope = coef(lvl_fit)[[2]],
                 r2 = summary(lvl_fit)$r.squared, mean_KNMet_minus_met = mean(lvl$k5 - lvl$SWC5_met)),
          file.path(OUT, "B0_met_vs_KNMet_levels.csv"))

# Daily met series (interval-end stamps -> day of stamp - 1 min)
met_day <- met_hh %>% mutate(date = as_date(stamp - minutes(1))) %>%
  group_by(date) %>%
  summarise(SWC5_met = mean(SWC5_met, na.rm = TRUE), n_hh_met = sum(!is.na(sm5)), .groups = "drop") %>%
  mutate(SWC5_met = ifelse(is.nan(SWC5_met), NA, SWC5_met))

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

daily <- tibble(date = seq(as.Date("2013-01-01"), as.Date("2020-12-31"), by = "day")) %>%
  left_join(select(ys, date, SWC5_production = meanSWC5), by = "date") %>%
  left_join(raw, by = "date") %>%
  left_join(met_day, by = "date") %>%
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
SER <- c(production = "SWC5_production", rescaled = "SWC5_rescaled", met_station = "SWC5_met")
long <- daily %>% select(date, suspect, all_of(unname(SER))) %>%
  pivot_longer(all_of(unname(SER)), names_to = "series", values_to = "SWC5") %>%
  mutate(series = factor(names(SER)[match(series, SER)], levels = names(SER)))

annual <- long %>% mutate(year = year(date), month = month(date)) %>%
  group_by(series, year) %>%
  summarise(n_days = sum(!is.na(SWC5)),
            floor_p05_MayJun = quantile(SWC5[month %in% 5:6], 0.05, na.rm = TRUE),
            median_MayJun    = median(SWC5[month %in% 5:6], na.rm = TRUE),
            median_year      = median(SWC5, na.rm = TRUE),
            .groups = "drop")
write_csv(annual, file.path(OUT, "B2_annual_floors_medians.csv"))

PAIRS <- list(c("rescaled", "production"), c("production", "met_station"), c("rescaled", "met_station"))
agree <- bind_rows(lapply(PAIRS, function(pr) {
  daily %>% transmute(period = ifelse(suspect, "suspect 2017-03-01 to 2018-12-31", "rest of 2013-2020"),
                      a = .data[[SER[[pr[1]]]]], b = .data[[SER[[pr[2]]]]]) %>%
    filter(!is.na(a), !is.na(b)) %>% mutate(diff = a - b) %>%
    group_by(period) %>%
    summarise(comparison = paste(pr[1], "minus", pr[2]), n_days = n(),
              n_days_differ = sum(abs(diff) > 1e-9), mean_diff = mean(diff), sd_diff = sd(diff),
              rmsd = sqrt(mean(diff^2)), p05_diff = quantile(diff, 0.05), p95_diff = quantile(diff, 0.95),
              max_abs_diff = max(abs(diff)), r = cor(a, b), .groups = "drop") %>%
    relocate(comparison)
}))
write_csv(agree, file.path(OUT, "B2_agreement.csv"))
agree_year <- bind_rows(lapply(PAIRS[2:3], function(pr) {
  daily %>% transmute(year = year(date), a = .data[[SER[[pr[1]]]]], b = .data[[SER[[pr[2]]]]]) %>%
    filter(!is.na(a), !is.na(b)) %>% group_by(year) %>%
    summarise(comparison = paste(pr[1], "minus", pr[2]), n_days = n(), mean_diff = mean(a - b),
              r = cor(a, b), slope_tower_on_met = coef(lm(a ~ b))[[2]], .groups = "drop") %>%
    relocate(comparison)
}))
write_csv(agree_year, file.path(OUT, "B2_agreement_by_year.csv"))
diff_days_rest <- daily %>% filter(!suspect, abs(SWC5_rescaled - SWC5_production) > 1e-9) %>%
  select(date, SWC5_production, SWC5_rescaled, SWC5_delivered)
write_csv(diff_days_rest, file.path(OUT, "B2_days_differing_outside_suspect.csv"))

COLS <- c(production = "black", rescaled = "#D55E00", met_station = "#0072B2")
shade <- annotate("rect", xmin = SUSPECT[1], xmax = SUSPECT[2], ymin = -Inf, ymax = Inf, fill = "grey90")
pA <- ggplot(long, aes(date, SWC5, colour = series)) + shade +
  geom_line(linewidth = 0.3, alpha = 0.9) + scale_colour_manual(values = COLS) +
  labs(x = NULL, y = "Daily 5 cm soil moisture (%)", colour = NULL,
       title = "Daily 5 cm soil moisture, 2013-2020",
       subtitle = "Tower production (-8 pp correction), tower rescaled, and Kendall met station. Grey: 2017-03-01 to 2018-12-31.") +
  theme_pub() + theme(legend.position = "bottom")
ggsave(file.path(OUT, "B2a_daily_series.png"), pA, width = 10, height = 4.5, dpi = SAVE_DPI_DIAG, bg = "white")
dl <- daily %>% transmute(date,
  `production - met station` = SWC5_production - SWC5_met,
  `rescaled - met station`   = SWC5_rescaled - SWC5_met,
  `rescaled - production`    = SWC5_rescaled - SWC5_production) %>%
  pivot_longer(-date, names_to = "difference")
pB <- ggplot(dl, aes(date, value)) + shade +
  geom_hline(yintercept = 0, colour = "grey50") + geom_line(linewidth = 0.3) +
  facet_wrap(~ difference, ncol = 1) +
  labs(x = NULL, y = "Difference (percentage points)", title = "Daily differences between the series") + theme_pub()
ggsave(file.path(OUT, "B2b_daily_difference.png"), pB, width = 10, height = 7, dpi = SAVE_DPI_DIAG, bg = "white")
pC <- annual %>% pivot_longer(c(floor_p05_MayJun, median_MayJun), names_to = "stat") %>%
  mutate(stat = recode(stat, floor_p05_MayJun = "May-June 5th percentile (floor)",
                       median_MayJun = "May-June median")) %>%
  ggplot(aes(year, value, colour = series)) + geom_line() + geom_point() +
  facet_wrap(~ stat, scales = "free_y") + scale_colour_manual(values = COLS) +
  scale_x_continuous(breaks = YEARS) +
  labs(x = NULL, y = "5 cm soil moisture (%)", colour = NULL, title = "Dry-season floor and median by year") +
  theme_pub() + theme(legend.position = "bottom")
ggsave(file.path(OUT, "B2c_annual_floors_medians.png"), pC, width = 9, height = 4, dpi = SAVE_DPI_DIAG, bg = "white")
pD <- ggplot(daily %>% filter(!is.na(SWC5_met)), aes(SWC5_met)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey60", linetype = "dashed") +
  geom_point(aes(y = SWC5_production, colour = "production"), size = 0.4, alpha = 0.5) +
  geom_point(aes(y = SWC5_rescaled, colour = "rescaled"), size = 0.4, alpha = 0.5) +
  facet_wrap(~ ifelse(suspect, "2017-03-01 to 2018-12-31", "rest of 2013-2020")) +
  scale_colour_manual(values = COLS) +
  labs(x = "Met station 5 cm (%)", y = "Tower 5 cm (%)", colour = NULL,
       title = "Daily tower series against the met station") + theme_pub() + theme(legend.position = "bottom")
ggsave(file.path(OUT, "B2d_tower_vs_met_scatter.png"), pD, width = 9, height = 4.5, dpi = SAVE_DPI_DIAG, bg = "white")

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

data_for <- function(col) base %>% left_join(select(daily, date, SWC = all_of(col)), by = "date") %>%
  mutate(SWC = SWC / 100) %>%
  filter(is.finite(meanRECO), is.finite(GPP), is.finite(T), is.finite(SWC), !is.na(pulse))
own <- lapply(SER, data_for)
common_dates <- Reduce(intersect, lapply(own, function(d) as.character(d$date)))
day_sets <- tibble(series = names(SER), own_days = sapply(own, nrow), common_days = length(common_dates))
write_csv(day_sets, file.path(OUT, "B3_day_counts.csv"))

metrics <- list(); params <- list(); folds <- list()
for (sn in names(SER)) for (ds in c("own days", "common days")) {
  d <- if (ds == "own days") own[[sn]] else filter(own[[sn]], as.character(date) %in% common_dates)
  for (st in c("Mean", "P-NP", "SWC threshold")) {
    message(format(Sys.time(), "%H:%M:%S"), "  ", sn, " | ", ds, " | ", st)
    full <- fit_structure(d, st); p <- full$predict(d)
    oof <- rep(NA_real_, nrow(d)); fl <- list()
    for (yr in sort(unique(d$year))) {
      te <- d$year == yr; fs <- fit_structure(d[!te, ], st)
      oof[te] <- fs$predict(d[te, ])
      fl[[length(fl) + 1]] <- tibble(series = sn, days = ds, model = st, year = yr, cutoff = fs$cutoff,
                                     test_rmse = rmse(d$meanRECO[te], oof[te]), n_test = sum(te))
    }
    fl <- bind_rows(fl); folds[[length(folds) + 1]] <- fl
    rss <- sum((d$meanRECO - p)^2)
    pr <- bind_rows(lapply(names(full$comps), function(cn)
      fit_params_row(full$comps[[cn]], cn, RECO_LOWER, RECO_UPPER))) %>%
      mutate(series = sn, days = ds, structure = st, .before = 1)
    params[[length(params) + 1]] <- pr
    metrics[[length(metrics) + 1]] <- tibble(
      series = sn, days = ds, model = st, N = nrow(d), k = full$k, cutoff = full$cutoff,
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
options(width = 220); print(day_sets); print(metrics %>% select(-CV_note, -fold_cutoffs), width = 220)

# --- .meta.json beside each committed output --------------------------------------------
commit <- system("git rev-parse --short HEAD", intern = TRUE)
for (f in setdiff(list.files(OUT, full.names = TRUE, pattern = "\\.(csv|png)$"),
                  file.path(OUT, "B1_daily_series_2013_2020.csv"))) {
  jsonlite::write_json(list(
    file = f, run_time = format(file.mtime(f), "%Y-%m-%dT%H:%M:%S%z"), commit = commit,
    script = "side_projects/swc5_treatments/01_swc5_treatments.R",
    inputs = c("out/derived/years_sum1_DM.csv (Part A production run)", tower_files,
               paste(MET_FILE, "(gitignored; from origin/data-transfer, not committed)"),
               paste(SWRC_DIR, "ks15-ks19 (gitignored)")),
    notes = "Exploratory, Part B (series 1-3)."),
    paste0(f, ".meta.json"), auto_unbox = TRUE, pretty = TRUE)
}
message("done")
