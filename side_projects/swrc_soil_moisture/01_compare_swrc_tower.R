# 01_compare_swrc_tower.R ---------------------------------------------------
# Side project: independent check of the suspected tower SWC5 offset
# (about 2017-03-01 to 2019-03-31) against USDA-ARS SWRC soil moisture at Kendall.
#
# Reads only. Writes only to side_projects/swrc_soil_moisture/results/.
# Run from the project root:  Rscript side_projects/swrc_soil_moisture/01_compare_swrc_tower.R
#
# Inputs
#   SWRC (downloaded from https://www.tucson.ars.ag.gov/metDAP/, not committed):
#     side_projects/swrc_soil_moisture/data/external/swrc/ks15..ks19.out
#       Kendall met station (site 3002): SM5, SM15 (% VWC), 30-min, end of interval.
#     side_projects/swrc_soil_moisture/data/external/swrc/rg82vt{YY,YY15,YY30}.out
#       Rain gauge 82 (Hydraprobe): SM at 5, 15, 30 cm (% VWC), 30-min.
#       2015-2017 files: whitespace; 2018: comma; both columns site year doy hr mn SM ST.
#       2019 files: comma, columns doy hr mn SM ST (no site or year).
#     Missing value code: 6999 (also -6999).
#   Tower (project raw data, read-only): the three AmeriFlux HH files read by
#     R/01_read_eddy.R plus the 2019-2020 file's SWC_2_* columns.

suppressPackageStartupMessages({
  library(dplyr); library(readr); library(tidyr); library(lubridate); library(ggplot2)
})
source("R/000_figure_style.R")

SP   <- "side_projects/swrc_soil_moisture"
DSW  <- file.path(SP, "data/external/swrc")
OUT  <- file.path(SP, "results")
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

SUSPECT  <- as_date(c("2017-03-01", "2019-03-31"))
BREAKS   <- as_date(c("2017-03-01", "2019-04-01"))   # dates set in the prompt
BREAK_X  <- as_date("2019-01-01")                     # added: where the exact offset ends (see segments)
YEARS    <- 2016:2020
MIN_HH   <- 36          # a daily mean needs >= 36 of 48 half-hours (75%)
MISSING  <- 6999

# --- SWRC readers ----------------------------------------------------------------
na_code <- function(x) ifelse(abs(x) >= MISSING, NA_real_, x)

swrc_ts <- function(year, doy, hr, mn) {
  # SWRC stamps are the END of the 30-min interval (hour 24 appears).
  make_datetime(year, 1, 1) + days(doy - 1) + hours(hr) + minutes(mn)
}

read_ks <- function(yy) {
  x <- read.table(file.path(DSW, sprintf("ks%02d.out", yy)), header = FALSE)
  names(x) <- c("site","year","doy","hr","mn","SHF","SM5","SM15","ST1","ST2","ST6","STsur")
  x %>% transmute(ts_end = swrc_ts(year, doy, hr, mn),
                  KNMet_5 = na_code(SM5), KNMet_15 = na_code(SM15))
}

read_rg82 <- function(yy, depth) {
  suf <- if (depth == 5) "" else as.character(depth)
  f <- list.files(DSW, pattern = sprintf("^rg82vt%02d%s\\.(out|OUT)$", yy, suf), full.names = TRUE)
  stopifnot(length(f) == 1)
  lines <- readLines(f, warn = FALSE)
  lines <- lines[grepl("^[[:space:]]*[0-9]", lines)]   # drop a trailing end-of-file marker line
  x <- read.table(text = lines, header = FALSE, sep = if (grepl(",", lines[1])) "," else "")
  if (ncol(x) == 5) {                       # 2019: doy hr mn SM ST
    names(x) <- c("doy","hr","mn","SM","ST")
    x$year <- 2000 + yy
  } else {                                  # 2015-2018: site year doy hr mn SM ST
    names(x) <- c("site","year","doy","hr","mn","SM","ST")
  }
  x %>% transmute(ts_end = swrc_ts(year, doy, hr, mn), value = na_code(SM),
                  series = paste0("RG82_", depth))
}

ks <- bind_rows(lapply(15:19, read_ks)) %>%
  pivot_longer(-ts_end, names_to = "series", values_to = "value")
rg <- bind_rows(lapply(15:19, function(y) bind_rows(lapply(c(5, 15, 30), function(d) read_rg82(y, d)))))

swrc_hh <- bind_rows(ks, rg) %>%
  group_by(series, ts_end) %>%                 # files repeat some stamps: average them
  summarise(value = mean(value, na.rm = TRUE), n_dup = n(), .groups = "drop") %>%
  mutate(value = ifelse(is.nan(value), NA, value))

dup_report <- swrc_hh %>% group_by(series) %>%
  summarise(n_hh = n(), n_dup_stamps = sum(n_dup > 1), n_missing = sum(is.na(value)),
            first = min(ts_end), last = max(ts_end), .groups = "drop")

swrc_day <- swrc_hh %>%
  mutate(date = as_date(ts_end - minutes(1))) %>%    # end-of-interval -> day it belongs to
  group_by(series, date) %>%
  summarise(n_hh = sum(!is.na(value)), value = mean(value, na.rm = TRUE), .groups = "drop") %>%
  mutate(value = ifelse(n_hh >= MIN_HH, value, NA_real_))

# --- Tower -----------------------------------------------------------------------
tower_files <- c(
  "data/AddedPartionedCflux_US-Wkg_HH_201212312330_201812312330.csv",
  "data/Wkg_Ameriflux_2017-2020 with added partitioning/GapfilledPartitionedFluxes_US-Wkg_HH_201812312330_201912312330.csv",
  "data/Wkg_Ameriflux_2017-2020 with added partitioning/GapfilledPartitionedFluxes_US-Wkg_HH_201912312330_202012302330.csv")
tw_hh <- bind_rows(lapply(tower_files, read_csv, na = c("-9999", "NaN"),
                          show_col_types = FALSE, col_types = cols(.default = "c"))) %>%
  transmute(date = as_date(ymd_hm(TIMESTAMP_START)),          # as in R/01_read_eddy.R
            Tower_5 = SWC_1_1_1, Tower_15 = SWC_1_2_1, Tower_30 = SWC_1_3_1,
            across(starts_with("SWC_2_"))) %>%
  mutate(across(-date, as.numeric))

tw_day <- tw_hh %>%
  pivot_longer(-date, names_to = "series", values_to = "value") %>%
  group_by(series, date) %>%
  summarise(n_hh = sum(!is.na(value)), value = mean(value, na.rm = TRUE), .groups = "drop") %>%
  mutate(value = ifelse(n_hh >= MIN_HH, value, NA_real_))

# --- Align -----------------------------------------------------------------------
daily <- bind_rows(swrc_day, tw_day) %>%
  filter(year(date) %in% YEARS) %>%
  select(date, series, value) %>%
  pivot_wider(names_from = series, values_from = value) %>%
  arrange(date) %>%
  mutate(suspect = date >= SUSPECT[1] & date <= SUSPECT[2])
write_csv(daily, file.path(OUT, "daily_aligned_2016_2020.csv"))

# Pairs: tower depth vs each SWRC series at the same nominal depth.
PAIRS <- tribble(
  ~depth, ~tower,     ~ref,
  5,      "Tower_5",  "KNMet_5",
  5,      "Tower_5",  "RG82_5",
  15,     "Tower_15", "KNMet_15",
  15,     "Tower_15", "RG82_15",
  30,     "Tower_30", "RG82_30")

long_pairs <- bind_rows(lapply(seq_len(nrow(PAIRS)), function(i) {
  p <- PAIRS[i, ]
  tibble(date = daily$date, suspect = daily$suspect, depth = p$depth,
         tower_series = p$tower, ref = p$ref,
         tower = daily[[p$tower]], swrc = daily[[p$ref]])
})) %>% mutate(diff = tower - swrc,
               pair = factor(paste0(depth, " cm: ", tower_series, " - ", ref),
                             levels = unique(paste0(PAIRS$depth, " cm: ", PAIRS$tower, " - ", PAIRS$ref))))

# --- Step check ----------------------------------------------------------------
# (1) Dry-season floor (5th percentile of May-June daily means) and annual median, by year.
series_all <- c("Tower_5", "KNMet_5", "RG82_5", "Tower_15", "KNMet_15", "RG82_15", "Tower_30", "RG82_30",
                grep("^SWC_2_", names(daily), value = TRUE))
by_year <- daily %>%
  pivot_longer(any_of(series_all), names_to = "series", values_to = "value") %>%
  group_by(series, year = year(date)) %>%
  summarise(n_days = sum(!is.na(value)),
            mayjun_n = sum(!is.na(value[month(date) %in% 5:6])),
            mayjun_p05 = if (mayjun_n >= 30) quantile(value[month(date) %in% 5:6], 0.05, na.rm = TRUE) else NA_real_,
            median = if (n_days >= 180) median(value, na.rm = TRUE) else NA_real_,
            .groups = "drop")
write_csv(by_year, file.path(OUT, "step_by_year.csv"))

# Tower minus SWRC, by year (floor and median differences, and mean daily difference).
by_year_diff <- long_pairs %>%
  group_by(pair, year = year(date)) %>%
  summarise(n_both = sum(!is.na(diff)),
            mean_diff = if (n_both >= 180) mean(diff, na.rm = TRUE) else NA_real_,
            mayjun_n = sum(!is.na(diff[month(date) %in% 5:6])),
            floor_tower = if (mayjun_n >= 30) quantile(tower[month(date) %in% 5:6 & !is.na(diff)], 0.05) else NA_real_,
            floor_swrc  = if (mayjun_n >= 30) quantile(swrc[month(date) %in% 5:6 & !is.na(diff)], 0.05) else NA_real_,
            floor_diff = floor_tower - floor_swrc,
            .groups = "drop")
write_csv(by_year_diff, file.path(OUT, "step_by_year_diff.csv"))

# (2) Mean tower - SWRC difference, 90 days before vs after each break date.
swrc_internal <- tibble(date = daily$date, suspect = daily$suspect) %>%
  bind_cols(daily %>% transmute(d5 = RG82_5 - KNMet_5, d15 = RG82_15 - KNMet_15))
win_pairs <- bind_rows(
  long_pairs %>% select(date, pair, diff),
  swrc_internal %>% transmute(date, pair = "5 cm: RG82_5 - KNMet_5 (SWRC vs SWRC)", diff = d5),
  swrc_internal %>% transmute(date, pair = "15 cm: RG82_15 - KNMet_15 (SWRC vs SWRC)", diff = d15))
win <- bind_rows(lapply(sort(c(BREAKS, BREAK_X)), function(b) {
  win_pairs %>%
    mutate(window = case_when(date >= b - 90 & date < b ~ "before",
                              date >= b & date < b + 90 ~ "after")) %>%
    filter(!is.na(window)) %>%
    group_by(pair, window) %>%
    summarise(n = sum(!is.na(diff)), mean_diff = mean(diff, na.rm = TRUE),
              sd_diff = sd(diff, na.rm = TRUE), .groups = "drop") %>%
    mutate(break_date = b)
})) %>%
  pivot_wider(names_from = window, values_from = c(n, mean_diff, sd_diff)) %>%
  mutate(change = mean_diff_after - mean_diff_before) %>%
  select(break_date, pair, n_before, mean_diff_before, n_after, mean_diff_after, change,
         sd_diff_before, sd_diff_after)
write_csv(win, file.path(OUT, "step_windows_90d.csv"))

# Tower-to-tower: SWC_1_1_1 minus each SWC_2_* (overlap period only).
sw2 <- grep("^SWC_2_", names(daily), value = TRUE)
tower2 <- bind_rows(lapply(sw2, function(v) {
  daily %>% transmute(date, v = v, diff = Tower_5 - .data[[v]]) %>% filter(!is.na(diff))
})) %>%
  group_by(v, period = ifelse(date <= SUSPECT[2], "2018-12-31 to 2019-03-31", "2019-04-01 to 2020-12-31")) %>%
  summarise(n = n(), mean_diff_Tower5_minus = mean(diff), .groups = "drop")
write_csv(tower2, file.path(OUT, "tower_SWC1_minus_SWC2.csv"))
write_csv(dup_report, file.path(OUT, "swrc_file_report.csv"))

# Exact-offset segments: tower minus RG82 at half-hour resolution (rounded to 0.01).
# Runs of one constant offset lasting >= 1 day (48 half-hours) are listed.
tw_hh_end <- bind_rows(lapply(tower_files, read_csv, na = c("-9999", "NaN"),
                              show_col_types = FALSE, col_types = cols(.default = "c"))) %>%
  transmute(ts_end = ymd_hm(TIMESTAMP_END), Tower_5 = as.numeric(SWC_1_1_1),
            Tower_15 = as.numeric(SWC_1_2_1), Tower_30 = as.numeric(SWC_1_3_1)) %>%
  distinct(ts_end, .keep_all = TRUE)
rg_wide <- swrc_hh %>% filter(grepl("^RG82", series)) %>% select(series, ts_end, value) %>%
  pivot_wider(names_from = series, values_from = value)
hh_j <- inner_join(tw_hh_end, rg_wide, by = "ts_end") %>% arrange(ts_end) %>%
  filter(year(ts_end) %in% YEARS)
segments <- bind_rows(lapply(c(5, 15, 30), function(d) {
  x <- hh_j %>% transmute(ts_end, diff = round(.data[[paste0("Tower_", d)]] - .data[[paste0("RG82_", d)]], 2)) %>%
    filter(!is.na(diff))
  r <- rle(x$diff); e <- cumsum(r$lengths); b <- e - r$lengths + 1
  tibble(depth_cm = d, offset = r$values, n_hh = r$lengths, from = x$ts_end[b], to = x$ts_end[e]) %>%
    filter(n_hh >= 48) %>%
    mutate(share_of_pairs = n_hh / nrow(x))
}))
coverage_hh <- hh_j %>%
  mutate(period = case_when(ts_end < ymd("2017-01-16") ~ "2016-01-01 to 2017-01-15",
                            ts_end < ymd("2018-08-07") ~ "2017-01-16 to 2018-08-06",
                            year(ts_end) == 2018     ~ "2018-08-07 to 2018-12-31",
                            TRUE                     ~ "2019")) %>%
  group_by(period) %>%
  summarise(across(c(Tower_5, RG82_5, Tower_15, RG82_15, Tower_30, RG82_30), ~ sum(!is.na(.x)), .names = "n_{.col}"),
            med_diff_5  = median(round(Tower_5 - RG82_5, 2), na.rm = TRUE),
            med_diff_15 = median(round(Tower_15 - RG82_15, 2), na.rm = TRUE),
            med_diff_30 = median(round(Tower_30 - RG82_30, 2), na.rm = TRUE),
            .groups = "drop")
write_csv(segments, file.path(OUT, "tower_minus_RG82_segments.csv"))
write_csv(coverage_hh, file.path(OUT, "tower_vs_RG82_by_period.csv"))

# Same-sensor check: are the tower and KNMet series the same instrument?
same <- daily %>% summarise(
  frac_equal_5 = mean(abs(Tower_5 - KNMet_5) < 1e-6, na.rm = TRUE),
  r_5  = cor(Tower_5, KNMet_5, use = "complete.obs"),
  frac_equal_15 = mean(abs(Tower_15 - KNMet_15) < 1e-6, na.rm = TRUE),
  r_15 = cor(Tower_15, KNMet_15, use = "complete.obs"))
write_csv(same, file.path(OUT, "same_sensor_check.csv"))

# --- Plots ---------------------------------------------------------------------
shade <- annotate("rect", xmin = SUSPECT[1], xmax = SUSPECT[2], ymin = -Inf, ymax = Inf,
                  fill = "grey85", alpha = 0.6)
COLS <- c(Tower = "black", KNMet = "#d7301f", RG82 = "#2b8cbe", SWC_2 = "#31a354")

ts_long <- daily %>%
  pivot_longer(any_of(c("Tower_5", "KNMet_5", "RG82_5", "Tower_15", "KNMet_15", "RG82_15",
                        "Tower_30", "RG82_30", "SWC_2_1_A", "SWC_2_2_A")),
               names_to = "series", values_to = "value") %>%
  mutate(source = sub("_.*", "", series),
         source = ifelse(source == "SWC", "SWC_2", source),
         depth = case_when(grepl("_5$", series) ~ "5 cm",
                           grepl("_15$", series) ~ "15 cm",
                           grepl("_30$", series) ~ "30 cm",
                           series == "SWC_2_1_A" ~ "5 cm",
                           series == "SWC_2_2_A" ~ "15 cm"),
         depth = factor(depth, levels = c("5 cm", "15 cm", "30 cm")),
         source = factor(source, levels = names(COLS),
                         labels = c("Tower SWC_1_x_1", "SWRC Kendall met (ThetaProbe)",
                                    "SWRC rain gauge 82 (Hydraprobe)",
                                    "Tower SWC_2_1_A / SWC_2_2_A (depth undocumented; placed by index)")))
names(COLS) <- levels(ts_long$source)

p_a <- ggplot(ts_long, aes(date, value, colour = source)) + shade +
  geom_line(linewidth = 0.3, na.rm = TRUE) +
  facet_wrap(~depth, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = COLS, name = NULL) +
  labs(x = NULL, y = "Soil water content (% VWC)",
       title = "(a) Daily soil moisture, tower vs SWRC, 2016-2020 (grey: suspect period)") +
  theme_pub() + theme(legend.position = "top", legend.direction = "vertical")
ggsave(file.path(OUT, "fig_a_timeseries.png"), p_a, width = 9, height = 8, dpi = SAVE_DPI_DIAG, bg = "white")

# Centred 30-day running median that tolerates gaps (dates are consecutive days).
roll_med <- function(x, k = 30) {
  h <- k %/% 2
  vapply(seq_along(x), function(i) {
    w <- x[max(1, i - h):min(length(x), i + h)]
    if (sum(!is.na(w)) >= k / 2) median(w, na.rm = TRUE) else NA_real_
  }, numeric(1))
}
long_pairs <- long_pairs %>% group_by(pair) %>% arrange(date, .by_group = TRUE) %>%
  mutate(roll = roll_med(diff)) %>% ungroup()

p_b <- ggplot(long_pairs, aes(date, diff)) + shade +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_point(size = 0.3, alpha = 0.3, na.rm = TRUE) +
  geom_line(aes(y = roll), colour = "#d7301f", linewidth = 0.5, na.rm = TRUE) +
  geom_vline(xintercept = c(BREAKS, BREAK_X), linetype = "dashed", linewidth = 0.3) +
  facet_wrap(~pair, ncol = 1, scales = "free_y") +
  labs(x = NULL, y = "Tower minus SWRC (% VWC)",
       title = "(b) Daily difference, tower minus SWRC",
       subtitle = "Red: centred 30-day running median. Dashed: 2017-03-01, 2019-01-01, 2019-04-01. Grey: suspect period.") +
  theme_pub()
ggsave(file.path(OUT, "fig_b_difference.png"), p_b, width = 9, height = 10, dpi = SAVE_DPI_DIAG, bg = "white")

PERIOD_COLS <- c("Outside suspect period" = "grey60", "Inside suspect period (2017-03 to 2019-03)" = "#d7301f")
p_c <- long_pairs %>%
  filter(!is.na(diff)) %>%
  mutate(period = factor(ifelse(suspect, names(PERIOD_COLS)[2], names(PERIOD_COLS)[1]),
                         levels = names(PERIOD_COLS))) %>%
  ggplot(aes(swrc, tower, colour = period)) +
  geom_abline(slope = 1, intercept = 0, linewidth = 0.3) +
  geom_point(size = 0.5, alpha = 0.5) +
  facet_wrap(~pair, ncol = 3) +
  coord_equal() +
  scale_colour_manual(values = PERIOD_COLS, name = NULL) +
  guides(colour = guide_legend(override.aes = list(size = 2, alpha = 1))) +
  labs(x = "SWRC daily mean (% VWC)", y = "Tower daily mean (% VWC)",
       title = "(c) Tower vs SWRC daily means, 2016-2019 (line: 1:1)") +
  theme_pub() + theme(legend.position = "top")
ggsave(file.path(OUT, "fig_c_scatter.png"), p_c, width = 9, height = 7, dpi = SAVE_DPI_DIAG, bg = "white")

# --- Console summary -----------------------------------------------------------
cat("\nSWRC files:\n"); print(as.data.frame(dup_report))
cat("\nSame-sensor check:\n"); print(as.data.frame(same))
cat("\n90-day windows:\n"); print(as.data.frame(win), digits = 3)
cat("\nBy-year differences:\n"); print(as.data.frame(by_year_diff), digits = 3)
cat("\nTower minus RG82 exact-offset segments:\n"); print(as.data.frame(segments))
cat("\nTower vs RG82 by period:\n"); print(as.data.frame(coverage_hh))
cat("\nTower SWC_1_1_1 minus SWC_2_*:\n"); print(as.data.frame(tower2), digits = 3)
