# 32_data_checks_swc_outliers.R -------------------------------------------------
# DATA CHECKS (diagnostic; not called by run_all.R; changes no data or model).
#
# C1. Flat SWC5 runs ("stripes" in Fig 5): runs of >= 5 consecutive days whose
#     daily mean SWC5 changes by < 0.1 percentage points day to day. For each run:
#     dates, length, mean SWC5, ST5 range, rain, and from the raw half-hourly
#     AmeriFlux files: within-day (diurnal) variance, distinct and repeated
#     identical values, missing values, reporting resolution, and (2019-2020)
#     the second SWC profile SWC_2_1_A. The raw files carry no QC or gap-fill
#     flags for SWC or TS (only PPFD_IN_F), so none can be reported.
#     A rule-based verdict with its reason is given for each run.
#     Also: the dry-season SWC5 floor by year and month, compared with the
#     independent chamber SWC probes, to test for a sensor offset.
# C2. Rsoil outlier days: daily mean Rsoil > 5 umol m-2 s-1, with per-port values,
#     drivers, rain and pulse status. Flagged only; nothing is removed.
#
# Inputs:  data/ raw AmeriFlux HH files (as in 01_read_eddy.R)
#          out/derived/years_sum1_DM.csv, All_summary_chamber.csv, Chamber_data_clean.csv
# Outputs: review/MoistureFunction/06_swc_flat_runs.png, 06_swc_flat_runs.csv,
#          06_swc_flat_run_days.csv (one row per flat-run day; used by Fig 5),
#          07_rsoil_outliers.md, 07_rsoil_outliers.csv
# -----------------------------------------------------------------------------

setup_path <- if (file.exists("R/00_setup.R")) "R/00_setup.R" else "00_setup.R"
source(setup_path)
OUT <- "review/MoistureFunction"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

# ---- C1: flat SWC5 runs --------------------------------------------------------
FLAT_PP  <- 0.1   # percentage points per day
MIN_DAYS <- 5

ys <- read_csv("out/derived/years_sum1_DM.csv", show_col_types = FALSE) %>%
  mutate(date = as.Date(date)) %>% filter(year(date) >= 2013) %>% arrange(date)

# a day is "flat" relative to the previous calendar day; runs need consecutive dates
d <- ys %>%
  mutate(dSWC = meanSWC5 - lag(meanSWC5),
         consecutive = as.numeric(date - lag(date)) == 1,
         flat_step = consecutive & is.finite(dSWC) & abs(dSWC) < FLAT_PP)
# run id: a run starts on the day before the first flat step
r <- rle(d$flat_step %in% TRUE)
ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
runs <- tibble(i0 = starts[r$values] - 1, i1 = ends[r$values]) %>%   # include the anchor day
  filter(i0 >= 1) %>% mutate(n_days = i1 - i0 + 1) %>% filter(n_days >= MIN_DAYS)

# raw half-hourly SWC/TS
f <- c("data/AddedPartionedCflux_US-Wkg_HH_201212312330_201812312330.csv",
       "data/Wkg_Ameriflux_2017-2020 with added partitioning/GapfilledPartitionedFluxes_US-Wkg_HH_201812312330_201912312330.csv",
       "data/Wkg_Ameriflux_2017-2020 with added partitioning/GapfilledPartitionedFluxes_US-Wkg_HH_201912312330_202012302330.csv")
hh <- bind_rows(lapply(f, function(p) {
  x <- read_csv(p, na = c("NaN", "-9999"), show_col_types = FALSE)
  keep <- intersect(names(x), c("TIMESTAMP_START", "SWC_1_1_1", "SWC_1_2_1", "SWC_1_3_1", "TS_1_1_1", "P", "SWC_2_1_A"))
  x[, keep]
})) %>%
  mutate(ts = ymd_hm(as.character(TIMESTAMP_START)), date = as_date(ts)) %>%
  rename(SWC5 = SWC_1_1_1, SWC15 = SWC_1_2_1, SWC30 = SWC_1_3_1, ST5 = TS_1_1_1)
flag_cols <- grep("_QC$|_F$|FLAG", names(read_csv(f[2], n_max = 1, show_col_types = FALSE)), value = TRUE)

longest_identical <- function(v) { v <- v[!is.na(v)]; if (!length(v)) return(NA_integer_); max(rle(v)$lengths) }

run_tbl <- bind_rows(lapply(seq_len(nrow(runs)), function(k) {
  dd <- d[runs$i0[k]:runs$i1[k], ]
  h  <- filter(hh, date >= min(dd$date), date <= max(dd$date))
  dv <- h %>% group_by(date) %>% summarise(v = var(SWC5, na.rm = TRUE), .groups = "drop")
  res <- if (all(is.na(h$SWC5))) NA_real_ else {
    v <- h$SWC5[!is.na(h$SWC5)]
    if (all(abs(v - round(v)) < 1e-9)) 1 else if (all(abs(v * 10 - round(v * 10)) < 1e-6)) 0.1 else 0.01 }
  s2 <- if ("SWC_2_1_A" %in% names(h) && any(is.finite(h$SWC_2_1_A))) h$SWC_2_1_A else NA_real_
  tibble(
    start = min(dd$date), end = max(dd$date), n_days = nrow(dd),
    season = case_when(yday(min(dd$date)) >= 182 & yday(min(dd$date)) <= 304 ~ "Summer",
                       yday(min(dd$date)) >= 60  & yday(min(dd$date)) <= 181 ~ "Spring", TRUE ~ "Winter"),
    mean_SWC5 = mean(dd$meanSWC5), range_SWC5_daily = diff(range(dd$meanSWC5)),
    ST5_daily_min = min(dd$meanST5), ST5_daily_max = max(dd$meanST5),
    ST5_hh_min = min(h$ST5, na.rm = TRUE), ST5_hh_max = max(h$ST5, na.rm = TRUE),
    rain_total_mm = sum(dd$sum_R, na.rm = TRUE), rain_max_day_mm = max(dd$sum_R, na.rm = TRUE),
    pulse_days = sum(dd$max_pulse_duration > 0, na.rm = TRUE),
    dSWC15 = diff(range(dd$meanSWC15, na.rm = TRUE)), dSWC30 = diff(range(dd$meanSWC30, na.rm = TRUE)),
    hh_n = nrow(h), hh_missing_SWC5 = sum(is.na(h$SWC5)),
    hh_resolution_pp = res,
    hh_share_whole_percent = { v <- h$SWC5[!is.na(h$SWC5)]; if (length(v)) mean(abs(v - round(v)) < 1e-9) else NA_real_ },
    hh_distinct_SWC5 = n_distinct(h$SWC5[!is.na(h$SWC5)]),
    hh_share_modal_value = { v <- h$SWC5[!is.na(h$SWC5)]; if (length(v)) max(table(v)) / length(v) else NA_real_ },
    hh_longest_identical_run = longest_identical(h$SWC5),
    diurnal_var_mean = mean(dv$v, na.rm = TRUE),
    days_zero_diurnal_var = sum(dv$v == 0, na.rm = TRUE),
    SWC2_1_A_distinct = if (all(is.na(s2))) NA_integer_ else n_distinct(s2[is.finite(s2)]),
    SWC2_1_A_range = if (all(is.na(s2))) NA_real_ else diff(range(s2, na.rm = TRUE))
  )
}))

# Suspected SWC5 offset period (from the dry-floor comparison below): the tower
# SWC5 dry-season floor sits near 9-10 % from about March 2017 to March 2019,
# against about 4-5 % in other years and 4-6 % on the independent chamber probes.
OFFSET_START <- as.Date("2017-03-01"); OFFSET_END <- as.Date("2019-03-31")

# Rule-based verdict (order matters)
run_tbl <- run_tbl %>% mutate(
  quantised = hh_share_whole_percent >= 0.5,
  in_offset = start >= OFFSET_START & start <= OFFSET_END,
  verdict = case_when(
    rain_max_day_mm > 5                ~ "suspect: rain > 5 mm with no SWC5 response",
    hh_longest_identical_run >= 96     ~ "suspect stuck sensor",
    in_offset                          ~ "stable value inside suspected SWC5 offset period",
    mean_SWC5 <= 6                     ~ "real dry floor",
    TRUE                               ~ "real stable value"),
  verdict = ifelse(quantised & !grepl("^suspect: rain", verdict), paste0(verdict, " (quantised at 1 pp)"), verdict),
  reason = case_when(
    rain_max_day_mm > 5 ~ sprintf("%.1f mm rain day with SWC5 change < 0.1 pp", rain_max_day_mm),
    hh_longest_identical_run >= 96 ~ sprintf("%d consecutive identical half-hourly values (%.1f days); %d of %d days with zero diurnal variance",
                                             hh_longest_identical_run, hh_longest_identical_run / 48, days_zero_diurnal_var, n_days),
    in_offset ~ sprintf("SWC5 %.1f %% at ST5 %.0f-%.0f °C with %.1f mm rain: a dry-period value, but ~5 pp above the dry floor of other years and of the chamber probes",
                        mean_SWC5, ST5_daily_min, ST5_daily_max, rain_total_mm),
    TRUE ~ sprintf("SWC5 %.1f %%, ST5 %.0f-%.0f °C, rain %.1f mm; diurnal variation present (mean var %.3g)",
                   mean_SWC5, ST5_daily_min, ST5_daily_max, rain_total_mm, diurnal_var_mean)),
  reason = ifelse(quantised, paste0(reason, sprintf("; %.0f%% of HH values are whole percent, so day-to-day changes below 1 pp mostly cannot register", 100 * hh_share_whole_percent)), reason)
)
write_csv(run_tbl, file.path(OUT, "06_swc_flat_runs.csv"))

flat_days <- bind_rows(lapply(seq_len(nrow(run_tbl)), function(k)
  tibble(date = seq(run_tbl$start[k], run_tbl$end[k], by = "day"), run_start = run_tbl$start[k],
         verdict = run_tbl$verdict[k])))
write_csv(flat_days, file.path(OUT, "06_swc_flat_run_days.csv"))

# Plot: SWC5/15/30 daily, flat runs shaded, one panel per year
pl <- ys %>% select(date, SWC5 = meanSWC5, SWC15 = meanSWC15, SWC30 = meanSWC30) %>%
  pivot_longer(-date, names_to = "depth", values_to = "SWC") %>%
  mutate(year = year(date), depth = factor(depth, c("SWC5", "SWC15", "SWC30")))
shade <- run_tbl %>% mutate(year = year(start)) %>%
  mutate(kind = case_when(grepl("^suspect", verdict) ~ "suspect stuck sensor",
                          in_offset ~ "inside suspected offset period",
                          TRUE ~ "real dry floor / stable value"))
chm <- read_csv("out/derived/All_summary_chamber.csv", show_col_types = FALSE) %>%
  transmute(date = as.Date(date), depth = "Chamber SWC", SWC = 100 * meanSWC, year = year(date))
pl <- bind_rows(pl, chm) %>% mutate(depth = factor(depth, c("SWC5", "SWC15", "SWC30", "Chamber SWC")))
offset_bar <- tibble(year = 2017:2019) %>%
  mutate(xmin = pmax(OFFSET_START, as.Date(paste0(year, "-01-01"))),
         xmax = pmin(OFFSET_END,   as.Date(paste0(year, "-12-31"))))
p <- ggplot(pl) +
  geom_rect(data = shade, aes(xmin = start, xmax = end + 1, ymin = -Inf, ymax = Inf, fill = kind),
            alpha = 0.35, inherit.aes = FALSE) +
  geom_line(aes(date, SWC, colour = depth), linewidth = 0.35) +
  facet_wrap(~ year, ncol = 2, scales = "free_x") +
  geom_rect(data = offset_bar, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = 1.5), fill = "#CC79A7",
            alpha = 0.8, inherit.aes = FALSE) +
  scale_colour_manual(values = c(SWC5 = "black", SWC15 = "#0072B2", SWC30 = "#E69F00", "Chamber SWC" = "#009E73")) +
  scale_fill_manual(values = c("real dry floor / stable value" = "grey60", "inside suspected offset period" = "#CC79A7",
                               "suspect stuck sensor" = "#D55E00")) +
  scale_x_date(date_labels = "%b") +
  labs(x = NULL, y = "Daily mean SWC (%)", colour = NULL, fill = "Flat SWC5 run",
       title = sprintf("Flat SWC5 runs: >= %d days with daily change < %.1f pp (n = %d runs)", MIN_DAYS, FLAT_PP, nrow(run_tbl)),
       subtitle = "Solid pink bar along the bottom: suspected SWC5 offset period (Mar 2017 - Mar 2019)") +
  theme_bw(base_size = 10) + theme(panel.grid = element_blank(), legend.position = "bottom")
ggsave(file.path(OUT, "06_swc_flat_runs.png"), p, width = 10, height = 11, dpi = 150, bg = "white")

# resolution by year (context for the verdicts)
res_by_year <- hh %>% filter(!is.na(SWC5), year(date) >= 2013) %>% group_by(year = year(date)) %>%
  summarise(share_whole_percent = mean(abs(SWC5 - round(SWC5)) < 1e-9),
            distinct_values = n_distinct(SWC5), .groups = "drop")
write_csv(res_by_year, file.path(OUT, "06_swc5_resolution_by_year.csv"))

# Dry-season floor and tower-minus-chamber offset
chd <- read_csv("out/derived/All_summary_chamber.csv", show_col_types = FALSE) %>% transmute(date = as.Date(date), chSWC = 100 * meanSWC)
floor_year <- ys %>% left_join(chd, by = "date") %>% filter(month(date) %in% 5:6) %>%
  group_by(year = year(date)) %>%
  summarise(SWC5_p10 = quantile(meanSWC5, 0.1, na.rm = TRUE), SWC5_median = median(meanSWC5, na.rm = TRUE),
            SWC15_median = median(meanSWC15, na.rm = TRUE), SWC30_median = median(meanSWC30, na.rm = TRUE),
            chamber_SWC_median = median(chSWC, na.rm = TRUE), rain_mm = sum(sum_R, na.rm = TRUE), .groups = "drop")
offset_year <- ys %>% inner_join(chd, by = "date") %>% filter(is.finite(chSWC), is.finite(meanSWC5)) %>%
  group_by(year = year(date)) %>%
  summarise(n_days = n(), median_tower_minus_chamber_pp = median(meanSWC5 - chSWC), r = cor(meanSWC5, chSWC), .groups = "drop")
floor_month <- ys %>% left_join(chd, by = "date") %>% filter(date >= as.Date("2016-06-01"), date < as.Date("2019-08-01")) %>%
  group_by(month = format(date, "%Y-%m")) %>%
  summarise(SWC5_min = min(meanSWC5, na.rm = TRUE), SWC15_min = min(meanSWC15, na.rm = TRUE),
            SWC30_min = min(meanSWC30, na.rm = TRUE),
            chamber_SWC_min = suppressWarnings(min(chSWC, na.rm = TRUE)), rain_mm = sum(sum_R, na.rm = TRUE), .groups = "drop") %>%
  mutate(chamber_SWC_min = ifelse(is.finite(chamber_SWC_min), chamber_SWC_min, NA_real_))
write_csv(floor_year,  file.path(OUT, "06_swc5_dry_floor_by_year.csv"))
write_csv(offset_year, file.path(OUT, "06_swc5_tower_minus_chamber_by_year.csv"))
write_csv(floor_month, file.path(OUT, "06_swc_monthly_minimum_2016_2019.csv"))
message("Flat runs: ", nrow(run_tbl), " (", sum(run_tbl$n_days), " days); flag columns in raw files: ",
        ifelse(length(flag_cols), paste(flag_cols, collapse = ", "), "none"))

# ---- C2: Rsoil outliers --------------------------------------------------------
ch <- read_csv("out/derived/All_summary_chamber.csv", show_col_types = FALSE) %>% mutate(date = as.Date(date))
outl <- ch %>% filter(meanRsoil > 5)
raw <- read_csv("out/derived/Chamber_data_clean.csv", show_col_types = FALSE) %>% mutate(date = as.Date(date))
port_cols <- grep("^Port\\.[0-9].*(Resp|resp)", names(raw), value = TRUE)
names(port_cols) <- paste0("Rsoil", sub("^Port\\.([0-9]).*", "\\1", port_cols))
ports <- raw %>% filter(date %in% outl$date) %>%
  transmute(date, !!!setNames(lapply(port_cols, function(cn) rlang::expr(as.numeric(!!rlang::sym(cn)))), names(port_cols))) %>%
  group_by(date) %>% summarise(n_records = n(), across(starts_with("Rsoil"), ~ mean(.x, na.rm = TRUE)), .groups = "drop")
# typical per-port level for context: median of each port's daily mean over the record
ports_all <- raw %>% transmute(date, !!!setNames(lapply(port_cols, function(cn) rlang::expr(as.numeric(!!rlang::sym(cn)))), names(port_cols))) %>%
  group_by(date) %>% summarise(across(starts_with("Rsoil"), ~ mean(.x, na.rm = TRUE)), .groups = "drop")
port_median <- sapply(ports_all[names(port_cols)], median, na.rm = TRUE)
# repeated values for the reporting port (a constant value all day suggests a fill or stuck record)
port_detail <- bind_rows(lapply(seq_len(nrow(outl)), function(i) {
  rr <- raw %>% filter(date == outl$date[i])
  vals <- lapply(port_cols, function(cn) as.numeric(rr[[cn]]))
  pm <- sapply(vals, function(v) mean(v, na.rm = TRUE)); k <- names(which.max(pm))
  v <- vals[[k]]; v <- v[is.finite(v)]
  tibble(date = outl$date[i], port_n = length(v), port_distinct = n_distinct(v))
}))
ys_join <- ys %>% select(date, meanSWC5, meanST5, sum_R, max_pulse_duration, days_since_rain_event, meanRECO)
rec <- outl %>% rename(max_pulse_duration_chamber = max_pulse_duration) %>% left_join(ports, by = "date") %>% left_join(port_detail, by = "date") %>% left_join(ys_join, by = "date") %>%
  rowwise() %>%
  mutate(ports_reporting = sum(is.finite(c_across(all_of(names(port_cols))))),
         max_port = names(port_cols)[which.max(c_across(all_of(names(port_cols))))],
         max_port_value = max(c_across(all_of(names(port_cols))), na.rm = TRUE),
         mean_without_max_port = { v <- c_across(all_of(names(port_cols))); v <- v[is.finite(v)]; mean(v[-which.max(v)]) }) %>%
  ungroup() %>%
  mutate(pulse = max_pulse_duration > 0,
         # with a single port reporting, the daily mean IS that port
         one_port_drives = ports_reporting == 1 | (is.finite(mean_without_max_port) & max_port_value > 3 * mean_without_max_port))
write_csv(rec, file.path(OUT, "07_rsoil_outliers.csv"))

fmt <- function(x, d = 2) ifelse(is.finite(x), formatC(x, format = "f", digits = d), "–")
md <- c("# Rsoil outlier days (daily mean Rsoil > 5 µmol m⁻² s⁻¹)", "",
        "Generated by `R/32_data_checks_swc_outliers.R`. Flagged only: these days are kept in every",
        "model and figure. Per-port values are daily means of each chamber port from",
        "`out/derived/Chamber_data_clean.csv`; the daily Rsoil used in the models is the mean across",
        "ports of each measurement record, then over the day (08_read_chamber.R).", "",
        sprintf("Days found: %d.", nrow(rec)), "")
for (i in seq_len(nrow(rec))) {
  x <- rec[i, ]
  pv <- paste(sprintf("%s = %s (median %s)", names(port_cols), fmt(unlist(x[names(port_cols)])), fmt(port_median)), collapse = "; ")
  md <- c(md, sprintf("## %s", format(x$date, "%Y-%m-%d (%a)")), "",
          sprintf("- Daily mean Rsoil: **%s** µmol m⁻² s⁻¹ from %d records; %d of %d ports reporting.",
                  fmt(x$meanRsoil), x$n_records, x$ports_reporting, length(port_cols)),
          sprintf("- Per-port daily means (record median for that port): %s.", pv),
          sprintf("- Highest port: %s at %s; mean of the other ports: %s. One port drives the mean: **%s**%s.",
                  x$max_port, fmt(x$max_port_value), fmt(x$mean_without_max_port), ifelse(x$one_port_drives, "yes", "no"),
                  ifelse(x$ports_reporting == 1, " (it is the only port with data that day)", "")),
          sprintf("- That port's value is %.1f times its own record median, and %.1f times the median daily Rsoil of all chamber days (%s).",
                  x$max_port_value / port_median[[x$max_port]], x$max_port_value / median(ch$meanRsoil, na.rm = TRUE), fmt(median(ch$meanRsoil, na.rm = TRUE))),
          sprintf("- Distinct values that day for that port: %d across %d records with data.", x$port_distinct, x$port_n),
          sprintf("- Chamber SWC %s (fraction), chamber Tsoil %s °C; tower SWC5 %s %%, ST5 %s °C.",
                  fmt(x$meanSWC, 3), fmt(x$meanTsoil, 1), fmt(x$meanSWC5, 1), fmt(x$meanST5, 1)),
          sprintf("- GPP %s, tower Reco %s µmol m⁻² s⁻¹; rain that day %s mm; days since rain event %s; pulse window: %s (max_pulse_duration = %s).",
                  fmt(x$meanGPP), fmt(x$meanRECO), fmt(x$sum_R, 1), fmt(x$days_since_rain_event, 0),
                  ifelse(x$pulse, "yes", "no"), fmt(x$max_pulse_duration, 0)), "")
}
writeLines(md, file.path(OUT, "07_rsoil_outliers.md"))
print(select(run_tbl, start, end, n_days, mean_SWC5, rain_max_day_mm, hh_share_whole_percent, verdict), n = 100)
print(floor_year); print(offset_year)
print(select(rec, date, meanRsoil, all_of(names(port_cols)), max_port, one_port_drives, pulse))
