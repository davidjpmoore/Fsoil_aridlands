# 34_chamber_timing_check.R ----------------------------------------------------
# F1 timing check (logs/prompts/2026-12-15_final-data-fixes-and-moisture.md).
# Before chamber dates change from round(DOY) to floor(DOY), check the chamber
# clock against the tower: correlate hourly chamber Tsoil with tower ST5 at lags
# of -6 to +6 h and report the lag of best correlation. The prompt's rule: if the
# best lag is not within one hour of zero, stop and flag before changing dates.
#
# Chamber time: DOY 1.0 = 1 Jan 00:00, time = 1 Jan + (DOY - 1) days. Each record
# goes to the clock hour that contains it (floor). Tower: the two half-hours whose
# TIMESTAMP_START falls in that hour (both required). Lag k > 0 pairs the chamber
# hour h with the tower hour h + k (tower later).
# Two correlations: raw hourly values, and within-day anomalies (each value minus
# its day's mean over the paired hours; days with >= 12 paired hours), which
# remove the seasonal signal and keep the diurnal timing.
# Reference lags against other tower variables (surface temperature T_CANOPY_1_1_1,
# TA, SW_IN, G, ST15) place the chamber probe within the tower's own profile.
#
# Run from the project root:  Rscript R/34_chamber_timing_check.R
# Output: review/chamber_timing_2026-12-15/

source("R/00_setup.R")
OUT <- "review/chamber_timing_2026-12-15"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

x <- read.csv("data/KN_soil_resp17_20_longHead.csv", na.strings = c("NaN", "NA", ""))
x <- x %>% filter(!is.na(DOY)) %>%
  mutate(Year4 = ifelse(Year > 1900, Year, Year + 2000),
         time  = make_datetime(Year4, 1, 1) + round((DOY - 1) * 86400))
tcols <- grep("Soil\\.Temp", names(x), value = TRUE)

files <- c("data/AddedPartionedCflux_US-Wkg_HH_201212312330_201812312330.csv",
  "data/Wkg_Ameriflux_2017-2020 with added partitioning/GapfilledPartitionedFluxes_US-Wkg_HH_201812312330_201912312330.csv",
  "data/Wkg_Ameriflux_2017-2020 with added partitioning/GapfilledPartitionedFluxes_US-Wkg_HH_201912312330_202012302330.csv")
tw <- bind_rows(lapply(files, function(f) read_csv(f, na = c("NaN", "-9999"), show_col_types = FALSE,
                                                    col_types = cols(.default = "c")))) %>%
  transmute(start = ymd_hm(TIMESTAMP_START), ST5 = as.numeric(TS_1_1_1), ST15 = as.numeric(TS_1_2_1),
            TA = as.numeric(TA_1_1_1), T_CANOPY = as.numeric(T_CANOPY_1_1_1),
            SW_IN = as.numeric(SW_IN), G = as.numeric(G)) %>%
  filter(year(start) >= 2017)
twh <- tw %>% mutate(h = floor_date(start, "hour")) %>% group_by(h) %>%
  summarise(across(c(ST5, ST15, TA, T_CANOPY, SW_IN, G),
                   ~ if (sum(is.finite(.x)) == 2) mean(.x) else NA_real_), .groups = "drop")

hourly_chamber <- function(cols) x %>%
  mutate(Tch = rowMeans(across(all_of(cols)), na.rm = TRUE)) %>% filter(is.finite(Tch)) %>%
  transmute(h = floor_date(time, "hour"), Tch) %>% group_by(h) %>% summarise(Tch = mean(Tch), .groups = "drop")

lag_table <- function(chv, var, ks = -6:6, by = NULL) {
  bind_rows(lapply(ks, function(k) {
    j <- chv %>% mutate(th = h + hours(k)) %>%
      inner_join(select(twh, h2 = h, v = all_of(var)), by = c("th" = "h2")) %>% filter(is.finite(v)) %>%
      mutate(d = as_date(h)) %>% group_by(d) %>% filter(n() >= 12) %>%
      mutate(aT = Tch - mean(Tch), aV = v - mean(v)) %>% ungroup()
    j$group <- if (is.null(by)) "all" else as.character(by(j$h))
    j %>% group_by(group) %>%
      summarise(lag_hours = k, n_hours = n(), r_raw = cor(Tch, v), r_within_day = cor(aT, aV), .groups = "drop")
  }))
}
best_of <- function(r) r %>% group_by(group) %>%
  summarise(n_hours = max(n_hours), best_lag_raw = lag_hours[which.max(r_raw)],
            best_lag_within_day = lag_hours[which.max(r_within_day)],
            r_within_day_best = max(r_within_day), r_within_day_lag0 = r_within_day[lag_hours == 0],
            .groups = "drop")

chh <- hourly_chamber(tcols)
lag_all <- lag_table(chh, "ST5")
write_csv(lag_all, file.path(OUT, "F1_lag_chamberTsoil_vs_ST5.csv"))

# Half-hour resolution of the same test (chamber record -> half-hour slot that contains it)
chs <- x %>% mutate(Tch = rowMeans(across(all_of(tcols)), na.rm = TRUE)) %>% filter(is.finite(Tch)) %>%
  transmute(slot = floor_date(time, "30 min"), Tch)
lag_hh <- bind_rows(lapply(-12:12, function(k) {
  j <- chs %>% mutate(ts = slot + minutes(30 * k)) %>% inner_join(select(tw, start, ST5), by = c("ts" = "start")) %>%
    filter(is.finite(ST5)) %>% mutate(d = as_date(slot)) %>% group_by(d) %>%
    mutate(aT = Tch - mean(Tch), aS = ST5 - mean(ST5)) %>% ungroup()
  tibble(lag_hours = k / 2, n = nrow(j), r_raw = cor(j$Tch, j$ST5), r_within_day = cor(j$aT, j$aS))
}))
write_csv(lag_hh, file.path(OUT, "F1_lag_chamberTsoil_vs_ST5_halfhour.csv"))

by_year  <- best_of(lag_table(chh, "ST5", by = year))  %>% rename(year = group)
by_month <- best_of(lag_table(chh, "ST5", by = month)) %>% rename(month = group) %>% mutate(month = as.integer(month)) %>% arrange(month)
by_port  <- bind_rows(lapply(seq_along(tcols), function(p) best_of(lag_table(hourly_chamber(tcols[p]), "ST5")) %>%
                               mutate(group = paste("port", p))))
write_csv(by_year,  file.path(OUT, "F1_best_lag_by_year.csv"))
write_csv(by_month, file.path(OUT, "F1_best_lag_by_month.csv"))
write_csv(by_port,  file.path(OUT, "F1_best_lag_by_port.csv"))

# Reference lags: chamber Tsoil and tower ST5 against the same tower variables
refs <- c("T_CANOPY", "TA", "SW_IN", "G", "ST15")
ref_tab <- bind_rows(lapply(refs, function(v) bind_rows(
  best_of(lag_table(chh, v)) %>% mutate(series = "chamber Tsoil (mean of ports)"),
  best_of(lag_table(twh %>% transmute(h, Tch = ST5) %>% filter(is.finite(Tch)), v)) %>% mutate(series = "tower ST5")) %>%
  mutate(reference = v))) %>% select(series, reference, best_lag_within_day, r_within_day_best)
write_csv(ref_tab, file.path(OUT, "F1_reference_lags.csv"))

diurnal <- chh %>% inner_join(twh, by = "h") %>% mutate(hour = hour(h)) %>% group_by(hour) %>%
  summarise(n_hours = n(), chamber_Tsoil = mean(Tch), tower_ST5 = mean(ST5, na.rm = TRUE),
            tower_T_CANOPY = mean(T_CANOPY, na.rm = TRUE), tower_SW_IN = mean(SW_IN, na.rm = TRUE), .groups = "drop")
write_csv(diurnal, file.path(OUT, "F1_diurnal_means.csv"))

best_h  <- lag_all$lag_hours[which.max(lag_all$r_within_day)]
best_hh <- lag_hh$lag_hours[which.max(lag_hh$r_within_day)]
summ <- tibble(
  quantity = c("best lag, hourly, raw (h)", "best lag, hourly, within-day (h)",
               "best lag, half-hourly, raw (h)", "best lag, half-hourly, within-day (h)",
               "rule: within one hour of zero?",
               "chamber Tsoil diurnal range (C, mean by hour)", "tower ST5 diurnal range (C)",
               "hour of max, chamber Tsoil", "hour of max, tower ST5", "hour of max, tower T_CANOPY",
               "share of chamber records at or after 12:00 (date differs between round and floor)",
               "share of chamber records 22:00-24:00 (date would differ under a 2 h clock offset)"),
  value = c(lag_all$lag_hours[which.max(lag_all$r_raw)], best_h,
            lag_hh$lag_hours[which.max(lag_hh$r_raw)], best_hh,
            ifelse(abs(best_hh) <= 1, "yes", "NO"),
            round(diff(range(diurnal$chamber_Tsoil)), 2), round(diff(range(diurnal$tower_ST5)), 2),
            diurnal$hour[which.max(diurnal$chamber_Tsoil)], diurnal$hour[which.max(diurnal$tower_ST5)],
            diurnal$hour[which.max(diurnal$tower_T_CANOPY)],
            round(mean(round(x$DOY) != floor(x$DOY)), 4), round(mean(hour(x$time) >= 22), 4)))
write_csv(summ, file.path(OUT, "F1_summary.csv"))
print(summ, n = 20); print(by_year); print(by_month, n = 12); print(by_port); print(ref_tab)

pl <- diurnal %>% select(hour, `chamber Tsoil (mean of ports)` = chamber_Tsoil, `tower ST5 (5 cm)` = tower_ST5,
                         `tower surface (T_CANOPY_1_1_1)` = tower_T_CANOPY) %>%
  pivot_longer(-hour, names_to = "series", values_to = "T")
p1 <- ggplot(pl, aes(hour, T, colour = series)) + geom_line() + geom_point(size = 1) +
  scale_colour_manual(values = c("#D55E00", "black", "#0072B2")) +
  scale_x_continuous(breaks = seq(0, 23, 3)) +
  labs(x = "Hour of day (chamber clock; tower TIMESTAMP_START)", y = "Mean temperature (°C)", colour = NULL,
       title = "Diurnal course, hours with both chamber and tower data (2017-2020)") +
  theme(legend.position = "bottom")
p2 <- ggplot(lag_hh, aes(lag_hours, r_within_day)) + geom_vline(xintercept = c(-1, 1), linetype = "dotted", colour = "grey50") +
  geom_line() + geom_point(size = 1) +
  labs(x = "Lag (h): chamber hour h paired with tower hour h + lag", y = "r, within-day anomalies",
       title = "Chamber Tsoil vs tower ST5 (half-hour steps); dotted: the +/- 1 h rule")
ggsave(file.path(OUT, "F1_diurnal_means.png"), p1, width = 7.5, height = 4.5, dpi = 150, bg = "white")
ggsave(file.path(OUT, "F1_lag_correlation.png"), p2, width = 7.5, height = 4, dpi = 150, bg = "white")

commit <- system("git rev-parse --short HEAD", intern = TRUE)
for (f in list.files(OUT, full.names = TRUE, pattern = "\\.(csv|png)$"))
  jsonlite::write_json(list(file = f, run_time = format(file.mtime(f), "%Y-%m-%dT%H:%M:%S%z"), commit = commit,
    script = "R/34_chamber_timing_check.R",
    inputs = c("data/KN_soil_resp17_20_longHead.csv (raw chamber; not committed by this session)", files),
    notes = "F1 timing check, run before any date change. Chamber dates not changed."),
    paste0(f, ".meta.json"), auto_unbox = TRUE, pretty = TRUE)
message("done")
