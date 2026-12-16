# =====================================================
# >>> Read_chamber.R (robust + writes to out/derived)
# =====================================================
#
# 16-05-2024  (revised)
# Anastasia Makhnykina

# !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
# WARNING: This script reads out/derived/years_sum1_DM.csv (pulse definitions)
# That file may be a manually copied placeholder (from data/years_sum1_DM.csv)
# and NOT generated from raw eddy data via 01_read_eddy.R + 02_define_pulses.R.
# Before finalising any manuscript results, regenerate this file by running:
#   source("R/01_read_eddy.R")
#   source("R/02_define_pulses.R")
# This requires the full 2012-2018 AmeriFlux HH file which is currently missing
# from the repository. See CLAUDE.md for details.
# !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

# Portable setup import (works whether run from project root or from R/)
setup_path <- if (file.exists("R/00_setup.R")) "R/00_setup.R" else "00_setup.R"
if (file.exists(setup_path)) source(setup_path)

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(rlang)
})

# ---------------------------
# Paths
# ---------------------------
raw_chamber_path <- "data/KN_soil_resp17_20_longHead.csv"
pulses_primary   <- "out/derived/years_sum1_DM.csv"
pulses_fallback  <- "data/years_sum1_DM.csv"
out_dir          <- "out/derived"

if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

# ---------------------------
# Read raw chamber file
# ---------------------------
CH_USWkg17_20 <- read.csv(
  raw_chamber_path,
  header = TRUE,
  na.strings = c("NaN", "NA", ""),
  stringsAsFactors = FALSE
)

# ---------------------------
# Drop chamber port 4 entirely: Rsoil, VWC and Tsoil (F5, PI decision 2026-12-15;
# CLAUDE.md Rule 18). Its soil sensors are missing on about 40% of its flux records
# and its Tsoil tracks other ports better than its own.
# ---------------------------
port4_cols <- grep("^Port\\.?4|^Por4", names(CH_USWkg17_20), value = TRUE)
stopifnot(length(port4_cols) == 3)
CH_USWkg17_20 <- CH_USWkg17_20[, setdiff(names(CH_USWkg17_20), port4_cols)]
message("Port 4 dropped (F5): ", paste(port4_cols, collapse = ", "))

# ---------------------------
# DOY -> calendar date (F1, PI decision 2026-12-15; CLAUDE.md Rule 14).
# DOY 1.0 = 1 Jan 00:00, so a record's calendar date is 1 Jan + floor(DOY) - 1.
# (Was round(DOY), which put every record at or after 12:00 on the next day.)
# Timing check before the change: R/34_chamber_timing_check.R.
# ---------------------------
CH_USWkg17_20 <- CH_USWkg17_20 %>%
  filter(!is.na(DOY)) %>%
  mutate(
    Year4 = ifelse(Year > 1900, as.integer(Year), as.integer(Year + 2000)),
    DOY_i = as.integer(floor(DOY))
  ) %>%
  # DOY 366.01 in a non-leap year (3 records, the last of 2017, 2018, 2019) is
  # 1 Jan 00:14 of the next year; the formula gives that date, so they are kept
  # (round(DOY) used to drop them as "DOY 366 in a non-leap year").
  mutate(
    date = as.Date(lubridate::ymd(paste0(Year4, "0101")) + days(DOY_i - 1))
  ) %>%
  select(-DOY_i)

# Save a clean copy for debugging
write.csv(CH_USWkg17_20, file.path(out_dir, "Chamber_data_clean.csv"), row.names = FALSE)

# ---------------------------
# Pulse definitions (from eddy daily summaries)
# ---------------------------
pulses_path <- if (file.exists(pulses_primary)) pulses_primary else pulses_fallback
if (!file.exists(pulses_path)) {
  stop("No pulse definition table found. Expected: ",
       pulses_primary, " or ", pulses_fallback,
       ". Did R/02_define_pulses.R run?")
}

pulsedef_raw <- readr::read_csv(pulses_path, na = c("NaN", "NA", ""), show_col_types = FALSE)

# Helper to pick the first existing column among candidates (with relaxed matching)
pick <- function(df, candidates) {
  for (nm in candidates) {
    if (nm %in% names(df)) return(df[[nm]])
  }
  norm <- function(x) gsub("[\\._ ]", "", tolower(x))
  nn <- norm(names(df))
  for (nm in candidates) {
    hit <- which(nn == norm(nm))
    if (length(hit)) return(df[[ hit[1] ]])
  }
  return(NULL)
}

pulsedefinitions <- tibble(
  date                  = as.Date(pick(pulsedef_raw, c("date","Date"))),
  days_since_rain_event = suppressWarnings(as.numeric(pick(pulsedef_raw, c("days_since_rain_event","days.since.rain.event","Days_since_rain_event")))),
  max_pulse_duration    = suppressWarnings(as.numeric(pick(pulsedef_raw, c("max_pulse_duration","max.pulse.duration","Max_pulse_duration")))),
  sum_R                 = suppressWarnings(as.numeric(pick(pulsedef_raw, c("sum_R","sum.r","Sum_R")))),
  meanSWC5              = suppressWarnings(as.numeric(pick(pulsedef_raw, c("meanSWC5","meanswc5","mean_swc5")))),
  meanST5               = suppressWarnings(as.numeric(pick(pulsedef_raw, c("meanST5","meanst5","mean_st5")))),
  meanGPP               = suppressWarnings(as.numeric(pick(pulsedef_raw, c("meanGPP","meangpp","mean_gpp")))),
  meanRECO              = suppressWarnings(as.numeric(pick(pulsedef_raw, c("meanRECO","meanreco","mean_reco"))))
)

# Validate required fields
missing_now <- names(pulsedefinitions)[vapply(pulsedefinitions, function(x) all(is.na(x)), logical(1))]
if (length(missing_now)) {
  stop("Missing required columns in pulse table (", pulses_path, "): ",
       paste(missing_now, collapse = ", "),
       "\nMake sure R/02_define_pulses.R wrote a complete years_sum1_DM.csv.")
}

# Convert units and flags
pulsedefinitions <- pulsedefinitions %>%
  mutate(
    meanSWC5 = meanSWC5 / 100,                 # % -> fraction
    pulseIND = days_since_rain_event < max_pulse_duration
  )

# ---------------------------
# Join pulse info to chamber rows
# ---------------------------
Cham_USWKG_pulsedata <- CH_USWkg17_20 %>%
  left_join(pulsedefinitions, by = "date")

Cham_USWKG_pulsedata <- Cham_USWKG_pulsedata %>%
  mutate(
    days_since_rain_event = suppressWarnings(as.numeric(days_since_rain_event)),
    max_pulse_duration    = suppressWarnings(as.numeric(max_pulse_duration)),
    pulseIND = if_else(
      !is.na(days_since_rain_event) & !is.na(max_pulse_duration) &
        (days_since_rain_event < max_pulse_duration),
      TRUE, FALSE
    )
  )



# ---------------------------
# Normalize/Coalesce driver columns (handle .x / .y suffixes)
# ---------------------------
to_num <- function(x) suppressWarnings(as.numeric(x))
grab  <- function(df, base) {
  cands <- c(base, paste0(base, c(".x", ".y")))
  vals <- lapply(cands[cands %in% names(df)], function(nm) to_num(df[[nm]]))
  if (length(vals) == 0) return(rep(NA_real_, nrow(df)))
  out <- vals[[1]]
  if (length(vals) > 1) for (k in 2:length(vals)) out <- dplyr::coalesce(out, vals[[k]])
  out
}

# right before computing mean columns
if ("Por4VWC" %in% names(Cham_USWKG_pulsedata) && !"VWC4" %in% names(Cham_USWKG_pulsedata)) {
  Cham_USWKG_pulsedata <- dplyr::rename(Cham_USWKG_pulsedata, VWC4 = Por4VWC)
}



Cham_USWKG_pulsedata <- Cham_USWKG_pulsedata %>%
  mutate(
    meanGPP  = grab(cur_data_all(), "meanGPP"),
    meanRECO = grab(cur_data_all(), "meanRECO"),
    meanSWC5 = grab(cur_data_all(), "meanSWC5"),
    meanST5  = grab(cur_data_all(), "meanST5")
  ) %>%
  select(-tidyselect::any_of(c("meanGPP.x","meanGPP.y",
                               "meanRECO.x","meanRECO.y",
                               "meanSWC5.x","meanSWC5.y",
                               "meanST5.x","meanST5.y")))

# Coverage message
n_ch <- nrow(Cham_USWKG_pulsedata)
msg  <- function(n, label) paste0(label, ": ", n, " / ", n_ch, " (", round(100*n/max(n_ch,1),1), "%)")
message(
  "Date join + driver coverage -> ",
  paste(
    msg(sum(!is.na(Cham_USWKG_pulsedata$days_since_rain_event)), "JOIN"),
    msg(sum(is.finite(Cham_USWKG_pulsedata$meanGPP)),            "GPP"),
    msg(sum(is.finite(Cham_USWKG_pulsedata$meanRECO)),           "RECO"),
    msg(sum(is.finite(Cham_USWKG_pulsedata$meanSWC5)),           "SWC5"),
    msg(sum(is.finite(Cham_USWKG_pulsedata$meanST5)),            "ST5"),
    sep = " | "
  )
)
# ---------------------------
# Rename chamber port columns if present
# ---------------------------
rename_map <- c(
  "Port.1Soil.Resp.um.co2.m2.s" = "Rsoil1",
  "Port.1VWC"                   = "VWC1",
  "Port.1Soil.Temp.deg.C"       = "Tsoil1",
  "Port.2soil.respum.co2.m2.s"  = "Rsoil2",
  "Port.2VWC"                   = "VWC2",
  "Port.2Soil.Temp.deg.C"       = "Tsoil2",
  "Port.3soil.respum.co2.m2.s"  = "Rsoil3",
  "Port.3VWC"                   = "VWC3",
  "Port.3Soil.Temp.deg.C"       = "Tsoil3",
  "Port.4Soil.Resp.um.co2.m2.s" = "Rsoil4",
  "Port4VWC"                    = "VWC4",
  "Port.4Soil.Temp.deg.C"       = "Tsoil4",
  "Port.5soil.respum.co2.m2.s"  = "Rsoil5",
  "Port.5VWC"                   = "VWC5",
  "Port.5Soil.Temp.deg.C"       = "Tsoil5",
  "Port.6soil.respum.co2.m2.s"  = "Rsoil6",
  "Port.6VWC"                   = "VWC6",
  "Port.6Soil.Temp.deg.C"       = "Tsoil6",
  "Port.7soil.respum.co2.m2.s"  = "Rsoil7",
  "Port.7VWC"                   = "VWC7",
  "Port.7Soil.Temp.deg.C"       = "Tsoil7"
)

present_old <- intersect(names(rename_map), names(Cham_USWKG_pulsedata))
if (length(present_old)) {
  mapping_new_old <- rlang::set_names(present_old, rename_map[present_old]) # new = old
  Cham_USWKG_pulsedata <- Cham_USWKG_pulsedata %>%
    dplyr::rename(!!!mapping_new_old)
}
# Also catch Por4VWC -> VWC4 (odd header variant)
if ("Por4VWC" %in% names(Cham_USWKG_pulsedata) && !"VWC4" %in% names(Cham_USWKG_pulsedata)) {
  Cham_USWKG_pulsedata <- dplyr::rename(Cham_USWKG_pulsedata, VWC4 = Por4VWC)
}

# Detect port columns that actually exist
rsoil_cols <- grep("^Rsoil\\d+$", names(Cham_USWKG_pulsedata), value = TRUE)
vwc_cols   <- grep("^VWC\\d+$",   names(Cham_USWKG_pulsedata), value = TRUE)
tsoil_cols <- grep("^Tsoil\\d+$", names(Cham_USWKG_pulsedata), value = TRUE)

# Clean negatives in Rsoil if present
if (length(rsoil_cols)) {
  for (rc in rsoil_cols) {
    Cham_USWKG_pulsedata[[rc]] <- ifelse(Cham_USWKG_pulsedata[[rc]] < 0,
                                         NA_real_, Cham_USWKG_pulsedata[[rc]])
  }
}

# ---------------------------
# Chamber Tsoil outliers (F2, PI decision 2026-12-15; CLAUDE.md Rule 15).
# A port's Tsoil in a record is set to NA when it is above 60 C, or more than
# 10 C from the median of the other ports' Tsoil in the same record. Port 4 never
# counts among "the other ports" (PI 2026-12-15). With no other port reporting,
# only the 60 C test applies. Rsoil and VWC are not touched here.
# ---------------------------
TSOIL_MAX_C <- 60; TSOIL_DEV_C <- 10; TSOIL_MEDIAN_EXCLUDE <- "Tsoil4"
Tmat <- as.matrix(Cham_USWKG_pulsedata[, tsoil_cols])
mask_T <- matrix(FALSE, nrow(Tmat), ncol(Tmat), dimnames = list(NULL, tsoil_cols))
n_hot <- n_dev <- setNames(integer(length(tsoil_cols)), tsoil_cols)
for (tc in tsoil_cols) {
  oth <- setdiff(tsoil_cols, c(tc, TSOIL_MEDIAN_EXCLUDE))
  med <- apply(Tmat[, oth, drop = FALSE], 1, function(r) if (all(is.na(r))) NA_real_ else median(r, na.rm = TRUE))
  hot <- is.finite(Tmat[, tc]) & Tmat[, tc] > TSOIL_MAX_C
  dev <- is.finite(Tmat[, tc]) & is.finite(med) & abs(Tmat[, tc] - med) > TSOIL_DEV_C
  mask_T[, tc] <- hot | dev; n_hot[tc] <- sum(hot); n_dev[tc] <- sum(dev)
}
tsoil_mask_counts <- tibble(
  port = tsoil_cols,
  readings = colSums(is.finite(Tmat)),
  masked = colSums(mask_T),
  above_60C = n_hot,
  over_10C_from_median = n_dev,
  max_before = apply(Tmat, 2, max, na.rm = TRUE),
  max_after  = apply(ifelse(mask_T, NA, Tmat), 2, function(v) max(v, na.rm = TRUE)))
write.csv(tsoil_mask_counts, file.path(out_dir, "chamber_tsoil_mask_counts.csv"), row.names = FALSE)
for (tc in tsoil_cols) Cham_USWKG_pulsedata[[tc]][mask_T[, tc]] <- NA_real_
message("Chamber Tsoil mask (F2): ", paste(tsoil_mask_counts$port, tsoil_mask_counts$masked, sep = "=", collapse = " "))

# ---------------------------
# Port pairing (D2, PI decision 2026-12-15; CLAUDE.md Rule 20): in each record,
# port i is kept only when Rsoil_i, VWC_i and Tsoil_i are all present (after the
# Rsoil and Tsoil cleaning above); otherwise all three are set to NA for that port
# and record. Record means over the kept ports then give the daily means below,
# and Rule 13 counts the kept (paired) ports.
# ---------------------------
port_ids <- sub("^Rsoil", "", rsoil_cols)
stopifnot(setequal(port_ids, sub("^VWC", "", vwc_cols)), setequal(port_ids, sub("^Tsoil", "", tsoil_cols)))
pair_counts <- list()
for (i in port_ids) {
  rc <- paste0("Rsoil", i); vc <- paste0("VWC", i); tc <- paste0("Tsoil", i)
  keep <- is.finite(Cham_USWKG_pulsedata[[rc]]) & is.finite(Cham_USWKG_pulsedata[[vc]]) &
          is.finite(Cham_USWKG_pulsedata[[tc]])
  pair_counts[[i]] <- tibble(port = as.integer(i), Rsoil_present = sum(is.finite(Cham_USWKG_pulsedata[[rc]])),
                             paired = sum(keep))
  for (cc in c(rc, vc, tc)) Cham_USWKG_pulsedata[[cc]][!keep] <- NA_real_
}
pair_counts <- bind_rows(pair_counts) %>% mutate(Rsoil_dropped = Rsoil_present - paired)
write.csv(pair_counts, file.path(out_dir, "chamber_port_pairing_counts.csv"), row.names = FALSE)
message("Port pairing (D2): paired port-records ", sum(pair_counts$paired), " of ",
        sum(pair_counts$Rsoil_present), " with Rsoil")

# ---------------------------
# Minimum ports per chamber day (CLAUDE.md Rule 13, PI decision 2026-12-15).
# A port reports on a day if any record that day has a finite Rsoil (after the
# negative values above are set to NA). Days with Rsoil from fewer than 2 ports
# (i.e. exactly 1) are dropped before the daily summaries. Days with no finite
# Rsoil at all (0 ports) are left as before: they carry no Rsoil and are already
# excluded from every Rsoil fit.
# ---------------------------
MIN_PORTS_PER_DAY <- 2
ports_day <- Cham_USWKG_pulsedata %>%
  group_by(date) %>%
  summarise(across(all_of(rsoil_cols), ~ any(is.finite(.x))), .groups = "drop")
ports_day$ports <- rowSums(as.matrix(ports_day[, rsoil_cols]))
days_dropped <- ports_day %>% filter(ports >= 1, ports < MIN_PORTS_PER_DAY) %>% select(date, ports)
write.csv(days_dropped, file.path(out_dir, "chamber_days_dropped_min_ports.csv"), row.names = FALSE)
message("Minimum ports rule (>= ", MIN_PORTS_PER_DAY, "): dropping ", nrow(days_dropped), " day(s): ",
        paste(days_dropped$date, collapse = ", "))
Cham_USWKG_pulsedata <- Cham_USWKG_pulsedata %>%
  filter(!date %in% days_dropped$date)

# ---------------------------
# Pulse / Non-Pulse splits (AFTER renames)
# ---------------------------
Cham_USWKG_PULSETIME     <- Cham_USWKG_pulsedata %>% dplyr::filter(pulseIND)
Cham_USWKG_NON_PULSETIME <- Cham_USWKG_pulsedata %>% dplyr::filter(!pulseIND)

# ---------------------------
# Mean across ports
# ---------------------------
# Safe row mean even if none of the columns exist
safe_rowmean <- function(df, cols) {
  cols <- intersect(cols, names(df))
  if (!length(cols)) return(rep(NA_real_, nrow(df)))
  rowMeans(as.data.frame(df[, cols, drop = FALSE]), na.rm = TRUE)
}

mean_across <- function(df) {
  df %>%
    mutate(
      meanRsoil = safe_rowmean(cur_data_all(), rsoil_cols),
      meanTsoil = safe_rowmean(cur_data_all(), tsoil_cols),
      meanVWC   = safe_rowmean(cur_data_all(), vwc_cols)
    )
}

Cham_USWKG_pulsedata     <- mean_across(Cham_USWKG_pulsedata)
message("All rows: ", nrow(Cham_USWKG_pulsedata),
        " | meanRsoil finite: ", sum(is.finite(Cham_USWKG_pulsedata$meanRsoil)))

Cham_USWKG_PULSETIME     <- mean_across(Cham_USWKG_PULSETIME)
message("All rows: ", nrow(Cham_USWKG_PULSETIME),
        " | meanRsoil finite: ", sum(is.finite(Cham_USWKG_PULSETIME$meanRsoil)))

Cham_USWKG_NON_PULSETIME <- mean_across(Cham_USWKG_NON_PULSETIME)
message("All rows: ", nrow(Cham_USWKG_NON_PULSETIME),
        " | meanRsoil finite: ", sum(is.finite(Cham_USWKG_NON_PULSETIME$meanRsoil)))

# ---------------------------
# Daily summaries (All / Pulse / Non-Pulse)
# ---------------------------
sum_daily <- function(df) {
  df %>%
    group_by(date) %>%
    summarise(
      meanGPP = mean(meanGPP,  na.rm = TRUE),
      meanRsoil = mean(meanRsoil, na.rm = TRUE),
      sumRain = mean(sum_R, na.rm = TRUE),
      meanTsoil = mean(meanTsoil, na.rm = TRUE),
      meanSWC = mean(meanVWC,   na.rm = TRUE),
      max_pulse_duration = mean(max_pulse_duration, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(DOY = lubridate::yday(date))
}

Sum_Chamber_all <- sum_daily(Cham_USWKG_pulsedata)
Sum_Chamber_P   <- sum_daily(Cham_USWKG_PULSETIME)
Sum_Chamber_NP  <- sum_daily(Cham_USWKG_NON_PULSETIME)

# ---------------------------
# WRITE DERIVED OUTPUTS (out/derived)
# ---------------------------
write.csv(Sum_Chamber_all, file.path(out_dir, "All_summary_chamber.csv"),   row.names = FALSE)
write.csv(Sum_Chamber_NP,  file.path(out_dir, "NonPulse_sum_chamber.csv"),  row.names = FALSE)
write.csv(Sum_Chamber_P,   file.path(out_dir, "Pulse_sum_chamber.csv"),     row.names = FALSE)

message("Wrote chamber summaries to '", out_dir, "': ",
        "All_summary_chamber.csv, NonPulse_sum_chamber.csv, Pulse_sum_chamber.csv")
