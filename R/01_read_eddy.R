# 01_read_eddy.R ----------------------------------------------------------

# find setup no matter where this script is sourced from
setup_path <- if (file.exists("R/00_setup.R")) "R/00_setup.R" else "00_setup.R"
source(setup_path)

f1 <- "data/AddedPartionedCflux_US-Wkg_HH_201212312330_201812312330.csv"
f2 <- "data/Wkg_Ameriflux_2017-2020 with added partitioning/GapfilledPartitionedFluxes_US-Wkg_HH_201812312330_201912312330.csv"
f3 <- "data/Wkg_Ameriflux_2017-2020 with added partitioning/GapfilledPartitionedFluxes_US-Wkg_HH_201912312330_202012302330.csv"

read_fx <- function(fp) read_csv(fp, na = c("NaN","-9999"), show_col_types = FALSE)

# SWC5 offset correction (CLAUDE.md Rule 11; PI decision 2026-12-15). The tower SWC_1_1_1 is
# the SWRC rain gauge 82 5 cm record plus exactly 8.00 percentage points over this window
# (side_projects/swrc_soil_moisture/). The window is on TIMESTAMP_END (interval end, the SWRC
# convention): END 2017-03-01 00:00 to END 2018-12-31 23:30 inclusive, i.e. TIMESTAMP_START
# 2017-02-28 23:30 to 2018-12-31 23:00. Applied to the half-hourly values before any daily
# aggregation. SWC15 and SWC30 are not corrected.
SWC5_OFFSET_PP       <- 8.00
SWC5_OFFSET_END_FROM <- ymd_hm("2017-03-01 00:00")
SWC5_OFFSET_END_TO   <- ymd_hm("2018-12-31 23:30")

# SWC15 / SWC30 windows (Rule 12), all on TIMESTAMP_END, inclusive
SWCDEEP_MASK_END_FROM <- ymd_hm("2018-08-06 21:30")
SWCDEEP_MASK_END_TO   <- ymd_hm("2018-12-31 23:30")
SWC15_OFFSET_PP       <- 2.00
SWC15_OFFSET_END_FROM <- ymd_hm("2019-01-01 00:00")
SWC15_OFFSET_END_TO   <- ymd_hm("2019-12-31 23:30")
SWC30_OFFSET_PP       <- 6.00
SWC30_OFFSET_END_FROM <- ymd_hm("2019-01-01 00:00")
SWC30_OFFSET_END_TO   <- ymd_hm("2019-08-27 23:30")

USWkg12_20 <- bind_rows(read_fx(f1), read_fx(f2), read_fx(f3)) %>%
  mutate(
    TIMESTAMP_END = ymd_hm(as.character(TIMESTAMP_END)),
    SWC5_corrected = !is.na(SWC_1_1_1) &
      TIMESTAMP_END >= SWC5_OFFSET_END_FROM & TIMESTAMP_END <= SWC5_OFFSET_END_TO,
    SWC_1_1_1 = ifelse(SWC5_corrected, SWC_1_1_1 - SWC5_OFFSET_PP, SWC_1_1_1)
  ) %>%
  # SWC15 / SWC30 (CLAUDE.md Rule 12; PI decision 2026-12-15). Windows on TIMESTAMP_END.
  #  (i)  missing for END 2018-08-06 21:30 to 2018-12-31 23:30 (SWRC withholds RG82
  #       15/30 cm from END 2018-08-06 21:30);
  #  (ii) 2019 offsets against RG82: -2.00 at 15 cm for END 2019-01-01 00:00 to
  #       2019-12-31 23:30; -6.00 at 30 cm for END 2019-01-01 00:00 to 2019-08-27 23:30
  #       (tower 30 cm is missing for the rest of 2019);
  #  (iii) not corrected, flagged: 2020 (15 and 30 cm; no RG82 to check against) and
  #       2016 30 cm (does not match RG82).
  #  SWC15_flag / SWC30_flag: "" | "masked_2018" | "offset_2019" | "unverified_2020" |
  #  "not_RG82_2016" (30 cm only).
  mutate(
    SWC15_flag = case_when(
      TIMESTAMP_END >= SWCDEEP_MASK_END_FROM & TIMESTAMP_END <= SWCDEEP_MASK_END_TO ~ "masked_2018",
      TIMESTAMP_END >= SWC15_OFFSET_END_FROM & TIMESTAMP_END <= SWC15_OFFSET_END_TO ~ "offset_2019",
      year(TIMESTAMP_END - minutes(1)) == 2020 ~ "unverified_2020",
      TRUE ~ ""),
    SWC30_flag = case_when(
      TIMESTAMP_END >= SWCDEEP_MASK_END_FROM & TIMESTAMP_END <= SWCDEEP_MASK_END_TO ~ "masked_2018",
      TIMESTAMP_END >= SWC30_OFFSET_END_FROM & TIMESTAMP_END <= SWC30_OFFSET_END_TO ~ "offset_2019",
      year(TIMESTAMP_END - minutes(1)) == 2020 ~ "unverified_2020",
      year(TIMESTAMP_END - minutes(1)) == 2016 ~ "not_RG82_2016",
      TRUE ~ ""),
    SWC_1_2_1 = case_when(SWC15_flag == "masked_2018" ~ NA_real_,
                          SWC15_flag == "offset_2019" ~ SWC_1_2_1 - SWC15_OFFSET_PP,
                          TRUE ~ SWC_1_2_1),
    SWC_1_3_1 = case_when(SWC30_flag == "masked_2018" ~ NA_real_,
                          SWC30_flag == "offset_2019" ~ SWC_1_3_1 - SWC30_OFFSET_PP,
                          TRUE ~ SWC_1_3_1)
  ) %>%
  mutate(
    T_CANOPY_2_1_1 = suppressWarnings(as.numeric(T_CANOPY_2_1_1)),
    TIMESTAMP_START = ymd_hm(as.character(TIMESTAMP_START)),
    date = as_date(TIMESTAMP_START),
    DOY_S = yday(date),
    RainEvent_0 = as.numeric(P > 0),
    RainEvent_5 = as.numeric(P > 5)
  ) %>%
  rename(
    SWC5=SWC_1_1_1, SWC15=SWC_1_2_1, SWC30=SWC_1_3_1,
    ST5=TS_1_1_1,  ST15=TS_1_2_1,  ST30=TS_1_3_1,
    AT2=TA_1_2_1,  AT6=TA_1_1_1,
    RH2=RH_1_2_1,  RH6=RH_1_1_1
  )

stopifnot(all(USWkg12_20$TIMESTAMP_END - USWkg12_20$TIMESTAMP_START == minutes(30)))
message("SWC5 offset correction: ", sum(USWkg12_20$SWC5_corrected), " half-hours lowered by ",
        SWC5_OFFSET_PP, " pp (TIMESTAMP_START ",
        format(min(USWkg12_20$TIMESTAMP_START[USWkg12_20$SWC5_corrected])), " to ",
        format(max(USWkg12_20$TIMESTAMP_START[USWkg12_20$SWC5_corrected])), ")")
message("SWC15 flags: ", paste(names(table(USWkg12_20$SWC15_flag)), table(USWkg12_20$SWC15_flag), sep = "=", collapse = " "),
        " | SWC30 flags: ", paste(names(table(USWkg12_20$SWC30_flag)), table(USWkg12_20$SWC30_flag), sep = "=", collapse = " "))

# Daily means of SWC5 and ST5 need at least 24 of the 48 half-hours (F3, PI decision
# 2026-12-15; CLAUDE.md Rule 16); with fewer, the day's meanSWC5, sdSWC5 and meanST5
# are missing. Other variables are unchanged.
MIN_HH_PER_DAY <- 24
mean_min <- function(v) if (sum(is.finite(v)) >= MIN_HH_PER_DAY) mean(v, na.rm = TRUE) else NA_real_
sd_min   <- function(v) if (sum(is.finite(v)) >= MIN_HH_PER_DAY) sd(v, na.rm = TRUE) else NA_real_

USWkg12_20_summary <- USWkg12_20 %>%
  group_by(date) %>%
  summarise(
    n_hh_SWC5 = sum(is.finite(SWC5)),
    n_hh_ST5  = sum(is.finite(ST5)),
    meanAT2 = mean(AT2, na.rm = TRUE),
    meanAT6 = mean(AT6, na.rm = TRUE),
    sum_R   = sum(P, na.rm = TRUE),
    rain_events = sum(RainEvent_0, na.rm = TRUE),
    meanRH2 = mean(RH2, na.rm = TRUE),
    meanRH6 = mean(RH6, na.rm = TRUE),
    meanSWC5 = mean_min(SWC5),
    sdSWC5   = sd_min(SWC5),
    meanSWC15 = mean(SWC15, na.rm = TRUE),
    sdSWC15   = sd(SWC15, na.rm = TRUE),
    meanSWC30 = mean(SWC30, na.rm = TRUE),
    meanST5 = mean_min(ST5),
    meanST15 = mean(ST15, na.rm = TRUE),
    meanST30 = mean(ST30, na.rm = TRUE),
    meanNEE = mean(NEE, na.rm = TRUE),
    meanGPP = mean(GPP, na.rm = TRUE),
    meanRECO = mean(RECO, na.rm = TRUE),
    sdReco = sd(RECO, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(DOY = yday(date),
         year = year(date))

# F3 report: days whose SWC5 / ST5 daily mean is dropped (1-23 half-hours), by year
f3_lost <- USWkg12_20_summary %>%
  group_by(year) %>%
  summarise(days = n(),
            SWC5_days_lost = sum(n_hh_SWC5 > 0 & n_hh_SWC5 < MIN_HH_PER_DAY),
            ST5_days_lost  = sum(n_hh_ST5  > 0 & n_hh_ST5  < MIN_HH_PER_DAY),
            either_lost    = sum((n_hh_SWC5 > 0 & n_hh_SWC5 < MIN_HH_PER_DAY) |
                                 (n_hh_ST5  > 0 & n_hh_ST5  < MIN_HH_PER_DAY)),
            SWC5_days_none = sum(n_hh_SWC5 == 0), ST5_days_none = sum(n_hh_ST5 == 0),
            .groups = "drop")
write_csv(f3_lost, "out/derived/tower_daily_min_halfhours_lost.csv")
message("F3 (>= ", MIN_HH_PER_DAY, " half-hours): days lost SWC5 ", sum(f3_lost$SWC5_days_lost),
        ", ST5 ", sum(f3_lost$ST5_days_lost))

write_csv(USWkg12_20_summary, "out/derived/USWkg12_20_summary.csv")
