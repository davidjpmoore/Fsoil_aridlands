# side_projects/fluxnet_pulse_sites/01_inventory/01_inventory.R
#
# Read-only inventory of the FLUXNET Shuttle snapshot (20 Sep 2026) held in the separate
# FLUXNET annual repository, for the Russ Scott and Marcy Litvak sites.
# Reads the extracted CSVs in place; copies nothing and writes nothing outside this folder.
# No model fitting. Prompt: logs/prompts/2026-12-15_side-fluxnet-inventory.md
#
# Run from the Fsoil_aridlands project root:
#   Rscript side_projects/fluxnet_pulse_sites/01_inventory/01_inventory.R

suppressPackageStartupMessages({
  library(dplyr); library(readr); library(tidyr); library(jsonlite)
})

FLUX_ROOT  <- path.expand("~/Research/R/fluxnet-annual-2026")
SNAPSHOT   <- "data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv"
EXTRACTED  <- "data/extracted"
OUT        <- "side_projects/fluxnet_pulse_sites/01_inventory"
SCRIPT     <- file.path(OUT, "01_inventory.R")
LISTED     <- c("US-CMW", "US-LS1", "US-LS2", "US-MtB", "US-SRG", "US-SRM", "US-Whs",
                "US-Wkg", "US-Mpj", "US-Seg", "US-Ses", "US-Vcm", "US-Vcp", "US-Wjs")
MISSING    <- -9999
QC_ONE     <- 1 - 1e-6        # a daily _QC of 1 (all half-hours measured or good-quality fill)
K48_TOL    <- 48 * 0.0005     # DD values carry 3 decimals: k/48 survives rounding to within this
WHOLE_FRAC <- 0.5             # screening: >= 50% of QC = 1 days on k/48 (chance is about 5%)
FLOOR_PP   <- 3               # screening: annual floor >= 3 pp from the site's median floor
MIN_DAYS_Y <- 200             # days needed for an annual 5th percentile
MIN_DAYS_MJ <- 40             # days needed for a May-June 5th percentile

stopifnot(dir.exists(FLUX_ROOT), dir.exists(OUT))
fx <- function(...) file.path(FLUX_ROOT, ...)
rel <- function(p) sub(paste0("^", FLUX_ROOT), "~/Research/R/fluxnet-annual-2026", p)
num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[!is.na(x) & x <= MISSING] <- NA; x }

commit <- system("git rev-parse --short HEAD", intern = TRUE)
dirty  <- length(system(paste("git status --porcelain --", SCRIPT), intern = TRUE)) > 0
if (dirty) warning("script has uncommitted changes; meta.json commit hash will not match")
flux_commit <- system(sprintf("git -C %s rev-parse --short HEAD", shQuote(FLUX_ROOT)), intern = TRUE)

write_meta <- function(file, inputs, notes) {
  m <- list(file = basename(file),
            run_time = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
            commit = commit, script = SCRIPT,
            inputs = inputs,
            source_repository = list(path = "~/Research/R/fluxnet-annual-2026",
                                     commit = flux_commit, access = "read-only"),
            notes = notes)
  write_json(m, paste0(file, ".meta.json"), auto_unbox = TRUE, pretty = TRUE)
}
out_csv <- function(df, name, inputs, notes) {
  f <- file.path(OUT, name)
  write_csv(df, f, na = "")
  write_meta(f, inputs, notes)
  message("wrote ", f, " (", nrow(df), " rows)")
}

# ---- Site list ------------------------------------------------------------------------
snap <- read_csv(fx(SNAPSHOT), show_col_types = FALSE, col_types = cols(.default = "c"))
pi_names <- function(names, roles) {
  n <- strsplit(names, ";")[[1]]; r <- strsplit(roles, ";")[[1]]
  paste(trimws(n[r == "PI"]), collapse = "; ")
}
snap <- snap %>% rowwise() %>%
  mutate(pis = pi_names(team_member_name, team_member_role)) %>% ungroup()
is_target_pi <- function(p) grepl("Litvak", p) | grepl("\\bRuss(ell)? Scott\\b", p)
sites <- snap %>%
  filter(site_id %in% LISTED | is_target_pi(pis)) %>%
  transmute(site_id, site_name, igbp, lat = location_lat, lon = location_long,
            pis, first_year, last_year, fluxnet_product_name,
            oneflux_code_version, product_source_network,
            listed_in_prompt = site_id %in% LISTED,
            scott_or_litvak_pi = is_target_pi(pis)) %>%
  arrange(desc(grepl("Scott", pis)), site_id)
stopifnot(all(LISTED %in% sites$site_id))
out_csv(sites, "item0_sites.csv", SNAPSHOT,
        paste("Sites in the 20 Sep 2026 snapshot listed in the prompt or with Russ/Russell Scott",
              "or Marcy Litvak as PI (team_member_role == 'PI'). The snapshot has",
              sum(sites$scott_or_litvak_pi), "such sites and no others; no 15th site was found."))

site_dir <- function(s) {
  d <- list.files(fx(EXTRACTED), pattern = paste0("^AMF_", s, "_FLUXNET_"), full.names = TRUE)
  stopifnot(length(d) == 1); d
}
site_file <- function(s, pat) {
  f <- list.files(site_dir(s), pattern = pat, full.names = TRUE)
  if (length(f) == 0) NA_character_ else f[1]
}

# BIFVARINFO in long form: one row per variable entry (GROUP_ID)
read_bifvar <- function(f) {
  if (is.na(f)) return(tibble())
  b <- read_csv(f, show_col_types = FALSE, col_types = cols(.default = "c"),
                locale = locale(encoding = "UTF-8"))
  b %>% filter(VARIABLE_GROUP == "GRP_VAR_INFO") %>%
    select(GROUP_ID, VARIABLE, DATAVALUE) %>%
    pivot_wider(names_from = VARIABLE, values_from = DATAVALUE, values_fn = function(x) paste(x, collapse = " | "))
}
oneflux_info <- function(f) {
  b <- read_csv(f, show_col_types = FALSE, col_types = cols(.default = "c"))
  g <- b %>% filter(VARIABLE_GROUP == "GRP_ONEFLUX")
  setNames(g$DATAVALUE, g$VARIABLE)
}

# ---- Item 1: products, versions, resolutions, paths -------------------------------------
item1 <- list()
for (s in sites$site_id) {
  fs <- list.files(site_dir(s), full.names = TRUE)
  for (f in fs) {
    b  <- basename(f)
    pr <- sub(paste0("^AMF_", s, "_FLUXNET_([A-Z0-9]+?)_.*$"), "\\1", b)
    res <- regmatches(b, regexpr("_(HH|HR|DD|WW|MM|YY)_", b))
    res <- if (length(res)) gsub("_", "", res) else NA_character_
    yrs <- regmatches(b, regexpr("[0-9]{4}-[0-9]{4}", b))
    ver <- regmatches(b, regexpr("v[0-9.]+_r[0-9]+", b))
    n   <- length(readLines(f, warn = FALSE)) - 1L
    first_ts <- last_ts <- NA_character_
    if (pr %in% c("FLUXMET", "ERA5")) {
      ts <- read_csv(f, col_select = 1, show_col_types = FALSE, col_types = cols(.default = "c"))[[1]]
      first_ts <- ts[1]; last_ts <- ts[length(ts)]
    }
    proc <- NA_character_; ofv <- NA_character_
    if (pr == "BIFVARINFO") {
      oi <- oneflux_info(f); proc <- unname(oi["PRODUCT_PROCESSING_DATE"])
      ofv <- unname(oi["PRODUCT_ONEFLUX_VERSION"])
    }
    item1[[length(item1) + 1]] <- tibble(
      site_id = s, product = pr, resolution = res, version = ver, years_in_name = yrs,
      n_rows = n, first_timestamp = first_ts, last_timestamp = last_ts,
      processing_date = proc, oneflux_version = ofv, size_bytes = file.size(f), path = rel(f))
  }
  for (r in c("HH", "HR", "WW")) {
    item1[[length(item1) + 1]] <- tibble(
      site_id = s, product = "FLUXMET", resolution = r, version = NA, years_in_name = NA,
      n_rows = NA, first_timestamp = NA, last_timestamp = NA, processing_date = NA,
      oneflux_version = NA, size_bytes = NA,
      path = "not present: the repository extracts DD, MM and YY only and deletes the zips")
  }
}
item1 <- bind_rows(item1)
out_csv(item1, "item1_products.csv", rel(fx(EXTRACTED)),
        paste("One row per extracted file per site, plus placeholder rows for resolutions not",
              "present locally (HH, HR, WW). BIF files have no resolution. processing_date and",
              "oneflux_version come from GRP_ONEFLUX in the BIFVARINFO file."))

# ---- Read DD (FLUXMET) per site -----------------------------------------------------------
DD_VARS <- c("TIMESTAMP", "P", "P_QC", "P_F", "P_F_QC", "P_ERA",
             "RECO_NT_VUT_REF", "RECO_DT_VUT_REF", "GPP_NT_VUT_REF", "GPP_DT_VUT_REF",
             "NEE_VUT_REF", "NEE_VUT_REF_QC", "NEE_CUT_REF", "NEE_CUT_REF_QC",
             "RECO_NT_CUT_REF", "RECO_DT_CUT_REF", "GPP_NT_CUT_REF", "GPP_DT_CUT_REF",
             "TS_F_MDS_1", "TS_F_MDS_1_QC",
             "SWC_F_MDS_1", "SWC_F_MDS_1_QC", "SWC_F_MDS_2", "SWC_F_MDS_2_QC",
             "SWC_F_MDS_3", "SWC_F_MDS_3_QC")
read_dd <- function(s) {
  f <- site_file(s, "_FLUXMET_DD_")
  hdr <- names(read_csv(f, n_max = 0, show_col_types = FALSE))
  d <- read_csv(f, col_select = any_of(DD_VARS), show_col_types = FALSE,
                col_types = cols(.default = "c"))
  d <- d %>% mutate(across(-TIMESTAMP, num),
                    date = as.Date(TIMESTAMP, "%Y%m%d"),
                    year = as.integer(format(date, "%Y")),
                    month = as.integer(format(date, "%m")))
  attr(d, "header") <- hdr
  d
}
dd <- setNames(lapply(sites$site_id, read_dd), sites$site_id)

# ---- Item 2: per-year fraction of days measured, from _QC ---------------------------------
QC_MAP <- tribble(
  ~quantity, ~value_col,          ~qc_col,
  "RECO",    "RECO_NT_VUT_REF",   "NEE_VUT_REF_QC",
  "GPP",     "GPP_NT_VUT_REF",    "NEE_VUT_REF_QC",
  "TS_1",    "TS_F_MDS_1",        "TS_F_MDS_1_QC",
  "SWC_1",   "SWC_F_MDS_1",       "SWC_F_MDS_1_QC",
  "P",       "P_F",               "P_F_QC",
  # supplementary: the CUT realisation (not requested; listed because US-Whs has empty VUT)
  "RECO (CUT, supplementary)", "RECO_NT_CUT_REF", "NEE_CUT_REF_QC",
  "GPP (CUT, supplementary)",  "GPP_NT_CUT_REF",  "NEE_CUT_REF_QC")
item2 <- list()
for (s in sites$site_id) {
  d <- dd[[s]]
  for (i in seq_len(nrow(QC_MAP))) {
    q <- QC_MAP[i, ]
    has_v <- q$value_col %in% names(d); has_q <- q$qc_col %in% names(d)
    v  <- if (has_v) d[[q$value_col]] else rep(NA_real_, nrow(d))
    qc <- if (has_q) d[[q$qc_col]] else rep(NA_real_, nrow(d))
    item2[[length(item2) + 1]] <- tibble(year = d$year, v = v, qc = qc) %>%
      group_by(year) %>%
      summarise(n_days = n(),
                frac_days_value_present = mean(!is.na(v)),
                frac_days_qc_eq_1 = if (has_q) mean(!is.na(qc) & qc >= QC_ONE) else NA_real_,
                frac_days_qc_ge_0.75 = if (has_q) mean(!is.na(qc) & qc >= 0.75) else NA_real_,
                frac_days_qc_ge_0.5 = if (has_q) mean(!is.na(qc) & qc >= 0.5) else NA_real_,
                frac_days_qc_eq_0 = if (has_q) mean(!is.na(qc) & qc == 0) else NA_real_,
                mean_qc = if (has_q) mean(qc, na.rm = TRUE) else NA_real_,
                .groups = "drop") %>%
      mutate(site_id = s, quantity = q$quantity, value_col = q$value_col,
             qc_col = q$qc_col, column_present = has_v, .before = 1)
  }
}
item2 <- bind_rows(item2) %>% mutate(across(where(is.double), ~ round(.x, 4)))
out_csv(item2, "item2_qc_by_year.csv", "FLUXMET_DD files of each site",
        paste("Per site, year and quantity. DD _QC is the fraction (0-1) of half-hours that were",
              "measured OR good-quality gap-fill (BIFVARINFO definition), so DD cannot separate",
              "measured from good-quality filled half-hours; that needs HH, which is not present",
              "locally. RECO and GPP have no _QC column; NEE_VUT_REF_QC is used for both. P uses",
              "P_F_QC (there is no raw P in DD). Several thresholds are reported; none is chosen.",
              "Rows marked supplementary report the CUT realisation, which was not requested."))

# ---- Item 3: variables present, with units ------------------------------------------------
ITEM3_VARS <- c("RECO_NT_VUT_REF", "RECO_DT_VUT_REF", "GPP_NT_VUT_REF", "GPP_DT_VUT_REF",
                "TS_F_MDS_1", "SWC_F_MDS_1", "SWC_F_MDS_2", "SWC_F_MDS_3", "P", "P_F", "P_ERA",
                # supplementary (not requested): NEE and the CUT realisations
                "NEE_VUT_REF", "NEE_CUT_REF", "RECO_NT_CUT_REF", "RECO_DT_CUT_REF",
                "GPP_NT_CUT_REF", "GPP_DT_CUT_REF")
item3 <- list(); bifv <- list()
for (s in sites$site_id) {
  hdr <- list(DD = attr(dd[[s]], "header"))
  for (r in c("MM", "YY")) {
    f <- site_file(s, paste0("_FLUXMET_", r, "_"))
    hdr[[r]] <- if (is.na(f)) character() else names(read_csv(f, n_max = 0, show_col_types = FALSE))
  }
  era <- site_file(s, "_ERA5_DD_")
  hdr_era <- names(read_csv(era, n_max = 0, show_col_types = FALSE))
  units <- list()
  for (r in c("DD", "MM", "YY")) {
    bv <- read_bifvar(site_file(s, paste0("_BIFVARINFO_", r, "_")))
    bifv[[paste(s, r)]] <- bv %>% mutate(site_id = s, resolution = r, .before = 1)
    units[[r]] <- bv
  }
  for (v in ITEM3_VARS) {
    u <- function(r) {
      b <- units[[r]]
      if (!nrow(b) || !"VAR_INFO_UNIT" %in% names(b)) return(NA_character_)
      x <- b$VAR_INFO_UNIT[b$VAR_INFO_VARNAME == v]
      if (length(x)) paste(unique(x), collapse = " | ") else NA_character_
    }
    dv <- if (v %in% names(dd[[s]])) dd[[s]][[v]] else NULL
    item3[[length(item3) + 1]] <- tibble(
      site_id = s, variable = v,
      in_DD = v %in% hdr$DD, in_MM = v %in% hdr$MM, in_YY = v %in% hdr$YY,
      in_ERA5_DD = v %in% hdr_era,
      in_HH = NA, # HH not present locally
      frac_DD_days_non_missing = if (is.null(dv)) NA_real_ else round(mean(!is.na(dv)), 4),
      unit_DD = u("DD"), unit_MM = u("MM"), unit_YY = u("YY"))
  }
}
item3 <- bind_rows(item3)
bifv  <- bind_rows(bifv)
out_csv(item3, "item3_variables.csv", "FLUXMET_DD/MM/YY, ERA5_DD and BIFVARINFO_DD/MM/YY files",
        paste("Presence of each variable by resolution, share of DD days with a non-missing value,",
              "and VAR_INFO_UNIT from BIFVARINFO. in_HH is NA because HH is not present locally.",
              "No file in any site carries raw P (P and P_QC); P_F and P_ERA are present.",
              "NEE and the CUT variables are supplementary (not requested): a column can be",
              "present with no non-missing values (US-Whs VUT)."))

# ---- Item 4: soil probe depths and sensors from BIF / BIFVARINFO --------------------------
soil <- bifv %>%
  filter(grepl("^(SWC|TS)_F_MDS_[0-9]+$", VAR_INFO_VARNAME), resolution == "DD") %>%
  transmute(site_id, variable = VAR_INFO_VARNAME, group_id = GROUP_ID,
            height_m = suppressWarnings(as.numeric(VAR_INFO_HEIGHT)),
            depth_cm = round(-100 * height_m, 1),
            sensor_model = VAR_INFO_MODEL, unit = VAR_INFO_UNIT,
            var_info_date = VAR_INFO_DATE, source = "BIFVARINFO_DD")
# Do the MM and YY BIFVARINFO files agree with DD?
chk <- bifv %>% filter(grepl("^(SWC|TS)_F_MDS_[0-9]+$", VAR_INFO_VARNAME)) %>%
  group_by(site_id, variable = VAR_INFO_VARNAME) %>%
  summarise(same_in_DD_MM_YY = n_distinct(paste(VAR_INFO_HEIGHT, VAR_INFO_MODEL, VAR_INFO_UNIT)) == 1,
            .groups = "drop")
soil <- soil %>% left_join(chk, by = c("site_id", "variable"))
# Any soil-related entries in the site BIF file?
bif_soil <- list()
for (s in sites$site_id) {
  b <- read_csv(site_file(s, "_FLUXNET_BIF_"), show_col_types = FALSE, col_types = cols(.default = "c"))
  h <- b %>% filter(grepl("SWC|SOIL|^TS|INST|SENSOR|DEPTH", VARIABLE_GROUP, ignore.case = TRUE) |
                    grepl("^(SWC|TS|SOIL)", VARIABLE, ignore.case = TRUE))
  if (nrow(h)) bif_soil[[s]] <- h %>% transmute(site_id = SITE_ID, variable = VARIABLE,
                                                group_id = GROUP_ID, bif_group = VARIABLE_GROUP,
                                                value = DATAVALUE, source = "BIF")
}
none <- setdiff(sites$site_id, soil$site_id)
item4 <- bind_rows(soil, bind_rows(bif_soil),
                   tibble(site_id = none, variable = "none",
                          source = "no SWC_F_MDS_* or TS_F_MDS_* in any BIFVARINFO or FLUXMET file")) %>%
  arrange(site_id, variable)
out_csv(item4, "item4_soil_sensors.csv", "BIFVARINFO_DD/MM/YY and BIF files",
        paste("One row per SWC_F_MDS_n and TS_F_MDS_n entry. depth_cm = -100 x VAR_INFO_HEIGHT.",
              "same_in_DD_MM_YY compares height, model and unit across the three BIFVARINFO files.",
              "The BIF files were searched for soil, sensor, instrument and depth groups; rows with",
              "source = BIF are what was found (none if absent). Sensor labels are reported as",
              "given; for US-Wkg the SWRC side project found the SWC_F_MDS_1 record matches a",
              "Hydraprobe (rain gauge 82) record, while BIFVARINFO labels it SWC-TDR."))

# ---- Item 5: share of annual P_F from gap-filling -----------------------------------------
yy_pqc <- bind_rows(lapply(sites$site_id, function(s) {
  f <- site_file(s, "_FLUXMET_YY_")
  y <- read_csv(f, col_select = any_of(c("TIMESTAMP", "P_F", "P_F_QC")), show_col_types = FALSE,
                col_types = cols(.default = "c"))
  tibble(site_id = s, year = as.integer(y$TIMESTAMP), P_F_YY = num(y$P_F), P_F_QC_YY = num(y$P_F_QC))
}))
item5 <- bind_rows(lapply(sites$site_id, function(s) {
  dd[[s]] %>% group_by(year) %>%
    summarise(n_days = n(),
              P_F_sum_mm = sum(P_F, na.rm = TRUE),
              P_ERA_sum_mm = sum(P_ERA, na.rm = TRUE),
              n_days_qc_lt_1 = sum(P_F_QC < QC_ONE, na.rm = TRUE),
              n_days_qc_eq_0 = sum(P_F_QC == 0, na.rm = TRUE),
              share_filled_lower = sum(P_F[P_F_QC == 0], na.rm = TRUE) / P_F_sum_mm,
              share_filled_weighted = sum(P_F * (1 - P_F_QC), na.rm = TRUE) / P_F_sum_mm,
              share_filled_upper = sum(P_F[P_F_QC < QC_ONE], na.rm = TRUE) / P_F_sum_mm,
              frac_qc0_days_P_F_eq_P_ERA = if (any(P_F_QC == 0, na.rm = TRUE))
                mean(abs(P_F - P_ERA)[P_F_QC == 0] < 0.01, na.rm = TRUE) else NA_real_,
              .groups = "drop") %>%
    mutate(site_id = s, .before = 1)
})) %>% left_join(yy_pqc, by = c("site_id", "year")) %>%
  mutate(across(where(is.double), ~ round(.x, 4)))
out_csv(item5, "item5_precip_gapfill_by_year.csv", "FLUXMET_DD and FLUXMET_YY files",
        paste("Raw P is not in any file, so the filled share is estimated from daily P_F and",
              "P_F_QC (fraction of half-hours measured or good-quality fill). lower = P_F on days",
              "with QC = 0 / annual P_F; upper = P_F on days with QC < 1 / annual P_F; weighted =",
              "sum(P_F x (1 - QC)) / annual P_F, which assumes rain is spread evenly within a",
              "day. The exact share needs HH. frac_qc0_days_P_F_eq_P_ERA checks that fully filled",
              "days equal P_ERA. P_F_YY and P_F_QC_YY are the annual values from the YY file."))

# ---- Item 6: SWC_F_MDS_1 flags ------------------------------------------------------------
swc_sites <- sites$site_id[sapply(sites$site_id, function(s) "SWC_F_MDS_1" %in% names(dd[[s]]))]
item6 <- bind_rows(lapply(swc_sites, function(s) {
  d <- dd[[s]] %>% transmute(year, month, v = SWC_F_MDS_1, qc = SWC_F_MDS_1_QC)
  y <- d %>% group_by(year) %>%
    summarise(n_days_valid = sum(!is.na(v)),
              n_days_qc1 = sum(!is.na(v) & qc >= QC_ONE),
              frac_qc1_days_on_k48 = {
                x <- v[!is.na(v) & qc >= QC_ONE]
                if (length(x)) mean(abs(x * 48 - round(x * 48)) < K48_TOL) else NA_real_ },
              min = suppressWarnings(min(v, na.rm = TRUE)),
              max = suppressWarnings(max(v, na.rm = TRUE)),
              n_days_lt_0 = sum(v < 0, na.rm = TRUE),
              n_days_gt_50 = sum(v > 50, na.rm = TRUE),
              floor_p05_annual = if (sum(!is.na(v)) >= MIN_DAYS_Y)
                unname(quantile(v, 0.05, na.rm = TRUE)) else NA_real_,
              n_days_MJ = sum(!is.na(v) & month %in% 5:6),
              floor_p05_MayJun = if (sum(!is.na(v) & month %in% 5:6) >= MIN_DAYS_MJ)
                unname(quantile(v[month %in% 5:6], 0.05, na.rm = TRUE)) else NA_real_,
              frac_days_qc_eq_0 = mean(!is.na(qc) & qc == 0),
              floor_p05_annual_qc1 = {
                x <- v[!is.na(v) & qc >= QC_ONE]
                if (length(x) >= MIN_DAYS_Y) unname(quantile(x, 0.05)) else NA_real_ },
              floor_p05_MayJun_qc1 = {
                x <- v[!is.na(v) & qc >= QC_ONE & month %in% 5:6]
                if (length(x) >= MIN_DAYS_MJ) unname(quantile(x, 0.05)) else NA_real_ },
              .groups = "drop") %>%
    mutate(min = ifelse(is.finite(min), min, NA), max = ifelse(is.finite(max), max, NA))
  med <- median(y$floor_p05_annual, na.rm = TRUE)
  y %>% mutate(site_id = s, .before = 1,
               site_median_floor_p05 = med,
               floor_minus_site_median = floor_p05_annual - med,
               floor_change_from_prev_year = floor_p05_annual - lag(floor_p05_annual),
               flag_whole_number = !is.na(frac_qc1_days_on_k48) & frac_qc1_days_on_k48 >= WHOLE_FRAC,
               flag_floor_step = !is.na(floor_minus_site_median) &
                 abs(floor_minus_site_median) >= FLOOR_PP,
               flag_out_of_range = n_days_lt_0 > 0 | n_days_gt_50 > 0) %>%
    select(site_id, year, everything())
})) %>% mutate(across(where(is.double), ~ round(.x, 3)))
out_csv(item6, "item6_swc1_flags_by_year.csv", "FLUXMET_DD files of sites with SWC_F_MDS_1",
        paste("SWC_F_MDS_1 (%) by year. Whole-number test: DD values have 3 decimals, so a daily",
              "mean of 48 whole-percent half-hours equals k/48 to within rounding; random values",
              "do so about 5% of the time. flag_whole_number = at least 50% of QC = 1 days on k/48.",
              "Floors are 5th percentiles of daily values (annual: >= 200 days; May-June: >= 40",
              "days). flag_floor_step = annual floor at least 3 pp from the site's median annual",
              "floor. Both thresholds are screening choices, not determinations. Floors include",
              "gap-filled days; the _qc1 floors use QC = 1 days only.",
              "flag_out_of_range = any day < 0 or > 50%."))

# ---- Item 7: does DD alone carry a daily pulse analysis? ----------------------------------
NEED <- c(P = "P_F", RECO = "RECO_NT_VUT_REF", GPP = "GPP_NT_VUT_REF",
          TS = "TS_F_MDS_1", SWC = "SWC_F_MDS_1")
unit_of <- function(s, v) {
  b <- bifv %>% filter(site_id == s, resolution == "DD", VAR_INFO_VARNAME == v)
  if (nrow(b) && "VAR_INFO_UNIT" %in% names(b)) b$VAR_INFO_UNIT[1] else NA_character_
}
item7 <- bind_rows(lapply(sites$site_id, function(s) {
  d <- dd[[s]]
  present <- sapply(NEED, function(v) v %in% names(d))
  all5 <- if (all(present)) complete.cases(d[, NEED]) else rep(FALSE, nrow(d))
  tibble(site_id = s, first_year = min(d$year), last_year = max(d$year), n_days = nrow(d),
         has_P_F = present[["P"]], has_RECO_NT = present[["RECO"]], has_GPP_NT = present[["GPP"]],
         has_TS_F_MDS_1 = present[["TS"]], has_SWC_F_MDS_1 = present[["SWC"]],
         has_all_five = all(present),
         n_days_all_five_non_missing = sum(all5),
         frac_days_all_five_non_missing = round(mean(all5), 4),
         has_raw_P = "P" %in% names(d),
         unit_RECO_NT_DD = unit_of(s, "RECO_NT_VUT_REF"),
         unit_GPP_NT_DD = unit_of(s, "GPP_NT_VUT_REF"),
         unit_P_F_DD = unit_of(s, "P_F"),
         unit_TS_DD = unit_of(s, "TS_F_MDS_1"),
         unit_SWC_DD = unit_of(s, "SWC_F_MDS_1"))
}))
out_csv(item7, "item7_dd_sufficiency.csv", "FLUXMET_DD and BIFVARINFO_DD files",
        paste("Whether the DD product alone carries daily P (P_F), RECO and GPP (NT_VUT_REF), TS",
              "(TS_F_MDS_1) and SWC (SWC_F_MDS_1), the share of days with all five non-missing, and",
              "the DD units from BIFVARINFO. has_raw_P is whether measured-only P is in DD."))

message("done")
