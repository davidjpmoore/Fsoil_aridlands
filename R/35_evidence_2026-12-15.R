# 35_evidence_2026-12-15.R --------------------------------------------------------
# EVIDENCE TABLE (Part 3b of logs/prompts/2026-12-15_final-data-fixes-and-moisture.md).
# Not called by run_all.R; changes no production output. Everything is on the fixed data
# (F1-F5) as written by the production pipeline at this commit.
#
# Reco, six moisture series (own days, and the days common to all six):
#   SWC5_production : tower SWC5 (Rule 11, F3), term (SWC/0.10)^a, cutoff grid 0.05-0.30
#   SWC5_rescaled   : tower SWC5 as delivered (no Rule 11; >= 24 half-hours), days
#                     2017-03-01..2018-12-31 mapped so their p05/p95 equal those of the
#                     other 2013-2020 days (side_projects/swc5_treatments); as above
#   SWC5_met        : met-station 5 cm (gitignored source); as above
#   H (production)  : two-probe index, (max(H, 0.01)/H_ref)^a, grid 0.05-0.95 (D1)
#   R, M            : W_RG82 and W_MET alone, same form with their own median as reference
#   Settings as 07/07b: a in [0, 3], n >= 1e-4 uncapped, 20 starts; LOYO CV (Mean, P-NP);
#   nested LOYO CV for the threshold (cutoff re-selected per fold).
# Rsoil, three chamber series (F1, F2, F5 applied; Rule 13 on the ports used):
#   P0 pooled : every reporting probe of ports 1-3, 5-7 (the pre-D2 averaging)
#   P1 paired : production (D2); must reproduce 14
#   P2 paired, VWC as per-port relative wetness W_i = (VWC_i - p01_i)/(p99_i - p01_i),
#      optimum theta_W = mean over ports of the W equivalent of 0.10 (PI 2026-12-15)
#   Settings as 14 (bounds style "12"): Fref [0,5], c4 [-35, c4_max], b4 [0,0.2], n [0, Inf),
#   30 starts, seed 2025; c4_max = 1/max((theta - x)^2) per series (Rule 6); grid 0.05-0.30
#   (P0, P1), 0.05-0.95 on W (P2); warm-start CV as 14; nested threshold CV.
# Shape-free multipliers (one figure, a panel per series): All-days fit, script 31 logic via
#   side_projects/common/shapefree_multipliers.R; VWC series 0.02 bins, reference 0.10;
#   W series 0.05 bins, reference at the series' reference value.
#
# Run from the project root after the production pipeline:
#   Rscript R/35_evidence_2026-12-15.R
# Outputs: review/evidence_2026-12-15/ (tables, figure); daily series with met-station
# values are written to the gitignored out/ folder only.

source("R/00_setup.R")
source("R/000_figure_style.R")
source("side_projects/common/shapefree_multipliers.R")
OUT <- "review/evidence_2026-12-15"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
YEARS <- 2013:2020

# ==================================================================================
# A. Reco
# ==================================================================================
ys <- read_csv("out/derived/years_sum1_DM.csv", show_col_types = FALSE) %>% mutate(date = as.Date(date))
hsc <- read_csv("out/derived/reco_moisture_index_scaling.csv", show_col_types = FALSE)
H_REF <- hsc$H_ref[1]
GPPMAX_E <- max(ys$meanGPP, na.rm = TRUE)                           # Rule 4

# Rescaled tower SWC5: as delivered, daily mean with >= 24 half-hours (F3)
tower_files <- c(
  "data/AddedPartionedCflux_US-Wkg_HH_201212312330_201812312330.csv",
  "data/Wkg_Ameriflux_2017-2020 with added partitioning/GapfilledPartitionedFluxes_US-Wkg_HH_201812312330_201912312330.csv",
  "data/Wkg_Ameriflux_2017-2020 with added partitioning/GapfilledPartitionedFluxes_US-Wkg_HH_201912312330_202012302330.csv")
hh <- bind_rows(lapply(tower_files, read_csv, na = c("NaN", "-9999"), show_col_types = FALSE,
                       col_types = cols(.default = "c"))) %>%
  transmute(start = ymd_hm(TIMESTAMP_START), swc = as.numeric(SWC_1_1_1), st5 = as.numeric(TS_1_1_1))
F2_ST5_MAX <- max(hh$st5[year(hh$start) %in% 2017:2020], na.rm = TRUE)
deliv <- hh %>% mutate(date = as_date(start)) %>% group_by(date) %>%
  summarise(SWC5_delivered = if (sum(is.finite(swc)) >= 24) mean(swc, na.rm = TRUE) else NA_real_, .groups = "drop")
SUSPECT <- as.Date(c("2017-03-01", "2018-12-31"))
daily <- tibble(date = seq(as.Date("2013-01-01"), as.Date("2020-12-31"), by = "day")) %>%
  left_join(select(ys, date, meanSWC5, meanSWC5_met, W_RG82, W_MET, meanH), by = "date") %>%
  left_join(deliv, by = "date") %>% mutate(suspect = date >= SUSPECT[1] & date <= SUSPECT[2])
q_rest <- quantile(daily$SWC5_delivered[!daily$suspect], c(0.05, 0.95), na.rm = TRUE)
q_susp <- quantile(daily$SWC5_delivered[daily$suspect],  c(0.05, 0.95), na.rm = TRUE)
rs_slope <- unname((q_rest[2] - q_rest[1]) / (q_susp[2] - q_susp[1]))
daily <- daily %>% mutate(SWC5_rescaled = ifelse(suspect, q_rest[[1]] + (SWC5_delivered - q_susp[[1]]) * rs_slope,
                                                 SWC5_delivered))
write_csv(tibble(quantity = c("p05_rest", "p95_rest", "p05_suspect_delivered", "p95_suspect_delivered", "slope"),
                 value = c(q_rest, q_susp, rs_slope)), file.path(OUT, "A_rescaling_parameters.csv"))
write_csv(daily, "out/derived/evidence_reco_daily_series.csv")       # contains met values: not committed

ref_of <- function(v) median(v[year(daily$date) %in% YEARS], na.rm = TRUE)
RSER <- list(
  SWC5_production = list(col = "meanSWC5",      scale = 100, ref = 0.10, floor = NA, grid = seq(0.05, 0.30, 0.01), unit = "VWC"),
  SWC5_rescaled   = list(col = "SWC5_rescaled", scale = 100, ref = 0.10, floor = NA, grid = seq(0.05, 0.30, 0.01), unit = "VWC"),
  SWC5_met        = list(col = "meanSWC5_met",  scale = 100, ref = 0.10, floor = NA, grid = seq(0.05, 0.30, 0.01), unit = "VWC"),
  H               = list(col = "meanH",  scale = 1, ref = H_REF,                floor = 0.01, grid = seq(0.05, 0.95, 0.01), unit = "W"),
  R               = list(col = "W_RG82", scale = 1, ref = ref_of(daily$W_RG82), floor = 0.01, grid = seq(0.05, 0.95, 0.01), unit = "W"),
  M               = list(col = "W_MET",  scale = 1, ref = ref_of(daily$W_MET),  floor = 0.01, grid = seq(0.05, 0.95, 0.01), unit = "W"))
stopifnot(abs(RSER$H$ref - median(daily$meanH, na.rm = TRUE)) < 1e-12)

base <- ys %>% filter(year(date) %in% YEARS) %>%
  transmute(date, year = year(date), meanRECO, GPP = meanGPP, T = meanST5, GPPmax = GPPMAX_E,
            pulse = max_pulse_duration > 0) %>%
  filter(is.finite(meanRECO), is.finite(GPP), is.finite(T), !is.na(pulse))
reco_data <- function(sp) base %>% left_join(select(daily, date, Zraw = all_of(sp$col)), by = "date") %>%
  mutate(Z = Zraw / sp$scale, Xr = if (is.na(sp$floor)) Z / sp$ref else pmax(Z, sp$floor) / sp$ref) %>%
  filter(is.finite(Z))
own <- lapply(RSER, reco_data)
common_dates <- Reduce(intersect, lapply(own, function(d) as.character(d$date)))

fit1 <- function(d) fit_nlsLM_multistart(reco_formula, d, reco_draw_start, RECO_LOWER, RECO_UPPER)
select_cutoff <- function(d, grid) {
  best <- NULL
  for (c0 in grid) {
    lo <- d[d$Z < c0, ]; hi <- d[d$Z >= c0, ]
    if (nrow(lo) < RECO_THR_MIN_N || nrow(hi) < RECO_THR_MIN_N) next
    f_lo <- try(fit1(lo), silent = TRUE); f_hi <- try(fit1(hi), silent = TRUE)
    if (inherits(f_lo, "try-error") || inherits(f_hi, "try-error")) next
    r <- rmse(d$meanRECO, ifelse(d$Z >= c0, reco_predict(coef(f_hi), d), reco_predict(coef(f_lo), d)))
    if (is.finite(r) && (is.null(best) || r < best$rmse)) best <- list(cutoff = c0, rmse = r, lo = f_lo, hi = f_hi)
  }
  best
}
fit_structure <- function(d, st, grid) {
  if (st == "Mean") { f <- fit1(d)
    return(list(predict = function(nd) reco_predict(coef(f), nd), k = 4, comps = list(All = f), cutoff = NA)) }
  if (st == "P-NP") { fn <- fit1(d[!d$pulse, ]); fp <- fit1(d[d$pulse, ])
    return(list(predict = function(nd) ifelse(nd$pulse, reco_predict(coef(fp), nd), reco_predict(coef(fn), nd)),
                k = 8, comps = list(NonPulse = fn, Pulse = fp), cutoff = NA)) }
  s <- select_cutoff(d, grid)
  list(predict = function(nd) ifelse(nd$Z >= s$cutoff, reco_predict(coef(s$hi), nd), reco_predict(coef(s$lo), nd)),
       k = 9, comps = list(Below = s$lo, Above = s$hi), cutoff = s$cutoff)
}
r_metrics <- list(); r_params <- list(); r_folds <- list()
for (sn in names(RSER)) for (ds in c("own days", "common days")) {
  sp <- RSER[[sn]]
  d <- if (ds == "own days") own[[sn]] else filter(own[[sn]], as.character(date) %in% common_dates)
  for (st in c("Mean", "P-NP", "Threshold")) {
    message(format(Sys.time(), "%H:%M:%S"), "  Reco ", sn, " | ", ds, " | ", st)
    full <- fit_structure(d, st, sp$grid); p <- full$predict(d)
    oof <- rep(NA_real_, nrow(d)); fl <- list()
    for (yr in sort(unique(d$year))) {
      te <- d$year == yr; fs <- fit_structure(d[!te, ], st, sp$grid); oof[te] <- fs$predict(d[te, ])
      fl[[length(fl) + 1]] <- tibble(series = sn, days = ds, model = st, year = yr, cutoff = fs$cutoff,
                                     test_rmse = rmse(d$meanRECO[te], oof[te]), n_test = sum(te))
    }
    fl <- bind_rows(fl); r_folds[[length(r_folds) + 1]] <- fl
    pr <- bind_rows(lapply(names(full$comps), function(cn) fit_params_row(full$comps[[cn]], cn, RECO_LOWER, RECO_UPPER))) %>%
      mutate(flux = "Reco", series = sn, days = ds, structure = st, .before = 1)
    r_params[[length(r_params) + 1]] <- pr
    r_metrics[[length(r_metrics) + 1]] <- tibble(
      flux = "Reco", series = sn, days = ds, model = st, N = nrow(d), k = full$k,
      moisture_unit = sp$unit, moisture_ref = sp$ref, cutoff = full$cutoff,
      RMSE = rmse(d$meanRECO, p), R2 = r2_nse(d$meanRECO, p), MBE = mbe(d$meanRECO, p),
      AIC = aic_ls(sum((d$meanRECO - p)^2), nrow(d), full$k),
      CV_RMSE = mean(fl$test_rmse),
      CV_note = if (st == "Threshold") "nested LOYO (cutoff re-selected per fold)" else "LOYO refit",
      fold_cutoffs = if (st == "Threshold") paste(sprintf("%d:%.2f", fl$year, fl$cutoff), collapse = " ") else NA_character_,
      pulse_share_obs = sum(d$meanRECO[d$pulse]) / sum(d$meanRECO),
      pulse_share_pred = sum(p[d$pulse]) / sum(p),
      params_at_bound = paste(paste0(pr$model, ":", pr$at_bound)[pr$at_bound != ""], collapse = " "))
  }
}

# ==================================================================================
# B. Rsoil
# ==================================================================================
RAW <- "data/KN_soil_resp17_20_longHead.csv"
PORTS <- c(1:3, 5:7)                                                 # F5
raw <- read.csv(RAW, header = TRUE, na.strings = c("NaN", "NA", ""), stringsAsFactors = FALSE)
cn <- names(raw)
col_of <- function(i, what) {
  pat <- switch(what, R = sprintf("^Port\\.%d[Ss]oil\\.(Resp|resp)", i),
                V = sprintf("^Por(t\\.)?%dVWC$", i), T = sprintf("^Port\\.%dSoil\\.Temp", i))
  hit <- grep(pat, cn, value = TRUE); stopifnot(length(hit) == 1); hit
}
rec <- raw %>% filter(!is.na(DOY)) %>%
  mutate(Year4 = ifelse(Year > 1900, as.integer(Year), as.integer(Year + 2000)),
         date = as.Date(ymd(paste0(Year4, "0101")) + days(as.integer(floor(DOY)) - 1)),   # F1
         rec_id = row_number())
for (i in PORTS) {
  rec[[paste0("Rsoil", i)]] <- ifelse(rec[[col_of(i, "R")]] < 0, NA, rec[[col_of(i, "R")]])
  rec[[paste0("VWC", i)]]   <- rec[[col_of(i, "V")]]
  rec[[paste0("Tsoil", i)]] <- rec[[col_of(i, "T")]]
}
# F2 (port 4 already absent, so never among the other ports)
Tm <- as.matrix(rec[, paste0("Tsoil", PORTS)])
f2 <- bind_rows(lapply(seq_along(PORTS), function(k) {
  med <- apply(Tm[, -k, drop = FALSE], 1, function(r) if (all(is.na(r))) NA_real_ else median(r, na.rm = TRUE))
  hot <- is.finite(Tm[, k]) & Tm[, k] > 60; dev <- is.finite(Tm[, k]) & is.finite(med) & abs(Tm[, k] - med) > 10
  rec[[paste0("Tsoil", PORTS[k])]][hot | dev] <<- NA
  tibble(port = PORTS[k], readings = sum(is.finite(Tm[, k])), above_60C = sum(hot), over_10C_from_median = sum(dev),
         masked = sum(hot | dev), max_before = max(Tm[, k], na.rm = TRUE))
}))
f2_prod <- read_csv("out/derived/chamber_tsoil_mask_counts.csv", show_col_types = FALSE)
stopifnot(all(f2$masked == f2_prod$masked))
write_csv(mutate(f2, tower_ST5_halfhourly_max_2017_2020 = F2_ST5_MAX), file.path(OUT, "F2_tsoil_mask_by_port.csv"))

long <- bind_rows(lapply(PORTS, function(i) tibble(rec_id = rec$rec_id, date = rec$date, port = i,
  Rsoil = rec[[paste0("Rsoil", i)]], VWC = rec[[paste0("VWC", i)]], Tsoil = rec[[paste0("Tsoil", i)]])))
pq <- long %>% filter(is.finite(VWC)) %>% group_by(port) %>%
  summarise(p01 = quantile(VWC, 0.01), p99 = quantile(VWC, 0.99), n_records = n(), .groups = "drop") %>%
  mutate(W_at_0.10 = (0.10 - p01) / (p99 - p01))
write_csv(pq, file.path(OUT, "B_port_VWC_percentiles.csv"))
THETA_W <- mean(pq$W_at_0.10)
long <- long %>% left_join(select(pq, port, p01, p99), by = "port") %>% mutate(W = (VWC - p01) / (p99 - p01))

ysp <- ys %>% transmute(date, meanGPP,
  pulse = !is.na(days_since_rain_event) & !is.na(max_pulse_duration) & days_since_rain_event < max_pulse_duration)
build_pooled <- function(dat) {                     # each variable averaged over its own reporting probes
  dat %>% group_by(rec_id, date) %>%
    summarise(Rsoil = mean(Rsoil, na.rm = TRUE), X = mean(VWC, na.rm = TRUE), Tsoil = mean(Tsoil, na.rm = TRUE),
              nR = sum(is.finite(Rsoil)), .groups = "drop") %>%
    mutate(across(c(Rsoil, X, Tsoil), ~ ifelse(is.nan(.x), NA, .x)))
}
build_paired <- function(dat, xvar) {
  dat %>% group_by(rec_id, date) %>%
    summarise(Rsoil = mean(Rsoil, na.rm = TRUE), X = mean(.data[[xvar]], na.rm = TRUE), Tsoil = mean(Tsoil, na.rm = TRUE),
              .groups = "drop") %>% mutate(across(c(Rsoil, X, Tsoil), ~ ifelse(is.nan(.x), NA, .x)))
}
to_daily <- function(per_rec, used) {
  ports_d <- used %>% filter(is.finite(Rsoil)) %>% group_by(date) %>% summarise(ports = n_distinct(port), .groups = "drop")
  per_rec %>% group_by(date) %>%
    summarise(meanRsoil = mean(Rsoil, na.rm = TRUE), x = mean(X, na.rm = TRUE), meanTsoil = mean(Tsoil, na.rm = TRUE), .groups = "drop") %>%
    mutate(across(c(meanRsoil, x, meanTsoil), ~ ifelse(is.nan(.x), NA, .x))) %>%
    left_join(ports_d, by = "date") %>% mutate(ports = coalesce(ports, 0L)) %>%
    filter(!(ports >= 1 & ports < 2))                                    # Rule 13
}
paired <- long %>% filter(is.finite(Rsoil), is.finite(VWC), is.finite(Tsoil))
rseries <- list(P0 = to_daily(build_pooled(long), long),
                P1 = to_daily(build_paired(paired, "VWC"), paired),
                P2 = to_daily(build_paired(paired, "W"), paired))
rseries <- lapply(rseries, function(s) s %>% left_join(ysp, by = "date") %>%
  filter(is.finite(meanRsoil), is.finite(x), is.finite(meanTsoil), is.finite(meanGPP)))
prod_ch <- read_csv("out/derived/All_summary_chamber.csv", show_col_types = FALSE) %>% mutate(date = as.Date(date))
chk <- prod_ch %>% inner_join(rseries$P1, by = "date") %>%
  summarise(days_production = sum(is.finite(prod_ch$meanRsoil) & is.finite(prod_ch$meanSWC) & is.finite(prod_ch$meanTsoil) & is.finite(prod_ch$meanGPP)),
            days_P1 = nrow(rseries$P1), days_joined = n(),
            max_abs_diff_Rsoil = max(abs(meanRsoil.x - meanRsoil.y)), max_abs_diff_SWC = max(abs(meanSWC - x)),
            max_abs_diff_Tsoil = max(abs(meanTsoil.x - meanTsoil.y)))
write_csv(chk, file.path(OUT, "B_P1_rebuild_check.csv"))
stopifnot(chk$days_P1 == chk$days_joined, chk$max_abs_diff_Rsoil < 1e-9, chk$max_abs_diff_SWC < 1e-9)
kept <- bind_rows(lapply(names(rseries), function(sn) { s <- rseries[[sn]]
  tibble(series = sn, days = nrow(s), pulse_days = sum(s$pulse), mean_ports = mean(s$ports),
         days_2_ports = sum(s$ports == 2), x_min = min(s$x), x_max = max(s$x)) }))
write_csv(kept, file.path(OUT, "B_days_and_ports.csv"))

form_a <- meanRsoil ~ Fref * ((meanGPP / GPPmax + n) / (1 + n)) * (1 - c4 * (theta - x)^2) * exp(b4 * meanTsoil)
pred_a <- function(co, d) pmax(with(d, co[["Fref"]] * ((meanGPP / GPPmax + co[["n"]]) / (1 + co[["n"]])) *
                                          (1 - co[["c4"]] * (theta - x)^2) * exp(co[["b4"]] * meanTsoil)), 0)
run_rsoil <- function(sn, s, theta, grid) {
  c4max <- 1 / max((theta - s$x)^2)                                  # Rule 6, recomputed
  s <- s %>% mutate(GPPmax = max(meanGPP), theta = theta, year = year(date))   # as 14 (max over its days)
  LO <- c(Fref = 0, c4 = -35, b4 = 0, n = 0); UP <- c(Fref = 5, c4 = c4max, b4 = 0.2, n = Inf)
  fit_ms <- function(df, hint = NULL) {
    set.seed(2025); starts <- list()
    if (!is.null(hint)) starts[[1]] <- pmin(pmax(hint[names(LO)], LO), UP)
    while (length(starts) < 30) starts[[length(starts) + 1]] <-
      c(Fref = runif(1, 0.2, 2), c4 = runif(1, -20, 20), b4 = runif(1, 0.005, 0.08), n = runif(1, 0.01, 0.8))
    best <- NULL
    for (st in starts) { st <- pmin(pmax(st, LO), UP)
      f <- try(nlsLM(form_a, data = df, start = as.list(st), lower = LO, upper = UP, control = nls.lm.control(maxiter = 1000)), silent = TRUE)
      if (!inherits(f, "try-error") && (is.null(best) || sum(residuals(f)^2) < sum(residuals(best)^2))) best <- f }
    best
  }
  warm <- function(df, fit) { f <- try(nlsLM(form_a, data = df, start = as.list(coef(fit)), lower = LO, upper = UP,
                                             control = nls.lm.control(maxiter = 500)), silent = TRUE)
    if (inherits(f, "try-error")) NULL else f }
  thr_fit <- function(df, c0, hint) { lo <- df[df$x < c0, ]; hi <- df[df$x >= c0, ]
    if (nrow(lo) < 20 || nrow(hi) < 20) return(NULL); list(c0 = c0, lo = fit_ms(lo, hint), hi = fit_ms(hi, hint)) }
  thr_pred <- function(t, df) ifelse(df$x >= t$c0, pred_a(coef(t$hi), df), pred_a(coef(t$lo), df))
  yrs <- sort(unique(s$year))
  f_All <- fit_ms(s); f_NP <- fit_ms(s[!s$pulse, ]); f_P <- fit_ms(s[s$pulse, ])
  p_All <- pred_a(coef(f_All), s); p_PN <- ifelse(s$pulse, pred_a(coef(f_P), s), pred_a(coef(f_NP), s))
  best <- NULL; best_r <- Inf
  for (c0 in grid) { t <- thr_fit(s, c0, coef(f_All)); if (is.null(t)) next
    r <- rmse(s$meanRsoil, thr_pred(t, s)); if (is.finite(r) && r < best_r) { best <- t; best_r <- r } }
  p_Thr <- thr_pred(best, s)
  cv_all <- mean(sapply(yrs, function(y) { f <- warm(s[s$year != y, ], f_All); if (is.null(f)) NA else
    rmse(s$meanRsoil[s$year == y], pred_a(coef(f), s[s$year == y, ])) }), na.rm = TRUE)
  cv_pn <- mean(sapply(yrs, function(y) { tr <- s[s$year != y, ]; te <- s[s$year == y, ]
    fn <- warm(tr[!tr$pulse, ], f_NP); fp <- warm(tr[tr$pulse, ], f_P); if (is.null(fn) || is.null(fp)) return(NA)
    rmse(te$meanRsoil, ifelse(te$pulse, pred_a(coef(fp), te), pred_a(coef(fn), te))) }), na.rm = TRUE)
  folds <- bind_rows(lapply(yrs, function(y) {
    tr <- s[s$year != y, ]; te <- s[s$year == y, ]; hint <- coef(fit_ms(tr)); bt <- NULL; br <- Inf
    for (c0 in grid) { t <- thr_fit(tr, c0, hint); if (is.null(t)) next
      r <- rmse(tr$meanRsoil, thr_pred(t, tr)); if (is.finite(r) && r < br) { bt <- t; br <- r } }
    tibble(series = sn, model = "Threshold", year = y, cutoff = bt$c0, test_rmse = rmse(te$meanRsoil, thr_pred(bt, te)), n_test = nrow(te))
  }))
  prm <- bind_rows(fit_params_row(f_All, "All", LO, UP), fit_params_row(f_NP, "NonPulse", LO, UP), fit_params_row(f_P, "Pulse", LO, UP),
                   fit_params_row(best$lo, "Below", LO, UP), fit_params_row(best$hi, "Above", LO, UP)) %>%
    mutate(flux = "Rsoil", series = sn, days = "own days",
           structure = c("Mean", "P-NP", "P-NP", "Threshold", "Threshold"), .before = 1)
  atb <- function(st) { q <- prm[prm$structure == st, ]; paste(paste0(q$model, ":", q$at_bound)[q$at_bound != ""], collapse = " ") }
  obs <- s$meanRsoil
  met <- tibble(flux = "Rsoil", series = sn, days = "own days", model = c("Mean", "P-NP", "Threshold"), N = nrow(s), k = c(4, 8, 9),
    moisture_unit = ifelse(sn == "P2", "W", "VWC"), moisture_ref = theta, cutoff = c(NA, NA, best$c0),
    RMSE = c(rmse(obs, p_All), rmse(obs, p_PN), rmse(obs, p_Thr)),
    R2 = c(r2_nse(obs, p_All), r2_nse(obs, p_PN), r2_nse(obs, p_Thr)),
    MBE = c(mbe(obs, p_All), mbe(obs, p_PN), mbe(obs, p_Thr)),
    AIC = c(aic_ls(sum((obs - p_All)^2), nrow(s), 4), aic_ls(sum((obs - p_PN)^2), nrow(s), 8), aic_ls(sum((obs - p_Thr)^2), nrow(s), 9)),
    CV_RMSE = c(cv_all, cv_pn, mean(folds$test_rmse)),
    CV_note = c("warm-start LOYO refit (as 14)", "warm-start LOYO refit (as 14)", "nested LOYO (cutoff re-selected per fold)"),
    fold_cutoffs = c(NA, NA, paste(sprintf("%d:%.2f", folds$year, folds$cutoff), collapse = " ")),
    pulse_share_obs = sum(obs[s$pulse]) / sum(obs),
    pulse_share_pred = c(sum(p_All[s$pulse]) / sum(p_All), sum(p_PN[s$pulse]) / sum(p_PN), sum(p_Thr[s$pulse]) / sum(p_Thr)),
    params_at_bound = c(atb("Mean"), atb("P-NP"), atb("Threshold")), c4_max = c4max)
  list(metrics = met, params = prm, folds = folds, fit_all = f_All)
}
rspec <- list(P0 = list(theta = 0.10, grid = seq(0.05, 0.30, 0.01)), P1 = list(theta = 0.10, grid = seq(0.05, 0.30, 0.01)),
              P2 = list(theta = THETA_W, grid = seq(0.05, 0.95, 0.01)))
rres <- lapply(names(rspec), function(sn) { message(format(Sys.time(), "%H:%M:%S"), "  Rsoil ", sn)
  run_rsoil(sn, rseries[[sn]], rspec[[sn]]$theta, rspec[[sn]]$grid) })
names(rres) <- names(rspec)

metrics <- bind_rows(bind_rows(r_metrics), bind_rows(lapply(rres, `[[`, "metrics")))
params  <- bind_rows(bind_rows(r_params),  bind_rows(lapply(rres, `[[`, "params")))
folds   <- bind_rows(bind_rows(r_folds) %>% mutate(flux = "Reco", .before = 1),
                     bind_rows(lapply(rres, `[[`, "folds")) %>% mutate(flux = "Rsoil", days = "own days", .before = 1))
write_csv(metrics, file.path(OUT, "evidence_metrics.csv"))
write_csv(params,  file.path(OUT, "evidence_params.csv"))
write_csv(folds,   file.path(OUT, "evidence_cv_folds.csv"))
write_csv(tibble(series = names(RSER), moisture_ref = sapply(RSER, `[[`, "ref"), n_own_days = sapply(own, nrow),
                 n_common_days = length(common_dates)), file.path(OUT, "A_reco_series_days.csv"))

# Production check: P1 and H reproduce the production scripts
p14 <- read_csv("out/model_eval/chamber/14/params_metrics.csv", show_col_types = FALSE)
m15 <- read_csv("out/derived/metrics_RECO_15.csv", show_col_types = FALSE)
mpn <- read_csv("out/derived/metrics_RECO_PNP.csv", show_col_types = FALSE)
g <- function(fx, sn, m, col) metrics[[col]][metrics$flux == fx & metrics$series == sn & metrics$days == "own days" & metrics$model == m]
prod_chk <- tibble(
  check = c("Reco H Mean RMSE vs 07", "Reco H P-NP RMSE vs 07b", "Reco H Threshold RMSE vs 07", "Reco H Threshold nested CV vs 07",
            "Reco H Mean CV vs 07b", "Reco H P-NP CV vs 07b",
            "Rsoil P1 Mean RMSE vs 14", "Rsoil P1 P-NP RMSE vs 14", "Rsoil P1 Threshold RMSE vs 14", "Rsoil P1 Threshold nested CV vs 14",
            "Rsoil P1 Mean CV vs 14", "Rsoil P1 P-NP CV vs 14"),
  evidence = c(g("Reco", "H", "Mean", "RMSE"), g("Reco", "H", "P-NP", "RMSE"), g("Reco", "H", "Threshold", "RMSE"), g("Reco", "H", "Threshold", "CV_RMSE"),
               g("Reco", "H", "Mean", "CV_RMSE"), g("Reco", "H", "P-NP", "CV_RMSE"),
               g("Rsoil", "P1", "Mean", "RMSE"), g("Rsoil", "P1", "P-NP", "RMSE"), g("Rsoil", "P1", "Threshold", "RMSE"), g("Rsoil", "P1", "Threshold", "CV_RMSE"),
               g("Rsoil", "P1", "Mean", "CV_RMSE"), g("Rsoil", "P1", "P-NP", "CV_RMSE")),
  production = c(m15$RMSE[m15$model == "MeanAll"], mpn$RMSE[mpn$model == "PNP_Combined"], m15$RMSE[m15$model == "SwitchThr"],
                 m15$CV_RMSE_nested[m15$model == "SwitchThr"], mpn$CV_RMSE[mpn$model == "MeanAll"], mpn$CV_RMSE[mpn$model == "PNP_Combined"],
                 p14$RMSE[p14$model == "All_12"], p14$RMSE[p14$model == "PNP_Switch_12"], p14$RMSE[grepl("^ThresholdSwitch_12", p14$model)],
                 p14$CV_RMSE_YearBlock[grepl("^ThresholdSwitch_12", p14$model)], p14$CV_RMSE_YearBlock[p14$model == "All_12"],
                 p14$CV_RMSE_YearBlock[p14$model == "PNP_Switch_12"])) %>%
  mutate(abs_diff = abs(evidence - production), match_1e4 = abs_diff < 1e-4)
write_csv(prod_chk, file.path(OUT, "production_reproduction_check.csv"))
print(prod_chk, n = 20)

# ==================================================================================
# C. Shape-free multipliers: one figure, a panel per series (All days)
# ==================================================================================
lo_reco <- c(Fref = 0, n = 1e-4, b4 = 0); hi_reco <- c(Fref = 10, n = Inf, b4 = 0.2)
lo_rs <- c(Fref = 0, n = 0, b4 = 0); hi_rs <- c(Fref = 5, n = Inf, b4 = 0.2)
mult <- list(); curves <- list()
for (sn in names(RSER)) {
  sp <- RSER[[sn]]; d <- own[[sn]]
  w <- if (sp$unit == "VWC") 0.02 else 0.05
  b <- fit_binned_gen(tibble(y = d$meanRECO, GPP = d$GPP, T = d$T), d$Z, sp$ref, w, GPPMAX_E, lo_reco, hi_reco)
  mult[[sn]] <- mutate(b, flux = "Reco", series = sn, unit = sp$unit, ref_value = sp$ref, N = nrow(d))
  a <- params$a[params$flux == "Reco" & params$series == sn & params$days == "own days" & params$structure == "Mean"]
  gx <- seq(min(d$Z), max(d$Z), length.out = 200)
  curves[[sn]] <- tibble(flux = "Reco", series = sn, x = gx,
                         mult = (if (is.na(sp$floor)) gx / sp$ref else pmax(gx, sp$floor) / sp$ref)^a)
}
for (sn in names(rspec)) {
  s <- rseries[[sn]]; th <- rspec[[sn]]$theta; w <- if (sn == "P2") 0.05 else 0.02
  b <- fit_binned_gen(tibble(y = s$meanRsoil, GPP = s$meanGPP, T = s$meanTsoil), s$x, th, w, max(s$meanGPP), lo_rs, hi_rs)
  mult[[sn]] <- mutate(b, flux = "Rsoil", series = sn, unit = ifelse(sn == "P2", "W", "VWC"), ref_value = th, N = nrow(s))
  c4 <- coef(rres[[sn]]$fit_all)[["c4"]]; gx <- seq(min(s$x), max(s$x), length.out = 200)
  curves[[sn]] <- tibble(flux = "Rsoil", series = sn, x = gx, mult = (1 - c4 * (th - gx)^2))
}
mult <- bind_rows(mult); curves <- bind_rows(curves)
write_csv(mult, file.path(OUT, "C_shapefree_multipliers.csv"))
LAB <- c(SWC5_production = "Reco: tower SWC5 (VWC)", SWC5_rescaled = "Reco: tower SWC5 rescaled (VWC)",
         SWC5_met = "Reco: met station 5 cm (VWC)", H = "Reco: H, production (W)", R = "Reco: R = W_RG82 (W)",
         M = "Reco: M = W_MET (W)", P0 = "Rsoil: P0 pooled (VWC)", P1 = "Rsoil: P1 paired, production (VWC)",
         P2 = "Rsoil: P2 paired (W)")
lev <- names(LAB)
mult$panel <- factor(LAB[mult$series], LAB[lev]); curves$panel <- factor(LAB[curves$series], LAB[lev])
refs <- mult %>% distinct(panel, ref_value)
pC <- ggplot() +
  geom_hline(yintercept = 1, colour = "grey60", linetype = "dashed") +
  geom_vline(data = refs, aes(xintercept = ref_value), colour = "grey80") +
  geom_errorbar(data = mult, aes(x_mid, ymin = lo95, ymax = hi95), width = 0, colour = "grey30") +
  geom_point(data = mult, aes(x_mid, mult, shape = ref), size = 1.8, fill = "white") +
  geom_line(data = curves, aes(x, mult), colour = "#009E73", linewidth = 0.7) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), labels = c("binned multiplier (95% CI)", "reference bin (fixed at 1)")) +
  facet_wrap(~ panel, scales = "free", ncol = 3) +
  labs(x = "Moisture (VWC: volume fraction; W, H: relative wetness, dimensionless)",
       y = "Moisture multiplier (1 in the reference bin)", shape = NULL,
       title = "Shape-free moisture multipliers, all days, fixed data (F1-F5)",
       subtitle = paste0("Bins: 0.02 (VWC) or 0.05 (W, H), merged to >= 20 days; vertical line: reference value.\n",
                         "Green: fitted moisture term of the Mean model (Reco (x/ref)^a; Rsoil 1 - c4 (theta - x)^2).")) +
  theme_bw(base_size = 10) + theme(panel.grid = element_blank(), legend.position = "bottom")
ggsave(file.path(OUT, "C_shapefree_multipliers.png"), pC, width = 11, height = 10, dpi = 150, bg = "white")

# --- .meta.json -------------------------------------------------------------------------
commit <- system("git rev-parse --short HEAD", intern = TRUE)
for (f in list.files(OUT, full.names = TRUE, pattern = "\\.(csv|png)$"))
  jsonlite::write_json(list(file = f, run_time = format(file.mtime(f), "%Y-%m-%dT%H:%M:%S%z"), commit = commit,
    script = "R/35_evidence_2026-12-15.R",
    inputs = c("out/derived/years_sum1_DM.csv", "out/derived/reco_moisture_index_scaling.csv",
               "out/derived/All_summary_chamber.csv", "out/derived/chamber_tsoil_mask_counts.csv",
               "out/model_eval/chamber/14/params_metrics.csv", "out/derived/metrics_RECO_15.csv",
               "out/derived/metrics_RECO_PNP.csv", tower_files, paste(RAW, "(raw chamber)"),
               "met-station 5 cm via years_sum1_DM.csv (source gitignored; no met values in committed files)"),
    notes = "Evidence table, fixed data (F1-F5); production H and P1 must reproduce 07/07b/14 (production_reproduction_check.csv)."),
    paste0(f, ".meta.json"), auto_unbox = TRUE, pretty = TRUE)
message("done")
