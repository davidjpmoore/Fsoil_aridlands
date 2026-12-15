# side_projects/chamber_port_pairing/01_port_pairing.R
#
# EXPLORATORY (Part 2 of logs/prompts/2026-12-15_harmonised-swc-port-pairing.md). No production
# change. Chamber soil moisture paired by port.
#   2a port map check (report only)
#   2b daily chamber series: P0 production (out/derived/All_summary_chamber.csv, checked against a
#      rebuild from the raw file); P1 paired (port i kept in a record only when Rsoil_i, VWC_i and
#      Tsoil_i are all present); P2 paired with each port's VWC as relative wetness
#      W_i = (VWC_i - p01_i)/(p99_i - p01_i) over that port's whole record (DEFINED CHOICE).
#      Rule 13 (>= 2 ports with Rsoil per day) applied to the ports used. Dates as in 08
#      (date = Jan 1 + round(DOY) - 1).
#   2c Rsoil refits with the production 14 settings (form a, 30 starts, seed 2025, bounds style
#      "12": Fref [0,5], c4 [-35, c4_max], b4 [0,0.2], n [0, Inf); warm-start CV as in 14; cutoff
#      grid with nested CV). Fixed optimum theta = 0.10 VWC; for P2 (PI decision 2026-12-15)
#      theta_W = mean over ports of (0.10 - p01_i)/(p99_i - p01_i). c4_max per Rule 6 =
#      1/D^2 with D = largest |theta - x| over the series (P0 uses production's 35). Grid:
#      0.05-0.30 (P0, P1), 0.05-0.95 on W (P2).
#   2d shape-free multipliers (plot 01 logic of script 31): P1 on VWC (0.02 bins, ref 0.10), P2 on
#      W (0.05 bins, ref theta_W; PI decision 2026-12-15).
#
# Run from the project root:  Rscript side_projects/chamber_port_pairing/01_port_pairing.R

source("R/00_setup.R")
source("R/000_figure_style.R")
source("side_projects/common/shapefree_multipliers.R")

OUT  <- "side_projects/chamber_port_pairing/results"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
RAW  <- "data/KN_soil_resp17_20_longHead.csv"
PORTS <- 1:7
SEED <- 2025; NSTART <- 30; MIN_PORTS <- 2

# --- Raw records, as in 08 --------------------------------------------------------------
raw <- read.csv(RAW, header = TRUE, na.strings = c("NaN", "NA", ""), stringsAsFactors = FALSE)
cn <- names(raw)
col_of <- function(i, what) {
  pat <- switch(what, R = sprintf("^Port\\.%d[Ss]oil\\.(Resp|resp)", i),
                V = sprintf("^Por(t\\.)?%dVWC$", i), T = sprintf("^Port\\.%dSoil\\.Temp", i))
  hit <- grep(pat, cn, value = TRUE); stopifnot(length(hit) == 1); hit
}
rec <- raw %>%
  mutate(Year4 = ifelse(Year > 1900, as.integer(Year), as.integer(Year + 2000)),
         DOY_i = as.integer(round(DOY))) %>%
  filter(!(DOY_i == 366 & !leap_year(Year4))) %>%
  mutate(date = as.Date(ymd(paste0(Year4, "0101")) + days(DOY_i - 1)), rec_id = row_number())
for (i in PORTS) {
  rec[[paste0("Rsoil", i)]] <- ifelse(rec[[col_of(i, "R")]] < 0, NA, rec[[col_of(i, "R")]])   # 08: negatives -> NA
  rec[[paste0("VWC", i)]]   <- rec[[col_of(i, "V")]]
  rec[[paste0("Tsoil", i)]] <- rec[[col_of(i, "T")]]
}
rec <- rec %>% select(rec_id, date, DOY, matches("^(Rsoil|VWC|Tsoil)[1-7]$"))
long <- bind_rows(lapply(PORTS, function(i) tibble(rec_id = rec$rec_id, date = rec$date, port = i,
  Rsoil = rec[[paste0("Rsoil", i)]], VWC = rec[[paste0("VWC", i)]], Tsoil = rec[[paste0("Tsoil", i)]])))

ys <- read_csv("out/derived/years_sum1_DM.csv", show_col_types = FALSE) %>%
  transmute(date = as.Date(date), meanGPP, sum_R,
            pulse = !is.na(days_since_rain_event) & !is.na(max_pulse_duration) &
                    days_since_rain_event < max_pulse_duration)            # pulseIND, as in 08

# --- 2a: port map check -------------------------------------------------------------------
pres <- long %>% group_by(port) %>%
  summarise(records = n(), n_Rsoil = sum(is.finite(Rsoil)), n_VWC = sum(is.finite(VWC)), n_Tsoil = sum(is.finite(Tsoil)),
            all_three = sum(is.finite(Rsoil) & is.finite(VWC) & is.finite(Tsoil)),
            Rsoil_only = sum(is.finite(Rsoil) & !is.finite(VWC) & !is.finite(Tsoil)),
            Rsoil_without_VWC = sum(is.finite(Rsoil) & !is.finite(VWC)),
            Rsoil_without_Tsoil = sum(is.finite(Rsoil) & !is.finite(Tsoil)),
            VWC_and_Tsoil_without_Rsoil = sum(!is.finite(Rsoil) & is.finite(VWC) & is.finite(Tsoil)),
            first_date = min(date[is.finite(Rsoil) | is.finite(VWC)]), last_date = max(date[is.finite(Rsoil) | is.finite(VWC)]),
            .groups = "drop")
write_csv(pres, file.path(OUT, "2a_presence_by_port.csv"))

pday <- long %>% group_by(port, date) %>%
  summarise(Rsoil = mean(Rsoil, na.rm = TRUE), VWC = mean(VWC, na.rm = TRUE), Tsoil = mean(Tsoil, na.rm = TRUE), .groups = "drop") %>%
  mutate(across(c(Rsoil, VWC, Tsoil), ~ ifelse(is.nan(.x), NA, .x)))
wide <- function(v) pday %>% select(date, port, all_of(v)) %>% pivot_wider(names_from = port, values_from = all_of(v), names_prefix = paste0(v, "_")) %>% arrange(date)
corm <- function(v) { w <- wide(v); m <- cor(as.matrix(w[, -1]), use = "pairwise.complete.obs")
  as_tibble(m, rownames = "port") }
write_csv(corm("VWC"),   file.path(OUT, "2a_cor_daily_VWC.csv"))
write_csv(corm("Tsoil"), file.path(OUT, "2a_cor_daily_Tsoil.csv"))

# Rain response: event onsets = days with sum_R > 5 mm after a day with <= 5 mm.
# Rise = max daily VWC on the onset day and the next 2 days minus the daily VWC on the day before.
onsets <- ys %>% arrange(date) %>% filter(sum_R > 5, lag(sum_R, default = 0) <= 5,
                                          date >= min(rec$date), date <= max(rec$date)) %>% pull(date)
vw <- wide("VWC")
rise <- bind_rows(lapply(onsets, function(d0) {
  pre <- vw %>% filter(date == d0 - 1); post <- vw %>% filter(date >= d0, date <= d0 + 2)
  if (!nrow(pre) || !nrow(post)) return(NULL)
  tibble(onset = d0, port = PORTS,
         rise = sapply(PORTS, function(i) { c <- paste0("VWC_", i)
           if (!c %in% names(vw)) return(NA_real_)
           mx <- suppressWarnings(max(post[[c]], na.rm = TRUE)); if (!is.finite(mx)) NA_real_ else mx - pre[[c]] }))
}))
rise <- rise %>% group_by(onset) %>% mutate(others_median = sapply(seq_along(port), function(k) median(rise[-k], na.rm = TRUE))) %>% ungroup()
write_csv(rise, file.path(OUT, "2a_rain_event_VWC_rise_by_port.csv"))
rise_sum <- rise %>% filter(is.finite(rise)) %>% group_by(port) %>%
  summarise(events = n(), median_rise = median(rise), median_rise_other_ports = median(others_median, na.rm = TRUE),
            share_rise_ge_0.01 = mean(rise >= 0.01),
            share_others_rise_ge_0.01 = mean(others_median >= 0.01, na.rm = TRUE),
            r_with_others = suppressWarnings(cor(rise, others_median, use = "complete.obs")), .groups = "drop")
write_csv(rise_sum, file.path(OUT, "2a_rain_event_VWC_rise_summary.csv"))

# Does port i's Rsoil co-vary more with its own VWC/Tsoil than with other ports'? Record level.
# Two versions: raw record values, and within-day anomalies (record minus that port's daily mean),
# which remove the shared seasonal signal and keep diurnal co-variation.
rec_anom <- rec
for (v in grep("^(Rsoil|VWC|Tsoil)[1-7]$", names(rec), value = TRUE))
  rec_anom[[v]] <- rec[[v]] - ave(rec[[v]], rec$date, FUN = function(z) mean(z, na.rm = TRUE))
rv <- function(drv, src = rec) {
  m <- matrix(NA_real_, 7, 7, dimnames = list(paste0("Rsoil_", PORTS), paste0(drv, "_", PORTS)))
  for (i in PORTS) for (j in PORTS) {
    a <- src[[paste0("Rsoil", i)]]; b <- src[[paste0(drv, j)]]; ok <- is.finite(a) & is.finite(b)
    if (sum(ok) > 50) m[i, j] <- cor(a[ok], b[ok], method = "spearman")
  }
  m
}
own_vs <- bind_rows(lapply(c("VWC", "Tsoil"), function(drv) lapply(c("raw records", "within-day anomalies"), function(src) {
  m <- rv(drv, if (src == "raw records") rec else rec_anom)
  tibble(driver = drv, values = src, port = PORTS, rho_own = diag(m),
         rho_best_other = sapply(PORTS, function(i) max(m[i, -i], na.rm = TRUE)),
         best_other_port = sapply(PORTS, function(i) PORTS[-i][which.max(m[i, -i])]),
         own_is_highest = sapply(PORTS, function(i) isTRUE(m[i, i] >= max(m[i, -i], na.rm = TRUE))))
})))
write_csv(own_vs, file.path(OUT, "2a_Rsoil_own_vs_other_port_drivers.csv"))
write_csv(as_tibble(rv("VWC"), rownames = "Rsoil_port"), file.path(OUT, "2a_spearman_Rsoil_vs_VWC.csv"))
write_csv(as_tibble(rv("Tsoil"), rownames = "Rsoil_port"), file.path(OUT, "2a_spearman_Rsoil_vs_Tsoil.csv"))
write_csv(as_tibble(rv("VWC", rec_anom), rownames = "Rsoil_port"), file.path(OUT, "2a_spearman_Rsoil_vs_VWC_withinday.csv"))
write_csv(as_tibble(rv("Tsoil", rec_anom), rownames = "Rsoil_port"), file.path(OUT, "2a_spearman_Rsoil_vs_Tsoil_withinday.csv"))

pV <- pday %>% filter(is.finite(VWC)) %>% ggplot(aes(date, VWC)) + geom_line(linewidth = 0.25) +
  facet_wrap(~ paste("Port", port), ncol = 1) + labs(x = NULL, y = "Daily mean VWC (fraction)", title = "Chamber VWC by port") + theme_pub()
ggsave(file.path(OUT, "2a_VWC_by_port.png"), pV, width = 10, height = 12, dpi = SAVE_DPI_DIAG, bg = "white")

# --- 2b: daily series ------------------------------------------------------------------------
pq <- long %>% filter(is.finite(VWC)) %>% group_by(port) %>%
  summarise(p01 = quantile(VWC, 0.01), p99 = quantile(VWC, 0.99), n_records = n(), .groups = "drop") %>%
  mutate(W_at_0.10 = (0.10 - p01) / (p99 - p01))
write_csv(pq, file.path(OUT, "2b_port_VWC_percentiles.csv"))
THETA_W <- mean(pq$W_at_0.10)
long <- long %>% left_join(select(pq, port, p01, p99), by = "port") %>% mutate(W = (VWC - p01) / (p99 - p01))

build <- function(dat, xvar, ports_rule) {
  # record means over the ports kept, then daily means; Rule 13 on ports with Rsoil that day
  per_rec <- dat %>% group_by(rec_id, date) %>%
    summarise(Rsoil = mean(Rsoil, na.rm = TRUE), X = mean(.data[[xvar]], na.rm = TRUE),
              Tsoil = mean(Tsoil, na.rm = TRUE), .groups = "drop") %>%
    mutate(across(c(Rsoil, X, Tsoil), ~ ifelse(is.nan(.x), NA, .x)))
  ports_d <- dat %>% filter(is.finite(Rsoil)) %>% group_by(date) %>% summarise(ports = n_distinct(port), .groups = "drop")
  per_rec %>% group_by(date) %>%
    summarise(meanRsoil = mean(Rsoil, na.rm = TRUE), x = mean(X, na.rm = TRUE), meanTsoil = mean(Tsoil, na.rm = TRUE), .groups = "drop") %>%
    left_join(ports_d, by = "date") %>% mutate(ports = coalesce(ports, 0L)) %>%
    filter(!(ports >= 1 & ports < MIN_PORTS))
}
# P0 rebuild (all reporting probes, as in 08) to check the reading against production
p0_rebuild <- build(long, "VWC", "any")
p0_prod <- read_csv("out/derived/All_summary_chamber.csv", show_col_types = FALSE) %>% mutate(date = as.Date(date))
chk <- p0_prod %>% inner_join(p0_rebuild, by = "date") %>%
  summarise(days_prod = nrow(p0_prod), days_rebuild = nrow(p0_rebuild), days_joined = n(),
            max_abs_diff_Rsoil = max(abs(meanRsoil.x - meanRsoil.y), na.rm = TRUE),
            max_abs_diff_SWC = max(abs(meanSWC - x), na.rm = TRUE),
            max_abs_diff_Tsoil = max(abs(meanTsoil.x - meanTsoil.y), na.rm = TRUE))
write_csv(chk, file.path(OUT, "2b_P0_rebuild_check.csv"))
paired <- long %>% filter(is.finite(Rsoil), is.finite(VWC), is.finite(Tsoil))
series <- list(
  P0 = p0_prod %>% transmute(date, meanRsoil, x = meanSWC, meanTsoil) %>%
    left_join(select(p0_rebuild, date, ports), by = "date"),
  P1 = build(paired, "VWC", "paired"),
  P2 = build(paired, "W", "paired"))
series <- lapply(series, function(s) s %>% left_join(ys, by = "date") %>%
  filter(is.finite(meanRsoil), is.finite(x), is.finite(meanTsoil), is.finite(meanGPP)))
GPPMAX <- max(series$P0$meanGPP)                                      # Rule 4, as in 14
kept <- bind_rows(lapply(names(series), function(sn) {
  s <- series[[sn]]
  tibble(series = sn, days = nrow(s), pulse_days = sum(s$pulse), first = min(s$date), last = max(s$date),
         ports_1 = sum(s$ports == 1), ports_2 = sum(s$ports == 2), ports_3 = sum(s$ports == 3),
         ports_4 = sum(s$ports == 4), ports_5 = sum(s$ports == 5), ports_6 = sum(s$ports == 6),
         ports_7 = sum(s$ports == 7), mean_ports = mean(s$ports), x_min = min(s$x), x_max = max(s$x))
}))
write_csv(kept, file.path(OUT, "2b_days_and_ports.csv"))
daily_out <- bind_rows(lapply(names(series), function(sn) mutate(series[[sn]], series = sn)))
write_csv(daily_out, file.path(OUT, "2b_daily_series.csv"))                  # derived; not committed

# --- 2c: Rsoil refits, 14 settings --------------------------------------------------------
form_a <- meanRsoil ~ Fref * ((meanGPP / GPPmax + n) / (1 + n)) * (1 - c4 * (theta - x)^2) * exp(b4 * meanTsoil)
pred_a <- function(co, d) pmax(with(d, co[["Fref"]] * ((meanGPP / GPPmax + co[["n"]]) / (1 + co[["n"]])) *
                                          (1 - co[["c4"]] * (theta - x)^2) * exp(co[["b4"]] * meanTsoil)), 0)
run_series <- function(sn, s, theta, grid, c4max) {
  s <- s %>% mutate(GPPmax = GPPMAX, theta = theta, year = year(date))
  LO <- c(Fref = 0, c4 = -35, b4 = 0, n = 0); UP <- c(Fref = 5, c4 = c4max, b4 = 0.2, n = Inf)
  fit_ms <- function(df, hint = NULL) {
    set.seed(SEED)
    starts <- list()
    if (!is.null(hint)) starts[[1]] <- pmin(pmax(hint[names(LO)], LO), UP)
    while (length(starts) < NSTART) starts[[length(starts) + 1]] <-
      c(Fref = runif(1, 0.2, 2), c4 = runif(1, -20, 20), b4 = runif(1, 0.005, 0.08), n = runif(1, 0.01, 0.8))
    best <- NULL
    for (st in starts) {
      st <- pmin(pmax(st, LO), UP)
      f <- try(nlsLM(form_a, data = df, start = as.list(st), lower = LO, upper = UP,
                     control = nls.lm.control(maxiter = 1000)), silent = TRUE)
      if (!inherits(f, "try-error") && (is.null(best) || sum(residuals(f)^2) < sum(residuals(best)^2))) best <- f
    }
    best
  }
  warm <- function(df, fit) { f <- try(nlsLM(form_a, data = df, start = as.list(coef(fit)), lower = LO, upper = UP,
                                             control = nls.lm.control(maxiter = 500)), silent = TRUE)
    if (inherits(f, "try-error")) NULL else f }
  thr_fit <- function(df, c0, hint) {
    lo <- df[df$x < c0, ]; hi <- df[df$x >= c0, ]
    if (nrow(lo) < 20 || nrow(hi) < 20) return(NULL)
    list(c0 = c0, lo = fit_ms(lo, hint), hi = fit_ms(hi, hint))
  }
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
  cv_sub <- function(sub, fit) mean(sapply(yrs, function(y) { tr <- sub[sub$year != y, ]; te <- sub[sub$year == y, ]
    if (!nrow(te)) return(NA); f <- warm(tr, fit); if (is.null(f)) NA else rmse(te$meanRsoil, pred_a(coef(f), te)) }), na.rm = TRUE)
  cv_pn <- mean(sapply(yrs, function(y) { tr <- s[s$year != y, ]; te <- s[s$year == y, ]
    fn <- warm(tr[!tr$pulse, ], f_NP); fp <- warm(tr[tr$pulse, ], f_P); if (is.null(fn) || is.null(fp)) return(NA)
    rmse(te$meanRsoil, ifelse(te$pulse, pred_a(coef(fp), te), pred_a(coef(fn), te))) }), na.rm = TRUE)
  folds <- bind_rows(lapply(yrs, function(y) {
    tr <- s[s$year != y, ]; te <- s[s$year == y, ]; hint <- coef(fit_ms(tr))
    bt <- NULL; br <- Inf
    for (c0 in grid) { t <- thr_fit(tr, c0, hint); if (is.null(t)) next
      r <- rmse(tr$meanRsoil, thr_pred(t, tr)); if (is.finite(r) && r < br) { bt <- t; br <- r } }
    tibble(series = sn, year = y, cutoff = bt$c0, train_rmse = br, test_rmse = rmse(te$meanRsoil, thr_pred(bt, te)), n_test = nrow(te))
  }))
  aicf <- function(f) aic_ls(sum(residuals(f)^2), length(residuals(f)), 4)
  obs <- s$meanRsoil
  met <- tibble(series = sn, model = c("Mean", "P-NP switch", "SWC threshold", "NonPulse (NP days)", "Pulse (P days)"),
    N = c(nrow(s), nrow(s), nrow(s), sum(!s$pulse), sum(s$pulse)), theta = theta, c4_max = c4max,
    cutoff = c(NA, NA, best$c0, NA, NA),
    RMSE = c(rmse(obs, p_All), rmse(obs, p_PN), rmse(obs, p_Thr), NA, NA),
    R2 = c(r2_nse(obs, p_All), r2_nse(obs, p_PN), r2_nse(obs, p_Thr), NA, NA),
    MBE = c(mbe(obs, p_All), mbe(obs, p_PN), mbe(obs, p_Thr), NA, NA),
    AIC = c(aicf(f_All), aic_ls(sum((obs - p_PN)^2), nrow(s), 8), aic_ls(sum((obs - p_Thr)^2), nrow(s), 9), aicf(f_NP), aicf(f_P)),
    CV_RMSE = c(cv_all, cv_pn, mean(folds$test_rmse), cv_sub(s[!s$pulse, ], f_NP), cv_sub(s[s$pulse, ], f_P)),
    CV_note = c("warm-start refit (as 14)", "warm-start refit (as 14)", "nested: cutoff re-selected per fold",
                "NP days only (as 14)", "P days only (as 14)"),
    fold_cutoffs = c(NA, NA, paste(sprintf("%d:%.2f", folds$year, folds$cutoff), collapse = " "), NA, NA),
    pulse_share_obs = sum(obs[s$pulse]) / sum(obs),
    pulse_share_pred = c(sum(p_All[s$pulse]) / sum(p_All), sum(p_PN[s$pulse]) / sum(p_PN), sum(p_Thr[s$pulse]) / sum(p_Thr), NA, NA))
  prm <- bind_rows(
    fit_params_row(f_All, "All", LO, UP), fit_params_row(f_NP, "NonPulse", LO, UP), fit_params_row(f_P, "Pulse", LO, UP),
    fit_params_row(best$lo, sprintf("Below %.2f", best$c0), LO, UP), fit_params_row(best$hi, sprintf("At/above %.2f", best$c0), LO, UP)) %>%
    mutate(series = sn, .before = 1)
  list(metrics = met, params = prm, folds = folds)
}
specs <- list(
  P0 = list(theta = 0.10, grid = seq(0.05, 0.30, by = 0.01), c4max = 35),
  P1 = list(theta = 0.10, grid = seq(0.05, 0.30, by = 0.01)),
  P2 = list(theta = THETA_W, grid = seq(0.05, 0.95, by = 0.01)))
for (sn in c("P1", "P2")) { x <- series[[sn]]$x; specs[[sn]]$c4max <- 1 / max((specs[[sn]]$theta - x)^2) }
res <- lapply(names(specs), function(sn) { message(format(Sys.time(), "%H:%M:%S"), " 2c ", sn)
  run_series(sn, series[[sn]], specs[[sn]]$theta, specs[[sn]]$grid, specs[[sn]]$c4max) })
metrics <- bind_rows(lapply(res, `[[`, "metrics")); params <- bind_rows(lapply(res, `[[`, "params")); folds <- bind_rows(lapply(res, `[[`, "folds"))
write_csv(metrics, file.path(OUT, "2c_rsoil_metrics.csv"))
write_csv(params,  file.path(OUT, "2c_rsoil_params.csv"))
write_csv(folds,   file.path(OUT, "2c_rsoil_cv_folds.csv"))
options(width = 220); print(kept); print(chk); print(metrics %>% select(-CV_note), width = 220)

# --- 2d: shape-free multipliers --------------------------------------------------------------
lo_b <- c(Fref = 0, n = 0, b4 = 0); hi_b <- c(Fref = 5, n = Inf, b4 = 0.2)
mk <- function(sn, ref, width) bind_rows(lapply(c("All", "NonPulse", "Pulse"), function(m) {
  s <- series[[sn]]; s <- switch(m, All = s, NonPulse = s[!s$pulse, ], Pulse = s[s$pulse, ])
  d <- tibble(y = s$meanRsoil, GPP = s$meanGPP, T = s$meanTsoil)
  fit_binned_gen(d, s$x, ref, width, GPPMAX, lo_b, hi_b) %>% mutate(series = sn, model = m, N = nrow(s))
}))
bins <- bind_rows(mk("P1", 0.10, 0.02), mk("P2", THETA_W, 0.05))
write_csv(bins, file.path(OUT, "2d_binned_multipliers.csv"))
pD <- ggplot(bins, aes(x_mid, mult)) +
  geom_hline(yintercept = 1, colour = "grey60", linetype = "dashed") +
  geom_errorbar(aes(ymin = lo95, ymax = hi95), width = 0, colour = "grey30") +
  geom_point(aes(shape = ref), size = 2, fill = "white") + geom_line(linewidth = 0.3, colour = "grey40") +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), labels = c("binned multiplier (95% CI)", "reference bin (fixed at 1)")) +
  facet_grid(model ~ series, scales = "free", labeller = labeller(series = c(
    P1 = "P1 paired VWC (fraction); 0.02 bins, ref 0.10",
    P2 = sprintf("P2 paired relative wetness W; 0.05 bins, ref theta_W = %.3f", THETA_W)))) +
  labs(x = "Moisture (P1: VWC fraction; P2: W)", y = "Moisture multiplier (1 in the reference bin)", shape = NULL,
       title = "Rsoil: shape-free moisture effect with port-paired chamber moisture") +
  theme_bw(base_size = 10) + theme(panel.grid = element_blank(), legend.position = "bottom")
ggsave(file.path(OUT, "2d_binned_multipliers.png"), pD, width = 11, height = 9, dpi = 150, bg = "white")

# --- .meta.json -------------------------------------------------------------------------------
commit <- system("git rev-parse --short HEAD", intern = TRUE)
for (f in setdiff(list.files(OUT, full.names = TRUE, pattern = "\\.(csv|png)$"), file.path(OUT, "2b_daily_series.csv"))) {
  jsonlite::write_json(list(
    file = f, run_time = format(file.mtime(f), "%Y-%m-%dT%H:%M:%S%z"), commit = commit,
    script = "side_projects/chamber_port_pairing/01_port_pairing.R",
    inputs = c(paste(RAW, "(raw chamber file; not committed)"), "out/derived/All_summary_chamber.csv",
               "out/derived/years_sum1_DM.csv (GPP, rain, pulse labels)"),
    notes = "Exploratory, Part 2. P2 relative wetness and theta_W are defined choices (PI 2026-12-15)."),
    paste0(f, ".meta.json"), auto_unbox = TRUE, pretty = TRUE)
}
message("done")
