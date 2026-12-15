# 07_threshold15_RECO.R ---------------------------------------------------
# Reco SWC-threshold switch (Rule 2). Since 2026-12-15 the cutoff is data-selected
# (grid 0.05-0.30) rather than fixed at 15%; the file name is kept.

# !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
# WARNING: This script reads out/derived/years_sum1_DM.csv
# That file may be a manually copied placeholder (from data/years_sum1_DM.csv)
# and NOT generated from raw eddy data via 01_read_eddy.R + 02_define_pulses.R.
# Before finalising any manuscript results, regenerate this file by running:
#   source("R/01_read_eddy.R")
#   source("R/02_define_pulses.R")
# This requires the full 2012-2018 AmeriFlux HH file which is currently missing
# from the repository. See CLAUDE.md for details.
# !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!

# find setup no matter where this script is sourced from
setup_path <- if (file.exists("R/00_setup.R")) "R/00_setup.R" else "00_setup.R"
source(setup_path)

# PI decisions 2026-12-15 (CLAUDE.md Rules 2 and 6): moisture form (c),
# (SWC/0.10)^a; no upper bound on n; the SWC cutoff is selected from a grid
# (0.05-0.30, step 0.01) by the lowest training RMSE of the switch, as for Rsoil
# in 14, and re-selected inside each leave-one-year-out fold for the nested CV.
# The file names keep "15" for continuity with the figure scripts.

ys1 <- read_csv("out/derived/years_sum1_DM.csv", show_col_types = FALSE) %>%
  mutate(
    SWC    = meanSWC5 / 100,                     # % -> fraction
    T      = meanST5,
    GPP    = meanGPP,
    GPPmax = max(meanGPP, na.rm = TRUE),         # global max (Rule 4)
    year   = year(date)
  )
d <- ys1 %>% filter(is.finite(meanRECO), is.finite(SWC), is.finite(T), is.finite(GPP))

fit_reco <- function(dd) fit_nlsLM_multistart(reco_formula, dd, reco_draw_start,
                                              RECO_LOWER, RECO_UPPER)

# Fit the below/above pair at every grid cutoff on dd; return the best by RMSE on dd
select_cutoff <- function(dd) {
  best <- NULL; prof <- list()
  for (c0 in RECO_THR_GRID) {
    lo <- dd[dd$SWC < c0, ]; hi <- dd[dd$SWC >= c0, ]
    if (nrow(lo) < RECO_THR_MIN_N || nrow(hi) < RECO_THR_MIN_N) next
    f_lo <- try(fit_reco(lo), silent = TRUE); f_hi <- try(fit_reco(hi), silent = TRUE)
    if (inherits(f_lo, "try-error") || inherits(f_hi, "try-error")) next
    p  <- ifelse(dd$SWC >= c0, reco_predict(coef(f_hi), dd), reco_predict(coef(f_lo), dd))
    r  <- rmse(dd$meanRECO, p)
    prof[[length(prof) + 1]] <- tibble(cutoff = c0, n_below = nrow(lo), n_above = nrow(hi), train_rmse = r)
    if (is.finite(r) && (is.null(best) || r < best$rmse)) best <- list(cutoff = c0, rmse = r, lo = f_lo, hi = f_hi)
  }
  best$profile <- bind_rows(prof)
  best
}

m_all <- fit_reco(d)
sel   <- select_cutoff(d)
THR   <- sel$cutoff
m_np  <- sel$lo; m_p <- sel$hi
message(sprintf("Reco SWC cutoff (full data, lowest training RMSE): %.2f  (below %d / above %d days)",
                THR, sum(d$SWC < THR), sum(d$SWC >= THR)))
write_csv(sel$profile, "out/derived/reco_threshold_grid.csv")
write_csv(tibble(cutoff = THR, n_below = sum(d$SWC < THR), n_above = sum(d$SWC >= THR),
                 train_rmse = sel$rmse, grid = "0.05-0.30 by 0.01",
                 criterion = "lowest training RMSE of the below/above switch"),
          "out/derived/reco_threshold_selected.csv")

# Nested leave-one-year-out CV: the cutoff and both fits are redone on the
# training years only; CV RMSE = mean of the fold RMSEs (as in 14).
folds <- bind_rows(lapply(sort(unique(d$year)), function(yr) {
  tr <- d[d$year != yr, ]; te <- d[d$year == yr, ]
  s  <- select_cutoff(tr)
  pt <- ifelse(te$SWC >= s$cutoff, reco_predict(coef(s$hi), te), reco_predict(coef(s$lo), te))
  tibble(year = yr, cutoff = s$cutoff, train_rmse = s$rmse,
         test_rmse = rmse(te$meanRECO, pt), n_test = nrow(te))
}))
write_csv(folds, "out/derived/reco_threshold_cv_folds.csv")
CV_NESTED <- mean(folds$test_rmse)
message(sprintf("Nested CV RMSE (threshold switch): %.4f; fold cutoffs: %s",
                CV_NESTED, paste(sprintf("%.2f", folds$cutoff), collapse = " ")))

params <- bind_rows(
  fit_params_row(m_all, "All", RECO_LOWER, RECO_UPPER),
  fit_params_row(m_np,  sprintf("Below (SWC < %.2f)",  THR), RECO_LOWER, RECO_UPPER),
  fit_params_row(m_p,   sprintf("Above (SWC >= %.2f)", THR), RECO_LOWER, RECO_UPPER)
)
write_csv(params, "out/derived/params_RECO_15.csv")
message("\nCoefficients (written to out/derived/params_RECO_15.csv):")
print(select(params, model, n_obs, Fref, a, b4, n, at_bound))
if (any(params$at_bound != "")) warning("07: parameter(s) at a bound: ",
  paste(params$model[params$at_bound != ""], params$at_bound[params$at_bound != ""], collapse = "; "))

ok <- is.finite(ys1$SWC) & is.finite(ys1$T) & is.finite(ys1$GPP)
pred_np  <- ifelse(ok, reco_predict(coef(m_np),  ys1), NA_real_)
pred_p   <- ifelse(ok, reco_predict(coef(m_p),   ys1), NA_real_)
pred_all <- ifelse(ok, reco_predict(coef(m_all), ys1), NA_real_)

out <- ys1 %>%
  select(date, meanRECO, All_meanSWC5 = SWC) %>%
  mutate(NonPulseM_15 = pred_np,          # below-cutoff component, applied to all days
         PulseM_15    = pred_p,           # above-cutoff component, applied to all days
         MeanM_15     = pred_all,
         Reco_Combined = ifelse(All_meanSWC5 >= THR, PulseM_15, NonPulseM_15))

metrics <- tibble(
  model = c("SwitchThr", "AboveThr", "BelowThr", "MeanAll"),
  RMSE  = c(rmse(out$meanRECO, out$Reco_Combined),
            rmse(out$meanRECO, out$PulseM_15),
            rmse(out$meanRECO, out$NonPulseM_15),
            rmse(out$meanRECO, out$MeanM_15)),
  MAPE  = c(mape(out$meanRECO, out$Reco_Combined),
            mape(out$meanRECO, out$PulseM_15),
            mape(out$meanRECO, out$NonPulseM_15),
            mape(out$meanRECO, out$MeanM_15)),
  R2    = c(r2_nse(out$meanRECO, out$Reco_Combined),
            r2_nse(out$meanRECO, out$PulseM_15),
            r2_nse(out$meanRECO, out$NonPulseM_15),
            r2_nse(out$meanRECO, out$MeanM_15)),
  MBE   = c(mbe(out$meanRECO, out$Reco_Combined),
            mbe(out$meanRECO, out$PulseM_15),
            mbe(out$meanRECO, out$NonPulseM_15),
            mbe(out$meanRECO, out$MeanM_15)),
  cutoff = THR,
  CV_RMSE_nested = c(CV_NESTED, NA, NA, NA)
)
write_csv(metrics, "out/derived/metrics_RECO_15.csv")
message("\nMetrics (written to out/derived/metrics_RECO_15.csv):")
print(metrics)

preds_15 <- out %>%
  left_join(select(ys1, date, meanSWC5, max_pulse_duration), by = "date") %>%
  mutate(PulseFlag = as.integer(max_pulse_duration > 0)) %>%
  select(date, meanRECO, MeanM_15, Reco_Combined, NonPulseM_15, PulseM_15,
         meanSWC5, max_pulse_duration, PulseFlag)
write_csv(preds_15, "out/derived/RECO_predictions_15.csv")
message("Per-day predictions written to out/derived/RECO_predictions_15.csv")

p_ts <- ggplot(out, aes(date)) +
  geom_point(aes(y=meanRECO), color="blue", size=0.8) +
  geom_point(aes(y=NonPulseM_15), color="red",   size=0.5, alpha=.6) +
  geom_point(aes(y=PulseM_15),    color="cyan4", size=0.5, alpha=.6) +
  geom_point(aes(y=MeanM_15),     color="green4",size=0.5, alpha=.6) +
  labs(y = expression(paste("Reco (", mu, "mol ", m^{-2}," ", s^{-1},")")), x = NULL,
       title = sprintf("RECO time series with model overlays (SWC threshold %.2f)", THR))
save_plot(p_ts, "Fig6a_RecoModels_15pct_TimeSeries.png", w=7.5)

cum <- out %>%
  drop_na(meanRECO, Reco_Combined, MeanM_15) %>%
  arrange(date) %>%
  mutate(
    culMeasured = cumsum(meanRECO),
    culCombined = cumsum(Reco_Combined),
    culMean     = cumsum(MeanM_15)
  )
p_cum <- ggplot(cum, aes(date)) +
  geom_line(aes(y=culMeasured), color="blue") +
  geom_line(aes(y=culMean),     color="red")  +
  geom_line(aes(y=culCombined), color="green4") +
  labs(y="Cumulative Reco", x=NULL, title="Cumulative RECO")
save_plot(p_cum, "Fig6b_RecoModels_15pct_Cumulative.png", w=7.5)
