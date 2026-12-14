# 07_threshold15_RECO.R ---------------------------------------------------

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

ys1 <- read_csv("out/derived/years_sum1_DM.csv", show_col_types = FALSE) %>%
  mutate(
    All_meanSWC5 = meanSWC5/100,
    All_meanST5  = meanST5,
    All_meanGPP  = meanGPP,
    All_GPPmax   = max(meanGPP, na.rm=TRUE),
    Threshold_15 = (meanSWC5 >= 15)
  )

less <- filter(ys1, !Threshold_15) %>%
  mutate(meanSWC5_NP_15 = meanSWC5/100,
         meanST5_NP_15  = meanST5)

more <- filter(ys1, Threshold_15) %>%
  mutate(meanSWC5_P_15 = meanSWC5/100,
         meanST5_P_15  = meanST5)

# c4 upper bound from the tower data (Scientific Rule 6): the moisture term
# 1 - c4*(0.1 - SWC)^2 stays >= 0 at the wettest observed day.
SWC5_max <- max(ys1$All_meanSWC5, na.rm = TRUE)
c4_max   <- 1 / (SWC5_max - 0.1)^2
message(sprintf("Tower SWC5 max = %.3f -> c4 upper bound = %.2f", SWC5_max, c4_max))
lower <- c(Fref=0,   c4=-35,    b4=0,     n=0.0001)
upper <- c(Fref=10,  c4=c4_max, b4=0.20,  n=1.0)

m_np <- fit_nlsLM(
  meanRECO ~ Fref*((All_meanGPP/All_GPPmax + n)/(1 + n)) *
    (1 - c4*(0.1 - meanSWC5_NP_15)^2) * exp(b4*meanST5_NP_15),
  data=less, start=c(Fref=0.75, c4=min(30, c4_max), b4=0.04, n=0.08),
  lower=lower, upper=upper
)
m_p  <- fit_nlsLM(
  meanRECO ~ Fref*((All_meanGPP/All_GPPmax + n)/(1 + n)) *
    (1 - c4*(0.1 - meanSWC5_P_15)^2) * exp(b4*meanST5_P_15),
  data=more, start=c(Fref=0.35, c4=-10, b4=0.06, n=0.40),
  lower=lower, upper=upper
)
m_all <- fit_nlsLM(
  meanRECO ~ Fref*((All_meanGPP/All_GPPmax + n)/(1 + n)) *
    (1 - c4*(0.1 - All_meanSWC5)^2) * exp(b4*All_meanST5),
  data=ys1, start=c(Fref=1.1, c4=-8, b4=0.036, n=0.08),
  lower=lower, upper=upper
)

co_np  <- coef(m_np); co_p <- coef(m_p); co_all <- coef(m_all)

params <- bind_rows(
  fit_params_row(m_all, "All",                 lower, upper),
  fit_params_row(m_np,  "Below15 (SWC < 0.15)",  lower, upper),
  fit_params_row(m_p,   "Above15 (SWC >= 0.15)", lower, upper)
)
write_csv(params, "out/derived/params_RECO_15.csv")
message("\nCoefficients (written to out/derived/params_RECO_15.csv):")
print(select(params, model, n_obs, Fref, c4, b4, n, at_bound))
if (any(params$at_bound != "")) warning("07: parameter(s) at a bound: ",
  paste(params$model[params$at_bound != ""], params$at_bound[params$at_bound != ""], collapse = "; "))

pred_np  <- pmax(with(ys1,  co_np[["Fref"]]*((All_meanGPP/All_GPPmax + co_np[["n"]])/(1+co_np[["n"]]))*
                   (1 - co_np[["c4"]]*(0.1 - All_meanSWC5)^2) * exp(co_np[["b4"]]*All_meanST5)), 0)
pred_p   <- pmax(with(ys1,  co_p [["Fref"]]*((All_meanGPP/All_GPPmax + co_p [["n"]])/(1+co_p [["n"]]))*
                   (1 - co_p [["c4"]]*(0.1 - All_meanSWC5)^2) * exp(co_p [["b4"]]*All_meanST5)), 0)
pred_all <- pmax(with(ys1,  co_all[["Fref"]]*((All_meanGPP/All_GPPmax + co_all[["n"]])/(1+co_all[["n"]]))*
                   (1 - co_all[["c4"]]*(0.1 - All_meanSWC5)^2) * exp(co_all[["b4"]]*All_meanST5)), 0)

out <- ys1 %>%
  select(date, meanRECO, All_meanSWC5) %>%
  mutate(NonPulseM_15 = pred_np,
         PulseM_15    = pred_p,
         MeanM_15     = pred_all,
         Reco_Combined = ifelse(All_meanSWC5 >= 0.15, PulseM_15, NonPulseM_15))

metrics <- tibble(
  model = c("Combined15","Pulse15","NonPulse15","MeanAll"),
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
            mbe(out$meanRECO, out$MeanM_15))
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
       title = "RECO time series with model overlays (15% threshold)")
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
