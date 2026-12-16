# 35b_step_metrics.R -----------------------------------------------------------------
# Production metrics after each step in turn (Part 3b of
# logs/prompts/2026-12-15_final-data-fixes-and-moisture.md): HEAD before this session, then
# F1, F2, F3, F5 (includes F4, which changes no model input), D1, D2. Each step is the
# production pipeline (01, 02, 07, 07b, 08, 14) run at that step's commit in its own git
# worktree by R/35a_run_step_at_commit.sh; this script only reads those runs' outputs.
#
# Reco: 07 (Mean, threshold switch, nested CV) and 07b (P-NP). 07/07b report LOYO CV for
# Mean and P-NP only from D1 on; for earlier steps it is computed here from that step's
# years_sum1_DM.csv with that step's model (form (c) on SWC5, (SWC/0.10)^a, 20 starts),
# over 2013-2020 as in script 30 (which gave the production CV before this session).
# Rsoil: 14 (bounds style "12"). Pulse share: share of the summed flux on rainfall-event
# pulse days (max_pulse_duration > 0), observed and predicted, over the model days.
#
# Usage (from the project root): Rscript R/35b_step_metrics.R <steps_dir>
#   <steps_dir>/<step>/out/... and <steps_dir>/<step>/commit.txt as written by 35a.

source("R/00_setup.R")
args <- commandArgs(trailingOnly = TRUE)
STEPS_DIR <- if (length(args)) args[1] else stop("usage: Rscript R/35b_step_metrics.R <steps_dir>")
OUT <- "review/evidence_2026-12-15"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
STEPS <- c(base = "HEAD before session", F1 = "+ F1 chamber dates", F2 = "+ F2 Tsoil mask",
           F3 = "+ F3 >= 24 half-hours", F5 = "+ F4, F5 (port 4 dropped)",
           D1 = "+ D1 Reco on H", D2 = "+ D2 Rsoil paired (P1)")

# Pre-D1 Reco model, as 07/07b were at those commits: (SWC/0.10)^a on tower SWC5
old_formula <- meanRECO ~ Fref * ((GPP / GPPmax + n) / (1 + n)) * (SWC / 0.10)^a * exp(b4 * T)
old_pred <- function(co, d) pmax(with(d, co[["Fref"]] * ((GPP / GPPmax + co[["n"]]) / (1 + co[["n"]])) *
                                        (SWC / 0.10)^co[["a"]] * exp(co[["b4"]] * T)), 0)
cv_old <- function(ys) {
  d <- ys %>% transmute(year = year(date), meanRECO, GPP = meanGPP, T = meanST5, SWC = meanSWC5 / 100,
                        GPPmax = max(meanGPP, na.rm = TRUE), np = max_pulse_duration == 0) %>%
    filter(year %in% 2013:2020, is.finite(meanRECO), is.finite(GPP), is.finite(T), is.finite(SWC))
  f <- function(dd) fit_nlsLM_multistart(old_formula, dd, reco_draw_start, RECO_LOWER, RECO_UPPER)
  r <- sapply(sort(unique(d$year)), function(y) {
    tr <- d[d$year != y, ]; te <- d[d$year == y, ]
    fa <- f(tr); fn <- f(tr[tr$np, ]); fp <- f(tr[!tr$np, ])
    c(mean = rmse(te$meanRECO, old_pred(coef(fa), te)),
      pnp = rmse(te$meanRECO, ifelse(te$np, old_pred(coef(fn), te), old_pred(coef(fp), te))))
  })
  c(mean = mean(r["mean", ]), pnp = mean(r["pnp", ]))
}
share <- function(obs, pred, pulse) { ok <- is.finite(obs) & is.finite(pred)
  c(obs = sum(obs[ok & pulse]) / sum(obs[ok]), pred = sum(pred[ok & pulse]) / sum(pred[ok])) }

rows <- list(); fold_rows <- list()
for (st in names(STEPS)) {
  dd <- file.path(STEPS_DIR, st, "out")
  rd <- function(p) read_csv(file.path(dd, p), show_col_types = FALSE)
  commit <- readLines(file.path(STEPS_DIR, st, "commit.txt"))
  ys <- rd("derived/years_sum1_DM.csv") %>% mutate(date = as.Date(date))
  m15 <- rd("derived/metrics_RECO_15.csv"); mpn <- rd("derived/metrics_RECO_PNP.csv")
  p15 <- rd("derived/RECO_predictions_15.csv"); ppn <- rd("derived/RECO_predictions_PNP.csv")
  cvf <- rd("derived/reco_threshold_cv_folds.csv")
  thr <- rd("derived/reco_threshold_selected.csv")
  cv <- if ("CV_RMSE" %in% names(mpn)) c(mean = mpn$CV_RMSE[mpn$model == "MeanAll"], pnp = mpn$CV_RMSE[mpn$model == "PNP_Combined"]) else cv_old(ys)
  pulse15 <- p15$PulseFlag == 1; pulsepn <- ppn$PulseFlag == 1
  nR <- sum(is.finite(p15$meanRECO) & is.finite(p15$Reco_Combined))
  var_lab <- if ("variable" %in% names(thr)) "H" else "SWC5"
  add <- function(flux, model, N, RMSE, R2, MBE, CV, cutoff, sh, note = "")
    rows[[length(rows) + 1]] <<- tibble(step = st, step_label = STEPS[[st]], commit = commit, flux = flux, model = model,
      N = N, RMSE = RMSE, R2 = R2, MBE = MBE, CV_RMSE = CV, cutoff = cutoff,
      pulse_share_obs = sh[["obs"]], pulse_share_pred = sh[["pred"]], note = note)
  add("Reco", "Mean", nR, m15$RMSE[m15$model == "MeanAll"], m15$R2[m15$model == "MeanAll"], m15$MBE[m15$model == "MeanAll"],
      cv[["mean"]], NA, share(p15$meanRECO, p15$MeanM_15, pulse15),
      if ("CV_RMSE" %in% names(mpn)) "CV from 07b" else "CV recomputed here (2013-2020)")
  add("Reco", "P-NP", sum(is.finite(ppn$meanRECO) & is.finite(ppn$Reco_PNP)), mpn$RMSE[mpn$model == "PNP_Combined"],
      mpn$R2[mpn$model == "PNP_Combined"], mpn$MBE[mpn$model == "PNP_Combined"], cv[["pnp"]], NA,
      share(ppn$meanRECO, ppn$Reco_PNP, pulsepn), if ("CV_RMSE" %in% names(mpn)) "CV from 07b" else "CV recomputed here (2013-2020)")
  add("Reco", "Threshold", nR, m15$RMSE[m15$model == "SwitchThr"], m15$R2[m15$model == "SwitchThr"], m15$MBE[m15$model == "SwitchThr"],
      m15$CV_RMSE_nested[m15$model == "SwitchThr"], thr$cutoff, share(p15$meanRECO, p15$Reco_Combined, pulse15),
      paste0("cutoff on ", var_lab, "; nested CV"))
  fold_rows[[length(fold_rows) + 1]] <- tibble(step = st, flux = "Reco", variable = var_lab, year = cvf$year, cutoff = cvf$cutoff)

  p14 <- rd("model_eval/chamber/14/params_metrics.csv")
  c14 <- rd("derived/Chamber_model_predictions_14.csv") %>% filter(Bounds == 12) %>% mutate(date = as.Date(date)) %>%
    left_join(select(ys, date, max_pulse_duration), by = "date") %>% mutate(pulse = max_pulse_duration > 0)
  f14 <- rd("model_eval/chamber/14/threshold_cv_folds_12.csv")
  thr_row <- grepl("^ThresholdSwitch_12", p14$model)
  for (m in c("Mean", "P-NP", "Threshold")) {
    pm <- switch(m, Mean = p14$model == "All_12", `P-NP` = p14$model == "PNP_Switch_12", Threshold = thr_row)
    pc <- switch(m, Mean = c14$Pred_All, `P-NP` = c14$Pred_PN, Threshold = c14$Pred_Thr)
    add("Rsoil", m, sum(is.finite(c14$meanRsoil) & is.finite(pc)), p14$RMSE[pm], p14$R2[pm], p14$MBE[pm],
        p14$CV_RMSE_YearBlock[pm], if (m == "Threshold") unique(c14$Thr_used) else NA,
        share(c14$meanRsoil, pc, c14$pulse),
        paste0(if (m == "Threshold") "cutoff on chamber VWC; nested CV. " else "",
               "params at bound: ", ifelse(is.na(p14$at_bound[pm]) | p14$at_bound[pm] == "", "none", p14$at_bound[pm])))
  }
  fold_rows[[length(fold_rows) + 1]] <- tibble(step = st, flux = "Rsoil", variable = "chamber VWC", year = f14$year, cutoff = f14$thr)
}
steps_tab <- bind_rows(rows); folds_tab <- bind_rows(fold_rows)
write_csv(steps_tab, file.path(OUT, "steps_production_metrics.csv"))
write_csv(folds_tab, file.path(OUT, "steps_fold_cutoffs.csv"))
print(steps_tab %>% select(step, flux, model, N, RMSE, R2, CV_RMSE, cutoff), n = 60)

commit <- system("git rev-parse --short HEAD", intern = TRUE)
for (f in file.path(OUT, c("steps_production_metrics.csv", "steps_fold_cutoffs.csv")))
  jsonlite::write_json(list(file = f, run_time = format(file.mtime(f), "%Y-%m-%dT%H:%M:%S%z"), commit = commit,
    script = "R/35b_step_metrics.R",
    inputs = paste0("production outputs of 01, 02, 07, 07b, 08, 14 run at each step's commit by R/35a_run_step_at_commit.sh: ",
                    paste(sprintf("%s=%s", names(STEPS), sapply(names(STEPS), function(s) readLines(file.path(STEPS_DIR, s, "commit.txt")))), collapse = ", ")),
    notes = "Step outputs live in a scratch folder (not committed); only these tables are."),
    paste0(f, ".meta.json"), auto_unbox = TRUE, pretty = TRUE)
