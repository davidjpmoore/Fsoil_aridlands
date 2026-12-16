# 36_rsoil_free_optimum_2026-12-16.R ---------------------------------------------
# TEST ONLY (Part 1 of logs/prompts/2026-12-16_cleanup-and-freeze.md). Not called by
# run_all.R; changes no production output. Results: review/rsoil_free_optimum_2026-12-16/.
#
# Refits the Rsoil models of script 14 (Mean, P-NP switch, threshold switch with nested
# CV) twice on the production inputs (out/derived/*_chamber.csv, port-paired VWC, D2):
#   fixed : production form  1 - c4 (0.10 - SWC)^2, bounds style "12" of 14
#           (Fref [0,5], c4 [-35, c4_max], b4 [0,0.2], n [0, Inf)); must reproduce 14.
#   free  : 1 - c4 (theta - SWC)^2 with theta in [0.05, 0.25] estimated.
#           Rule 6 bound with the fitted theta: c4 <= K(theta) = 1/max((theta - SWC)^2)
#           over the observed daily chamber SWC (all 992 days, as 14). To keep the bound
#           exact during fitting, c4 is reparametrised as c4 = -35 + (K(theta) + 35) * s,
#           s in [0, 1] (s = 0: c4 at -35; s = 1: c4 at K(theta)). Reported c4 and its SE
#           (delta method from vcov of (s, theta)) are on the c4 scale.
# Everything else as 14: global GPPmax (Rule 4), 30 random starts, seed 2025 reset per
# multistart, warm-start LOYO CV for Mean and P-NP, nested LOYO CV for the threshold
# (cutoff re-selected per fold, grid 0.05-0.30 on chamber VWC, >= 20 days each side),
# predictions clamped at 0. Pulse = rainfall-event PulseFlag (Rule 1); threshold on
# chamber meanSWC (Rule 2).
#
# Run from the project root after the production pipeline:
#   Rscript R/36_rsoil_free_optimum_2026-12-16.R

source("R/00_setup.R")
source("side_projects/common/shapefree_multipliers.R")
suppressPackageStartupMessages({ library(dplyr); library(readr); library(lubridate); library(tidyr)
  library(ggplot2); library(minpack.lm) })

OUT <- "review/rsoil_free_optimum_2026-12-16"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
IN_DIR <- "out/derived"
MULTISTART <- 30; SEED <- 2025
GRID <- seq(0.05, 0.30, by = 0.01)
THETA_LO <- 0.05; THETA_HI <- 0.25; C4_LO <- -35

# ------------------ Data (as 14) ------------------
coerce_clean <- function(d) {
  d %>% mutate(date = as.Date(date), across(c(meanSWC, meanTsoil, meanGPP, meanRsoil), ~ suppressWarnings(as.numeric(.x)))) %>%
    { if (max(.$meanSWC, na.rm = TRUE) > 1.5) mutate(., meanSWC = meanSWC / 100) else . } %>%
    filter(is.finite(meanSWC), is.finite(meanTsoil), is.finite(meanGPP), is.finite(meanRsoil))
}
df_all   <- read_csv(file.path(IN_DIR, "All_summary_chamber.csv"),  show_col_types = FALSE) |> coerce_clean()
df_np    <- read_csv(file.path(IN_DIR, "NonPulse_sum_chamber.csv"), show_col_types = FALSE) |> coerce_clean()
df_pulse <- read_csv(file.path(IN_DIR, "Pulse_sum_chamber.csv"),    show_col_types = FALSE) |> coerce_clean()
GPP_scale <- max(df_all$meanGPP, na.rm = TRUE)                       # Rule 4
SWC_OBS <- df_all$meanSWC
Kfun <- function(theta) 1 / max((theta - SWC_OBS)^2)                 # Rule 6 bound at theta
C4_MAX_010 <- Kfun(0.10)
new_all <- df_all %>% select(date, meanSWC, meanTsoil, meanGPP, meanRsoil) %>%
  left_join(df_pulse %>% transmute(date, PulseFlag = 1L), by = "date") %>%
  mutate(PulseFlag = if_else(is.na(PulseFlag), 0L, PulseFlag), GPPmax = GPP_scale)
message(sprintf("n = %d days; pulse days %d; c4_max at 0.10 = %.2f", nrow(new_all), sum(new_all$PulseFlag), C4_MAX_010))

# ------------------ Model specs ------------------
SPEC <- list(
  fixed = list(
    form  = meanRsoil ~ Fref * ((meanGPP / GPPmax + n) / (1 + n)) * (1 - c4 * (0.1 - meanSWC)^2) * exp(b4 * meanTsoil),
    lower = c(Fref = 0, c4 = C4_LO, b4 = 0, n = 0),
    upper = c(Fref = 5, c4 = C4_MAX_010, b4 = 0.2, n = Inf),
    draw  = function() list(Fref = runif(1, 0.2, 2.0), c4 = runif(1, -20, 20), b4 = runif(1, 0.005, 0.08), n = runif(1, 0.01, 0.8))),
  free = list(
    form  = meanRsoil ~ Fref * ((meanGPP / GPPmax + n) / (1 + n)) *
      (1 - (C4_LO + (Kfun(theta) + 35) * s) * (theta - meanSWC)^2) * exp(b4 * meanTsoil),
    lower = c(Fref = 0, s = 0, b4 = 0, n = 0, theta = THETA_LO),
    upper = c(Fref = 5, s = 1, b4 = 0.2, n = Inf, theta = THETA_HI),
    draw  = function() {
      st <- list(Fref = runif(1, 0.2, 2.0), c4 = runif(1, -20, 20), b4 = runif(1, 0.005, 0.08), n = runif(1, 0.01, 0.8),
                 theta = runif(1, THETA_LO, THETA_HI))
      st$s <- min(1, max(0, (st$c4 - C4_LO) / (Kfun(st$theta) + 35)))
      st[c("Fref", "s", "b4", "n", "theta")]
    })
)

fit_ms <- function(df, sp, hint = NULL) {
  set.seed(SEED)
  d <- df %>% mutate(GPPmax = GPP_scale)
  starts <- list()
  if (!is.null(hint)) {
    h <- as.list(hint[names(sp$lower)])
    for (nm in names(h)) h[[nm]] <- max(sp$lower[[nm]], min(sp$upper[[nm]], as.numeric(h[[nm]])))
    starts[[1]] <- h
  }
  while (length(starts) < MULTISTART) starts[[length(starts) + 1]] <- sp$draw()
  best <- NULL; best_rss <- Inf
  for (st in starts) {
    f <- try(nlsLM(sp$form, data = d, start = st, lower = sp$lower, upper = sp$upper,
                   control = nls.lm.control(maxiter = 1000)), silent = TRUE)
    if (!inherits(f, "try-error")) { r <- sum(residuals(f)^2); if (r < best_rss) { best <- f; best_rss <- r } }
  }
  if (is.null(best)) stop("all starts failed")
  best
}
warm <- function(df, fit, sp, maxiter = 500) {
  f <- try(nlsLM(sp$form, data = df %>% mutate(GPPmax = GPP_scale), start = as.list(coef(fit)),
                 lower = sp$lower, upper = sp$upper, control = nls.lm.control(maxiter = maxiter)), silent = TRUE)
  if (inherits(f, "try-error")) NULL else f
}
pred <- function(fit, df) pmax(as.numeric(predict(fit, newdata = df %>% mutate(GPPmax = GPP_scale))), 0)

# Parameters on the c4 scale, SEs, bound flags
report_params <- function(fit, mode, model) {
  co <- coef(fit); V <- tryCatch(vcov(fit), error = function(e) NULL)
  se <- if (is.null(V)) setNames(rep(NA_real_, length(co)), names(co)) else sqrt(pmax(diag(V), 0))
  sp <- SPEC[[mode]]
  at <- names(co)[abs(co - sp$lower[names(co)]) < 1e-6 | abs(co - sp$upper[names(co)]) < 1e-6]
  if (mode == "fixed") {
    th <- 0.10; th_se <- NA_real_; c4 <- co[["c4"]]; c4_se <- se[["c4"]]; K <- C4_MAX_010
  } else {
    th <- co[["theta"]]; th_se <- se[["theta"]]; K <- Kfun(th)
    c4 <- C4_LO + (K + 35) * co[["s"]]
    h <- 1e-6; dK <- (Kfun(th + h) - Kfun(th - h)) / (2 * h)
    g <- setNames(rep(0, length(co)), names(co)); g[["s"]] <- K + 35; g[["theta"]] <- co[["s"]] * dK
    c4_se <- if (is.null(V)) NA_real_ else sqrt(as.numeric(t(g) %*% V %*% g))
    at <- sub("^s$", "c4", at)
  }
  tibble(mode = mode, model = model, N_fit = length(residuals(fit)), Fref = co[["Fref"]], Fref_se = se[["Fref"]],
         c4 = c4, c4_se = c4_se, c4_max_at_theta = K, b4 = co[["b4"]], b4_se = se[["b4"]], n = co[["n"]], n_se = se[["n"]],
         theta = th, theta_se = th_se, at_bound = paste(at, collapse = ";"),
         min_moisture_term = min(1 - c4 * (th - SWC_OBS)^2))
}

thr_fit <- function(df, c0, sp, hint) {
  lo <- df[df$meanSWC < c0, ]; hi <- df[df$meanSWC >= c0, ]
  if (nrow(lo) < 20 || nrow(hi) < 20) return(NULL)
  list(c0 = c0, lo = fit_ms(lo, sp, hint), hi = fit_ms(hi, sp, hint))
}
thr_pred <- function(t, df) ifelse(df$meanSWC >= t$c0, pred(t$hi, df), pred(t$lo, df))

run_mode <- function(mode) {
  sp <- SPEC[[mode]]; t0 <- Sys.time()
  f_All <- fit_ms(df_all, sp); f_NP <- fit_ms(df_np, sp); f_P <- fit_ms(df_pulse, sp)
  p_All <- pred(f_All, new_all); p_NP <- pred(f_NP, new_all); p_P <- pred(f_P, new_all)
  p_PN <- ifelse(new_all$PulseFlag == 1L, p_P, p_NP)
  best <- NULL; best_r <- Inf
  for (c0 in GRID) { t <- try(thr_fit(df_all, c0, sp, coef(f_All)), silent = TRUE)
    if (inherits(t, "try-error") || is.null(t)) next
    r <- rmse(new_all$meanRsoil, thr_pred(t, new_all)); if (is.finite(r) && r < best_r) { best <- t; best_r <- r } }
  p_Thr <- thr_pred(best, new_all)
  yrs <- sort(unique(year(new_all$date)))
  cv_all <- mean(sapply(yrs, function(y) { f <- warm(df_all[year(df_all$date) != y, ], f_All, sp)
    if (is.null(f)) NA else rmse(df_all$meanRsoil[year(df_all$date) == y], pred(f, df_all[year(df_all$date) == y, ])) }), na.rm = TRUE)
  cv_pn <- mean(sapply(yrs, function(y) {
    fn <- warm(df_np[year(df_np$date) != y, ], f_NP, sp); fp <- warm(df_pulse[year(df_pulse$date) != y, ], f_P, sp)
    te <- new_all[year(new_all$date) == y, ]; if (is.null(fn) || is.null(fp)) return(NA)
    rmse(te$meanRsoil, ifelse(te$PulseFlag == 1L, pred(fp, te), pred(fn, te))) }), na.rm = TRUE)
  folds <- bind_rows(lapply(yrs, function(y) {
    tr <- new_all[year(new_all$date) != y, ]; te <- new_all[year(new_all$date) == y, ]
    hint <- coef(fit_ms(tr, sp)); bt <- NULL; br <- Inf
    for (c0 in GRID) { t <- try(thr_fit(tr, c0, sp, hint), silent = TRUE)
      if (inherits(t, "try-error") || is.null(t)) next
      r <- rmse(tr$meanRsoil, thr_pred(t, tr)); if (is.finite(r) && r < br) { bt <- t; br <- r } }
    tibble(mode = mode, year = y, cutoff = bt$c0, train_rmse = br, test_rmse = rmse(te$meanRsoil, thr_pred(bt, te)),
           n_test = nrow(te), theta_low = if (mode == "free") coef(bt$lo)[["theta"]] else 0.10,
           theta_high = if (mode == "free") coef(bt$hi)[["theta"]] else 0.10)
  }))
  k1 <- length(coef(f_All)); obs <- new_all$meanRsoil; pu <- new_all$PulseFlag == 1L
  share <- function(p) sum(p[pu]) / sum(p)
  prm <- bind_rows(report_params(f_All, mode, "Mean"), report_params(f_NP, mode, "NonPulse"),
                   report_params(f_P, mode, "Pulse"), report_params(best$lo, mode, sprintf("Thr_low(<%.2f)", best$c0)),
                   report_params(best$hi, mode, sprintf("Thr_high(>=%.2f)", best$c0)))
  atb <- function(rows) { q <- prm[rows, ]; paste(paste0(q$model, ":", q$at_bound)[q$at_bound != ""], collapse = " ") }
  met <- tibble(mode = mode, model = c("Mean", "P-NP switch", "Threshold switch"), N = nrow(new_all),
    k = c(k1, 2 * k1, 2 * k1 + 1), cutoff = c(NA, NA, best$c0),
    RMSE = c(rmse(obs, p_All), rmse(obs, p_PN), rmse(obs, p_Thr)),
    R2 = c(r2_nse(obs, p_All), r2_nse(obs, p_PN), r2_nse(obs, p_Thr)),
    MBE = c(mbe(obs, p_All), mbe(obs, p_PN), mbe(obs, p_Thr)),
    AIC = c(aic_ls(sum((obs - p_All)^2), nrow(new_all), k1), aic_ls(sum((obs - p_PN)^2), nrow(new_all), 2 * k1),
            aic_ls(sum((obs - p_Thr)^2), nrow(new_all), 2 * k1 + 1)),
    CV_RMSE = c(cv_all, cv_pn, mean(folds$test_rmse, na.rm = TRUE)),
    CV_scheme = c("warm-start LOYO (as 14)", "warm-start LOYO (as 14)", "nested LOYO, cutoff re-selected per fold"),
    fold_cutoffs = c(NA, NA, paste(sprintf("%d:%.2f", folds$year, folds$cutoff), collapse = " ")),
    pulse_share_obs = share(obs), pulse_share_pred = c(share(p_All), share(p_PN), share(p_Thr)),
    params_at_bound = c(atb(1), atb(2:3), atb(4:5)))
  message(sprintf("%s mode done in %.1f min", mode, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  list(metrics = met, params = prm, folds = folds, f_All = f_All,
       preds = tibble(date = new_all$date, mode = mode, obs = obs, PulseFlag = new_all$PulseFlag,
                      Pred_All = p_All, Pred_PN = p_PN, Pred_Thr = p_Thr))
}

res <- lapply(c("fixed", "free"), run_mode); names(res) <- c("fixed", "free")
metrics <- bind_rows(lapply(res, `[[`, "metrics"))
params  <- bind_rows(lapply(res, `[[`, "params"))
folds   <- bind_rows(lapply(res, `[[`, "folds"))
write_csv(metrics, file.path(OUT, "metrics_fixed_vs_free.csv"))
write_csv(params,  file.path(OUT, "params_fixed_vs_free.csv"))
write_csv(folds,   file.path(OUT, "threshold_nested_cv_folds.csv"))
print(as.data.frame(metrics)); print(as.data.frame(params))

# ------------------ Check: fixed mode reproduces production (14, Bounds "12") ------------------
p14 <- read_csv("out/model_eval/chamber/14/params_metrics.csv", show_col_types = FALSE)
pm <- function(pat, col) p14[[col]][grepl(pat, p14$model, fixed = TRUE)]
fx <- res$fixed$metrics
chk <- tibble(
  quantity = c("Mean RMSE", "Mean CV", "Mean AIC", "P-NP RMSE", "P-NP CV", "Thr RMSE", "Thr CV nested", "Thr cutoff", "Mean c4"),
  production = c(pm("All_12", "RMSE"), pm("All_12", "CV_RMSE_YearBlock"), pm("All_12", "AIC"),
                 pm("PNP_Switch_12", "RMSE"), pm("PNP_Switch_12", "CV_RMSE_YearBlock"),
                 pm("ThresholdSwitch_12", "RMSE"), pm("ThresholdSwitch_12", "CV_RMSE_YearBlock"),
                 as.numeric(sub(".*thr=([0-9.]+)\\).*", "\\1", p14$model[grepl("ThresholdSwitch_12", p14$model)])),
                 pm("All_12", "c4")),
  this_script = c(fx$RMSE[1], fx$CV_RMSE[1], fx$AIC[1], fx$RMSE[2], fx$CV_RMSE[2], fx$RMSE[3], fx$CV_RMSE[3], fx$cutoff[3],
                  res$fixed$params$c4[1])) %>%
  mutate(abs_diff = abs(this_script - production), match_1e6 = abs_diff < 1e-6)
write_csv(chk, file.path(OUT, "production_reproduction_check.csv"))
print(chk)
if (!all(chk$match_1e6)) warning("fixed mode does not reproduce production to 1e-6; see production_reproduction_check.csv")

# ------------------ Figure: shape-free multipliers with both fitted curves ------------------
b <- fit_binned_gen(tibble(y = df_all$meanRsoil, GPP = df_all$meanGPP, T = df_all$meanTsoil), df_all$meanSWC, 0.10, 0.02,
                    GPP_scale, c(Fref = 0, n = 0, b4 = 0), c(Fref = 5, n = Inf, b4 = 0.2))
write_csv(b, file.path(OUT, "shapefree_multipliers_P1.csv"))
pf <- res$fixed$params[1, ]; pv <- res$free$params[1, ]
gx <- seq(min(SWC_OBS), max(SWC_OBS), length.out = 300)
term <- function(c4, th, x) 1 - c4 * (th - x)^2
curves <- bind_rows(
  tibble(x = gx, mult = term(pf$c4, 0.10, gx),
         curve = sprintf("Production: optimum fixed at 0.10 (c4 = %.1f)", pf$c4)),
  tibble(x = gx, mult = term(pv$c4, pv$theta, gx) / term(pv$c4, pv$theta, 0.10),
         curve = sprintf("Free optimum: theta = %.3f, c4 = %.1f (scaled to 1 at 0.10)", pv$theta, pv$c4)))
pfig <- ggplot() +
  geom_hline(yintercept = 1, colour = "grey60", linetype = "dashed") +
  geom_vline(xintercept = 0.10, colour = "grey80") +
  geom_vline(xintercept = pv$theta, colour = "#D55E00", linetype = "dotted") +
  geom_errorbar(data = b, aes(x_mid, ymin = lo95, ymax = hi95), width = 0, colour = "grey30") +
  geom_point(data = b, aes(x_mid, mult, shape = ref), size = 2, fill = "white") +
  geom_line(data = curves, aes(x, mult, colour = curve, linetype = curve), linewidth = 0.8) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21),
                     labels = c("Binned multiplier (95% CI)", "Reference bin (fixed at 1)")) +
  scale_colour_manual(values = setNames(c("#009E73", "#D55E00"), unique(curves$curve))) +   # production green, free orange
  scale_linetype_manual(values = setNames(c("solid", "longdash"), unique(curves$curve))) +
  labs(x = "Chamber VWC (volume fraction, port-paired)", y = "Moisture multiplier (1 in the reference bin)",
       shape = NULL, colour = NULL, linetype = NULL,
       title = expression(R[soil]~"shape-free moisture multipliers with fixed- and free-optimum Mean-model terms"),
       subtitle = sprintf("All days (n = %d); bins 0.02, merged to >= 20 days. Grey line: 0.10; dotted: fitted theta.", nrow(df_all))) +
  guides(shape = guide_legend(order = 1, ncol = 1),
         colour = guide_legend(order = 2, ncol = 1, override.aes = list(linetype = c("solid", "longdash"))),
         linetype = "none") +
  theme_bw(base_size = 10) + theme(panel.grid = element_blank(), legend.position = "bottom", legend.box = "vertical")
ggsave(file.path(OUT, "shapefree_multipliers_fixed_vs_free.png"), pfig, width = 8, height = 6, dpi = 150, bg = "white")

# ------------------ .meta.json ------------------
commit <- system("git rev-parse --short HEAD", intern = TRUE)
for (f in list.files(OUT, full.names = TRUE, pattern = "\\.(csv|png)$"))
  jsonlite::write_json(list(file = f, run_time = format(file.mtime(f), "%Y-%m-%dT%H:%M:%S%z"), commit = commit,
    script = "R/36_rsoil_free_optimum_2026-12-16.R",
    inputs = c("out/derived/All_summary_chamber.csv", "out/derived/NonPulse_sum_chamber.csv",
               "out/derived/Pulse_sum_chamber.csv", "out/model_eval/chamber/14/params_metrics.csv"),
    notes = "Test only (no production change): Rsoil moisture term with free optimum theta in [0.05, 0.25] vs production fixed 0.10; settings as 14, bounds style 12."),
    paste0(f, ".meta.json"), auto_unbox = TRUE, pretty = TRUE)
message("done")
