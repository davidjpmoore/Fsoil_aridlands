# 30_explore_moisture_and_threshold.R ------------------------------------------
# EXPLORATORY (Phase 3 of the December 2026 rerun). Not called by run_all.R and
# does not change any production script. Results feed review/rerun_2026-12.md
# for a PI decision.
#
# Moisture series (2026-12-16, PI request: the production series): Reco on the
# two-probe index H (Rule 19; column meanH), Rsoil on port-paired chamber VWC
# (Rule 20). In the code the column SWC holds the moisture variable x of each
# dataset (H for Reco, chamber VWC fraction for Rsoil), and each dataset carries
# its reference point x_ref, the optimum range for form (b), the cutoff grid and
# the bin width used by scripts 31 and 33:
#   Reco : x_ref = H_ref (median H, 0.314; out/derived/reco_moisture_index_scaling.csv),
#          th in [0.05, 0.95], cutoff grid 0.05-0.95 (Rule 2), bins 0.05
#   Rsoil: x_ref = 0.10, th in [0.05, 0.30], cutoff grid 0.05-0.30, bins 0.02
#
# Item 8: three moisture terms in
#   R = Fref * ((GPP/GPPmax + n)/(1+n)) * f(x) * exp(b4*T)
#   (a) fixed optimum : f = 1 - c4*(x_ref - x)^2,  c4 in [-35, 1/D(x_ref)]
#   (b) free optimum  : f = 1 - c4*(th - x)^2 with c4 = k / D(th),
#                       th in the dataset's range, k in [-35*D(x_ref), 1]
#   (c) monotonic     : f = (max(x, floor)/x_ref)^a,  a in [0, 3]; floor 0.01 on H
#                       (the production Reco form, Rule 19), none on chamber VWC
#   D(th) = max over all observed x of (th - x)^2, so f >= 0 at every
#   observed x for any th (Scientific Rule 6). At th = x_ref form (b) has the
#   same bounds as (a), so (a) is nested in (b). In (c), Fref is the rate at
#   x = x_ref, as in (a). Predictions are also clamped at >= 0.
#   On H the fixed optimum of (a) is H_ref (the production reference); the H
#   equivalent of 0.10 VWC is about 0.33 (mean over the two probes of
#   (10 - p01)/(p99 - p01), RG82 day-weighted over its two scalings), close to
#   H_ref = 0.314. The c4 lower bound -35 is
#   kept as on the VWC scale (not rescaled to the wider H range).
#
#   Structures (classification rules unchanged):
#     Reco : All; P-NP switch (max_pulse_duration > 0; Rule 1);
#            threshold switch with the cutoff chosen by grid search (Rule 2 since
#            2026-12-15; as in 07; re-chosen inside each CV fold)
#     Rsoil: All; P-NP switch (PulseFlag from Pulse_sum_chamber, as in 14);
#            threshold switch with the cutoff chosen by grid search (as in 14;
#            re-chosen inside each CV fold)
#
# Item 9: the Reco threshold cutoff is selected on the grid inside each
#   leave-one-year-out fold (Rule 2), so it is part of the item-8 loop.
#
# Metrics: AIC = N log(RSS/N) + 2k (k counts every fitted parameter of every
# component, +1 when a cutoff is selected); RMSE, MBE (pred - obs), R2 (NSE)
# in-sample; CV = leave-one-year-out with every fit (and cutoff) redone on
# training years; CV_RMSE = mean of per-fold RMSE (as in 14); CV_MBE pools the
# out-of-fold predictions. Pulse share = share of the summed predicted flux
# falling on rainfall-event pulse days (same days as observed).
#
# GPPmax = global max of GPP in each dataset (Rule 4).
# Outputs: out/model_eval/phase3/*.csv
# -----------------------------------------------------------------------------

setup_path <- if (file.exists("R/00_setup.R")) "R/00_setup.R" else "00_setup.R"
source(setup_path)

OUT    <- "out/model_eval/phase3"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
NSTART <- 20
MIN_N  <- 20
H_REF  <- read_csv("out/derived/reco_moisture_index_scaling.csv", show_col_types = FALSE)$H_ref[1]

# --- Data ---------------------------------------------------------------------
ys_raw <- read_csv("out/derived/years_sum1_DM.csv", show_col_types = FALSE)
reco_d <- ys_raw %>%
  transmute(date = as.Date(date), year = year(date), y = meanRECO, GPP = meanGPP,
            SWC = meanH, T = meanST5, pulse = max_pulse_duration > 0) %>%    # SWC holds H (Rule 19)
  filter(year >= 2013, is.finite(y), is.finite(GPP), is.finite(SWC), is.finite(T), !is.na(pulse))
RECO <- list(name = "Reco", d = reco_d,
             GPPmax = max(ys_raw$meanGPP, na.rm = TRUE),          # as in 07/07b
             lo = c(Fref = 0, n = 1e-4, b4 = 0), hi = c(Fref = 10, n = Inf, b4 = 0.2),   # no n cap (Rule 6, 2026-12-15)
             thr_fixed = NA,                                    # cutoff data-selected (Rule 2, 2026-12-15)
             x_ref = H_REF, floor = 0.01, th_range = c(0.05, 0.95), grid = seq(0.05, 0.95, by = 0.01),
             bin_w = 0.05, xvar = "H")

ch <- read_csv("out/derived/All_summary_chamber.csv", show_col_types = FALSE) %>%
  mutate(date = as.Date(date), across(c(meanSWC, meanTsoil, meanGPP, meanRsoil), as.numeric))
if (max(ch$meanSWC, na.rm = TRUE) > 1.5) ch$meanSWC <- ch$meanSWC / 100
ch <- filter(ch, is.finite(meanSWC), is.finite(meanTsoil), is.finite(meanGPP), is.finite(meanRsoil))
p_dates <- read_csv("out/derived/Pulse_sum_chamber.csv", show_col_types = FALSE)$date
rsoil_d <- ch %>% transmute(date, year = year(date), y = meanRsoil, GPP = meanGPP,
                            SWC = meanSWC, T = meanTsoil, pulse = date %in% as.Date(p_dates))
RSOIL <- list(name = "Rsoil", d = rsoil_d,
              GPPmax = max(ch$meanGPP),                            # as in 14
              lo = c(Fref = 0, n = 0, b4 = 0), hi = c(Fref = 5, n = Inf, b4 = 0.2),     # no n cap (Rule 6, 2026-12-15)
              thr_fixed = NA,
              x_ref = 0.10, floor = NA, th_range = c(0.05, 0.30), grid = seq(0.05, 0.30, by = 0.01),
              bin_w = 0.02, xvar = "chamber VWC")

# --- Moisture forms -------------------------------------------------------------
make_forms <- function(ds) {
  smin <- min(ds$d$SWC); smax <- max(ds$d$SWC)
  D <- function(th) pmax((th - smin)^2, (th - smax)^2)
  xr <- ds$x_ref; D10 <- D(xr); thr <- ds$th_range
  flr <- if (is.na(ds$floor)) function(x) x else function(x) pmax(x, ds$floor)
  base <- function(p, GPP, T) p[["Fref"]] * ((GPP / ds$GPPmax + p[["n"]]) / (1 + p[["n"]])) * exp(p[["b4"]] * T)
  list(
    a_fixed_opt = list(
      par = c("Fref", "n", "b4", "c4"),
      lo  = c(ds$lo, c4 = -35), hi = c(ds$hi, c4 = 1 / D10),
      f   = function(p, SWC) 1 - p[["c4"]] * (xr - SWC)^2,
      start = function() c(c4 = runif(1, -20, 1 / D10))),
    b_free_opt = list(
      par = c("Fref", "n", "b4", "k", "th"),
      lo  = c(ds$lo, k = -35 * D10, th = thr[1]), hi = c(ds$hi, k = 1, th = thr[2]),
      f   = function(p, SWC) 1 - (p[["k"]] / D(p[["th"]])) * (p[["th"]] - SWC)^2,
      start = function() c(k = runif(1, -35 * D10, 1), th = runif(1, thr[1], thr[2]))),
    c_monotonic = list(
      par = c("Fref", "n", "b4", "a"),
      lo  = c(ds$lo, a = 0), hi = c(ds$hi, a = 3),
      f   = function(p, SWC) (flr(SWC) / xr)^p[["a"]],
      start = function() c(a = runif(1, 0, 2))),
    .base = base, .D = D)
}

predict_form <- function(fit, form, base, d) {
  if (is.null(fit)) return(rep(NA_real_, nrow(d)))
  pmax(base(fit$par, d$GPP, d$T) * form$f(fit$par, d$SWC), 0)
}

# Multi-start bounded LM on residuals; returns list(par, rss, n)
fit_form <- function(d, form, base, seed = 1) {
  set.seed(seed)
  resid_fn <- function(p) { names(p) <- form$par
    pmax(base(p, d$GPP, d$T) * form$f(p, d$SWC), 0) - d$y }
  best <- NULL
  for (i in seq_len(NSTART)) {
    st <- c(Fref = runif(1, 0.2, 2), n = runif(1, 0.01, 0.8), b4 = runif(1, 0.005, 0.08), form$start())
    st <- pmin(pmax(st[form$par], form$lo[form$par]), form$hi[form$par])
    r <- try(nls.lm(par = st, lower = form$lo[form$par], upper = form$hi[form$par], fn = resid_fn,
                    control = nls.lm.control(maxiter = 500)), silent = TRUE)
    if (inherits(r, "try-error")) next
    rss <- sum(r$fvec^2)
    if (is.finite(rss) && (is.null(best) || rss < best$rss)) {
      p <- r$par; names(p) <- form$par
      best <- list(par = p, rss = rss, n = nrow(d))
    }
  }
  if (!is.null(best)) {
    best$at_bound <- paste(form$par[at_bound_flags(best$par, form$lo[form$par], form$hi[form$par])],
                           collapse = ";")
  }
  best
}

# Fit a structure on d; returns predictor, k, components
fit_structure <- function(d, struct, form, base, cutoff = NA, grid) {
  if (struct == "All") {
    f1 <- fit_form(d, form, base)
    return(list(pred = function(nd) predict_form(f1, form, base, nd),
                k = length(form$par), comps = list(All = f1), cutoff = NA))
  }
  if (struct == "PNP") {
    fnp <- fit_form(d[!d$pulse, ], form, base); fp <- fit_form(d[d$pulse, ], form, base)
    return(list(pred = function(nd) ifelse(nd$pulse, predict_form(fp, form, base, nd),
                                           predict_form(fnp, form, base, nd)),
                k = 2 * length(form$par), comps = list(NonPulse = fnp, Pulse = fp), cutoff = NA))
  }
  # Threshold: fixed cutoff, or grid search by in-sample RMSE on d
  cands <- if (is.na(cutoff)) grid else cutoff
  best <- NULL
  for (c0 in cands) {
    lo <- d[d$SWC < c0, ]; hi <- d[d$SWC >= c0, ]
    if (nrow(lo) < MIN_N || nrow(hi) < MIN_N) next
    flo <- fit_form(lo, form, base); fhi <- fit_form(hi, form, base)
    if (is.null(flo) || is.null(fhi)) next
    rss <- flo$rss + fhi$rss
    if (is.null(best) || rss < best$rss) best <- list(rss = rss, c0 = c0, flo = flo, fhi = fhi)
  }
  list(pred = function(nd) ifelse(nd$SWC >= best$c0, predict_form(best$fhi, form, base, nd),
                                  predict_form(best$flo, form, base, nd)),
       k = 2 * length(form$par) + as.integer(is.na(cutoff)),
       comps = list(Below = best$flo, Above = best$fhi), cutoff = best$c0)
}

evaluate <- function(ds, struct, form_name, cutoff = NA) {
  forms <- make_forms(ds); form <- forms[[form_name]]; base <- forms$.base; d <- ds$d
  full <- fit_structure(d, struct, form, base, cutoff, ds$grid)
  pred <- full$pred(d)
  rss  <- sum((d$y - pred)^2)
  # Leave-one-year-out, refitting everything (incl. cutoff selection) on training years
  oof <- rep(NA_real_, nrow(d)); folds <- list()
  for (yr in sort(unique(d$year))) {
    tr <- d[d$year != yr, ]; te <- d$year == yr
    fs <- fit_structure(tr, struct, form, base, cutoff, ds$grid)
    oof[te] <- fs$pred(d[te, ])
    folds[[length(folds) + 1]] <- tibble(year = yr, cutoff = fs$cutoff,
                                         test_rmse = rmse(d$y[te], oof[te]), n_test = sum(te))
  }
  folds <- bind_rows(folds)
  params <- bind_rows(lapply(names(full$comps), function(cn) {
    f <- full$comps[[cn]]
    as_tibble(as.list(f$par)) %>% mutate(component = cn, n_obs = f$n, at_bound = f$at_bound, .before = 1)
  }))
  if (form_name == "b_free_opt") params$c4_implied <- params$k / forms$.D(params$th)
  metrics <- tibble(
    dataset = ds$name, structure = struct, form = form_name,
    cutoff_mode = if (struct != "THR") NA_character_ else if (is.na(cutoff)) "grid (nested in CV)" else "fixed",
    cutoff = full$cutoff, N = nrow(d), k = full$k, AIC = aic_ls(rss, nrow(d), full$k),
    RMSE = rmse(d$y, pred), MBE = mbe(d$y, pred), R2 = r2_nse(d$y, pred),
    CV_RMSE = mean(folds$test_rmse), CV_MBE = mbe(d$y, oof), CV_R2 = r2_nse(d$y, oof),
    pulse_share_obs  = sum(d$y[d$pulse]) / sum(d$y),
    pulse_share_pred = sum(pred[d$pulse]) / sum(pred),
    params_at_bound  = paste(unique(paste0(params$component, ":", params$at_bound)[params$at_bound != ""]), collapse = " ")
  )
  list(metrics = metrics, params = mutate(params, dataset = ds$name, structure = struct, form = form_name, .before = 1),
       folds = mutate(folds, dataset = ds$name, structure = struct, form = form_name, .before = 1),
       pred = tibble(date = d$date, dataset = ds$name, structure = struct, form = form_name,
                     obs = d$y, pred = pred, oof = oof, pulse = d$pulse))
}

# --- Item 8 runs ----------------------------------------------------------------
runs <- list()
FORMS <- c("a_fixed_opt", "b_free_opt", "c_monotonic")
for (fm in FORMS) {
  for (st in c("All", "PNP", "THR")) {
    message(format(Sys.time(), "%H:%M:%S"), "  Reco  ", st, " ", fm)
    runs[[length(runs) + 1]] <- evaluate(RECO, st, fm, cutoff = NA)    # Reco THR: grid-selected (Rule 2)
    message(format(Sys.time(), "%H:%M:%S"), "  Rsoil ", st, " ", fm)
    runs[[length(runs) + 1]] <- evaluate(RSOIL, st, fm, cutoff = NA)   # Rsoil THR: grid-selected
  }
}
# Since 2026-12-15 the Reco THR runs above select the cutoff by grid search
# (Rule 2), so the former item-9 run (form a, grid) is part of the loop.

# Full-data RMSE profile of the Reco cutoff on H (form c, the production form), for context
forms_r <- make_forms(RECO)
profile <- bind_rows(lapply(RECO$grid, function(c0) {
  d <- RECO$d; lo <- d[d$SWC < c0, ]; hi <- d[d$SWC >= c0, ]
  if (nrow(lo) < MIN_N || nrow(hi) < MIN_N) return(NULL)
  flo <- fit_form(lo, forms_r$c_monotonic, forms_r$.base); fhi <- fit_form(hi, forms_r$c_monotonic, forms_r$.base)
  tibble(cutoff = c0, n_below = nrow(lo), n_above = nrow(hi),
         RMSE = sqrt((flo$rss + fhi$rss) / nrow(d)),
         at_bound = paste0("below:", flo$at_bound, " above:", fhi$at_bound))
}))

metrics <- bind_rows(lapply(runs, `[[`, "metrics"))
write_csv(metrics,                                    file.path(OUT, "phase3_metrics.csv"))
write_csv(bind_rows(lapply(runs, `[[`, "params")),    file.path(OUT, "phase3_params.csv"))
write_csv(bind_rows(lapply(runs, `[[`, "folds")),     file.path(OUT, "phase3_cv_folds.csv"))
write_csv(bind_rows(lapply(runs, `[[`, "pred")),      file.path(OUT, "phase3_predictions.csv"))
write_csv(profile,                                    file.path(OUT, "reco_threshold_profile.csv"))
message("Wrote ", OUT, "/phase3_*.csv and reco_threshold_profile.csv")
options(width = 220); print(metrics, n = 50, width = 220)
