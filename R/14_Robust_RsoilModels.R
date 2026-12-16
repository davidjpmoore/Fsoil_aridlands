# =====================================================
# >>> 14_Robust_RsoilModels.R
# =====================================================
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(lubridate)
  library(ggplot2); library(tidyr); library(minpack.lm)
})

# ------------------ Config (edit here) ------------------
# --- Fast add-ons toggles ---
CV_FOR_NP_P_THR   <- TRUE   # add year-blocked CV for NP, P, Threshold
ADD_MBE_MAE       <- TRUE   # add bias & absolute error to metrics
SHOW_PARAM_CORR   <- TRUE   # compute param correlation across multi-starts
SHOW_DRIVER_COLL  <- TRUE   # summarize driver collinearity (All/NP/P)
PLOT_RESIDUALS    <- TRUE   # residual vs fitted / drivers / QQ
setup_path <- if (file.exists("R/00_setup.R")) "R/00_setup.R" else "00_setup.R"
source(setup_path)   # shared metric helpers: rmse(), r2_nse(), mbe()

IN_DIR      <- "out/derived"
FIG_DIR     <- "review/figures"
EVAL_DIR    <- "out/model_eval/chamber/14"
dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(EVAL_DIR, recursive = TRUE, showWarnings = FALSE)

USE_ROBUST_GPP <- FALSE        # must stay FALSE: Scientific Rule 4 requires the global max of GPP
GPP_Q          <- 0.99
MULTISTART     <- 30           # number of random starts per fit
THRESH_SEARCH  <- TRUE         # grid search SWC cutoff
THRESH_GRID    <- seq(0.05, 0.30, by = 0.01)
BOUNDS_STYLE   <- "12and13"    # "12" (c4 can be <0), "13" (c4>=0), or "12and13"
SEED           <- 2025

# ------------------ Data ------------------
files <- c(
  all   = file.path(IN_DIR, "All_summary_chamber.csv"),
  np    = file.path(IN_DIR, "NonPulse_sum_chamber.csv"),
  pulse = file.path(IN_DIR, "Pulse_sum_chamber.csv")
)
missing <- names(files)[!file.exists(files)]
if (length(missing)) stop("Missing inputs: ", paste(basename(files[missing]), collapse = ", "))

coerce_clean <- function(d) {
  d %>%
    mutate(
      date      = as.Date(date),
      meanSWC   = suppressWarnings(as.numeric(meanSWC)),
      meanTsoil = suppressWarnings(as.numeric(meanTsoil)),
      meanGPP   = suppressWarnings(as.numeric(meanGPP)),
      meanRsoil = suppressWarnings(as.numeric(meanRsoil))
    ) %>%
    { if (max(.$meanSWC, na.rm=TRUE) > 1.5) mutate(., meanSWC = meanSWC/100) else . } %>%
    filter(is.finite(meanSWC), is.finite(meanTsoil), is.finite(meanGPP), is.finite(meanRsoil))
}
df_all   <- read_csv(files["all"],   show_col_types = FALSE) |> coerce_clean()
df_np    <- read_csv(files["np"],    show_col_types = FALSE) |> coerce_clean()
df_pulse <- read_csv(files["pulse"], show_col_types = FALSE) |> coerce_clean()

# Robust GPP scale
GPP_scale <- if (USE_ROBUST_GPP) quantile(df_all$meanGPP, probs = GPP_Q, na.rm = TRUE) else max(df_all$meanGPP, na.rm = TRUE)
if (USE_ROBUST_GPP) warning("USE_ROBUST_GPP = TRUE violates Scientific Rule 4 (GPPmax must be the global max).")
if (!is.finite(GPP_scale) || GPP_scale <= 0) stop("Invalid GPP scale.")

# ------------------ Model & helpers ------------------
mae <- function(o,p) mean(abs(o-p), na.rm=TRUE)

safe_rmse <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  if (any(ok)) sqrt(mean((x[ok] - y[ok])^2)) else NA_real_
}

# param correlation from multi-starts (matrix), robust to few starts
param_corr <- function(coef_mat) {
  if (is.null(coef_mat) || nrow(coef_mat) < 5) return(matrix(NA_real_, 4, 4, dimnames=list(c("Fref","c4","b4","n"), c("Fref","c4","b4","n"))))
  suppressWarnings(cor(coef_mat, use="pairwise.complete.obs"))
}


form <- meanRsoil ~ Fref *
  ((meanGPP/GPPmax + n)/(1 + n)) *
  (1 - c4 * (0.1 - meanSWC)^2) *
  exp(b4 * meanTsoil)

# AIC of one nls fit on the rows it was fitted to. (n_obs is ignored: it used to
# be the all-days count, which mismatched the subset RSS of the NP/P fits.)
aic_from_fit <- function(fit, n_obs = NULL) {
  r <- residuals(fit)
  aic_ls(sum(r^2), length(r), length(coef(fit)))
}

# Upper bound on c4 (Rule 6), recomputed from the data (D2, PI decision 2026-12-15):
# 1/max((0.1 - SWC)^2) over the observed daily chamber SWC, so the moisture term
# 1 - c4*(0.1 - SWC)^2 stays >= 0 at every observed SWC (was fixed at 35).
C4_MAX <- 1 / max((0.1 - df_all$meanSWC)^2)
message(sprintf("c4 upper bound (Rule 6): %.2f (chamber SWC %.3f-%.3f)", C4_MAX,
                min(df_all$meanSWC), max(df_all$meanSWC)))

# bounds sets
get_bounds <- function(style=c("12","13")){
  style <- match.arg(style)
  # no upper bound on n (Rule 6, PI decision 2026-12-15)
  if (style=="12") list(lower=c(Fref=0, c4=-35, b4=0,   n=0), upper=c(Fref=5, c4=C4_MAX, b4=0.2, n=Inf))
  else             list(lower=c(Fref=0, c4=  0, b4=0,   n=0), upper=c(Fref=5, c4=C4_MAX, b4=0.2, n=Inf))
}


# Fit low/high SWC models around a candidate threshold, then predict all days
fit_threshold <- function(df_all, thr, style, start_hint = NULL, min_n = 20) {
  low  <- df_all  %>% filter(meanSWC <  thr)
  high <- df_all  %>% filter(meanSWC >= thr)
  
  # skip thresholds that leave too few rows to fit
  if (nrow(low)  < min_n || nrow(high) < min_n) return(NULL)
  
  f_low  <- fit_multistart(low,  style, start_hint = start_hint)
  f_high <- fit_multistart(high, style, start_hint = start_hint)
  
  pred_low_all  <- predict_all_days(f_low$best,  new_all)
  pred_high_all <- predict_all_days(f_high$best, new_all)
  pred_comb     <- ifelse(new_all$meanSWC >= thr, pred_high_all, pred_low_all)
  
  list(thr = thr,
       f_low = f_low, f_high = f_high,
       pred_low_all = pred_low_all, pred_high_all = pred_high_all,
       pred_comb = pred_comb)
}



# multi-start fitter
# ---- REPLACE your current fit_multistart() with this ----
fit_multistart <- function(df, style, nstart = MULTISTART, start_hint = NULL) {
  set.seed(SEED)
  b <- get_bounds(style)
  d <- df %>% mutate(GPPmax = GPP_scale)
  
  draw_start <- function(){
    list(
      Fref = runif(1, 0.2, 2.0),
      c4   = if (style=="12") runif(1, -20, 20) else runif(1, 0, 20),
      b4   = runif(1, 0.005, 0.08),
      n    = runif(1, 0.01, 0.8)
    )
  }
  
  # build starts; use hint first (clipped to bounds)
  starts <- list()
  if (!is.null(start_hint)) {
    sh <- as.list(start_hint[c("Fref","c4","b4","n")])
    for (nm in names(sh)) {
      sh[[nm]] <- max(b$lower[[nm]], min(b$upper[[nm]], as.numeric(sh[[nm]])))
    }
    starts[[length(starts)+1]] <- sh
  }
  while (length(starts) < nstart) starts[[length(starts)+1]] <- draw_start()
  
  fits <- vector("list", length(starts)); rss <- rep(Inf, length(starts))
  for (i in seq_along(starts)) {
    st <- starts[[i]]
    fit <- try(
      nlsLM(form, data=d, start=st, lower=b$lower, upper=b$upper,
            control=nls.lm.control(maxiter=1000)),
      silent=TRUE
    )
    if (!inherits(fit,"try-error")) {
      fits[[i]] <- fit
      rss[i] <- sum(residuals(fit)^2)
    }
  }
  if (all(!is.finite(rss))) stop("All multi-start fits failed (style ", style, ").")
  best <- fits[[which.min(rss)]]
  
  coefs <- do.call(rbind, lapply(Filter(Negate(is.null), fits), coef))
  list(best = best,
       coef_spread = apply(coefs, 2, IQR, na.rm=TRUE),
       coef_draws  = coefs)
}


predict_all_days <- function(fit, new_all) pmax(as.numeric(predict(fit, newdata=new_all)), 0)

# year-block CV (leave-one-year-out)
cv_year_block <- function(fit, df_train, df_full, bounds_style = "12") {
  yrs <- sort(unique(year(df_full$date)))
  rmse_test <- c()
  for (y in yrs) {
    train <- df_train %>% filter(year(date)!=y) %>% mutate(GPPmax=GPP_scale)
    test  <- df_full  %>% filter(year(date)==y) %>% mutate(GPPmax=GPP_scale)
    # refit on train (with the bounds style of the fit being evaluated)
    f2 <- try(nlsLM(form, data=train, start=as.list(coef(fit)),
                    lower=get_bounds(bounds_style)$lower, upper=get_bounds(bounds_style)$upper,
                    control=nls.lm.control(maxiter=500)), silent=TRUE)
    if (inherits(f2,"try-error")) { rmse_test <- c(rmse_test, NA_real_); next }
    pred <- pmax(as.numeric(predict(f2, newdata=test)), 0)
    rmse_test <- c(rmse_test, rmse(test$meanRsoil, pred))
  }
  mean(rmse_test, na.rm=TRUE)
}

# NP/P CV: train on subset (!= year), test on same subset (== year)
cv_year_block_subset <- function(df_subset, fit_seed, bounds_style) {
  yrs <- sort(unique(year(df_subset$date)))
  rm <- c()
  for (y in yrs) {
    train <- df_subset %>% filter(year(date)!=y) %>% mutate(GPPmax=GPP_scale)
    test  <- df_subset %>% filter(year(date)==y)  %>% mutate(GPPmax=GPP_scale)
    f2 <- try(nlsLM(form, data=train, start=as.list(coef(fit_seed)),
                    lower=get_bounds(bounds_style)$lower,
                    upper=get_bounds(bounds_style)$upper,
                    control=nls.lm.control(maxiter=500)), silent=TRUE)
    if (inherits(f2,"try-error")) { rm <- c(rm, NA_real_); next }
    pred <- pmax(as.numeric(predict(f2, newdata=test)), 0)
    rm   <- c(rm, rmse(test$meanRsoil, pred))
  }
  mean(rm, na.rm=TRUE)
}

# Threshold CV: true leave-one-year-out — refit low/high components on training
# years inside the loop, then apply the SWC switch to the held-out year.
cv_year_block_threshold <- function(df_all_full, cutoff,
                                    fit_seed_low, fit_seed_high,
                                    bounds_style, min_n = 20) {
  yrs <- sort(unique(year(df_all_full$date)))
  rm <- c()
  for (y in yrs) {
    train <- df_all_full %>% filter(year(date) != y) %>% mutate(GPPmax = GPP_scale)
    test  <- df_all_full %>% filter(year(date) == y) %>% mutate(GPPmax = GPP_scale)

    train_low  <- train %>% filter(meanSWC <  cutoff)
    train_high <- train %>% filter(meanSWC >= cutoff)

    if (nrow(train_low) < min_n || nrow(train_high) < min_n) {
      rm <- c(rm, NA_real_); next
    }

    f_low  <- try(nlsLM(form, data = train_low,
                        start   = as.list(coef(fit_seed_low)),
                        lower   = get_bounds(bounds_style)$lower,
                        upper   = get_bounds(bounds_style)$upper,
                        control = nls.lm.control(maxiter = 500)), silent = TRUE)
    f_high <- try(nlsLM(form, data = train_high,
                        start   = as.list(coef(fit_seed_high)),
                        lower   = get_bounds(bounds_style)$lower,
                        upper   = get_bounds(bounds_style)$upper,
                        control = nls.lm.control(maxiter = 500)), silent = TRUE)

    if (inherits(f_low, "try-error") || inherits(f_high, "try-error")) {
      rm <- c(rm, NA_real_); next
    }

    pred_low  <- pmax(as.numeric(predict(f_low,  newdata = test)), 0)
    pred_high <- pmax(as.numeric(predict(f_high, newdata = test)), 0)
    pt <- ifelse(test$meanSWC >= cutoff, pred_high, pred_low)

    rm <- c(rm, rmse(test$meanRsoil, pt))
  }
  mean(rm, na.rm = TRUE)
}

# Nested threshold CV: leave-one-year-out with the SWC cutoff re-selected inside
# each fold. For every held-out year the grid search runs on the training years
# only (cutoff = lowest training RMSE of the refitted low/high switch); the
# chosen low/high fits are then applied to the held-out year. Nothing from the
# held-out year (data, cutoff or start values) enters the fit.
cv_year_block_threshold_nested <- function(df_all_full, grid, bounds_style, min_n = 20) {
  yrs <- sort(unique(year(df_all_full$date)))
  folds <- lapply(yrs, function(y) {
    train <- df_all_full %>% filter(year(date) != y) %>% mutate(GPPmax = GPP_scale)
    test  <- df_all_full %>% filter(year(date) == y) %>% mutate(GPPmax = GPP_scale)
    hint  <- coef(fit_multistart(train, bounds_style)$best)   # warm start from training years
    best  <- NULL; best_r <- Inf
    for (thr in grid) {
      lo <- train %>% filter(meanSWC <  thr)
      hi <- train %>% filter(meanSWC >= thr)
      if (nrow(lo) < min_n || nrow(hi) < min_n) next
      f_lo <- try(fit_multistart(lo, bounds_style, start_hint = hint), silent = TRUE)
      f_hi <- try(fit_multistart(hi, bounds_style, start_hint = hint), silent = TRUE)
      if (inherits(f_lo, "try-error") || inherits(f_hi, "try-error")) next
      p_tr <- ifelse(train$meanSWC >= thr,
                     predict_all_days(f_hi$best, train),
                     predict_all_days(f_lo$best, train))
      r <- rmse(train$meanRsoil, p_tr)
      if (is.finite(r) && r < best_r) { best_r <- r; best <- list(thr = thr, lo = f_lo$best, hi = f_hi$best) }
    }
    if (is.null(best)) return(tibble(year = y, thr = NA_real_, train_rmse = NA_real_,
                                     test_rmse = NA_real_, n_test = nrow(test)))
    pt <- ifelse(test$meanSWC >= best$thr,
                 predict_all_days(best$hi, test),
                 predict_all_days(best$lo, test))
    tibble(year = y, thr = best$thr, train_rmse = best_r,
           test_rmse = rmse(test$meanRsoil, pt), n_test = nrow(test))
  })
  folds <- bind_rows(folds)
  list(cv = mean(folds$test_rmse, na.rm = TRUE), folds = folds)
}


# ------------------ Fit(s) ------------------
# new_all <- df_all %>% select(date, meanSWC, meanTsoil, meanGPP, meanRsoil) %>% mutate(GPPmax = GPP_scale)


# Build Pulse flag (1=pulse, 0=non-pulse) on the main new_all table
pulse_dates <- df_pulse %>% transmute(date, PulseFlag = 1L)
new_all <- df_all %>%
  select(date, meanSWC, meanTsoil, meanGPP, meanRsoil) %>%
  left_join(pulse_dates, by = "date") %>%
  mutate(PulseFlag = if_else(is.na(PulseFlag), 0L, PulseFlag),
         GPPmax    = GPP_scale)

# # (later, after you compute pred_NP and pred_P)
# Pred_PN <- ifelse(new_all$PulseFlag == 1L, pred_P, pred_NP)



styles <- switch(BOUNDS_STYLE,
                 "12"="12",
                 "13"="13",
                 "12and13"=c("12","13"))

results_list <- list()

for (style in styles) {
  # multi-start per subset
  f_All <- fit_multistart(df_all,   style)
  f_NP  <- fit_multistart(df_np,    style)
  f_P   <- fit_multistart(df_pulse, style)
  
  pred_All <- predict_all_days(f_All$best, new_all)
  pred_NP  <- predict_all_days(f_NP$best,  new_all)
  pred_P   <- predict_all_days(f_P$best,   new_all)  
  
  # Single Pulse/Non-pulse model series (apply NP params on NP days, P params on P days)
  Pred_PN <- ifelse(new_all$PulseFlag == 1L, pred_P, pred_NP)
  
  # ---------------------------
  # Threshold search with re-fitting at each cutoff
  # Use the 'All' fit as a warm start to stabilize low/high fits
  # ---------------------------
  cands <- if (THRESH_SEARCH) THRESH_GRID else 0.15
  best <- NULL; best_rmse <- Inf
  for (thr in cands) {
    th <- try(fit_threshold(df_all, thr, style, start_hint = coef(f_All$best)), silent = TRUE)
    if (inherits(th, "try-error") || is.null(th)) next
    r  <- rmse(new_all$meanRsoil, th$pred_comb)
    if (is.finite(r) && r < best_rmse) { best <- th; best_rmse <- r }
  }
  
  # If no threshold candidate worked, fall back (keep NP/P components and mark Thr as NA)
  if (is.null(best)) {
    best_thr     <- NA_real_
    pred_ThrLow  <- rep(NA_real_, nrow(new_all))
    pred_ThrHigh <- rep(NA_real_, nrow(new_all))
    pred_Thr_opt <- rep(NA_real_, nrow(new_all))
    thr_low_fit  <- NULL
    thr_high_fit <- NULL
  } else {
    best_thr     <- best$thr
    pred_ThrLow  <- best$pred_low_all
    pred_ThrHigh <- best$pred_high_all
    pred_Thr_opt <- best$pred_comb
    thr_low_fit  <- best$f_low$best
    thr_high_fit <- best$f_high$best
  }
  
  # ---------------------------
  # CV metrics (computed after threshold selection)
  # ---------------------------
  obs   <- new_all$meanRsoil
  n_obs <- sum(is.finite(obs) & is.finite(pred_All))
  
  cv_All <- cv_year_block(f_All$best, df_all, df_all, style)
  cv_NP  <- if (CV_FOR_NP_P_THR) cv_year_block_subset(df_np,    f_NP$best,  style) else NA_real_
  cv_P   <- if (CV_FOR_NP_P_THR) cv_year_block_subset(df_pulse, f_P$best,   style) else NA_real_
  # Old scheme (kept for comparison): cutoff chosen on all years, then held
  # fixed in the CV loop, so the held-out year influenced the cutoff.
  cv_Thr_fixedcut <- if (CV_FOR_NP_P_THR && !is.null(best))
    cv_year_block_threshold(new_all, best_thr,
                            best$f_low$best, best$f_high$best, style)
  else NA_real_
  # Reported scheme: cutoff re-selected inside each fold on training years only.
  thr_cv <- if (CV_FOR_NP_P_THR)
    cv_year_block_threshold_nested(new_all, cands, style)
  else list(cv = NA_real_, folds = NULL)
  cv_Thr <- thr_cv$cv
  if (!is.null(thr_cv$folds)) {
    write_csv(mutate(thr_cv$folds, Bounds = style, thr_full_data = best_thr),
              file.path(EVAL_DIR, paste0("threshold_cv_folds_", style, ".csv")))
  }

  # P-NP switch CV: leave-one-year-out — refit NP and P on training years,
  # apply PulseFlag switch to all held-out days, compute RMSE on all days.
  # Analogous to cv_year_block_threshold but switches on PulseFlag (Scientific Rule 1).
  cv_PN <- if (CV_FOR_NP_P_THR) {
    yrs_pn    <- sort(unique(year(new_all$date)))
    cv_PN_vec <- vapply(yrs_pn, function(y) {
      train_np <- df_np    %>% filter(year(date) != y) %>% mutate(GPPmax = GPP_scale)
      train_p  <- df_pulse %>% filter(year(date) != y) %>% mutate(GPPmax = GPP_scale)
      test     <- new_all  %>% filter(year(date) == y)
      if (nrow(train_np) < 5 || nrow(train_p) < 5) return(NA_real_)
      f_np2 <- try(nlsLM(form, data = train_np, start = as.list(coef(f_NP$best)),
                         lower = get_bounds(style)$lower, upper = get_bounds(style)$upper,
                         control = nls.lm.control(maxiter = 500)), silent = TRUE)
      f_p2  <- try(nlsLM(form, data = train_p,  start = as.list(coef(f_P$best)),
                         lower = get_bounds(style)$lower, upper = get_bounds(style)$upper,
                         control = nls.lm.control(maxiter = 500)), silent = TRUE)
      if (inherits(f_np2, "try-error") || inherits(f_p2, "try-error")) return(NA_real_)
      pred_np2 <- pmax(as.numeric(predict(f_np2, newdata = test)), 0)
      pred_p2  <- pmax(as.numeric(predict(f_p2,  newdata = test)), 0)
      pt <- ifelse(test$PulseFlag == 1L, pred_p2, pred_np2)
      rmse(test$meanRsoil, pt)
    }, FUN.VALUE = numeric(1))
    mean(cv_PN_vec, na.rm = TRUE)
  } else NA_real_
  
  # ---------------------------
  # Parameter correlation matrices (CSV)
  # ---------------------------
  if (SHOW_PARAM_CORR) {
    write.csv(param_corr(f_All$coef_draws), file.path(EVAL_DIR, paste0("param_corr_All_", style, ".csv")), row.names=TRUE)
    write.csv(param_corr(f_NP$coef_draws),  file.path(EVAL_DIR, paste0("param_corr_NonPulse_", style, ".csv")), row.names=TRUE)
    write.csv(param_corr(f_P$coef_draws),   file.path(EVAL_DIR, paste0("param_corr_Pulse_", style, ".csv")), row.names=TRUE)
  }
  
  # ---------------------------
  # Driver collinearity (write once)
  # ---------------------------
  if (SHOW_DRIVER_COLL && style == styles[1]) {
    dc <- bind_rows(
      df_all   %>% mutate(Set="All")   %>% select(Set, meanSWC, meanTsoil, meanGPP),
      df_np    %>% mutate(Set="NP")    %>% select(Set, meanSWC, meanTsoil, meanGPP),
      df_pulse %>% mutate(Set="Pulse") %>% select(Set, meanSWC, meanTsoil, meanGPP)
    ) %>%
      group_by(Set) %>%
      summarise(
        cor_SWC_T = cor(meanSWC,  meanTsoil, use="pairwise.complete.obs"),
        cor_SWC_G = cor(meanSWC,  meanGPP,   use="pairwise.complete.obs"),
        cor_T_G   = cor(meanTsoil,meanGPP,   use="pairwise.complete.obs"),
        .groups="drop"
      )
    write_csv(dc, file.path(EVAL_DIR, "driver_collinearity.csv"))
  }
  
  # ---------------------------
  # Metrics table (initialize for this style)
  # ---------------------------
  params_tbl <- dplyr::bind_rows(
    tibble(model=paste0("All_",style),
           Fref=coef(f_All$best)["Fref"], c4=coef(f_All$best)["c4"], b4=coef(f_All$best)["b4"], n=coef(f_All$best)["n"],
           RMSE=rmse(obs,pred_All), MAE=mae(obs,pred_All), MBE=mbe(obs,pred_All), R2=r2_nse(obs,pred_All),
           AIC=aic_from_fit(f_All$best,n_obs), CV_RMSE_YearBlock=cv_All,
           cIQR_Fref=f_All$coef_spread["Fref"], cIQR_c4=f_All$coef_spread["c4"], cIQR_b4=f_All$coef_spread["b4"], cIQR_n=f_All$coef_spread["n"]),
    tibble(model=paste0("NonPulse_",style),
           Fref=coef(f_NP$best)["Fref"], c4=coef(f_NP$best)["c4"], b4=coef(f_NP$best)["b4"], n=coef(f_NP$best)["n"],
           RMSE=rmse(obs,pred_NP), MAE=mae(obs,pred_NP), MBE=mbe(obs,pred_NP), R2=r2_nse(obs,pred_NP),
           AIC=aic_from_fit(f_NP$best,n_obs), CV_RMSE_YearBlock=cv_NP,
           cIQR_Fref=f_NP$coef_spread["Fref"], cIQR_c4=f_NP$coef_spread["c4"], cIQR_b4=f_NP$coef_spread["b4"], cIQR_n=f_NP$coef_spread["n"]),
    tibble(model=paste0("Pulse_",style),
           Fref=coef(f_P$best)["Fref"], c4=coef(f_P$best)["c4"], b4=coef(f_P$best)["b4"], n=coef(f_P$best)["n"],
           RMSE=rmse(obs,pred_P), MAE=mae(obs,pred_P), MBE=mbe(obs,pred_P), R2=r2_nse(obs,pred_P),
           AIC=aic_from_fit(f_P$best,n_obs), CV_RMSE_YearBlock=cv_P,
           cIQR_Fref=f_P$coef_spread["Fref"], cIQR_c4=f_P$coef_spread["c4"], cIQR_b4=f_P$coef_spread["b4"], cIQR_n=f_P$coef_spread["n"]),
    tibble(model=paste0("ThresholdSwitch_",style,"(thr=",sprintf("%.2f",best_thr),")"),
           Fref=NA_real_, c4=NA_real_, b4=NA_real_, n=NA_real_,
           RMSE=rmse(obs,pred_Thr_opt), MAE=mae(obs,pred_Thr_opt), MBE=mbe(obs,pred_Thr_opt), R2=r2_nse(obs,pred_Thr_opt),
           AIC=aic_ls(sum((obs-pred_Thr_opt)^2, na.rm=TRUE), sum(is.finite(obs-pred_Thr_opt)), 9),  # 2 x 4 params + cutoff
           CV_RMSE_YearBlock=cv_Thr, CV_RMSE_FixedCut=cv_Thr_fixedcut,
           cIQR_Fref=NA_real_, cIQR_c4=NA_real_, cIQR_b4=NA_real_, cIQR_n=NA_real_),
    tibble(model = paste0("PNP_Switch_", style),
           Fref = NA_real_, c4 = NA_real_, b4 = NA_real_, n = NA_real_,
           RMSE = rmse(obs, Pred_PN), MAE = mae(obs, Pred_PN),
           MBE  = mbe(obs, Pred_PN),  R2  = r2_nse(obs, Pred_PN),
           AIC  = aic_ls(sum((obs-Pred_PN)^2, na.rm=TRUE), sum(is.finite(obs-Pred_PN)), 8),  # 2 x 4 params
           CV_RMSE_YearBlock = cv_PN,
           cIQR_Fref = NA_real_, cIQR_c4 = NA_real_,
           cIQR_b4   = NA_real_, cIQR_n  = NA_real_)
  )

  # Append fitted threshold sides only if we have them
  if (!is.null(thr_low_fit) && !is.null(thr_high_fit)) {
    params_tbl <- bind_rows(
      params_tbl,
      tibble(model = paste0("Thr_low_", style, "(<", sprintf("%.2f", best_thr), ")"),
             Fref = coef(thr_low_fit)["Fref"],  c4 = coef(thr_low_fit)["c4"],
             b4 = coef(thr_low_fit)["b4"],      n  = coef(thr_low_fit)["n"],
             RMSE = rmse(obs, pred_ThrLow), MAE = mae(obs, pred_ThrLow),
             MBE  = mbe(obs, pred_ThrLow),  R2  = r2_nse(obs, pred_ThrLow),
             AIC  = aic_from_fit(thr_low_fit, n_obs), CV_RMSE_YearBlock = NA_real_,
             cIQR_Fref = best$f_low$coef_spread["Fref"], cIQR_c4 = best$f_low$coef_spread["c4"],
             cIQR_b4   = best$f_low$coef_spread["b4"],   cIQR_n  = best$f_low$coef_spread["n"]),
      tibble(model = paste0("Thr_high_", style, "(≥", sprintf("%.2f", best_thr), ")"),
             Fref = coef(thr_high_fit)["Fref"], c4 = coef(thr_high_fit)["c4"],
             b4 = coef(thr_high_fit)["b4"],     n  = coef(thr_high_fit)["n"],
             RMSE = rmse(obs, pred_ThrHigh), MAE = mae(obs, pred_ThrHigh),
             MBE  = mbe(obs, pred_ThrHigh), R2  = r2_nse(obs, pred_ThrHigh),
             AIC  = aic_from_fit(thr_high_fit, n_obs), CV_RMSE_YearBlock = NA_real_,
             cIQR_Fref = best$f_high$coef_spread["Fref"], cIQR_c4 = best$f_high$coef_spread["c4"],
             cIQR_b4   = best$f_high$coef_spread["b4"],   cIQR_n  = best$f_high$coef_spread["n"])
    )
  }
  
  # ---------------------------
  # Predictions table for this style
  # ---------------------------
  preds_tbl <- new_all %>%
    transmute(date, meanRsoil, meanSWC, meanTsoil, meanGPP,
              Pred_All  = pred_All,
              Pred_PN   = Pred_PN,         # single PN model series
              Pred_NP   = pred_NP,         # components (optional)
              Pred_P    = pred_P,          # components (optional)
              Pred_Thr  = pred_Thr_opt,    # combined threshold series (NA if no threshold workable)
              Pred_ThrLow  = pred_ThrLow,  # NA if no threshold workable
              Pred_ThrHigh = pred_ThrHigh, # NA if no threshold workable
              Thr_used  = best_thr,
              Bounds    = style)
  
  # Standard errors of the best (lowest-RSS) fit of each component (nlsLM summary).
  # SEs of parameters at a bound are not meaningful.
  pn <- c("Fref", "c4", "b4", "n")
  se_of <- function(f) {
    s <- try(summary(f)$coefficients[, "Std. Error"], silent = TRUE)
    if (inherits(s, "try-error") || is.null(f)) setNames(rep(NA_real_, 4), pn) else s[pn]
  }
  fits_by_model <- list(All = f_All$best, NonPulse = f_NP$best, Pulse = f_P$best,
                        Thr_low  = if (!is.null(best)) best$f_low$best,
                        Thr_high = if (!is.null(best)) best$f_high$best)
  key <- sub("_(12|13).*$", "", params_tbl$model)
  se  <- t(vapply(key, function(k) if (!is.null(fits_by_model[[k]])) se_of(fits_by_model[[k]])
                                   else setNames(rep(NA_real_, 4), pn), numeric(4)))
  for (p in pn) params_tbl[[paste0(p, "_se")]] <- unname(se[, p])

  results_list[[style]] <- list(params = params_tbl, preds = preds_tbl)
} # end for (style in styles)


# ===========================
# Bind & write outputs
# ===========================
params_out <- bind_rows(lapply(results_list, `[[`, "params"))

# Flag parameters sitting on a bound (bounds style taken from the model label)
params_out$at_bound <- vapply(seq_len(nrow(params_out)), function(i) {
  st <- if (grepl("_13", params_out$model[i])) "13" else "12"
  b  <- get_bounds(st); hit <- character()
  for (nm in c("Fref","c4","b4","n")) {
    v <- params_out[[nm]][i]
    if (is.finite(v) && (abs(v - b$lower[[nm]]) < 1e-6 || abs(v - b$upper[[nm]]) < 1e-6)) hit <- c(hit, nm)
  }
  paste(hit, collapse = ";")
}, character(1))
if (any(params_out$at_bound != "")) warning("14: parameter(s) at a bound: ",
  paste(params_out$model[params_out$at_bound != ""], params_out$at_bound[params_out$at_bound != ""], collapse = "; "))
preds_out  <- bind_rows(lapply(results_list, `[[`, "preds"))

write_csv(params_out, file.path(EVAL_DIR, "params_metrics.csv"))
write_csv(preds_out,  file.path(IN_DIR,  "Chamber_model_predictions_14.csv"))
message("Wrote: ", file.path(EVAL_DIR,"params_metrics.csv"))
message("Wrote: ", file.path(IN_DIR, "Chamber_model_predictions_14.csv"))

# ===========================
# Minimal plots (saved)
# ===========================
# Annual sums incl. PN and Thr
annual <- preds_out %>%
  group_by(Bounds, year = year(date)) %>%
  summarise(
    Obs = sum(meanRsoil, na.rm=TRUE),
    All = sum(Pred_All,  na.rm=TRUE),
    PN  = sum(Pred_PN,   na.rm=TRUE),
    NP  = sum(Pred_NP,   na.rm=TRUE),
    P   = sum(Pred_P,    na.rm=TRUE),
    Thr = sum(Pred_Thr,  na.rm=TRUE),
    .groups="drop"
  ) %>%
  pivot_longer(-c(Bounds,year), names_to="Series", values_to="Sum")

p_annual <- ggplot(annual, aes(year, Sum, color=Series)) +
  geom_line() + geom_point(size=1) +
  facet_wrap(~ Bounds, scales="free_y") +
  theme_bw() + theme(panel.grid=element_blank()) +
  labs(x="Year", y=expression(paste("Annual ", R[soil])),
       title="Annual sums (Obs vs Models) by bounds style")
ggsave(file.path(FIG_DIR, "Fig7c_RsoilModels_Robust_AnnualSums.png"), p_annual, width=9, height=5, dpi=150, bg="white")

# Obs vs Pred (faceted by model incl. PN)
p_sc <- preds_out %>%
  select(Bounds, meanRsoil, Pred_All, Pred_PN, Pred_NP, Pred_P, Pred_Thr) %>%
  pivot_longer(-c(Bounds,meanRsoil), names_to="Model", values_to="Pred") %>%
  ggplot(aes(meanRsoil, Pred)) +
  geom_point(shape=1, alpha=0.7, size=1.3) +
  geom_abline(slope=1, intercept=0, linetype="dashed") +
  facet_grid(Bounds ~ Model, scales="free") +
  theme_bw() + theme(panel.grid=element_blank()) +
  labs(x=expression(paste("Observed ", R[soil])),
       y=expression(paste("Predicted ", R[soil])),
       title="Observed vs Predicted (by bounds style)")
ggsave(file.path(FIG_DIR, "Fig7d_RsoilModels_Robust_ObsVsPred.png"), p_sc, width=11, height=6, dpi=150, bg="white")

# Residual ACF (All model, example)
resids <- preds_out %>% mutate(res_All = Pred_All - meanRsoil)
png(file.path(FIG_DIR, "Fig_Diagnostics_ACF_All.png"), width=800, height=500, bg="white")
acf(resids$res_All[is.finite(resids$res_All)], main="ACF of residuals (All model)")
dev.off()

# Residual panels (optional)
if (PLOT_RESIDUALS) {
  one <- preds_out %>% filter(Bounds == unique(preds_out$Bounds)[1]) %>%
    mutate(res = Pred_All - meanRsoil)
  p1 <- ggplot(one, aes(Pred_All, res)) + geom_point(alpha=0.5, size=1) +
    geom_hline(yintercept=0, linetype="dashed") +
    theme_bw() + theme(panel.grid=element_blank()) +
    labs(x="Fitted (All)", y="Residual", title="Residual vs Fitted (All)")
  p2 <- ggplot(one, aes(meanSWC, res)) + geom_point(alpha=0.5, size=1) +
    geom_hline(yintercept=0, linetype="dashed") +
    theme_bw() + theme(panel.grid=element_blank()) +
    labs(x="Chamber VWC (volume fraction, port-paired)", y="Residual", title="Residual vs chamber VWC")
  p3 <- ggplot(one, aes(meanTsoil, res)) + geom_point(alpha=0.5, size=1) +
    geom_hline(yintercept=0, linetype="dashed") +
    theme_bw() + theme(panel.grid=element_blank()) +
    labs(x="Tsoil", y="Residual", title="Residual vs Tsoil")
  qq <- qqnorm(one$res, plot.it=FALSE); qqdf <- data.frame(x=qq$x, y=qq$y)
  p4 <- ggplot(qqdf, aes(x, y)) + geom_point(alpha=0.6, size=1) +
    geom_abline(slope=1, intercept=0, linetype="dashed") +
    theme_bw() + theme(panel.grid=element_blank()) +
    labs(x="Theoretical Quantiles", y="Sample Quantiles", title="QQ Plot (Residuals)")
  ggsave(file.path(FIG_DIR, "Fig_Diagnostics_ResvsFitted_All.png"), p1, width=6, height=4, dpi=150, bg="white")
  ggsave(file.path(FIG_DIR, "Fig_Diagnostics_ResvsSWC_All.png"),   p2, width=6, height=4, dpi=150, bg="white")
  ggsave(file.path(FIG_DIR, "Fig_Diagnostics_ResvsTsoil_All.png"), p3, width=6, height=4, dpi=150, bg="white")
  ggsave(file.path(FIG_DIR, "Fig_Diagnostics_QQ_All.png"),         p4, width=6, height=4, dpi=150, bg="white")
}

# ===========================
# Build combined predictions data frame for diagnostics (3-model view)
# ===========================
# Build combined predictions data frame (3-model view)
df_preds <- preds_out %>%
  select(date, obs = meanRsoil,
         Pred_All, Pred_PN, Pred_Thr,
         Pred_NP, Pred_P, Pred_ThrLow, Pred_ThrHigh,
         Bounds, Thr_used) %>%
  pivot_longer(cols = starts_with("Pred_"),
               names_to = "series", values_to = "pred") %>%
  mutate(model = case_when(
    series == "Pred_All" ~ "All",
    series == "Pred_PN"  ~ "Pulse/Non-pulse",
    series == "Pred_Thr" ~ "Threshold",
    series %in% c("Pred_NP","Pred_P") ~ "PN components",
    series %in% c("Pred_ThrLow","Pred_ThrHigh") ~ "Threshold components",
    TRUE ~ "Other"
  ))

# Keep only the 3 final model series
df_preds_3 <- df_preds %>% filter(series %in% c("Pred_All","Pred_PN","Pred_Thr")) %>%
  filter(Bounds == "12")   # one row per day (both bounds styles are stacked in preds_out)

# Drop all-NA series (e.g., Threshold when no valid split)
df_preds_3 <- df_preds_3 %>%
  group_by(series) %>%
  filter(any(is.finite(pred))) %>%
  ungroup()

# Summary table robust to empty series
df_preds_3 %>%
  group_by(series) %>%
  summarise(
    n_pairs = sum(is.finite(pred) & is.finite(obs)),
    RMSE    = safe_rmse(pred, obs),
    R2      = r2_nse(obs, pred),
    .groups = "drop"
  ) %>%
  print()

# Time series (3 panels)
ggplot(df_preds_3, aes(x = date)) +
  geom_point(aes(y = obs), color = "black", size = 0.8, alpha = 0.5) +
  geom_line(aes(y = pred, color = series), size = 0.8) +
  scale_color_manual(values = c(Pred_All="#1b9e77", Pred_PN="#d95f02", Pred_Thr="#7570b3"),
                     labels = c(Pred_All="All", Pred_PN="Pulse/Non-pulse", Pred_Thr="Threshold")) +
  facet_wrap(~ series, scales = "free_y", ncol = 1,
             labeller = as_labeller(c(Pred_All="All", Pred_PN="Pulse/Non-pulse", Pred_Thr="Threshold"))) +
  labs(y = expression(R[soil]~(µmol~CO[2]~m^{-2}~s^{-1})),
       x = "Date", color = NULL,
       title = "Model predictions vs. observations (three-model view)") +
  theme_bw() + theme(legend.position = "bottom")

# Scatter (3 panels)
ggplot(df_preds_3, aes(x = obs, y = pred, color = series)) +
  geom_point(alpha = 0.6, size = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  scale_color_manual(values = c(Pred_All="#1b9e77", Pred_PN="#d95f02", Pred_Thr="#7570b3"),
                     labels = c(Pred_All="All", Pred_PN="Pulse/Non-pulse", Pred_Thr="Threshold")) +
  facet_wrap(~ series, scales = "free",
             labeller = as_labeller(c(Pred_All="All", Pred_PN="Pulse/Non-pulse", Pred_Thr="Threshold"))) +
  labs(x = expression(Observed~R[soil]), y = expression(Predicted~R[soil]),
       color = NULL, title = "Predicted vs Observed (three-model view)") +
  theme_bw() + theme(legend.position = "bottom")

