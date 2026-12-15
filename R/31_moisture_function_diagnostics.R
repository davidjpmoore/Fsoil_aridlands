# 31_moisture_function_diagnostics.R -------------------------------------------
# DIAGNOSTIC (not called by run_all.R; changes no production script). Evidence for
# and against the three moisture terms compared in 30_explore_moisture_and_threshold.R:
#   (a) 1 - c4*(0.10 - SWC)^2   (b) free optimum th   (c) (SWC/0.10)^a
# The fitting engine, forms, bounds, data and multi-start settings are taken from
# script 30 unchanged: its code above "# --- Item 8 runs" is evaluated here.
#
# Reco uses tower SWC5 and ST5; Rsoil uses chamber SWC and Tsoil. Models: All days,
# and the P-NP switch components (NonPulse, Pulse; rainfall-event classification).
#
#   01 binned (shape-free) moisture multipliers with 95% CI, forms overlaid
#   02 median residual (pred - obs) by SWC bin, bootstrap 95% CI, per form
#   03 raw observed flux vs SWC within soil-temperature bands (no model)
#   04 Rsoil free-optimum fit with/without SWC > 0.20 and the two outlier days
#   05 nested leave-one-year-out CV RMSE against threshold cutoff, per form
# Outputs: review/MoistureFunction/0[1-5]_*.png and tables (.csv), or the folder in
# the environment variable MF_OUT (e.g. review/MoistureFunction_2026-12-15)
# -----------------------------------------------------------------------------

lines30 <- readLines("R/30_explore_moisture_and_threshold.R")
stop_at <- grep("^# --- Item 8 runs", lines30)
stopifnot(length(stop_at) == 1)
eval(parse(text = lines30[seq_len(stop_at - 1)]), envir = globalenv())   # engine + data

OUT <- Sys.getenv("MF_OUT", "review/MoistureFunction")   # output folder; set MF_OUT to write elsewhere
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
set.seed(2026)
FORM_LAB <- c(a_fixed_0.10 = "(a) fixed optimum 0.10", b_free_opt = "(b) free optimum",
              c_monotonic = "(c) monotonic (SWC/0.10)^a")
FORM_COL <- c("(a) fixed optimum 0.10" = "#0072B2", "(b) free optimum" = "#D55E00",
              "(c) monotonic (SWC/0.10)^a" = "#009E73")
OUTLIER_DATES <- as.Date(c("2018-06-18", "2018-06-26"))
OFFSET <- as.Date(c("2017-03-01", "2019-03-31"))

# Optional: Reco with another 5 cm SWC series (Part C2, 2026-12-15). If MF_RECO_SWC_CSV
# names a CSV with columns date and SWC5_met (%), Reco SWC is replaced by it (days without a
# value dropped), only the Reco panels are drawn, and the script stops after plot 03.
MET_CSV  <- Sys.getenv("MF_RECO_SWC_CSV", "")
MET_MODE <- nzchar(MET_CSV)
RECO_SWC_LAB <- "tower SWC5"
if (MET_MODE) {
  alt <- read_csv(MET_CSV, show_col_types = FALSE) %>% transmute(date = as.Date(date), SWC_alt = SWC5_met / 100)
  RECO$d <- RECO$d %>% inner_join(alt, by = "date") %>% filter(is.finite(SWC_alt)) %>%
    mutate(SWC = SWC_alt) %>% select(-SWC_alt)
  RECO_SWC_LAB <- "met-station 5 cm SWC"
  message("MF_RECO_SWC_CSV: Reco SWC from ", MET_CSV, " (", nrow(RECO$d), " days)")
}

# Data sets and model subsets ---------------------------------------------------
RECO_X <- RECO; RECO_X$name <- "Reco excl. Mar 2017-Mar 2019"
RECO_X$d <- filter(RECO$d, date < OFFSET[1] | date > OFFSET[2])
subsets <- list(
  list(ds = RECO,  model = "All"), list(ds = RECO,  model = "NonPulse"), list(ds = RECO,  model = "Pulse"),
  list(ds = RSOIL, model = "All"), list(ds = RSOIL, model = "NonPulse"), list(ds = RSOIL, model = "Pulse"))
if (MET_MODE) subsets <- subsets[1:3]   # Reco only
subset_data <- function(ds, model) switch(model, All = ds$d, NonPulse = ds$d[!ds$d$pulse, ], Pulse = ds$d[ds$d$pulse, ])

# SWC bins: 0.02 wide, centred so that 0.10 is a bin centre; merge bins < 20 days
make_bins <- function(swc, width = 0.02, min_n = 20) {
  edges <- seq(floor((min(swc) - 0.01) / width) * width + 0.01, max(swc) + width, by = width)
  b <- cut(swc, edges, right = FALSE, labels = FALSE)
  lev <- sort(unique(b))
  grp <- lev; cnt <- table(factor(b, levels = lev))
  # merge small bins into their neighbour, moving outward from the middle
  repeat {
    cn <- tapply(as.numeric(cnt), grp, sum); small <- names(cn)[cn < min_n]
    if (!length(small) || length(cn) == 1) break
    g <- as.numeric(small[1]); ug <- sort(unique(grp)); i <- match(g, ug)
    nb <- if (i == length(ug)) ug[i - 1] else if (i == 1) ug[2] else
      ug[c(i - 1, i + 1)][which.min(cn[as.character(ug[c(i - 1, i + 1)])])]
    grp[grp == g] <- nb
  }
  map <- setNames(grp, lev)
  id <- as.integer(factor(map[as.character(b)]))
  id
}

# ---- 01: shape-free binned multipliers -----------------------------------------
fit_binned <- function(d, base_ds) {
  bin <- make_bins(d$SWC)
  mids <- tapply(d$SWC, bin, mean); nb <- length(mids)
  ref <- which(tapply(d$SWC, bin, function(s) min(s) <= 0.10 & max(s) >= 0.10))
  ref <- if (length(ref)) ref[1] else which.min(abs(mids - 0.10))
  free <- setdiff(seq_len(nb), ref)
  pn <- c("Fref", "n", "b4", paste0("m", free))
  lo <- c(base_ds$lo, setNames(rep(0, length(free)), paste0("m", free)))
  hi <- c(base_ds$hi, setNames(rep(20, length(free)), paste0("m", free)))
  model <- function(p) {
    m <- rep(1, nb); m[free] <- p[paste0("m", free)]
    p[["Fref"]] * ((d$GPP / base_ds$GPPmax + p[["n"]]) / (1 + p[["n"]])) * exp(p[["b4"]] * d$T) * m[bin]
  }
  best <- NULL
  for (i in 1:10) {
    st <- c(Fref = runif(1, 0.3, 1.5), n = runif(1, 0.05, 0.6), b4 = runif(1, 0.02, 0.06),
            setNames(rep(1, length(free)), paste0("m", free)))
    st <- pmin(pmax(st, lo[pn]), hi[pn])
    r <- try(nls.lm(st, lower = lo[pn], upper = hi[pn], fn = function(p) { names(p) <- pn; model(p) - d$y },
                    control = nls.lm.control(maxiter = 500)), silent = TRUE)
    if (!inherits(r, "try-error") && (is.null(best) || sum(r$fvec^2) < sum(best$fvec^2))) best <- r
  }
  p <- best$par; names(p) <- pn
  # Jacobian-based covariance: s^2 (J'J)^-1
  J <- sapply(seq_along(p), function(j) { h <- 1e-6 * max(1, abs(p[j])); pp <- p; pp[j] <- pp[j] + h
    (model(pp) - model(p)) / h })
  s2 <- sum(best$fvec^2) / (nrow(d) - length(p))
  V <- tryCatch(s2 * solve(crossprod(J)), error = function(e) matrix(NA, length(p), length(p)))
  se <- sqrt(pmax(diag(V), 0)); names(se) <- pn
  m <- rep(1, nb); m[free] <- p[paste0("m", free)]
  mse <- rep(0, nb); mse[free] <- se[paste0("m", free)]
  counts <- as.numeric(table(factor(bin, levels = seq_len(nb))))
  tibble(bin = seq_len(nb), SWC_mid = as.numeric(mids), n_days = counts,
         mult = m, lo95 = pmax(m - 1.96 * mse, 0), hi95 = m + 1.96 * mse, ref = seq_len(nb) == ref,
         at_bound = m <= 1e-6 | m >= 20 - 1e-6)
}
form_curves <- function(d, ds) {
  forms <- make_forms(ds); g <- seq(min(d$SWC), max(d$SWC), length.out = 200)
  bind_rows(lapply(names(FORM_LAB), function(fn) {
    f <- fit_form(d, forms[[fn]], forms$.base)
    tibble(form = FORM_LAB[[fn]], SWC = g, mult = forms[[fn]]$f(f$par, g) / forms[[fn]]$f(f$par, 0.10),
           at_bound = f$at_bound, rss = f$rss, k = length(f$par),
           th = if ("th" %in% names(f$par)) f$par[["th"]] else NA_real_,
           a = if ("a" %in% names(f$par)) f$par[["a"]] else NA_real_)
  }))
}
b1_sets <- c(subsets, list(list(ds = RECO_X, model = "All")))
b1 <- lapply(b1_sets, function(s) {
  d <- subset_data(s$ds, s$model)
  list(bins = mutate(fit_binned(d, s$ds), dataset = s$ds$name, model = s$model),
       curves = mutate(form_curves(d, s$ds), dataset = s$ds$name, model = s$model, N = nrow(d)))
})
bins01 <- bind_rows(lapply(b1, `[[`, "bins")); curves01 <- bind_rows(lapply(b1, `[[`, "curves"))
panel_lab <- function(ds, m) factor(paste(ds, m, sep = ": "),
  levels = c("Reco: All", "Reco: NonPulse", "Reco: Pulse", "Rsoil: All", "Rsoil: NonPulse", "Rsoil: Pulse",
             "Reco excl. Mar 2017-Mar 2019: All"))
bins01$panel <- panel_lab(bins01$dataset, bins01$model); curves01$panel <- panel_lab(curves01$dataset, curves01$model)
fit_lab <- curves01 %>% group_by(panel, form) %>%
  summarise(lab = first(case_when(grepl("^\\(b", form) ~ sprintf("th = %.3f", th),
                                  grepl("^\\(c", form) ~ sprintf("a = %.2f", a), TRUE ~ "")), .groups = "drop") %>%
  group_by(panel) %>% summarise(lab = paste(lab[lab != ""], collapse = "; "), .groups = "drop")
p1 <- ggplot() +
  geom_hline(yintercept = 1, colour = "grey60", linetype = "dashed") +
  geom_errorbar(data = bins01, aes(SWC_mid, ymin = lo95, ymax = hi95), width = 0.004, colour = "grey30") +
  geom_point(data = bins01, aes(SWC_mid, mult, shape = ref), size = 2, fill = "white") +
  geom_line(data = curves01, aes(SWC, mult, colour = form), linewidth = 0.8) +
  geom_text(data = fit_lab, aes(x = -Inf, y = Inf, label = lab), hjust = -0.05, vjust = 1.5, size = 3) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), labels = c("binned multiplier (95% CI)", "reference bin (fixed at 1)")) +
  scale_colour_manual(values = FORM_COL) +
  facet_wrap(~ panel, ncol = 3, scales = "free") +
  labs(x = sprintf("SWC (fraction): %s for Reco, chamber SWC for Rsoil", RECO_SWC_LAB), y = "Moisture multiplier (1 at SWC = 0.10)",
       colour = NULL, shape = NULL,
       title = "Shape-free moisture effect: one multiplier per SWC bin (GPP and temperature terms kept)") +
  theme_bw(base_size = 10) + theme(panel.grid = element_blank(), legend.position = "bottom", legend.box = "vertical")
ggsave(file.path(OUT, "01_binned_moisture_effect.png"), p1, width = 11, height = 10, dpi = 150, bg = "white")
write_csv(bins01, file.path(OUT, "01_binned_moisture_effect.csv"))
write_csv(curves01 %>% group_by(dataset, model, form) %>%
            summarise(N = first(N), k = first(k), rss = first(rss), AIC = aic_ls(first(rss), first(N), first(k)),
                      th = first(th), a = first(a), at_bound = first(at_bound), .groups = "drop"),
          file.path(OUT, "01_form_fits.csv"))

# ---- 02: residuals vs SWC --------------------------------------------------------
boot_med <- function(x, B = 1000) { if (length(x) < 2) return(c(NA, NA))
  quantile(replicate(B, median(sample(x, replace = TRUE))), c(0.025, 0.975)) }
res02 <- bind_rows(lapply(subsets, function(s) {
  d <- subset_data(s$ds, s$model); forms <- make_forms(s$ds); bin <- make_bins(d$SWC)
  bind_rows(lapply(names(FORM_LAB), function(fn) {
    f <- fit_form(d, forms[[fn]], forms$.base)
    r <- predict_form(f, forms[[fn]], forms$.base, d) - d$y
    tibble(bin = bin, SWC = d$SWC, r = r) %>% group_by(bin) %>%
      summarise(SWC_mid = mean(SWC), n_days = n(), med = median(r),
                lo95 = boot_med(r)[1], hi95 = boot_med(r)[2], .groups = "drop") %>%
      mutate(form = FORM_LAB[[fn]])
  })) %>% mutate(dataset = s$ds$name, model = s$model)
}))
res02$panel <- panel_lab(res02$dataset, res02$model)
p2 <- ggplot(res02, aes(SWC_mid, med, colour = form)) +
  geom_hline(yintercept = 0, colour = "grey50", linetype = "dashed") +
  geom_errorbar(aes(ymin = lo95, ymax = hi95), width = 0.004) + geom_point(size = 1.6) + geom_line(linewidth = 0.4) +
  scale_colour_manual(values = FORM_COL, guide = "none") +
  facet_grid(panel ~ form, scales = "free_y") +
  labs(x = "SWC (fraction)", y = expression("Median residual, predicted - observed ("*mu*"mol m"^-2*" s"^-1*")"),
       title = "Residuals against SWC: median per SWC bin with bootstrap 95% CI") +
  theme_bw(base_size = 9) + theme(panel.grid = element_blank(), strip.text.y = element_text(angle = 0))
ggsave(file.path(OUT, "02_residual_vs_SWC.png"), p2, width = 11, height = 12, dpi = 150, bg = "white")
write_csv(res02, file.path(OUT, "02_residual_vs_SWC.csv"))

# ---- 03: raw flux vs SWC by temperature band --------------------------------------
raw03 <- bind_rows(mutate(RECO$d, dataset = sprintf("Reco (%s, ST5)", RECO_SWC_LAB)),
                   if (!MET_MODE) mutate(RSOIL$d, dataset = "Rsoil (chamber SWC, Tsoil)")) %>%
  mutate(Tband = cut(T, c(15, 20, 25, 30, Inf), labels = c("15-20 °C", "20-25 °C", "25-30 °C", "> 30 °C"), right = FALSE),
         status = ifelse(pulse, "Pulse", "Non-pulse")) %>% filter(!is.na(Tband))
med03 <- raw03 %>% mutate(sbin = floor(SWC / 0.02) * 0.02 + 0.01) %>%
  group_by(dataset, Tband, status, sbin) %>%
  summarise(n = n(), med = median(y), q25 = quantile(y, 0.25), q75 = quantile(y, 0.75), .groups = "drop") %>%
  filter(n >= 5)
p3 <- ggplot(raw03, aes(SWC, y, colour = status)) +
  geom_point(alpha = 0.25, size = 0.7) +
  geom_linerange(data = med03, aes(sbin, ymin = q25, ymax = q75), inherit.aes = FALSE, colour = "grey40", alpha = 0.6,
                 position = position_dodge2(width = 0.008)) +
  geom_line(data = med03, aes(sbin, med, colour = status), linewidth = 0.9) +
  geom_point(data = med03, aes(sbin, med, colour = status), size = 1.4) +
  scale_colour_manual(values = c(Pulse = "#D55E00", "Non-pulse" = "#0072B2")) +
  facet_grid(dataset ~ Tband, scales = "free_y") +
  labs(x = "SWC (fraction)", y = expression("Observed flux ("*mu*"mol m"^-2*" s"^-1*")"), colour = NULL,
       title = "Raw data, no model: observed flux against SWC within soil-temperature bands",
       subtitle = "Lines: median per 0.02 SWC bin (bins with >= 5 days); grey bars: interquartile range. Days below 15 °C not shown.") +
  theme_bw(base_size = 10) + theme(panel.grid = element_blank(), legend.position = "bottom")
ggsave(file.path(OUT, "03_raw_flux_vs_SWC_by_Tband.png"), p3, width = 12, height = 7, dpi = 150, bg = "white")
write_csv(med03, file.path(OUT, "03_raw_flux_binned_medians.csv"))
if (MET_MODE) { message("MF_RECO_SWC_CSV set: plots 01-03 (Reco) done; 04-05 skipped."); quit(save = "no") }

# ---- 04: Rsoil hump influence ----------------------------------------------------------
# The moisture-term bound D(th) uses the full observed chamber SWC range in every
# variant, so the curves stay non-negative over all observed SWC (Rule 6) and the
# variants are bounded identically. AIC is comparable only within a variant, so
# delta-AIC against forms (a) and (c) on the same days is reported as well.
forms_rs <- make_forms(RSOIL)
variants <- list("(i) all days" = RSOIL$d,
                 "(ii) without SWC > 0.20" = filter(RSOIL$d, SWC <= 0.20),
                 "(iii) without 2 outlier days" = filter(RSOIL$d, !date %in% OUTLIER_DATES),
                 "(iv) without both" = filter(RSOIL$d, SWC <= 0.20, !date %in% OUTLIER_DATES))
g <- seq(min(RSOIL$d$SWC), max(RSOIL$d$SWC), length.out = 300)
hump <- lapply(names(variants), function(v) {
  d <- variants[[v]]
  fits <- lapply(names(FORM_LAB), function(fn) fit_form(d, forms_rs[[fn]], forms_rs$.base)); names(fits) <- names(FORM_LAB)
  aic <- sapply(names(fits), function(fn) aic_ls(fits[[fn]]$rss, nrow(d), length(fits[[fn]]$par)))
  fb <- fits$b_free_opt
  list(tab = tibble(variant = v, N = nrow(d), SWC_max_fitted = max(d$SWC),
                    th = fb$par[["th"]], k = fb$par[["k"]], c4_implied = fb$par[["k"]] / forms_rs$.D(fb$par[["th"]]),
                    Fref = fb$par[["Fref"]], b4 = fb$par[["b4"]], n = fb$par[["n"]], at_bound = fb$at_bound,
                    AIC_b = aic[["b_free_opt"]], dAIC_b_minus_a = aic[["b_free_opt"]] - aic[["a_fixed_0.10"]],
                    dAIC_b_minus_c = aic[["b_free_opt"]] - aic[["c_monotonic"]],
                    RMSE_b = sqrt(fb$rss / nrow(d))),
       curve = tibble(variant = v, SWC = g,
                      mult = forms_rs$b_free_opt$f(fb$par, g) / forms_rs$b_free_opt$f(fb$par, 0.10),
                      fitted_range = g <= max(d$SWC)))
})
hump_tab <- bind_rows(lapply(hump, `[[`, "tab")); hump_curve <- bind_rows(lapply(hump, `[[`, "curve"))
write_csv(hump_tab, file.path(OUT, "04_rsoil_hump_influence.csv"))
VAR_COL <- setNames(c("black", "#0072B2", "#E69F00", "#CC79A7"), names(variants))
p4 <- ggplot(hump_curve, aes(SWC, mult, colour = variant)) +
  geom_hline(yintercept = 1, colour = "grey70", linetype = "dashed") +
  geom_vline(xintercept = 0.20, colour = "grey70", linetype = "dotted") +
  geom_line(aes(linetype = fitted_range), linewidth = 0.9) +
  geom_rug(data = RSOIL$d, aes(SWC), inherit.aes = FALSE, alpha = 0.2, sides = "b") +
  scale_linetype_manual(values = c(`TRUE` = "solid", `FALSE` = "22"), labels = c("extrapolated", "within fitted SWC range")) +
  scale_colour_manual(values = VAR_COL, labels = sprintf("%s: th = %.3f, ΔAIC(b-a) = %.1f, at bound: %s",
                                                         hump_tab$variant, hump_tab$th, hump_tab$dAIC_b_minus_a,
                                                         ifelse(hump_tab$at_bound == "", "none", hump_tab$at_bound))) +
  labs(x = "Chamber SWC (fraction); rug = observed days", y = "Moisture term, form (b), scaled to 1 at SWC = 0.10",
       colour = NULL, linetype = NULL,
       title = "Rsoil free-optimum fit (All days model): influence of wet days and of the two outlier days") +
  guides(colour = guide_legend(ncol = 1)) +
  theme_bw(base_size = 10) + theme(panel.grid = element_blank(), legend.position = "bottom", legend.box = "vertical")
ggsave(file.path(OUT, "04_rsoil_hump_influence.png"), p4, width = 9, height = 7, dpi = 150, bg = "white")

# ---- 05: threshold cutoff vs form (nested LOYO CV) -----------------------------------
thr_scan <- function(ds) {
  forms <- make_forms(ds); d <- ds$d; yrs <- sort(unique(d$year))
  bind_rows(lapply(names(FORM_LAB), function(fn) {
    fm <- forms[[fn]]; base <- forms$.base
    bind_rows(lapply(GRID, function(c0) {
      full <- {
        lo <- d[d$SWC < c0, ]; hi <- d[d$SWC >= c0, ]
        if (nrow(lo) < MIN_N || nrow(hi) < MIN_N) NA_real_ else {
          flo <- fit_form(lo, fm, base); fhi <- fit_form(hi, fm, base); sqrt((flo$rss + fhi$rss) / nrow(d)) } }
      bind_rows(lapply(yrs, function(yr) {
        tr <- d[d$year != yr, ]; te <- d[d$year == yr, ]
        lo <- tr[tr$SWC < c0, ]; hi <- tr[tr$SWC >= c0, ]
        if (nrow(lo) < MIN_N || nrow(hi) < MIN_N)
          return(tibble(cutoff = c0, year = yr, train_rmse = NA_real_, test_rmse = NA_real_))
        flo <- fit_form(lo, fm, base); fhi <- fit_form(hi, fm, base)
        ptr <- ifelse(tr$SWC >= c0, predict_form(fhi, fm, base, tr), predict_form(flo, fm, base, tr))
        pte <- ifelse(te$SWC >= c0, predict_form(fhi, fm, base, te), predict_form(flo, fm, base, te))
        tibble(cutoff = c0, year = yr, train_rmse = rmse(tr$y, ptr), test_rmse = rmse(te$y, pte))
      })) %>% mutate(full_rmse = full)
    })) %>% mutate(form = FORM_LAB[[fn]], dataset = ds$name)
  }))
}
message(format(Sys.time(), "%H:%M:%S"), " threshold scan (05) ...")
scan <- bind_rows(thr_scan(RECO), thr_scan(RSOIL))
write_csv(scan, file.path(OUT, "05_threshold_by_form_folds.csv"))
cv_curve <- scan %>% group_by(dataset, form, cutoff) %>%
  summarise(cv_rmse = if (all(is.finite(test_rmse))) mean(test_rmse) else NA_real_,
            full_rmse = first(full_rmse), .groups = "drop")
fold_pick <- scan %>% filter(is.finite(train_rmse)) %>% group_by(dataset, form, year) %>%
  slice_min(train_rmse, n = 1, with_ties = FALSE) %>% ungroup()
full_pick <- cv_curve %>% filter(is.finite(full_rmse)) %>% group_by(dataset, form) %>%
  slice_min(full_rmse, n = 1, with_ties = FALSE) %>% ungroup()
summ05 <- fold_pick %>% group_by(dataset, form) %>%
  summarise(fold_cutoffs = paste(sprintf("%d:%.2f", year, cutoff), collapse = " "),
            nested_cv_rmse = mean(test_rmse), .groups = "drop") %>%
  left_join(select(full_pick, dataset, form, full_data_cutoff = cutoff, full_data_rmse = full_rmse), by = c("dataset", "form")) %>%
  left_join(cv_curve %>% filter(is.finite(cv_rmse)) %>% group_by(dataset, form) %>%
              slice_min(cv_rmse, n = 1, with_ties = FALSE) %>%
              select(dataset, form, best_fixed_cutoff_by_cv = cutoff, best_fixed_cv_rmse = cv_rmse), by = c("dataset", "form")) %>%
  left_join(cv_curve %>% filter(abs(cutoff - 0.15) < 1e-9) %>% select(dataset, form, cv_rmse_at_0.15 = cv_rmse), by = c("dataset", "form"))
write_csv(summ05, file.path(OUT, "05_threshold_by_form.csv"))
p5 <- ggplot(cv_curve, aes(cutoff, cv_rmse, colour = form)) +
  geom_line(linewidth = 0.8) + geom_point(size = 1) +
  geom_vline(data = full_pick, aes(xintercept = cutoff, colour = form), linetype = "dashed") +
  geom_point(data = fold_pick %>% group_by(dataset, form, cutoff) %>% summarise(nf = n(), .groups = "drop") %>%
               left_join(cv_curve, by = c("dataset", "form", "cutoff")),
             aes(cutoff, cv_rmse, size = nf), shape = 21, fill = NA, stroke = 1) +
  geom_hline(data = summ05, aes(yintercept = nested_cv_rmse, colour = form), linetype = "dotted") +
  scale_colour_manual(values = FORM_COL) + scale_size_continuous(range = c(2, 6), breaks = 1:8) +
  facet_wrap(~ dataset, scales = "free_y") +
  labs(x = "SWC cutoff (fraction)", y = "Leave-one-year-out CV RMSE (cutoff fixed in all folds)",
       colour = NULL, size = "folds choosing\nthis cutoff",
       title = "Threshold switch: CV RMSE against cutoff, by moisture form",
       subtitle = "Dashed vertical: cutoff selected on all data. Open circles: per-fold choices (training years only). Dotted horizontal: nested CV RMSE.") +
  theme_bw(base_size = 10) + theme(panel.grid = element_blank(), legend.position = "bottom", legend.box = "vertical")
ggsave(file.path(OUT, "05_threshold_by_form.png"), p5, width = 11, height = 6, dpi = 150, bg = "white")

options(width = 200)
print(read_csv(file.path(OUT, "01_form_fits.csv"), show_col_types = FALSE), n = 30)
print(hump_tab); print(summ05)
