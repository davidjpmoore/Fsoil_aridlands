# side_projects/harmonised_swc/01_harmonised_swc.R
#
# EXPLORATORY (Part 1 of logs/prompts/2026-12-15_harmonised-swc-port-pairing.md). No production
# change. A harmonised 5 cm soil-moisture index for the tower Reco models, from the two probes
# that cover 2013-2020:
#   RG82 : production tower SWC5 (Rule 11 corrected), out/derived/years_sum1_DM.csv
#   MET  : Russ Scott's met-station 5 cm series, daily, as built by
#          side_projects/swc5_treatments/01_swc5_treatments.R (interval-end stamps)
# Relative wetness (DEFINED CHOICE): W = (SWC - p01)/(p99 - p01), percentiles of the sensor's
# daily means over 2013-2020; for RG82 separately before and from 2017-02-28. Not clipped.
# Indices: H = mean of W_RG82 and W_MET (whichever available); R = W_RG82; M = W_MET.
# Moisture term (DEFINED CHOICE): (max(W, 0.01)/W_ref)^a, W_ref = median of the index over the
# 2013-2020 days. Production comparison: (SWC/0.10)^a on SWC5 (Part A).
# Fits: Part A settings (form c, a in [0,3], n >= 1e-4 uncapped, 20 starts; leave-one-year-out
# CV). Threshold switch: grid on W 0.05-0.95 (production: SWC 0.05-0.30), step 0.01, >= 20 days
# per side, lowest training RMSE, re-selected in each fold (nested CV).
# Shape-free multipliers for H (PI decision 2026-12-15): 0.05 bins, reference bin at W_ref.
#
# Run from the project root (after side_projects/swc5_treatments/01_swc5_treatments.R):
#   Rscript side_projects/harmonised_swc/01_harmonised_swc.R

source("R/00_setup.R")
source("R/000_figure_style.R")
source("side_projects/common/shapefree_multipliers.R")

OUT      <- "side_projects/harmonised_swc/results"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
MET_DAILY <- "side_projects/swc5_treatments/results/B1_daily_series_2013_2020.csv"
if (!file.exists(MET_DAILY)) stop("Run side_projects/swc5_treatments/01_swc5_treatments.R first (", MET_DAILY, ")")
BREAK    <- as.Date("2017-02-28")
W_FLOOR  <- 0.01
GRID_W   <- seq(0.05, 0.95, by = 0.01)

ys <- read_csv("out/derived/years_sum1_DM.csv", show_col_types = FALSE) %>% mutate(date = as.Date(date))
GPPMAX <- max(ys$meanGPP, na.rm = TRUE)                                  # global max (Rule 4)
met <- read_csv(MET_DAILY, show_col_types = FALSE) %>% transmute(date = as.Date(date), MET = SWC5_met)

day <- tibble(date = seq(as.Date("2013-01-01"), as.Date("2020-12-31"), by = "day")) %>%
  left_join(select(ys, date, RG82 = meanSWC5), by = "date") %>%
  left_join(met, by = "date") %>%
  mutate(year = year(date), regime = ifelse(date < BREAK, "before 2017-02-28", "from 2017-02-28"))

# --- 1b: relative wetness ----------------------------------------------------------
pct <- function(v) quantile(v, c(0.01, 0.99), na.rm = TRUE, names = FALSE)
scal <- bind_rows(
  day %>% group_by(regime) %>% summarise(sensor = "RG82", n_days = sum(!is.na(RG82)),
                                         p01 = pct(RG82)[1], p99 = pct(RG82)[2], .groups = "drop"),
  tibble(sensor = "MET", regime = "2013-2020", n_days = sum(!is.na(day$MET)),
         p01 = pct(day$MET)[1], p99 = pct(day$MET)[2])) %>% relocate(sensor)
write_csv(scal, file.path(OUT, "1b_scaling_percentiles.csv"))
sc <- function(s, r) scal %>% filter(sensor == s, regime == r)
day <- day %>% mutate(
  W_RG82 = ifelse(regime == "before 2017-02-28",
                  (RG82 - sc("RG82", "before 2017-02-28")$p01) / (sc("RG82", "before 2017-02-28")$p99 - sc("RG82", "before 2017-02-28")$p01),
                  (RG82 - sc("RG82", "from 2017-02-28")$p01)   / (sc("RG82", "from 2017-02-28")$p99   - sc("RG82", "from 2017-02-28")$p01)),
  W_MET  = (MET - sc("MET", "2013-2020")$p01) / (sc("MET", "2013-2020")$p99 - sc("MET", "2013-2020")$p01),
  H = rowMeans(cbind(W_RG82, W_MET), na.rm = TRUE), H = ifelse(is.nan(H), NA, H),
  R = W_RG82, M = W_MET)

# --- 1c: index reference and floor ----------------------------------------------------
IDX <- c("H", "R", "M")
model_days <- ys %>% filter(year(date) %in% 2013:2020) %>%
  transmute(date, year = year(date), meanRECO, GPP = meanGPP, T = meanST5, GPPmax = GPPMAX,
            pulse = max_pulse_duration > 0) %>%
  filter(is.finite(meanRECO), is.finite(GPP), is.finite(T), !is.na(pulse))
ref_tab <- bind_rows(lapply(IDX, function(ix) {
  v <- day[[ix]]; vm <- day[[ix]][day$date %in% model_days$date]
  tibble(index = ix, W_ref_median = median(v, na.rm = TRUE), n_days = sum(!is.na(v)),
         min = min(v, na.rm = TRUE), max = max(v, na.rm = TRUE),
         days_below_floor_all = sum(v < W_FLOOR, na.rm = TRUE),
         days_below_floor_model = sum(vm < W_FLOOR, na.rm = TRUE),
         days_below_0 = sum(v < 0, na.rm = TRUE), days_above_1 = sum(v > 1, na.rm = TRUE))
}))
write_csv(ref_tab, file.path(OUT, "1c_index_reference_and_floor.csv"))
write_csv(day, file.path(OUT, "1_daily_indices_2013_2020.csv"))     # derived from MET; not committed

# --- 1d: comparisons -----------------------------------------------------------------------
SER <- c("H", "R", "M", "SWC5_production")
dd <- day %>% mutate(SWC5_production = RG82)
pairs <- combn(SER, 2, simplify = FALSE)
cmp <- bind_rows(lapply(pairs, function(pr) {
  bind_rows(dd %>% mutate(year = as.character(year)), dd %>% mutate(year = "2013-2020")) %>%
    group_by(year) %>%
    summarise(a = pr[1], b = pr[2], n_days = sum(!is.na(.data[[pr[1]]]) & !is.na(.data[[pr[2]]])),
              r = cor(.data[[pr[1]]], .data[[pr[2]]], use = "complete.obs"),
              mean_diff_a_minus_b = if (pr[2] == "SWC5_production") NA_real_ else
                mean(.data[[pr[1]]] - .data[[pr[2]]], na.rm = TRUE), .groups = "drop")
}))
write_csv(cmp, file.path(OUT, "1d_pairwise_by_year.csv"))
agree <- dd %>% filter(!is.na(W_RG82), !is.na(W_MET)) %>% group_by(regime) %>%
  summarise(n_days = n(), mean_diff_RG82_minus_MET = mean(W_RG82 - W_MET), sd_diff = sd(W_RG82 - W_MET),
            rmsd = sqrt(mean((W_RG82 - W_MET)^2)), r = cor(W_RG82, W_MET), .groups = "drop")
write_csv(agree, file.path(OUT, "1d_agreement_W_RG82_vs_W_MET.csv"))

COLS <- c(H = "black", R = "#D55E00", M = "#0072B2")
pA <- dd %>% select(date, all_of(IDX)) %>% pivot_longer(-date, names_to = "index") %>%
  ggplot(aes(date, value, colour = index)) +
  annotate("rect", xmin = BREAK, xmax = as.Date("2018-12-31"), ymin = -Inf, ymax = Inf, fill = "grey92") +
  geom_hline(yintercept = c(0, 1), colour = "grey60", linetype = "dotted") +
  geom_line(linewidth = 0.3, alpha = 0.9) + scale_colour_manual(values = COLS) +
  labs(x = NULL, y = "Relative wetness W", colour = NULL,
       title = "Daily relative-wetness indices, 2013-2020",
       subtitle = "H = mean of W_RG82 and W_MET; R = W_RG82 (scaled separately before/from 2017-02-28); M = W_MET. Grey: 2017-02-28 to 2018-12-31.") +
  theme_pub() + theme(legend.position = "bottom")
ggsave(file.path(OUT, "1d_indices_timeseries.png"), pA, width = 10, height = 4.5, dpi = SAVE_DPI_DIAG, bg = "white")
pB <- ggplot(dd %>% filter(!is.na(W_RG82), !is.na(W_MET)), aes(W_MET, W_RG82)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey60", linetype = "dashed") +
  geom_point(size = 0.4, alpha = 0.4) + facet_wrap(~ regime) +
  labs(x = "W_MET", y = "W_RG82", title = "Relative wetness: tower (RG82) against met station") + theme_pub()
ggsave(file.path(OUT, "1d_W_RG82_vs_W_MET.png"), pB, width = 9, height = 4.5, dpi = SAVE_DPI_DIAG, bg = "white")

# --- 1e: Reco refits ----------------------------------------------------------------------
form_idx <- meanRECO ~ Fref * ((GPP / GPPmax + n) / (1 + n)) * Xr^a * exp(b4 * T)
pred_idx <- function(co, d) pmax(with(d, co[["Fref"]] * ((GPP / GPPmax + co[["n"]]) / (1 + co[["n"]])) *
                                         Xr^co[["a"]] * exp(co[["b4"]] * T)), 0)
fit1 <- function(d) fit_nlsLM_multistart(form_idx, d, reco_draw_start, RECO_LOWER, RECO_UPPER)
select_cutoff <- function(d, grid) {
  best <- NULL
  for (c0 in grid) {
    lo <- d[d$Z < c0, ]; hi <- d[d$Z >= c0, ]
    if (nrow(lo) < 20 || nrow(hi) < 20) next
    f_lo <- try(fit1(lo), silent = TRUE); f_hi <- try(fit1(hi), silent = TRUE)
    if (inherits(f_lo, "try-error") || inherits(f_hi, "try-error")) next
    r <- rmse(d$meanRECO, ifelse(d$Z >= c0, pred_idx(coef(f_hi), d), pred_idx(coef(f_lo), d)))
    if (is.finite(r) && (is.null(best) || r < best$rmse)) best <- list(cutoff = c0, rmse = r, lo = f_lo, hi = f_hi)
  }
  best
}
fit_structure <- function(d, st, grid) {
  if (st == "Mean") { f <- fit1(d)
    return(list(predict = function(nd) pred_idx(coef(f), nd), k = 4, comps = list(All = f), cutoff = NA)) }
  if (st == "P-NP") { fn <- fit1(d[!d$pulse, ]); fp <- fit1(d[d$pulse, ])
    return(list(predict = function(nd) ifelse(nd$pulse, pred_idx(coef(fp), nd), pred_idx(coef(fn), nd)),
                k = 8, comps = list(NonPulse = fn, Pulse = fp), cutoff = NA)) }
  s <- select_cutoff(d, grid)
  list(predict = function(nd) ifelse(nd$Z >= s$cutoff, pred_idx(coef(s$hi), nd), pred_idx(coef(s$lo), nd)),
       k = 9, comps = list(Below = s$lo, Above = s$hi), cutoff = s$cutoff)
}
SPECS <- list(
  H = list(z = "H", ref = ref_tab$W_ref_median[ref_tab$index == "H"], floor = W_FLOOR, grid = GRID_W),
  R = list(z = "R", ref = ref_tab$W_ref_median[ref_tab$index == "R"], floor = W_FLOOR, grid = GRID_W),
  M = list(z = "M", ref = ref_tab$W_ref_median[ref_tab$index == "M"], floor = W_FLOOR, grid = GRID_W),
  production = list(z = "RG82", ref = 0.10, floor = NA, grid = RECO_THR_GRID, scale = 100))
metrics <- list(); params <- list(); folds <- list()
for (sn in names(SPECS)) {
  sp <- SPECS[[sn]]
  d <- model_days %>% left_join(select(day, date, Zraw = all_of(sp$z)), by = "date") %>%
    mutate(Z = if (!is.null(sp$scale)) Zraw / sp$scale else Zraw,
           Xr = if (is.na(sp$floor)) Z / sp$ref else pmax(Z, sp$floor) / sp$ref) %>%
    filter(is.finite(Z))
  for (st in c("Mean", "P-NP", "SWC threshold")) {
    message(format(Sys.time(), "%H:%M:%S"), "  ", sn, "  ", st)
    full <- fit_structure(d, st, sp$grid); p <- full$predict(d)
    oof <- rep(NA_real_, nrow(d)); fl <- list()
    for (yr in sort(unique(d$year))) {
      te <- d$year == yr; fs <- fit_structure(d[!te, ], st, sp$grid)
      oof[te] <- fs$predict(d[te, ])
      fl[[length(fl) + 1]] <- tibble(index = sn, model = st, year = yr, cutoff = fs$cutoff,
                                     test_rmse = rmse(d$meanRECO[te], oof[te]), n_test = sum(te))
    }
    fl <- bind_rows(fl); folds[[length(folds) + 1]] <- fl
    pr <- bind_rows(lapply(names(full$comps), function(cn)
      fit_params_row(full$comps[[cn]], cn, RECO_LOWER, RECO_UPPER))) %>%
      mutate(index = sn, structure = st, .before = 1)
    params[[length(params) + 1]] <- pr
    metrics[[length(metrics) + 1]] <- tibble(
      index = sn, model = st, N = nrow(d), k = full$k, moisture_ref = sp$ref,
      days_floored = if (is.na(sp$floor)) 0L else sum(d$Z < sp$floor), cutoff = full$cutoff,
      RMSE = rmse(d$meanRECO, p), R2 = r2_nse(d$meanRECO, p), MBE = mbe(d$meanRECO, p),
      AIC = aic_ls(sum((d$meanRECO - p)^2), nrow(d), full$k), CV_RMSE = mean(fl$test_rmse),
      CV_note = if (st == "SWC threshold") "nested (cutoff re-selected per fold)" else "leave-one-year-out",
      fold_cutoffs = if (st == "SWC threshold") paste(sprintf("%d:%.2f", fl$year, fl$cutoff), collapse = " ") else NA_character_,
      pulse_share_obs = sum(d$meanRECO[d$pulse]) / sum(d$meanRECO),
      pulse_share_pred = sum(p[d$pulse]) / sum(p),
      params_at_bound = paste(paste0(pr$model, ":", pr$at_bound)[pr$at_bound != ""], collapse = " "))
  }
}
metrics <- bind_rows(metrics); params <- bind_rows(params); folds <- bind_rows(folds)
write_csv(metrics, file.path(OUT, "1e_reco_metrics.csv"))
write_csv(params,  file.path(OUT, "1e_reco_params.csv"))
write_csv(folds,   file.path(OUT, "1e_reco_cv_folds.csv"))

# Cutoff equivalents in each sensor's % VWC (W cutoff c -> p01 + c (p99 - p01))
thr <- metrics %>% filter(model == "SWC threshold")
eq <- bind_rows(lapply(seq_len(nrow(thr)), function(i) {
  c0 <- thr$cutoff[i]
  if (thr$index[i] == "production") {
    v <- 100 * c0
    return(tibble(index = "production", cutoff = c0, RG82_pct = v,
                  W_RG82_before = (v - sc("RG82", "before 2017-02-28")$p01) / (sc("RG82", "before 2017-02-28")$p99 - sc("RG82", "before 2017-02-28")$p01),
                  W_RG82_from   = (v - sc("RG82", "from 2017-02-28")$p01) / (sc("RG82", "from 2017-02-28")$p99 - sc("RG82", "from 2017-02-28")$p01),
                  RG82_pct_before = NA, RG82_pct_from = NA, MET_pct = NA))
  }
  tibble(index = thr$index[i], cutoff = c0, RG82_pct = NA, W_RG82_before = NA, W_RG82_from = NA,
         RG82_pct_before = sc("RG82", "before 2017-02-28")$p01 + c0 * (sc("RG82", "before 2017-02-28")$p99 - sc("RG82", "before 2017-02-28")$p01),
         RG82_pct_from   = sc("RG82", "from 2017-02-28")$p01   + c0 * (sc("RG82", "from 2017-02-28")$p99   - sc("RG82", "from 2017-02-28")$p01),
         MET_pct         = sc("MET", "2013-2020")$p01          + c0 * (sc("MET", "2013-2020")$p99          - sc("MET", "2013-2020")$p01))
}))
write_csv(eq, file.path(OUT, "1e_cutoff_equivalents.csv"))
options(width = 220); print(metrics %>% select(-CV_note), width = 220); print(eq)

# --- 1f: shape-free multipliers with H ------------------------------------------------------
Href <- SPECS$H$ref
dH <- model_days %>% left_join(select(day, date, H), by = "date") %>% filter(is.finite(H)) %>% rename(y = meanRECO)
lo_b <- c(Fref = 0, n = 1e-4, b4 = 0); hi_b <- c(Fref = 10, n = Inf, b4 = 0.2)
subs <- list(All = dH, NonPulse = filter(dH, !pulse), Pulse = filter(dH, pulse))
bins <- bind_rows(lapply(names(subs), function(m) {
  s <- subs[[m]]
  fit_binned_gen(s, s$H, Href, 0.05, GPPMAX, lo_b, hi_b) %>% mutate(model = m, N = nrow(s))
}))
curve <- bind_rows(lapply(names(subs), function(m) {
  co <- params %>% filter(index == "H", structure == if (m == "All") "Mean" else "P-NP",
                          model == m)
  g <- seq(min(subs[[m]]$H), max(subs[[m]]$H), length.out = 200)
  tibble(model = m, H = g, mult = (pmax(g, W_FLOOR) / Href)^co$a, a = co$a)
}))
write_csv(bins, file.path(OUT, "1f_H_binned_multipliers.csv"))
pF <- ggplot() +
  geom_hline(yintercept = 1, colour = "grey60", linetype = "dashed") +
  geom_vline(xintercept = Href, colour = "grey80") +
  geom_errorbar(data = bins, aes(x_mid, ymin = lo95, ymax = hi95), width = 0.01, colour = "grey30") +
  geom_point(data = bins, aes(x_mid, mult, shape = ref), size = 2, fill = "white") +
  geom_line(data = curve, aes(H, mult), colour = "#009E73", linewidth = 0.8) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 21), labels = c("binned multiplier (95% CI)", "reference bin (fixed at 1)")) +
  facet_wrap(~ model, scales = "free_y") +
  labs(x = "Harmonised relative wetness H", y = sprintf("Moisture multiplier (1 at H = %.3f)", Href), shape = NULL,
       title = "Reco: shape-free moisture effect against the harmonised index H",
       subtitle = "0.05-wide bins (merged to >= 20 days); green: fitted (max(H, 0.01)/W_ref)^a from the Mean (All) and P-NP fits") +
  theme_bw(base_size = 10) + theme(panel.grid = element_blank(), legend.position = "bottom")
ggsave(file.path(OUT, "1f_H_binned_multipliers.png"), pF, width = 11, height = 4.5, dpi = 150, bg = "white")

# --- .meta.json ----------------------------------------------------------------------------
commit <- system("git rev-parse --short HEAD", intern = TRUE)
for (f in setdiff(list.files(OUT, full.names = TRUE, pattern = "\\.(csv|png)$"),
                  file.path(OUT, "1_daily_indices_2013_2020.csv"))) {
  jsonlite::write_json(list(
    file = f, run_time = format(file.mtime(f), "%Y-%m-%dT%H:%M:%S%z"), commit = commit,
    script = "side_projects/harmonised_swc/01_harmonised_swc.R",
    inputs = c("out/derived/years_sum1_DM.csv (Part A production)",
               paste(MET_DAILY, "(met-station daily, derived from the gitignored workbook; not committed)")),
    notes = "Exploratory, Part 1. Relative wetness and W_ref are defined choices of the prompt; scaling uses all 2013-2020 days (also inside CV folds)."),
    paste0(f, ".meta.json"), auto_unbox = TRUE, pretty = TRUE)
}
message("done")
