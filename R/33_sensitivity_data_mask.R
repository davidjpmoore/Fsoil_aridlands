# 33_sensitivity_data_mask.R ----------------------------------------------------
# BASELINE CHECK ON THE PRODUCTION MOISTURE SERIES (exploratory; not called by
# run_all.R; changes no production script, figure script or final/figures file).
#
# 2026-12-16 (PI request): variants V1 (Rsoil days with < 3 ports reporting dropped)
# and V2 (tower SWC5 offset period masked), and with them V3 = V1 + V2, are RETIRED.
# V1 counted ports with any Rsoil, not paired ports (Rule 20), and Rule 13 now drops
# days with < 2 paired ports; V2 masked a tower SWC5 offset that Rule 11 corrects, and
# Reco now uses H (Rule 19). Their last outputs stay in review/Sensitivity_DataMask/
# (marked retired in its README); the code that made them is in git history (last at
# commit 4732aa8).
#
# What remains is V0, the baseline, on the production moisture series (Reco on H,
# Rsoil on port-paired chamber VWC), with every moisture form of R/30 and every model:
#   Mean (All), P-NP switch, threshold switch at the production cutoff (THR_fixed:
#   H 0.47 for Reco, chamber VWC 0.11 for Rsoil) and with the cutoff selected on the
#   grid and re-selected in each CV fold (THR_grid).
# V0 must reproduce
#   - the Phase 3 metrics of R/30 (out/model_eval/phase3/phase3_metrics.csv),
#   - the production metrics of 07 and 07b (Reco, form c on H) and 14 (Rsoil, form a),
#   - the within-season pulse shares of R/19,
# else the script stops after writing 00_V0_reproduction_check.csv.
#
# Engine: R/30 is evaluated unchanged from its code above "# --- Item 8 runs"; the
# form labels come from R/31.
# Outputs: review/Sensitivity_DataMask/ (00_V0_reproduction_check.csv, sensitivity_*.csv,
#          sensitivity_summary.md, pulse_share_*.csv).
# -----------------------------------------------------------------------------

lines30 <- readLines("R/30_explore_moisture_and_threshold.R")
stop_at <- grep("^# --- Item 8 runs", lines30); stopifnot(length(stop_at) == 1)
eval(parse(text = lines30[seq_len(stop_at - 1)]), envir = globalenv())

pick_defs <- function(path, names) {          # evaluate only selected top-level assignments
  ex <- parse(path)
  keep <- vapply(ex, function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                   as.character(e[[2]])[1] %in% names, logical(1))
  for (e in ex[keep]) eval(e, envir = globalenv())
  missing <- setdiff(names, ls(globalenv())); if (length(missing)) stop("Not found in ", path, ": ", paste(missing, collapse = ", "))
}
pick_defs("R/31_moisture_function_diagnostics.R", c("FORM_LAB"))

OUT <- "review/Sensitivity_DataMask"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

# Production cutoffs (threshold model, Rule 2)
FIXED_CUT <- c(Reco  = read_csv("out/derived/reco_threshold_selected.csv", show_col_types = FALSE)$cutoff[1],
               Rsoil = unique(read_csv("out/derived/Chamber_model_predictions_14.csv", show_col_types = FALSE)$Thr_used))
versions <- list(Reco_V0 = RECO, Rsoil_V0 = RSOIL)

# ---- 1. Fits: every dataset x form x structure ---------------------------------------
runs <- list()
for (vn in names(versions)) {
  ds <- versions[[vn]]; flux <- ds$name
  for (fm in names(FORM_LAB)) for (st in c("All", "PNP", "THR_fixed", "THR_grid")) {
    message(format(Sys.time(), "%H:%M:%S"), "  ", vn, " ", st, " ", fm)
    r <- evaluate(ds, if (grepl("^THR", st)) "THR" else st, fm,
                  cutoff = if (st == "THR_fixed") FIXED_CUT[[flux]] else NA)
    r$key <- list(version = vn, structure = st, form = fm)
    runs[[paste(vn, st, fm)]] <- r
  }
}

# ---- 2. V0 must reproduce the existing metrics -----------------------------------------
get_m <- function(vn, st, fm) runs[[paste(vn, st, fm)]]$metrics
p3  <- read_csv("out/model_eval/phase3/phase3_metrics.csv", show_col_types = FALSE)
p14 <- read_csv("out/model_eval/chamber/14/params_metrics.csv", show_col_types = FALSE)
m15 <- read_csv("out/derived/metrics_RECO_15.csv", show_col_types = FALSE)
mpn <- read_csv("out/derived/metrics_RECO_PNP.csv", show_col_types = FALSE)
chk <- list()
add_chk <- function(what, ours, ref, tol) chk[[length(chk) + 1]] <<- tibble(check = what, V0 = ours, reference = ref, pass = abs(ours - ref) <= tol)
for (fm in names(FORM_LAB)) {
  for (st in c("All", "PNP")) for (fx in c("Reco", "Rsoil")) {
    ref <- filter(p3, dataset == fx, structure == st, form == fm)
    m <- get_m(paste0(fx, "_V0"), st, fm)
    add_chk(paste(fx, st, fm, "RMSE"), m$RMSE, ref$RMSE, 1e-4)
    add_chk(paste(fx, st, fm, "AIC"), m$AIC, ref$AIC, 0.05)
    add_chk(paste(fx, st, fm, "CV_RMSE"), m$CV_RMSE, ref$CV_RMSE, 1e-4)
  }
  for (fx in c("Reco", "Rsoil")) {
    ref <- filter(p3, dataset == fx, structure == "THR", form == fm)
    m <- get_m(paste0(fx, "_V0"), "THR_grid", fm)
    add_chk(paste(fx, "THR grid", fm, "CV_RMSE"), m$CV_RMSE, ref$CV_RMSE, 1e-4)
  }
}
# Production: 07/07b (Reco, form c on H) and 14 (Rsoil, form a on paired chamber VWC)
add_chk("07 MeanAll RMSE",        get_m("Reco_V0", "All", "c_monotonic")$RMSE,       m15$RMSE[m15$model == "MeanAll"], 1e-4)
add_chk("07b MeanAll CV",         get_m("Reco_V0", "All", "c_monotonic")$CV_RMSE,    mpn$CV_RMSE[mpn$model == "MeanAll"], 1e-4)
add_chk("07b P-NP RMSE",          get_m("Reco_V0", "PNP", "c_monotonic")$RMSE,       mpn$RMSE[mpn$model == "PNP_Combined"], 1e-4)
add_chk("07b P-NP CV",            get_m("Reco_V0", "PNP", "c_monotonic")$CV_RMSE,    mpn$CV_RMSE[mpn$model == "PNP_Combined"], 1e-4)
add_chk("07 Thr (production cutoff) RMSE", get_m("Reco_V0", "THR_fixed", "c_monotonic")$RMSE, m15$RMSE[m15$model == "SwitchThr"], 1e-4)
add_chk("07 Thr nested CV",       get_m("Reco_V0", "THR_grid", "c_monotonic")$CV_RMSE, m15$CV_RMSE_nested[m15$model == "SwitchThr"], 1e-3)
add_chk("07 Thr cutoff",          get_m("Reco_V0", "THR_grid", "c_monotonic")$cutoff, m15$cutoff[m15$model == "SwitchThr"], 1e-9)
add_chk("14 All RMSE",            get_m("Rsoil_V0", "All", "a_fixed_opt")$RMSE,      p14$RMSE[p14$model == "All_12"], 1e-4)
add_chk("14 PNP RMSE",            get_m("Rsoil_V0", "PNP", "a_fixed_opt")$RMSE,      p14$RMSE[p14$model == "PNP_Switch_12"], 1e-4)
add_chk("14 Thr (production cutoff) RMSE", get_m("Rsoil_V0", "THR_fixed", "a_fixed_opt")$RMSE, p14$RMSE[grepl("^ThresholdSwitch_12", p14$model)], 1e-4)
add_chk("14 Thr nested CV",       get_m("Rsoil_V0", "THR_grid", "a_fixed_opt")$CV_RMSE, p14$CV_RMSE_YearBlock[grepl("^ThresholdSwitch_12", p14$model)], 1e-3)
chk <- bind_rows(chk)
write_csv(chk, file.path(OUT, "00_V0_reproduction_check.csv"))
if (!all(chk$pass)) {
  print(filter(chk, !pass))
  stop("V0 does not reproduce the existing metrics; see 00_V0_reproduction_check.csv. Stopping.")
}
message("V0 reproduction check passed (", nrow(chk), " checks).")

# ---- 3. Summary table ---------------------------------------------------------------------
STRUCT_LAB <- c(All = "Mean", PNP = "P-NP switch", THR_fixed = "Threshold switch, production cutoff",
                THR_grid = "Threshold switch, nested-CV cutoff")
summ <- bind_rows(lapply(runs, function(r) {
  m <- r$metrics; p <- r$params; f <- r$folds
  tibble(variant = "V0", flux = sub("_V0$", "", r$key$version), moisture = versions[[r$key$version]]$xvar,
         model = STRUCT_LAB[[r$key$structure]], structure = r$key$structure,
         form = FORM_LAB[[r$key$form]], N = m$N, k = m$k,
         cutoff = m$cutoff, fold_cutoffs = if (r$key$structure == "THR_grid") paste(sprintf("%d:%.2f", f$year, f$cutoff), collapse = " ") else NA_character_,
         AIC = m$AIC, RMSE = m$RMSE, R2 = m$R2, MBE = m$MBE, CV_RMSE = m$CV_RMSE, CV_MBE = m$CV_MBE, CV_R2 = m$CV_R2,
         pulse_share_obs = m$pulse_share_obs, pulse_share_pred = m$pulse_share_pred,
         theta_b = if ("th" %in% names(p)) paste(sprintf("%s:%.3f", p$component, p$th), collapse = " ") else NA_character_,
         params_at_bound = m$params_at_bound)
})) %>%
  group_by(flux, form) %>%
  mutate(cv_rank_among_models = rank(ifelse(structure == "THR_fixed", NA, CV_RMSE), na.last = "keep")) %>%   # Mean, P-NP, nested switch
  ungroup() %>%
  group_by(flux, structure) %>%
  mutate(dAIC_vs_form_a = AIC - AIC[form == FORM_LAB[["a_fixed_opt"]]],
         cv_rank_among_forms = rank(CV_RMSE)) %>% ungroup()
write_csv(summ, file.path(OUT, "sensitivity_summary.csv"))
write_csv(bind_rows(lapply(runs, function(r) mutate(r$params, data_version = r$key$version, structure_run = r$key$structure, .before = 1))),
          file.path(OUT, "sensitivity_params.csv"))
write_csv(bind_rows(lapply(runs, function(r) mutate(r$folds, data_version = r$key$version, structure_run = r$key$structure, .before = 1))),
          file.path(OUT, "sensitivity_cv_folds.csv"))

# ---- 4. Pulse share within season (V0; must reproduce R/19) ----------------------------------
ys_all <- read_csv("out/derived/years_sum1_DM.csv", show_col_types = FALSE) %>%
  mutate(date = as.Date(date), year = year(date), DOY = yday(date)) %>%
  filter(year >= 2013, year <= 2020, is.finite(meanRECO), !is.na(max_pulse_duration)) %>%
  mutate(season = factor(case_when(DOY >= 60 & DOY <= 181 ~ "Spring", DOY >= 182 & DOY <= 304 ~ "Summer", TRUE ~ "Winter"),
                         levels = c("Winter", "Spring", "Summer")), pulse = max_pulse_duration > 0)
season_share <- function(d) {
  one <- function(x) tibble(n_days = nrow(x), frac_days = mean(x$pulse), frac_reco = sum(x$meanRECO[x$pulse]) / sum(x$meanRECO),
                            rate_ratio = mean(x$meanRECO[x$pulse]) / mean(x$meanRECO[!x$pulse])) %>% mutate(ratio = frac_reco / frac_days)
  bind_rows(lapply(c("Winter", "Spring", "Summer", "Annual"), function(s)
    mutate(one(if (s == "Annual") d else filter(d, season == s)), season = s, .before = 1)))
}
by_year_timing <- function(d) {   # share of annual Reco expected from season timing alone
  d %>% group_by(year, season) %>% summarise(n = n(), fd = mean(pulse), tot = sum(meanRECO), pr = sum(meanRECO[pulse]), .groups = "drop") %>%
    group_by(year) %>% summarise(obs = sum(pr) / sum(tot), timing = sum(fd * tot) / sum(tot), fdays = sum(fd * n) / sum(n), .groups = "drop") %>%
    summarise(frac_days = mean(fdays), frac_reco_obs = mean(obs), frac_reco_timing = mean(timing))
}
ss  <- mutate(season_share(ys_all), variant = "V0")
tim <- mutate(by_year_timing(ys_all), variant = "V0")
ref19 <- read_csv("out/derived/pulse_share_by_season_pooled.csv", show_col_types = FALSE)
c19 <- ss %>% left_join(select(ref19, season, ratio_ref = ratio, frac_days_ref = frac_days), by = "season")
if (any(abs(c19$ratio - c19$ratio_ref) > 1e-9 | abs(c19$frac_days - c19$frac_days_ref) > 1e-9))
  stop("V0 within-season pulse share does not reproduce out/derived/pulse_share_by_season_pooled.csv. Stopping.")
write_csv(ss,  file.path(OUT, "pulse_share_within_season.csv"))
write_csv(tim, file.path(OUT, "pulse_share_timing.csv"))

# ---- 5. Markdown summary ---------------------------------------------------------------------
f3 <- function(x) sprintf("%.3f", x); f0 <- function(x) sprintf("%.0f", x); pc <- function(x) sprintf("%.1f%%", 100 * x)
prod_form <- c(Reco = FORM_LAB[["c_monotonic"]], Rsoil = FORM_LAB[["a_fixed_opt"]])
t1 <- summ %>% filter(form == prod_form[flux]) %>% arrange(flux, structure) %>%
  transmute(row = sprintf("| %s | %s | %s | %d | %s | %s | %s | %s | %s | %s |", flux, model, form, N,
                          ifelse(is.na(cutoff), "–", sprintf("%.2f", cutoff)), f0(AIC), f3(R2), f3(MBE), f3(CV_RMSE),
                          ifelse(is.na(fold_cutoffs), "", fold_cutoffs)))
t2 <- summ %>% arrange(flux, structure, form) %>%
  transmute(row = sprintf("| %s | %s | %s | %s | %s | %s | %s |", flux, model, form, f0(dAIC_vs_form_a), f3(CV_RMSE),
                          ifelse(is.na(theta_b), "", theta_b), ifelse(params_at_bound == "", "–", params_at_bound)))
t3 <- summ %>% filter(structure %in% c("All", "PNP", "THR_fixed"), form == prod_form[flux]) %>% arrange(flux, structure) %>%
  transmute(row = sprintf("| %s | %s | %s | %s |", flux, model, pc(pulse_share_obs), pc(pulse_share_pred)))
t4 <- ss %>% transmute(row = sprintf("| %s | %d | %s | %s | %.2f | %.2f |", season, n_days, pc(frac_days), pc(frac_reco), ratio, rate_ratio))
md <- c("# Baseline (V0) on the production moisture series", "",
        "Generated by `R/33_sensitivity_data_mask.R`. Reco on the two-probe index H (Rule 19), Rsoil on",
        "port-paired chamber VWC (Rule 20). Variants V1, V2 and V3 are retired (2026-12-16); see README.md.", "",
        sprintf("V0 reproduces the existing metrics: %d of %d checks pass (`00_V0_reproduction_check.csv`).", sum(chk$pass), nrow(chk)), "",
        "## 1. Models, production moisture form (Reco (c) on H; Rsoil (a) on chamber VWC)", "",
        "| Flux | Model | Form | N | Cutoff | AIC | R² | MBE | CV RMSE | Fold cutoffs |", "|---|---|---|---|---|---|---|---|---|---|", t1$row, "",
        "## 2. Moisture forms", "", "ΔAIC is against form (a), same flux and model. x_ref: H_ref (Reco), 0.10 (Rsoil).", "",
        "| Flux | Model | Form | ΔAIC vs (a) | CV RMSE | θ (b) | At bound |", "|---|---|---|---|---|---|---|", t2$row, "",
        "## 3. Pulse share (production form)", "", "| Flux | Model | Observed | Predicted |", "|---|---|---|---|", t3$row, "",
        "## 4. Reco pulse share within season", "",
        "| Season | Days | Pulse share of days | Pulse share of Reco | Share ratio | Rate ratio |", "|---|---|---|---|---|---|", t4$row, "",
        sprintf("Timing decomposition (mean over years): days %s, Reco %s, timing-only %s.",
                pc(tim$frac_days[1]), pc(tim$frac_reco_obs[1]), pc(tim$frac_reco_timing[1])))
writeLines(md, file.path(OUT, "sensitivity_summary.md"))
message("Done. Outputs in ", OUT)
