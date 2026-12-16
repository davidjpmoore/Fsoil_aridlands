# CLAUDE.md — Project Context for Fsoil_aridlands

## Session record and push (mandatory)

**Working branch: `bug-fixes`.** `master` is out of date; do not work on it, merge into it,
or change the GitHub default branch without explicit PI instruction.

Every session that changes code, documentation, figures or outputs must leave a record
on GitHub. The PI reviews from GitHub, not the terminal.

1. **SESSION_LOG.md entries** (repo root, newest first, each under a dated heading):
   - (a) **Start:** goal, branch, HEAD commit, and the open items from `next_steps.md`.
   - (b) **Whenever something fails or the plan changes:** what happened and what changes.
   - (c) **End:** what changed and why, the commits made, scripts run, outputs regenerated,
     checks run with their results, parameters at a bound, and decisions left for the PI.
   - Commit and push after each entry.
2. **Push after every group of commits.** Never end a session with unpushed commits. If a
   push fails, record the failure in SESSION_LOG.md and stop.
3. **Save each prompt verbatim** as `logs/prompts/YYYY-MM-DD_<short-name>.md` and commit it.
4. **Commit what a reviewer needs.** `out/` and `review/` are gitignored, so force-add
   (`git add -f`) the report, tables and figures a reviewer needs. Put a `.meta.json` beside
   each one with: run time, commit hash of the code that produced it, script, inputs, notes.
5. **Read-only sessions** (no file changes) need no log entry.
6. **Never print what you will commit to the terminal in place of committing it.**

## Session Continuity

At the start of every session, read `next_steps.md` and the newest `SESSION_LOG.md`
entry. Record the open items in the session's start entry, then proceed. Stop for the
PI only if the prompt asks for PI acknowledgement or a scientific judgment call comes up.

---

## Scientific Context

This project studies **ecosystem and soil respiration responses to rainfall pulse events** in an arid grassland ecosystem at the **US-Wkg site** (Walnut Gulch Experimental Watershed, Arizona). The central hypothesis is that post-rain "pulse" periods disproportionately drive annual respiration, and that separate models for pulse vs. non-pulse conditions outperform a single lumped model.

- **Eddy covariance data**: US-Wkg AmeriFlux, half-hourly, 2012–2020 (gap-filled & flux-partitioned)
- **Chamber data**: 7-port automated soil respiration chambers (LI-COR), 2017–2020
- **Key fluxes**: NEE, GPP, RECO (eddy); Rsoil (chambers)
- **Key drivers**: SWC (5/15/30 cm), Tsoil (5/15/30 cm), precipitation (P)
- **Season definitions**: Winter = DOY 305–366 & 1–59; Spring = DOY 60–181; Summer = DOY 182–304

---

## Project Structure

```
Fsoil_aridlands/
├── R/                        # Active refactored scripts (use these)
│   ├── 00_setup.R            # Packages, theme, helper fns (rmse/mape/rsq, fit_nlsLM)
│   ├── run_all.R             # Pipeline orchestrator — sources 01–14 in order
│   ├── 01–07_*.R             # Eddy tower pipeline
│   ├── 08–14_*.R             # Chamber pipeline
│   ├── 101–105_*.R           # QC and publication figures
│   └── Scripts_RESP.R        # Reusable helper function library
├── data/                     # Raw input data (do not modify)
├── out/
│   ├── derived/              # Intermediate CSVs (pipeline outputs)
│   ├── chamber/              # Chamber model outputs
│   └── model_eval/chamber/   # Model evaluation metrics and diagnostics
├── review/
│   └── figures/              # Diagnostic figure outputs (gitignored)
└── final/
    └── figures/              # Publication-ready figure outputs (gitignored)
├── legacy/                   # READ-ONLY reference copies of original scripts
│   ├── Eddy model_2.R        # Original RECO model (1162 lines — complete version)
│   ├── Chamber model.R       # Original Rsoil model (1187 lines — complete version)
│   ├── 15% Threshold.R       # Original SWC-threshold RECO model
│   └── 15% for Rsoil.R       # Original SWC-threshold Rsoil model
├── Archive/ & Deprecated/    # Old scripts — ignore
└── *.R (root)                # Shorter root-level copies — use legacy/ for reference
```

> **Note on root-level legacy scripts**: The files `Eddy model_2.R` and `Chamber model.R`
> in the project root are shorter (775 and 792 lines) than the versions in `legacy/`
> (1162 and 1187 lines). The `legacy/` copies are the complete originals from Anastasia
> and are the authoritative reference for manuscript comparison.

---

## Pulse Classification Logic

A "pulse event" is triggered by a rainfall day with sum > 5 mm:
- Rain > 5 mm → 8-day pulse window
- Rain > 10 mm → 14-day pulse window
- Rain > 20 mm → 20-day pulse window
- Overlapping windows take the **maximum** duration

Key columns: `sum_R` (daily precip mm), `max_pulse_duration`, `days_since_rain_event`, `PulseFlag` (1 = pulse, 0 = non-pulse)

2012 is excluded from publication figures due to sparse coverage.

---

## Core Respiration Model

**PI decision 2026-12-15.** The model structure follows Zhang et al. (2018), *Agricultural and
Forest Meteorology* 259: 184–195, Eqs. 6–8. Roby et al. (2019) Eqs. 2 and 4 are misprinted: the
square belongs on the deviation, (0.1 − SWC)², not on SWC alone.

Reco (eddy covariance; `07`, `07b`) uses moisture form (c), monotonic, on the two-probe
soil-moisture index H (Rule 19, PI decision 2026-12-15):

```
R = Fref × ((GPP/GPPmax + n)/(1+n)) × (max(H, 0.01)/H_ref)^a × exp(b4×T)
```

H_ref = median H over 2013–2020 (`out/derived/reco_moisture_index_scaling.csv`; 0.314).

Rsoil (chambers; `12_13`, `14`) keeps moisture form (a), with the optimum fixed at SWC = 0.10,
on port-paired chamber VWC (Rule 20):

```
R = Fref × ((GPP/GPPmax + n)/(1+n)) × (1 - c4×(0.1 - SWC)²) × exp(b4×T)
```

| Parameter | Role |
|-----------|------|
| `Fref` | Baseline respiration scale (in form (c), the rate at H = H_ref) |
| `n` | Sets minimum when GPP=0: floor = `n/(1+n)`; ceiling = 1 when GPP=GPPmax. **No upper bound** (lower bound 1e-4 Reco, 0 Rsoil) |
| `a` | Reco moisture exponent on max(H, 0.01)/H_ref, a ∈ [0, 3]; a = 0 means no moisture effect |
| `c4` | Rsoil moisture parabola curvature; **optimum fixed at SWC=0.1**; positive = has optimum, negative = inverts shape |
| `b4` | Temperature sensitivity (exponential, not Q10) |
| `GPPmax` | Normalization scalar — **must always be the global max across all days** |

- SWC is always expressed as a **fraction [0–1]** in model fitting (convert if values > 1.5).
  H is a relative wetness (dimensionless, about 0–1; not clipped).
- Fitted using `nlsLM` (Levenberg-Marquardt) from `minpack.lm`. Reco fits use 20 random starts
  (`fit_nlsLM_multistart()`, bounds and starts in `00_setup.R`, as in script 30); Rsoil fits in
  `14` use 30 starts.

### Model Variants

Four variants are fitted and compared in each script:

| Variant | Trained on | Purpose |
|---------|-----------|---------|
| **All** | All days | Lumped baseline |
| **NonPulse (NP)** | Dry/non-pulse days | Captures background respiration |
| **Pulse (P)** | Wet/pulse days | Captures post-rain response |
| **Switch/Threshold** | NP and P separately | Applies NP or P parameters depending on conditions |

### Two Classification Schemes (keep consistent within a script)

The pipeline uses **two different ways** to define "pulse" vs "non-pulse". They are correlated but not equivalent — a pulse-window day can dry out below the SWC cutoff, and a non-pulse day can retain residual moisture above it.

| Scheme | Definition | Used in |
|--------|-----------|---------|
| **Rainfall-event** | Within rainfall-triggered window (from `02_define_pulses.R`) | `08_read_chamber.R` splits; `07b`, `12_13`, `13`, `14` model fitting |
| **Moisture threshold** | Reco: `H ≥ cutoff` (`07`); Rsoil: chamber `SWC ≥ cutoff` (`14`); cutoffs selected from the data | `07`, `14` (and legacy `12`) model fitting and switching |

**Rule**: the classification used for fitting must match the classification used for switching predictions. Do not mix them within a script.

---

## Lab Standards

At the start of any session involving figures or style, check all `.md` files in the project root for lab-wide standards and conventions (e.g. `figure_style_defaults.md`). These take precedence over any assumptions derived from existing code. Use `Glob("**/*.md")` to discover them.

---

## Scientific Rules — Never Violate

These rules encode scientific decisions made by the research team. They are not stylistic preferences. Any code edit that would violate one of these rules must be rejected or explicitly confirmed by the PI before proceeding.

1. **P-NP model uses rainfall-event classification exclusively.**
   Training data, prediction, and switch logic for the P-NP model must always use the rainfall-event criterion: `max_pulse_duration > 0` for pulse, `max_pulse_duration == 0` for non-pulse. Never substitute the SWC threshold for this model.

2. **The threshold model uses moisture classification exclusively.**
   Training data, prediction, and switch logic for the threshold model must always use the moisture cutoff: `H >= cutoff` for Reco and chamber `meanSWC >= cutoff` (fraction) for Rsoil. Never substitute rainfall-event labels for this model.
   **The Reco cutoff is selected from the data, on H (PI decisions 2026-12-15; previously fixed at 0.15 on SWC5, then selected on SWC5 0.05–0.30)**, by the same procedure as Rsoil in `14`: grid on H 0.05–0.95 in steps of 0.01, each side ≥ 20 days, cutoff = lowest training RMSE of the below/above switch. It is re-selected inside each leave-one-year-out fold, and the nested CV RMSE is the headline CV for the threshold model. Production fits and figures use the full-data selection (`out/derived/reco_threshold_selected.csv`). The Rsoil cutoff grid stays 0.05–0.30 on chamber VWC.

3. **The two classification schemes are scientifically distinct and never interchangeable.**
   The purpose of the study is to compare models built on rainfall-event vs SWC-threshold definitions. Mixing them within a script is a scientific error, not just a coding error.

4. **GPPmax must always be the global maximum from the full dataset.**
   Never compute GPPmax from a subset (e.g. pulse days only, non-pulse days only, a single year). Both fitting and prediction must use the same global GPPmax scalar.

5. **Cross-validation must refit the model inside the loop.**
   Any leave-one-year-out or other held-out CV must refit the model on training years only, then predict the held-out year. Never pass full-data predictions into a CV evaluation of a held-out period.

6. **The moisture term must never produce negative predictions.**
   For form (a), the term `1 - c4*(0.1 - SWC)²` must remain non-negative across all observed SWC values. The upper bound on `c4` must be constrained to `1/(SWC_max_observed - 0.1)²`, or predictions must be clamped to ≥ 0 post-hoc.
   **PI decision 2026-12-15:** the c4 bound applies to form (a) only (Rsoil). Form (c) (Reco) is non-negative by construction (a ≥ 0). There is **no upper bound on `n`** in any fit; the lower bounds are kept.
   **PI decision 2026-12-15 (D2):** `14` computes the bound from the data, `c4_max = 1/max((0.1 − SWC)²)` over the observed daily chamber SWC (30.09 on the port-paired series; was fixed at 35).

7. **Study site and period are fixed.**
   The site is Walnut Gulch Kendall (US-Wkg), Sonoran Desert. The analysis period is 2012–2020 for eddy covariance and 2017–2020 for chamber measurements. Any changes to data filtering or date ranges must be explicitly confirmed by the PI before implementation.

8. **Do not upgrade R or install new packages without explicit instruction.**
   Figure-related packages (`ggrepel`, `ggpubr`) are not required for the analysis scripts (01–14). Do not install them as part of bug-fix work.

9. **Bug fixes and documentation changes must be in separate commits.**
   Never mix scientific corrections with cosmetic edits, comment changes, or documentation updates in the same commit.
   `SESSION_LOG.md`, `logs/prompts/` and `.meta.json` files are documentation commits, kept separate from bug fixes.

10. **Confirm the active branch before running any script that writes output files.**
    Before running any script that produces output in `out/`, confirm the active branch and verify it is not `master`.

11. **Data correction: tower SWC5 offset.**
    "SWC_1_1_1 (SWC5): subtract 8.00 percentage points from 2017-03-01 00:00 to 2018-12-31
    23:30 inclusive. Source: SWRC rain gauge 82 comparison, side_projects/swrc_soil_moisture/.
    PI decision 2026-12-15."
    The timestamps are `TIMESTAMP_END` (interval end, the SWRC convention), i.e.
    `TIMESTAMP_START` 2017-02-28 23:30 to 2018-12-31 23:00. The PI chose this on 2026-12-15
    after the boundary check, because it matches RG82 at every half-hour. Applied once, in
    `R/01_read_eddy.R`, to half-hourly values before daily aggregation; `SWC5_corrected` marks
    the records. SWC15 and SWC30 are not corrected.

12. **Data correction: tower SWC15 and SWC30 (PI decision 2026-12-15).**
    Applied in `R/01_read_eddy.R` to half-hourly `SWC_1_2_1` / `SWC_1_3_1`; windows on `TIMESTAMP_END`, inclusive. Source: SWRC rain gauge 82 comparison (`side_projects/swrc_soil_moisture/`).
    - Set to missing from 2018-08-06 21:30 to 2018-12-31 23:30 (SWRC withholds RG82 15/30 cm from 2018-08-06 21:30).
    - 2019: subtract 2.00 at 15 cm from 2019-01-01 00:00 to 2019-12-31 23:30, and 6.00 at 30 cm from 2019-01-01 00:00 to 2019-08-27 23:30 (tower 30 cm is missing for the rest of 2019). Tower − RG82 is within 2.00 ± 0.05 (15 cm; resolution) and 6.0 or 5.9 (30 cm) at every paired half-hour; the PI chose to subtract over the whole span.
    - Not corrected, flagged in `SWC15_flag` / `SWC30_flag`: 2020 (both depths; no RG82 to check) and the 2016 30 cm series (does not match RG82).
    - Since F4 (Rule 17) SWC30 is dropped on read, so only the 15 cm parts of this rule still apply.

13. **Rsoil: minimum ports per chamber day (PI decision 2026-12-15).**
    In `R/08_read_chamber.R`, chamber days with Rsoil from fewer than 2 ports are dropped before the daily summaries (a port reports if any record that day has a finite Rsoil). Days with no Rsoil at all are left as before.
    Since F1, F5 and D2 (Rules 14, 18, 20) the ports counted are the paired ports (Rsoil, VWC and Tsoil all present), and the rule drops 2017-02-26, 2018-06-17, 2018-06-26 and 2019-12-28 (it dropped 2018-06-18 and 2018-06-26 under the old dates).


14. **Chamber dates: calendar date of each record (F1, PI decision 2026-12-15).**
    In `R/08_read_chamber.R`, date = 1 Jan + floor(DOY) − 1 (DOY 1.0 = 1 Jan 00:00); it was round(DOY), which put records at or after 12:00 on the next day. The 3 records at DOY 366.01 in non-leap years are 1 Jan 00:14 of the next year and are kept. Timing check before the change (`R/34_chamber_timing_check.R`, `review/chamber_timing_2026-12-15/`): chamber Tsoil leads tower ST5 by 1.5 h (2 h hourly), outside the ±1 h test; the PI read the lag as probe depth, not a clock error, and approved the change.

15. **Chamber Tsoil outliers (F2, PI decision 2026-12-15).**
    In `R/08_read_chamber.R`, a port's Tsoil in a record is set to missing when above 60 °C or more than 10 °C from the median of the other ports' Tsoil in that record. Port 4 never counts among the other ports. Counts by port: `out/derived/chamber_tsoil_mask_counts.csv`. Under Rule 20 a masked Tsoil removes that port from that record.

16. **Tower daily means need ≥ 24 of 48 half-hours (F3, PI decision 2026-12-15).**
    In `R/01_read_eddy.R`, `meanSWC5`, `sdSWC5` and `meanST5` are missing on days with fewer than 24 finite half-hours. Days lost by year: `out/derived/tower_daily_min_halfhours_lost.csv` (5 days in 2013–2020: 2 in 2017, 3 in 2018).

17. **No SWC30 in any derived product (F4, PI decision 2026-12-15).**
    `SWC_1_3_1` is dropped on read in `R/01_read_eddy.R`; no derived file carries SWC30.

18. **Chamber port 4 is dropped entirely (F5, PI decision 2026-12-15).**
    Its Rsoil, VWC and Tsoil columns are removed on read in `R/08_read_chamber.R` (soil sensors missing on about 40% of its flux records; its Tsoil tracks other ports better than its own). Chamber products use ports 1–3 and 5–7.

19. **Reco soil moisture is the two-probe index H (D1, PI decision 2026-12-15).**
    Built in `R/01_read_eddy.R` as in `side_projects/harmonised_swc/`: W = (SWC − p01)/(p99 − p01) per sensor, percentiles of the daily means over 2013–2020 after Rule 16. RG82 = tower SWC5 with the Rule 11 correction, scaled separately before and from 2017-02-28; MET = Russ Scott's Kendall met-station 5 cm series (`data/external/met_station/`, gitignored, **never commit it** or any file holding its values). H = mean of the available W (not clipped). Moisture term (max(H, 0.01)/H_ref)^a, H_ref = median H. Rule 11 stays; H builds on it. Scaling: `out/derived/reco_moisture_index_scaling.csv`; columns `meanSWC5_met`, `W_RG82`, `W_MET`, `meanH` in `years_sum1_DM.csv`.

20. **Rsoil soil moisture is paired by port (D2, PI decision 2026-12-15).**
    In `R/08_read_chamber.R`, in each record port i is kept only when Rsoil_i, VWC_i and Tsoil_i are all present (ports 1–3, 5–7); Rsoil, VWC and Tsoil are averaged over those ports, then daily means are taken. Form `1 − c4(0.10 − SWC)²`, c4 bound recomputed (Rule 6), n uncapped, cutoff grid 0.05–0.30 with nested CV. Counts: `out/derived/chamber_port_pairing_counts.csv`.

---

## Known Bugs (identified 2026-02-26) — all resolved on branch `bug-fixes`

> **Branch status (2026-12-16)**: All five bugs are fixed, and the final-data run (Rules 11–20)
> is in production on `bug-fixes`. The Kendall analysis is frozen at the annotated tag
> `analysis-freeze-2026-12-16` (before the FLUXNET record expansion). `bug-fixes` stays the
> working branch; it has not been merged to `master`, which is out of date (see the top of this file).

### ~~Bug 1~~ — `R/07_threshold15_RECO.R`: GPPmax mismatch between fitting and prediction — **FIXED** (commit `e7f91c5`)
- **Was**: NP and Pulse models fitted using per-subset GPPmax; predictions used global `All_GPPmax`. Parameters `Fref` and `n` were calibrated under a different normalization than used at prediction time.
- **Fix applied**: removed per-subset `GPPmax_NP_15` / `GPPmax_P_15` columns; changed `m_np` and `m_p` formulas to use `All_meanGPP/All_GPPmax`, consistent with `m_all` and all prediction blocks.

### ~~Bug 2~~ — `R/07_threshold15_RECO.R` lines 55–60: Classification mismatch in `Reco_Combined` — **FIXED** (commit `53be3ef`)
- **Was**: Models are fitted on SWC-threshold splits (`SWC < 15%` vs `SWC ≥ 15%`), but `Reco_Combined` switched using rainfall-event labels (`max_pulse_duration == 0` vs `c(8,14,20)`), with a spurious `MeanM_15` fallback.
- **Fix applied**: replaced `case_when` with `ifelse(All_meanSWC5 >= 0.15, PulseM_15, NonPulseM_15)`; `max_pulse_duration` replaced by `All_meanSWC5` in the `select()`.

### ~~Bug 3~~ — `R/12_13_chamber_models.R` lines 86 & 92: Classification mismatch in `pred_Thr` — **FIXED** (commit `53be3ef`)
- **Was**: NP and Pulse models fitted on rainfall-event-based splits (from `NonPulse_sum_chamber.csv` / `Pulse_sum_chamber.csv`), but `pred_Thr` switched using SWC: `ifelse(meanSWC >= 0.15, pred_P, pred_NP)`.
- **Fix applied**: added `max_pulse_duration` to the `select()` on line 86; changed switch on line 92 to `ifelse(max_pulse_duration > 0, pred_P, pred_NP)`, matching the rainfall-event criterion used in training.

> **Bug 1 verification for `12_13_chamber_models.R`** (confirmed 2026-03-02): Unlike the
> legacy `Chamber model.R`, the refactored script correctly uses a single
> `GPPmax_global = max(df_all$meanGPP)` injected via `mutate(GPPmax = GPPmax_global)`
> inside `fit_one()` before every fit. All three models (All, NP, Pulse) and all
> predictions use the same global scalar. **Bug 1 does not exist in this script.**

### ~~Bug 4~~ — `R/14_Robust_RsoilModels.R`: `cv_year_block_threshold` is not true CV — **FIXED** (commit `d17a0a8`)
- **Was**: The function received pre-computed `pred_NP_all` and `pred_P_all` from models fitted on **all data including the held-out year**. There was data leakage — `cv_Thr` was optimistic and could not be fairly compared to the true leave-one-year-out `cv_All`, `cv_NP`, and `cv_P`.
- **Fix applied**: rewrote `cv_year_block_threshold` to refit the low/high SWC component models on training years inside the loop, then predict the held-out year. Signature changed to accept seed fits and bounds style rather than pre-computed prediction vectors.
- **Note**: with only 4 years of chamber data (2017–2020) the numerical impact is negligible (NLS parameters are stable), but the code is now scientifically correct.

### ~~Bug 5~~ — All model scripts: moisture term can go negative at high SWC — **FIXED** (commit `047c42a`)
- **Was**: `1 - c4×(0.1 - SWC)²` goes negative when `c4 > 1/(SWC - 0.1)²`. With upper bounds of c4=50–200 and pulse-period SWC reaching 0.25–0.35, predictions become physically impossible (negative respiration). No clamp was applied after prediction.
- **Example**: c4=50, SWC=0.25 → moisture term = `1 - 50×0.0225 = −0.125`.
- **Fix applied**: tightened c4 upper bound to 35 (derived from max observed daily-mean SWC of 0.269: `1/(0.269−0.1)² ≈ 35`) and added `pmax(..., 0)` clamp to all prediction vectors as a defensive safeguard. Applied to five scripts: `07_threshold15_RECO.R`, `12_13_chamber_models.R`, `14_Robust_RsoilModels.R`, `12_threshold15_RSOIL.R`, `13_chamber_model.R`.
- **Update (2026-12-15)**: 07 and 07b now use moisture form (c), which has no c4 (Rules 2 and 6, PI decision); the next note is historical.
- **Update (2026-12-14, commit `36846d5`)**: 0.269 is the *chamber* maximum; tower SWC5 reaches 0.295 (0.289 after the Rule 11 correction). 07 and 07b now compute `c4_max = 1/(max(SWC5) − 0.1)²` in the script (26.24 before the correction; 28.13 after). The chamber scripts keep 35.

---

## Data Flow (Derived Files)

```
Raw AmeriFlux HH CSVs + met-station 5 cm (data/external/met_station/, gitignored)
  └─► 01_read_eddy.R → out/derived/USWkg12_20_summary.csv (incl. meanH; Rule 19)
                     → out/derived/reco_moisture_index_scaling.csv (p01/p99, H_ref)
        └─► 02_define_pulses.R → years_sum1_DM.csv          ← all days + pulse labels
                               → years_sum_Pulse0_DM.csv     ← non-pulse days
                               → years_sum_Pulse1_DM.csv     ← pulse days

Raw chamber CSV (KN_soil_resp17_20_longHead.csv)
  └─► 08_read_chamber.R → All_summary_chamber.csv
                        → Pulse_sum_chamber.csv
                        → NonPulse_sum_chamber.csv
        └─► 12_13_chamber_models.R → Chamber_model_predictions_12_13.csv
            14_Robust_RsoilModels.R → Chamber_model_predictions_14.csv
                                    → out/model_eval/chamber/14/params_metrics.csv
```

`101_ingest_daily_pulses_min.R` (an alternative to 01+02) is **retired** (2026-12-16): it bypasses Rules 11–20.

---

## Key Column Name Conventions

| Raw AmeriFlux name | Renamed to |
|--------------------|------------|
| `SWC_1_1_1`        | `SWC5`     |
| `SWC_1_2_1`        | `SWC15`    |
| `SWC_1_3_1`        | `SWC30`    |
| `TS_1_1_1`         | `ST5`      |
| `TS_1_2_1`         | `ST15`     |
| `TS_1_3_1`         | `ST30`     |
| `TA_1_2_1`         | `AT2`      |
| `TA_1_1_1`         | `AT6`      |
| `RH_1_2_1`         | `RH2`      |
| `RH_1_1_1`         | `RH6`      |

Chamber ports renamed from e.g. `Port.1Soil.Resp.um.co2.m2.s` → `Rsoil1`, `Port.1VWC` → `VWC1`, `Port.1Soil.Temp.deg.C` → `Tsoil1` (ports 1–7).

---

## Branches

| Branch | Purpose |
|--------|---------|
| `master` | Main branch — target for PRs |
| `PulseResp_Aridlands_refac` | Refactored pipeline (Anastasia Makhnykina + Dave Moore); base for bug-fixes |
| `bug-fixes` | **Current working branch**: bug fixes and the final-data analysis; branched from `PulseResp_Aridlands_refac`; frozen at tag `analysis-freeze-2026-12-16` |

---

## Running the Pipeline

**Repository**: https://github.com/davidjpmoore/Fsoil_aridlands

### Getting the code

```bash
# First time
git clone https://github.com/davidjpmoore/Fsoil_aridlands.git
cd Fsoil_aridlands
git checkout bug-fixes

# Already cloned
git fetch origin
git checkout bug-fixes
git pull
```

### Running scripts

Always run from the **project root** (the folder containing `R/` and `data/`). Open `SoilvEcorespiration.Rproj` in RStudio to ensure this automatically.

```r
# Full pipeline
source("R/run_all.R")

# Just the eddy RECO model (script 07 and its dependencies)
source("R/01_read_eddy.R")
source("R/02_define_pulses.R")
source("R/07_threshold15_RECO.R")

# Just the chamber models (scripts 12_13 and 14 and their dependency)
source("R/08_read_chamber.R")
source("R/12_13_chamber_models.R")
source("R/14_Robust_RsoilModels.R")
```

**Note on raw data**: the four raw inputs that `run_all.R` checks for under `data/` (three AmeriFlux
half-hourly files and the chamber file `KN_soil_resp17_20_longHead.csv`) are **tracked in git**,
with about 70 other files under `data/` (committed in 2022, e.g. `c90cc5e`). Whether to untrack
them or rewrite history is a PI decision. The fifth input, the met-station file
`data/external/met_station/metsoilmoistureWkg.xlsx`, is gitignored and never committed: see
`data/external/README.md` for its source and how to obtain it (from Dave Moore).

### Key outputs to check after running scripts 07 and 07b

| File | What it tells you |
|------|------------------|
| `out/derived/metrics_RECO_15.csv` | RMSE, MAPE, R² — SWC-threshold switch model |
| `out/derived/metrics_RECO_PNP.csv` | RMSE, MAPE, R² — rainfall-event P-NP switch model |
| `review/figures/Fig6a_RecoModels_15pct_TimeSeries.png` | Time-series overlay, threshold model |
| `review/figures/Fig6b_RecoModels_15pct_Cumulative.png` | Cumulative RECO, threshold model |
| `review/figures/Fig6c_RecoModels_PNP_TimeSeries.png` | Time-series overlay, P-NP model |
| `review/figures/Fig6d_RecoModels_PNP_Cumulative.png` | Cumulative RECO, P-NP model |
| R console | Printed coefficients for `m_np`, `m_p`, `m_all` (both scripts) |

---

## Pipeline Status and Current Model Performance (updated 2026-12-15, final data)

> **Final-data run (2026-12-15)**: data fixes F1–F5 and moisture decisions D1 (Reco on H) and D2
> (Rsoil on port-paired chamber VWC), Rules 14–20. Evidence, before/after and step-by-step
> metrics: `review/evidence_2026-12-15.md`. Earlier: `review/rerun_2026-12.md`,
> `review/decisions_2026-12-15.md`.
> All R² values are `r2_nse()` = 1 − SSE/SST (00_setup.R); MBE = mean(pred − obs). Rsoil figures
> use one row per day (`Bounds == "12"`, n = 992). The threshold CVs re-select the cutoff inside
> each fold (nested). No fitted parameter is at a bound.

> **Full pipeline run from raw data confirmed.** `source("R/run_all.R")` runs cleanly end to end
> (it needs the gitignored met-station file for H). The metrics below may be used as working
> results (subject to PI review before manuscript submission).

### RECO metrics — eddy covariance 2013–2020, n = 2893 days (scripts 07 and 07b; form (c) on H)

| Model | Script | RMSE | MAPE | R² | CV RMSE |
|-------|--------|------|------|----|---------|
| MeanAll (lumped) | 07 / 07b | 0.314 | 45.6% | 0.808 | 0.314 |
| Moisture threshold switch (H ≥ 0.47, data-selected) | 07 | 0.299 | 41.8% | 0.825 | 0.318 (nested; folds 0.43–0.68) |
| Rainfall-event P-NP switch | 07b | 0.299 | 40.2% | 0.825 | 0.308 |
| Below-cutoff component (applied to all) | 07 | 0.340 | 39.4% | 0.774 | |
| Above-cutoff component (applied to all) | 07 | 0.321 | 46.9% | 0.798 | |
| NonPulse_PN (applied to all) | 07b | 0.333 | 36.4% | 0.783 | |
| Pulse_PN (applied to all) | 07b | 0.365 | 77.7% | 0.740 | |

Source files: `out/derived/metrics_RECO_15.csv`, `out/derived/metrics_RECO_PNP.csv` (coefficients
`params_RECO_15.csv`, `params_RECO_PNP.csv`; cutoff `reco_threshold_selected.csv`; folds
`reco_threshold_cv_folds.csv`, `reco_pnp_cv_folds.csv`; H scaling `reco_moisture_index_scaling.csv`).
CV for Mean and P-NP now comes from 07/07b.

### Rsoil metrics — chamber 2017–2020, n = 992 days (script 14; port-paired VWC; cutoff = 0.11)

| Model | RMSE | R² | CV RMSE (year-block) |
|-------|------|----|----------------------|
| All (lumped) | 0.231 | 0.798 | 0.218 |
| P-NP switch (rainfall-event) | 0.221 | 0.814 | 0.217 |
| Threshold switch (SWC < / ≥ 0.11) | **0.181** | **0.876** | **0.191** (cutoff re-selected per fold) |
| NonPulse (applied to all) | 0.274 | 0.716 | 0.132 (NP days only; not comparable) |
| Pulse (applied to all) | 0.257 | 0.749 | 0.309 (P days only; not comparable) |

Source file: `out/model_eval/chamber/14/params_metrics.csv`

---

## Legacy Script Analysis (completed 2026-03-02)

A detailed review of the four original scripts that produced Tables 2 and 4 revealed
the following. **The legacy manuscript metrics are based on models with Bugs 1 and 2;
the refactored results will differ.**

| Legacy script | Model | Training split | GPPmax: fitting | GPPmax: prediction | Switch criterion | Bugs |
|---|---|---|---|---|---|---|
| `Eddy model_2.R` | Mean (RECO) | All days | Global | Global | — | None |
| `Eddy model_2.R` | P-NP Combined (RECO) | Rainfall-event | **Per-subset** | Global | Rainfall-event | Bug 1 |
| `Chamber model.R` | Mean (Rsoil) | All days | Global | Global | — | None |
| `Chamber model.R` | P-NP Combined (Rsoil) | Rainfall-event | **Per-subset** | Global | Rainfall-event | Bug 1 |
| `15% Threshold.R` | 15% Combined (RECO) | SWC-threshold | **Per-subset** | Global | **Rainfall-event** | Bug 1 + Bug 2 |
| `15% for Rsoil.R` | 15% Combined (Rsoil) | SWC-threshold | **Per-subset** | Global | **Rainfall-event** | Bug 1 + Bug 2 |

Key finding: in ALL legacy scripts, NP and Pulse models were fitted with a per-subset
GPPmax (Bug 1). In the threshold scripts, models were trained on SWC splits but the
combined prediction switched on rainfall-event labels (Bug 2). The P-NP scripts
switched on rainfall-event labels consistently with their training — so Bug 2 was
absent there, but Bug 1 was present.

---

## Open Architectural Questions (resolve before further development)

### ~~1. Three-way RECO comparison not yet implemented~~ — **RESOLVED** (2026-03-04)

`R/07b_pnp_RECO.R` was added (commit `79979c3`) and wired into `run_all.R` (line 111).
The three-way RECO comparison is now fully implemented:

| Script | Classification | Switch column | Output |
|--------|---------------|---------------|--------|
| `07_threshold15_RECO.R` | SWC ≥ 15% | `Reco_Combined` | `metrics_RECO_15.csv` |
| `07b_pnp_RECO.R` | Rainfall-event | `Reco_PNP` | `metrics_RECO_PNP.csv` |
| Both vs `MeanAll` | All days | `MeanM_*` | both files |

Corrections applied in `07b` vs legacy `Eddy model_2.R`: (a) single global GPPmax used
in fitting and prediction (Bug 1 fix); (b) correct operator precedence `(GPP/GPPmax + n)/(1+n)`.

### ~~2. Relationship between scripts 12, 13, and 12_13~~ — **RESOLVED** (PI, 2026-12-16)

**Decision:** `12_13_chamber_models.R` and `14_Robust_RsoilModels.R` are the canonical Rsoil
scripts. `14` provides the Mean, rainfall-event P-NP and chamber-VWC threshold models (cutoff
selected from the data, nested CV) and is the source of the reported Rsoil metrics. Scripts
`12_threshold15_RSOIL.R`, `13_chamber_model.R`, `99_chamber_model_investigation.R` and
`101_ingest_daily_pulses_min.R` are **retired**: kept in `R/` with a one-line RETIRED header,
not run. The text below is the original question, kept for the record.

Three scripts fit Rsoil chamber models:

| Script | Classification | Switch | Status in run_all.R |
|--------|---------------|--------|---------------------|
| `12_threshold15_RSOIL.R` | SWC ≥ 15% | Yes (pred_15) | Not called |
| `13_chamber_model.R` | Rainfall-event | No switch | Not called |
| `12_13_chamber_models.R` | Rainfall-event | Yes (Pred_Threshold) | Called |

`run_all.R` only calls `12_13_chamber_models.R`. The legacy scripts 12 and 13 are
superseded but not deleted. `99_chamber_model_investigation.R` reads outputs from the
legacy 12 and 13 scripts, which are no longer produced by the active pipeline.

Note: `12_13_chamber_models.R` currently produces only the rainfall-event P-NP switch.
It does **not** produce a SWC-threshold switch for Rsoil, which was in the legacy
`15% for Rsoil.R`. For the three-way Rsoil comparison, a SWC-threshold Rsoil model
is also needed.

**PI must decide**: (a) Are scripts 12 and 13 retired? (b) Should `12_13_chamber_models.R`
be extended to also fit and output a SWC-threshold Rsoil switch (mirroring what `07`
does for RECO)? (c) What is the canonical three-way comparison structure for Rsoil?

### 3. Manuscript Table 2/4 numbers will change — **PI should be aware**

Because Bugs 1 and 2 are now fixed in the refactored scripts, all threshold-model
metrics (RMSE, MAPE, R²) will differ from the published/submitted values. The P-NP
model metrics will also shift due to Bug 1 (GPPmax normalization). The full pipeline run
with the complete raw data has been done (final data, 2026-12-15); its numbers are in
"Pipeline Status and Current Model Performance" above and replace the legacy values.

---

## Notes & Gotchas

- Run all scripts from the **project root**, not from inside `R/`. Scripts use `if (file.exists("R/00_setup.R"))` to handle both cases.
- SWC in raw data is in **percent (%)**; model fitting requires **fraction [0–1]**. Scripts check `max(SWC) > 1.5` and divide by 100 if needed.
- Missing/fill values: `-9999` and `NaN` are treated as `NA` on read.
- `run_all.R` calls `12_13_chamber_models.R` and `14_Robust_RsoilModels.R`; `12_threshold15_RSOIL.R`, `13_chamber_model.R`, `99_chamber_model_investigation.R` and `101_ingest_daily_pulses_min.R` are retired (2026-12-16).
- `14_Robust_RsoilModels.R` is the most rigorous modelling script — it adds multi-start optimization (30 starts), year-blocked CV, and threshold grid search.
- Publication figures go to `final/figures/` (scripts 103, 104, 105 — temporarily disabled pending refactor).
- **All five bugs are resolved** on branch `bug-fixes` (commits `e7f91c5`, `53be3ef`, `d17a0a8`, `047c42a`). `bug-fixes` is not merged to `master`; the analysis is frozen at tag `analysis-freeze-2026-12-16`.
- **`R/07b_pnp_RECO.R` added** (commit `79979c3`) — resolves Architectural Question 1. Pipeline confirmed running cleanly from raw data.
- **No open architectural decision remains**: Question 2 was resolved on 2026-12-16 (12_13 and 14 canonical; 12, 13, 99, 101 retired), and Question 3 is an awareness note. Open items are listed in `next_steps.md`.
