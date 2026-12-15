# PI decisions of 15 Dec 2026: implementation and before/after (Part A)

Branch `bug-fixes`.
- **Before:** a fresh run at `3476949`, the HEAD at the start of this work. It reproduces the
  committed outputs byte for byte, which include the SWC5 correction.
- **After:** a run from code at `877d6b9`: `source("R/run_all.R")`, then scripts 106–108 and
  110–120, 19 and 30. Script 14 was then rerun alone at `7f443db` to add parameter SEs; every
  other column was identical. Fig 5 was rerun at `08841e3` for a caption fix.
- **Outputs:** commit `a2f1b5d`.

## 1. What changed

| Item | Change | Where |
|---|---|---|
| A1 | Upper bound on n removed. Caps found: n ≤ 1 in 07, 07b and 30 (Reco); n ≤ 5 in 12_13, 14 (bound styles 12 and 13), 30 (Rsoil) and 13 (not in the pipeline). Scripts 31 and 33 take their bounds from 30. The PI chose to remove every cap. Lower bounds are unchanged (Reco 1e-4, Rsoil 0). | `00_setup.R`, 07, 07b, 12_13, 13, 14, 30 |
| A2 | Reco moisture term is now form (c), `(SWC/0.10)^a`, in every 07 and 07b fit. Rsoil keeps `1 − c4(0.10 − SWC)²` and its c4 bound. | `00_setup.R`, 07, 07b |
| A3 | Chamber days with Rsoil from fewer than 2 ports are dropped. This removes exactly 2018-06-18 and 2018-06-26, one port each (section 6). | 08 |
| A4 | SWC15/SWC30: masked for END 2018-08-06 21:30 to 2018-12-31 23:30. 2019 offsets subtracted: 15 cm −2.00 (END 2019-01-01 00:00 to 2019-12-31 23:30); 30 cm −6.00 (END 2019-01-01 00:00 to 2019-08-27 23:30). Flag columns `SWC15_flag` and `SWC30_flag` added (section 7). | 01 |
| A5 | The Reco SWC cutoff is now selected from the data, by the same procedure as Rsoil in 14 (section 4). | 07, 30 |
| A6 | CLAUDE.md: model description (Zhang et al. 2018 Eqs. 6–8; the Roby et al. 2019 misprint), Rules 2 and 6, new Rules 12 and 13. | `877d6b9` |
| Figures | "15% threshold" became "SWC threshold". Captions read the selected cutoff, and the Fig 5 grey band follows it. The Fig 8 combined caption now says the two June 2018 days are excluded. The stale SWC5 review note was removed from the Fig 5 caption. | 111–120 |

**Form (c) parameterisation and bounds** (taken from script 30, now shared in `00_setup.R`):

`R = Fref × ((GPP/GPPmax + n)/(1 + n)) × (SWC/0.10)^a × exp(b4 × T)`

- Bounds: Fref ∈ [0, 10], a ∈ [0, 3], b4 ∈ [0, 0.2], n ∈ [1e-4, ∞).
- Interpretation: a = 0 means no moisture effect, and Fref is the rate at SWC = 0.10.
- GPPmax is the global maximum (Rule 4). Predictions are clamped at ≥ 0.
- **Fitting:** 07 and 07b now use 20 random starts, as script 30 does. Start ranges are
  Fref U(0.2, 2), a U(0, 2), b4 U(0.005, 0.08) and n U(0.01, 0.8), with seed 1, and the
  lowest-RSS fit is kept.

## 2. Reco, eddy covariance 2013–2020 (n = 2,898 days)

- **Before:** form (a), cutoff fixed at 0.15.
- **After:** form (c), with the cutoff selected (0.11).
- **Sources:** RMSE, MAPE, R² (NSE) and MBE come from `metrics_RECO_15.csv` and
  `metrics_RECO_PNP.csv`. AIC and CV come from `phase3_metrics.csv`. The threshold switch's
  after-CV is the nested CV from 07 (`reco_threshold_cv_folds.csv`); script 30 gives the same
  value and fold choices.
- **AIC:** for the switch after, k = 9, which counts the selected cutoff. The component AICs are
  subset AICs and are not comparable with the all-days rows.
- **CV:** leave-one-year-out, with CV RMSE the mean of the fold RMSEs.

| Model | RMSE | MAPE % | R² | MBE | AIC | CV RMSE | CV MBE |
|---|---|---|---|---|---|---|---|
| Mean (All) | 0.352 → **0.323** | 49.4 → 47.0 | 0.758 → 0.796 | +0.000 → +0.008 | −6052 → −6539 | 0.355 → 0.326 | +0.001 → +0.005 |
| SWC threshold switch | 0.302 → **0.295** | 43.3 → 41.3 | 0.822 → 0.829 | +0.002 → +0.004 | −6930 → −7050 | 0.305 (cutoff fixed) → **0.309 (nested)** | +0.003 → +0.006 |
| P-NP switch | 0.297 → **0.295** | 40.6 → 39.4 | 0.827 → 0.830 | +0.003 → +0.004 | −7015 → −7059 | 0.304 → **0.302** | +0.007 → +0.006 |
| Below cutoff, all days | 0.399 → 0.346 | 42.9 → 38.5 | 0.688 → 0.766 | −0.075 → −0.006 | −6160 → −5171 (subset) | | |
| Above cutoff, all days | 0.764 → 0.366 | 137.3 → 59.7 | −0.142 → 0.738 | +0.436 → +0.078 | −845 → −2074 (subset) | | |
| NonPulse_PN, all days | 0.424 → 0.345 | 38.6 → 36.7 | 0.649 → 0.767 | −0.149 → −0.074 | −6020 → −6053 (subset) | | |
| Pulse_PN, all days | 0.486 → 0.380 | 108.4 → 78.2 | 0.537 → 0.718 | +0.264 → +0.162 | −1950 → −1967 (subset) | | |

The below/above components were split at 0.15 before (2,454 / 444 days) and at 0.11 after
(1,870 / 1,028 days).

Ranking after:
- **CV RMSE:** P-NP 0.302 < SWC switch 0.309 (nested) < Mean 0.326.
- **AIC:** P-NP −7059 < SWC switch −7050 < Mean −6539.
- **In-sample RMSE:** P-NP 0.2950 and SWC switch 0.2954.

## 3. Rsoil, chambers 2017–2020 (bounds style "12")

Source: `out/model_eval/chamber/14/params_metrics.csv`. n = 997 → **995 days**, after the two
one-port days are dropped (A3). These changes combine A1 and A3. Before, no Rsoil n was at its
cap of 5; the largest was 4.30 (Thr_high).

| Model | RMSE | R² | MBE | AIC | CV RMSE |
|---|---|---|---|---|---|
| Mean (All) | 0.334 → **0.256** | 0.692 → 0.793 | +0.001 → +0.000 | −2176 → −2702 | 0.328 → 0.271 |
| P-NP switch | 0.316 → **0.242** | 0.726 → 0.815 | +0.005 → +0.004 | −2284 → −2807 | 0.321 → 0.270 |
| SWC switch (0.13) | 0.292 → **0.217** | 0.766 → 0.851 | +0.006 → +0.004 | −2437 → −3022 | **0.305 → 0.247 (nested)**; 0.300 → 0.241 (cutoff fixed) |
| NonPulse, all days | 0.394 → 0.327 | 0.574 → 0.663 | +0.037 → +0.047 | −2268 → −2268 (subset) | 0.211 → 0.211 (NP days only) |
| Pulse, all days | 0.382 → 0.287 | 0.599 → 0.740 | +0.127 → +0.088 | −568 → −817 (subset) | 0.416 → 0.329 (P days only) |

`12_13` (single start; feeds no figure), before → after:
- All: RMSE 0.335 → 0.256, AIC −2175 → −2701.
- Pulse: RMSE 0.378 → 0.285.
- NonPulse: RMSE 0.394 → 0.327.
- P-NP switch: RMSE 0.317 → 0.243, AIC −2277 → −2800.
- In 12_13, c4 is on its bound (35) in All and Pulse, before and after.

## 4. Selected SWC cutoffs

- **Procedure** (Reco since 2026-12-15, Rsoil as before):
  - grid 0.05–0.30 in steps of 0.01;
  - at least 20 days on each side;
  - cutoff = lowest training RMSE of the below/above switch;
  - re-selected inside each leave-one-year-out fold.
- **Reco** (07, form c): full-data cutoff **0.11** (training RMSE 0.2954). Before, the cutoff
  was fixed at 0.15.

| Held-out year | 2013 | 2014 | 2015 | 2016 | 2017 | 2018 | 2019 | 2020 |
|---|---|---|---|---|---|---|---|---|
| Reco cutoff | 0.11 | 0.09 | 0.11 | 0.11 | 0.13 | 0.11 | 0.11 | 0.11 |
| Test RMSE | 0.259 | 0.333 | 0.356 | 0.338 | 0.328 | 0.273 | 0.319 | 0.270 |

- **Rsoil** (14): full-data cutoff 0.13, before and after.

| Held-out year | 2017 | 2018 | 2019 | 2020 |
|---|---|---|---|---|
| Rsoil cutoff, before → after | 0.14 → 0.14 | 0.13 → 0.13 | 0.13 → 0.13 | 0.13 → 0.13 |
| Test RMSE, before → after | 0.284 → 0.278 | 0.389 → 0.171 | 0.215 → 0.206 | 0.334 → 0.332 |

The full-data grid profile is in `out/derived/reco_threshold_grid.csv`.

## 5. Pulse share of annual respiration (observed and each model)

The share of summed flux on rainfall-event pulse days, over model days: Reco 2,898; Rsoil 997
before and 995 after.

| Series | Reco before | Reco after | Rsoil before | Rsoil after |
|---|---|---|---|---|
| Observed | 63.5% | 63.5% | 49.3% | 48.5% |
| Mean (All) | 55.7% | 59.0% | 46.4% | 46.7% |
| SWC threshold switch | 59.1% | 60.6% | 48.8% | 48.5% |
| P-NP switch | 63.7% | 63.8% | 49.5% | 48.7% |
| Below-cutoff component, all days | 55.0% | 61.2% | 47.3% | 47.4% |
| Above-cutoff component, all days | 44.7% | 56.4% | 37.0% | 37.9% |
| NonPulse component, all days | 55.4% | 60.0% | 51.6% | 51.5% |
| Pulse component, all days | 48.3% | 53.4% | 42.7% | 43.8% |

## 6. Fitted parameters

**Reco after** (form c; ± SE; bounds Fref [0, 10], a [0, 3], b4 [0, 0.2], n [1e-4, ∞)). No
parameter is at a bound.

| Fit | n days | Fref | a | b4 | n |
|---|---|---|---|---|---|
| All | 2898 | 0.806 ± 0.032 | 0.390 ± 0.015 | 0.0500 ± 0.0013 | 0.335 ± 0.013 |
| Below (SWC < 0.11) | 1870 | 1.117 ± 0.045 | 0.250 ± 0.020 | 0.0462 ± 0.0015 | 0.156 ± 0.006 |
| Above (SWC ≥ 0.11) | 1028 | 0.400 ± 0.026 | 0.491 ± 0.038 | 0.0683 ± 0.0021 | 0.930 ± 0.072 |
| NonPulse (P-NP) | 1774 | 1.195 ± 0.042 | 0.192 ± 0.018 | 0.0399 ± 0.0014 | 0.149 ± 0.006 |
| Pulse (P-NP) | 1124 | 0.722 ± 0.047 | 0.290 ± 0.026 | 0.0519 ± 0.0021 | 0.604 ± 0.038 |

**Reco before** (form a; ± SE; c4 ∈ [−35, 28.13], n ∈ [1e-4, 1]). **(bound)** marks a value on
a bound.

| Fit | n days | Fref | c4 | b4 | n |
|---|---|---|---|---|---|
| All | 2898 | 1.400 ± 0.054 | −12.13 ± 1.70 | 0.0347 ± 0.0014 | 0.147 ± 0.005 |
| Below 15% | 2454 | 1.289 ± 0.047 | 28.13 **(bound)** | 0.0392 ± 0.0014 | 0.151 ± 0.006 |
| Above 15% | 444 | 0.424 ± 0.042 | −20.79 ± 3.15 | 0.0713 ± 0.0035 | 1.000 **(bound)** |
| NonPulse (P-NP) | 1774 | 1.270 ± 0.045 | 28.13 **(bound)** | 0.0364 ± 0.0014 | 0.140 ± 0.005 |
| Pulse (P-NP) | 1124 | 0.936 ± 0.052 | −19.12 ± 2.17 | 0.0446 ± 0.0020 | 0.449 ± 0.024 |

**Rsoil, 14 style "12"** (bounds Fref [0, 5], c4 [−35, 35], b4 [0, 0.2], n [0, ∞) after; n ≤ 5
before). The SEs are new; 14 did not write SEs before. Before → after; the SEs are the after
values.

| Fit | Fref | c4 | b4 | n |
|---|---|---|---|---|
| All | 1.172 → 1.256 ± 0.062 | 31.20 → 32.17 ± 3.47 | 0.0332 → 0.0310 ± 0.0016 | 0.265 → 0.246 ± 0.010 |
| NonPulse | 1.673 → 1.673 ± 0.071 | −14.00 → −14.00 ± 10.70 | 0.0264 → 0.0264 ± 0.0014 | 0.137 → 0.137 ± 0.008 |
| Pulse | 0.780 → 0.919 ± 0.083 | 22.73 → 26.16 ± 5.10 | 0.0433 → 0.0388 ± 0.0029 | 0.549 → 0.425 ± 0.039 |
| Thr_low (< 0.13) | 1.326 → 1.419 ± 0.066 | **35 (bound)** → **35 (bound)** | 0.0298 → 0.0275 ± 0.0015 | 0.223 → 0.214 ± 0.013 |
| Thr_high (≥ 0.13) | 0.228 → 0.278 ± 0.028 | 29.40 → 31.34 ± 4.44 | 0.0833 → 0.0783 ± 0.0030 | 4.295 → 2.082 ± 0.382 |

- NonPulse is identical because both dropped days are pulse days.
- Style "13": NonPulse_13 c4 = 0 (its lower bound) and Thr_low_13 c4 = 35 (bound), before and
  after.
- SEs of parameters at a bound are not meaningful.

**A3 check.** The rule was applied to days with Rsoil. Days with no Rsoil at all (0 ports, 63
days, e.g. 2017-02-28 to 2017-03-15 and 2019-01-28 to 2019-02-26) are left as before; they were
already excluded from every Rsoil fit. A literal "< 2 ports" would also have removed those 63
rows from the chamber summary files. The listing is in
`out/derived/chamber_days_dropped_min_ports.csv`; only 2018-06-18 and 2018-06-26 are dropped.

## 7. SWC15 and SWC30 (A4)

These are the offsets found against SWRC RG82 (tower minus RG82, joined on `TIMESTAMP_END`).

- **15 cm, 2019.** At all 17,370 paired half-hours (END 2019-01-01 00:30 to 2019-12-31 23:00),
  tower − RG82 lies in [1.95, 2.05]. The tower reports 0.1% and RG82 0.01%; tower =
  round(RG82 + 2, 1) at 94.7% of them. The PI chose to subtract 2.00 over the whole span, END
  2019-01-01 00:00 to 2019-12-31 23:30. After correction, tower − RG82 lies in [−0.05, +0.05].
- **30 cm, 2019.** Tower − RG82 is 6.0 at 10,338 and 5.9 at 1,129 paired half-hours (both
  series 0.1%; the 5.9 cases are scattered, with no run longer than 3), from END 2019-01-01
  00:30 to 2019-08-27 23:30. Tower 30 cm is missing for the rest of 2019. The PI chose to
  subtract 6.00 over END 2019-01-01 00:00 to 2019-08-27 23:30. After correction the difference
  is 0.0, or −0.1 at those 1,129 half-hours.
- **Mask.** RG82 15/30 cm is withheld from END 2018-08-06 21:30. The PI moved the mask start
  there from 2018-08-07 00:00, which also masks a 28% tower 30 cm spike at 21:30. 7,061
  half-hours are masked at each depth.
- **Flags, not corrected:**
  - `unverified_2020`: 17,519 half-hours at each depth; there is no RG82 file for 2020.
  - `not_RG82_2016`: 17,568 half-hours at 30 cm only. Tower − RG82 ranges from −18.4 to
    +21.3, and nothing matches.
- **Check after correction:**
  - 2017 and 2018 (to the mask) still equal RG82 exactly at both depths.
  - 5 cm is unchanged: 0 mismatches at 69,728 half-hours.
- **Who uses SWC15/SWC30:**
  - `R/01_read_eddy.R`: daily `meanSWC15`, `sdSWC15` and `meanSWC30` in
    `USWkg12_20_summary.csv`, passed on by `02_define_pulses.R` to `years_sum1_DM.csv`.
  - `R/101_ingest_daily_pulses_min.R`: an alternative entry point, not in `run_all.R`; reads
    the raw files, so it gets no correction.
  - `R/32_data_checks_swc_outliers.R`: data checks; reads the raw files.
  - No model, figure or committed table uses SWC15 or SWC30.

## 8. Figures

- **Changed** (committed with `.meta.json`):
  - Fig 4 (Rsoil);
  - Fig 5 (Rsoil panels; grey band now at 11%; caption);
  - Fig 6 and Fig 6 combined;
  - Fig 7;
  - Fig 8a, Fig 8b and Fig 8 combined;
  - Fig 9;
  - Fig 10 (both versions);
  - all of their captions.
- **Unchanged:** Fig 1, Fig 2 and Fig 3.
- **Pulse-share-by-season outputs (script 19):** unchanged, because observed Reco and the pulse
  labels did not change.

## 9. Not covered here

- Parts B and C are reported separately: `side_projects/swc5_treatments/README.md` and
  `review/MoistureFunction_2026-12-15/README.md`.
- Script 33 was not rerun.
- The output file names keep "15" (`metrics_RECO_15.csv`, `RECO_predictions_15.csv`,
  `params_RECO_15.csv`) for continuity with the figure scripts. Inside them, the threshold
  components are labelled by the selected cutoff.
