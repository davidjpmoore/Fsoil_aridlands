# SWC5 offset correction: before and after (2026-12-15)

Branch `bug-fixes`. PI decision 2026-12-15, recorded as Scientific Rule 11 in CLAUDE.md.
Code: `R/01_read_eddy.R` (commit `abb1458`). Outputs: commit `58601cd`.

"Before" is a fresh run at `c601d2f`, just before the code change; it reproduced every
committed output byte for byte. "After" is the same sequence from code at `abb1458`:
`source("R/run_all.R")`, then scripts 106–120 (except the retired 109), 19 and 30. All other
settings are unchanged: moisture form (a), Reco threshold 0.15, Rsoil cutoff grid search
re-selected in each fold, pulse definitions, and leave-one-year-out CV.

## 1. What changed

- **Correction:** tower SWC_1_1_1 (SWC5) is lowered by 8.00 percentage points on half-hourly
  records with `TIMESTAMP_END` from 2017-03-01 00:00 to 2018-12-31 23:30 inclusive. That is
  `TIMESTAMP_START` 2017-02-28 23:30 to 2018-12-31 23:00.
  - It is applied before daily aggregation, and the new column `SWC5_corrected` marks those
    records.
  - SWC15 and SWC30 are unchanged.
- **Window convention:** the PI chose `TIMESTAMP_END` after the boundary check (section 2).
  The rule's timestamps read as `TIMESTAMP_START` would leave one offset record uncorrected and
  lower one record that has no offset.
- **Extent:** 32,052 half-hours changed. In the Reco modelling set (2,898 days, 2013–2020),
  672 days changed SWC5: every day from 2017-02-28 to 2018-12-31.
- **c4 upper bound in 07 and 07b:** this is computed from the data (Rule 6), so it moved.
  Tower SWC5 max went from 0.295 to 0.289, and the bound from 1/(0.295 − 0.1)² = 26.24 to
  1/(0.289 − 0.1)² = **28.13**. The formula is unchanged.
- **Rsoil models (12_13, 14) use chamber VWC, not tower SWC5.** Their outputs are identical
  before and after. Figs 5 and 7 changed because they plot or join tower SWC5.

## 2. Boundary check (item 3)

- **Timestamps:**
  - `01_read_eddy.R` dates records by `TIMESTAMP_START`.
  - SWRC rain gauge 82 (RG82) stamps mark the end of each interval (hour 24 appears).
  - Tower equals RG82 when joined on `TIMESTAMP_END`. All three tower files have END − START
    = 30 min on every row, with no duplicate stamps.
- **Result:** the corrected tower SWC5 was checked against the local RG82 5 cm files
  (`side_projects/swrc_soil_moisture/data/external/swrc/`) at every matched half-hour,
  2016–2019. Production code was used (`01_read_eddy.R` at `abb1458`).

| Year | Matched half-hours | Of which corrected | Mismatches |
|---|---|---|---|
| 2016 | 17,508 | 0 | 0 |
| 2017 | 17,436 | 14,685 | 0 |
| 2018 | 17,271 | 17,271 | 0 |
| 2019 | 17,513 | 0 | 0 |
| **Total** | **69,728** | **31,956** | **0** |

The other 96 corrected half-hours have no RG82 value.

**The edges.** The first offset record is START 2017-02-28 23:30 (tower 11 against RG82 3, and
3 after correction). The last offset record with data is START 2018-12-31 00:30. Tower SWC5 is
missing from START 2018-12-31 01:00 to 23:00. START 2018-12-31 23:30 (12.5%, first row of the
2019 file) has no RG82 value; it falls outside the END window and is not changed. The
half-hours after it equal RG82 with no offset.

Under the literal `TIMESTAMP_START` reading:
- 1 mismatch at the start edge (START 2017-02-28 23:30);
- START 2018-12-31 23:30 would have been lowered to 4.5.

The work stopped there and the PI chose the END convention (SESSION_LOG, 2026-12-15).

## 3. The 2017-02-28 daily value (item 4)

Item 4 asked to leave 2017-02-28 at 4.56. That day has 9 non-missing half-hours, and one of
them (START 23:30) is in the offset. Under the convention the PI chose, its daily mean becomes
**3.667** (from 4.556). This is a departure from item 4, made by the PI's window choice.

The day remains in the Reco modelling set, which applies no minimum-half-hour rule. Two other
edge days:
- 2018-12-31: 3 half-hours, 18.17 → 12.83.
- 2017-03-01: 48 half-hours, 11.79 → 3.79.

## 4. Reco days crossing the 15% threshold

Of the 2,898 Reco model days, **216 moved from ≥ 15% to < 15%** and none moved the other way.
- By year: 48 in 2017 and 168 in 2018.
- 170 of them are rainfall-event pulse days and 46 non-pulse days.
- Days at ≥ 15%: 660 → 444 overall; 2017: 100 → 52; 2018: 201 → 33.
- The below-15% fit now has 2,454 days (was 2,238), and the above-15% fit 444 (was 660).
- The P-NP split is by rainfall and did not change (1,774 non-pulse, 1,124 pulse).

## 5. Table 1: Reco, eddy covariance 2013–2020 (n = 2,898 days)

- **Sources:** RMSE, MAPE, R² (NSE) and MBE come from `metrics_RECO_15.csv` and
  `metrics_RECO_PNP.csv` (07, 07b). AIC, CV RMSE and CV MBE for the Mean and switch models come
  from `phase3_metrics.csv` (script 30, form (a)), which reproduces the 07/07b fits.
- **AIC:** the component AICs are subset AICs (fit on their own days, from
  `params_RECO_*.csv`). They are not comparable with the all-days AICs.
- **CV:** leave-one-year-out; the 15% cutoff is fixed, so nothing is nested.

| Model | RMSE | MAPE % | R² | MBE | AIC | CV RMSE | CV MBE |
|---|---|---|---|---|---|---|---|
| Mean (All) | 0.352 → 0.352 | 49.7 → 49.4 | 0.758 → 0.758 | +0.002 → +0.000 | −6045 → −6052 | 0.362 → 0.355 | +0.004 → +0.001 |
| 15% threshold switch (07) | 0.314 → **0.302** | 45.4 → 43.3 | 0.807 → **0.822** | +0.002 → +0.002 | −6702 → −6930 | 0.330 → **0.305** | +0.013 → +0.003 |
| P-NP switch (07b) | 0.303 → **0.297** | 41.7 → 40.6 | 0.821 → **0.827** | +0.003 → +0.003 | −6910 → −7015 | 0.319 → **0.304** | +0.017 → +0.007 |
| NonPulse_15, all days | 0.435 → 0.399 | 43.2 → 42.9 | 0.630 → 0.688 | −0.114 → −0.075 | −5878 → −6160 (subset) | | |
| Pulse_15, all days | 0.622 → 0.764 | 123.9 → 137.3 | 0.244 → −0.142 | +0.361 → +0.436 | −1096 → −845 (subset) | | |
| NonPulse_PN, all days | 0.411 → 0.424 | 39.1 → 38.6 | 0.670 → 0.649 | −0.149 → −0.149 | −5935 → −6020 (subset) | | |
| Pulse_PN, all days | 0.475 → 0.486 | 107.0 → 108.4 | 0.559 → 0.537 | +0.258 → +0.264 | −1914 → −1950 (subset) | | |

Ranking:
- **CV RMSE:** before, P-NP 0.319 < 15% switch 0.330 < Mean 0.362. After, P-NP 0.304 <
  15% switch 0.305 < Mean 0.355.
- **AIC:** P-NP −7015 < 15% switch −6930 < Mean −6052.

## 6. Table 2: Rsoil, chambers 2017–2020 (n = 997 days, bounds style "12")

Unchanged: `params_metrics.csv` (14) and `params_metrics_12_13.csv` are identical before and
after. The threshold-switch CV is nested, with the cutoff re-selected inside each fold.

| Model | RMSE | R² | MBE | AIC | CV RMSE |
|---|---|---|---|---|---|
| Mean (All) | 0.334 | 0.692 | +0.001 | −2176 | 0.328 |
| P-NP switch | 0.316 | 0.726 | +0.005 | −2284 | 0.321 |
| SWC switch (0.13) | 0.292 | 0.766 | +0.006 | −2437 | 0.305 (nested); 0.300 (cutoff fixed) |
| NonPulse, all days | 0.394 | 0.574 | +0.037 | −2268 (subset) | 0.211 (NP days only) |
| Pulse, all days | 0.382 | 0.599 | +0.127 | −568 (subset) | 0.416 (P days only) |

The Rsoil SWC threshold, before and after: **0.13** on the full data. Fold choices are the same
before and after:

| Held-out year | 2017 | 2018 | 2019 | 2020 |
|---|---|---|---|---|
| Selected cutoff | 0.14 | 0.13 | 0.13 | 0.13 |

## 7. Pulse share of annual Reco

The share of summed Reco on rainfall-event pulse days, over the 2,898 model days. Observed or
predicted, as the column says.

| Series | Before | After |
|---|---|---|
| Observed | 63.5% | 63.5% |
| Mean (All) | 55.7% | 55.7% |
| 15% threshold switch | 59.4% | 59.1% |
| P-NP switch | 63.8% | 63.7% |
| NonPulse_15, all days | 53.6% | 55.0% |
| Pulse_15, all days | 46.4% | 44.7% |
| NonPulse_PN, all days | 55.4% | 55.4% |
| Pulse_PN, all days | 48.6% | 48.3% |

The Rsoil pulse share is unchanged (observed 49.2%; Mean 46.4%, P-NP 49.5%, SWC switch 48.7%).
The seasonal pulse-share outputs from script 19 do not use SWC and are unchanged.

## 8. Fitted parameters

**Reco, 07 and 07b** (`params_RECO_15.csv`, `params_RECO_PNP.csv`). Values are given ± SE.
Bounds: Fref [0, 10], c4 [−35, c4_max], b4 [0, 0.2], n [0.0001, 1]; c4_max = 26.24 before and
28.13 after. **(bound)** marks a value on a bound.

| Fit | n days | Fref | c4 | b4 | n |
|---|---|---|---|---|---|
| All, before | 2898 | 1.372 ± 0.053 | −7.88 ± 1.16 | 0.0348 ± 0.0014 | 0.159 ± 0.005 |
| All, after | 2898 | 1.400 ± 0.054 | −12.13 ± 1.70 | 0.0347 ± 0.0014 | 0.147 ± 0.005 |
| Below 15%, before | 2238 | 1.332 ± 0.049 | 26.24 **(bound)** | 0.0382 ± 0.0014 | 0.132 ± 0.005 |
| Below 15%, after | 2454 | 1.289 ± 0.047 | 28.13 **(bound)** | 0.0392 ± 0.0014 | 0.151 ± 0.006 |
| Above 15%, before | 660 | 0.588 ± 0.050 | −9.41 ± 1.94 | 0.0602 ± 0.0029 | 0.774 ± 0.068 |
| Above 15%, after | 444 | 0.424 ± 0.042 | −20.79 ± 3.15 | 0.0713 ± 0.0035 | 1.000 **(bound)** |
| NonPulse (P-NP), before | 1774 | 1.350 ± 0.048 | 11.67 ± 4.77 | 0.0334 ± 0.0014 | 0.125 ± 0.004 |
| NonPulse (P-NP), after | 1774 | 1.270 ± 0.045 | 28.13 **(bound)** | 0.0364 ± 0.0014 | 0.140 ± 0.005 |
| Pulse (P-NP), before | 1124 | 0.948 ± 0.055 | −10.10 ± 1.48 | 0.0437 ± 0.0020 | 0.478 ± 0.027 |
| Pulse (P-NP), after | 1124 | 0.936 ± 0.052 | −19.12 ± 2.17 | 0.0446 ± 0.0020 | 0.449 ± 0.024 |

Parameters on a bound:
- **Before:** Below-15% c4.
- **After:** Below-15% c4, above-15% n, and P-NP NonPulse c4.

The SEs on bound parameters are not meaningful.

**Rsoil, 14 (bounds style "12"): unchanged.**
- All: Fref 1.172, c4 31.20, b4 0.0332, n 0.265.
- NonPulse: Fref 1.673, c4 −14.00, b4 0.0264, n 0.137.
- Pulse: Fref 0.780, c4 22.73, b4 0.0433, n 0.549.
- Thr_low (< 0.13): Fref 1.326, c4 35 **(bound)**, b4 0.0298, n 0.223.
- Thr_high (≥ 0.13): Fref 0.228, c4 29.40, b4 0.0833, n 4.30.
- Style 13 differs only in NonPulse_13: c4 = 0 (lower bound for that style).

## 9. Phase 3 exploratory results (script 30), for information

These are not production models. They were rerun because Table 1's AIC and CV come from
script 30. Form (a) is in section 5. Values are before → after.

| Structure | Form | AIC | CV RMSE | Pulse share (pred) | At bound |
|---|---|---|---|---|---|
| Mean | (b) free optimum | −6306 → −6512 | 0.346 → 0.328 | 57.6% → 59.1% | – → – |
| Mean | (c) monotonic | −6297 → −6539 | 0.344 → 0.326 | 57.5% → 59.0% | – → – |
| P-NP | (b) | −6985 → −7061 | 0.315 → 0.306 | 63.8% → 63.8% | NonPulse θ, Pulse θ → Pulse θ |
| P-NP | (c) | −6987 → −7059 | 0.307 → 0.302 | 63.8% → 63.8% | – → – |
| 15% switch | (b) | −6744 → −7003 | 0.328 → 0.304 | 59.7% → 59.9% | Above k → Below k; Above n, θ |
| 15% switch | (c) | −6742 → −6970 | 0.327 → 0.306 | 59.7% → 59.8% | – → Above n |

Monotonic exponents (form c) after:
- Mean: a = 0.39.
- P-NP: a = 0.19 (NonPulse), 0.29 (Pulse).
- 15% switch: a = 0.23 (below), 0.67 (above).

The free optimum (form b) after: θ = 0.26 (Mean); 0.17 (NonPulse); 0.05 (Pulse, on its lower
bound).

**Reco cutoff selected by grid search** (Phase 3 item 9; nested in CV):

| | Full data | Folds (2013–2020) | AIC | CV RMSE | Pulse share |
|---|---|---|---|---|---|
| Before | 0.17 | 0.17, 0.17, 0.17, 0.17, 0.16, 0.16, 0.17, 0.17 | −6832 | 0.326 | 59.1% |
| After | **0.11** | 0.11 in all eight folds | −7042 | 0.303 | 60.0% |

After the correction, the grid-selected fit has below-cutoff c4 on its bound (before: above-cutoff n).

## 10. Figures

- **Regenerated and changed** (committed with `.meta.json`):
  - Fig 3 (seasonal);
  - Fig 5 (environmental controls; all four panels use the corrected SWC5);
  - Fig 6 and Fig 6 combined (Reco residuals);
  - Fig 7 (Rsoil residuals; the shared y-axis limits moved from −0.57 to −0.56);
  - Fig 8a and Fig 8 combined;
  - Fig 9;
  - Fig 10 (both versions).
- **Fig 8 combined, final cumulative residuals:** Reco Mean +7 → +1 g C m⁻², SWC threshold
  switch +7 → +5, P-NP switch +10 → +10. Rsoil is unchanged.
- **Regenerated but identical:** Fig 1, Fig 2, Fig 4 (two-panel) and Fig 8b.

## 11. Not covered

- Scripts 31, 32 and 33 and their outputs (`review/MoistureFunction/`,
  `review/Sensitivity_DataMask/`) were not rerun. They describe the uncorrected series.
- Two scripts read the raw half-hourly files directly and do not get the correction. Neither
  is run by `run_all.R`.
  - `R/32_data_checks_swc_outliers.R`: data checks of the raw series.
  - `R/101_ingest_daily_pulses_min.R`: an alternative entry point.
- SWC15 and SWC30 were not corrected.

## 12. Reproduce

From the project root, on `bug-fixes`:
`source("R/run_all.R")`, then scripts 106–108 and 110–120, `R/19_pulse_share_by_season.R` and
`R/30_explore_moisture_and_threshold.R`. The run log reports "SWC5 offset correction: 32052
half-hours lowered by 8 pp". The boundary check used the SWRC readers in
`side_projects/swrc_soil_moisture/01_compare_swrc_tower.R` against the `USWkg12_20` object
from `01_read_eddy.R`.
