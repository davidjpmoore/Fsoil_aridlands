# US-Wkg 5 cm soil moisture: two treatments of 2017–2018 compared

Prepared for Russ Scott, 15 Dec 2026. Results only, with no recommendation. This is
exploratory: the production analysis is not changed by it.

## Background

The AmeriFlux US-Wkg half-hourly record we use has `SWC_1_1_1` (5 cm). From 2017-03-01 00:00 to
2018-12-31 (interval-end times) it equals the SWRC rain gauge 82 5 cm Hydraprobe record plus
exactly 8.00 percentage points. Outside that window the two are identical (69,728 matched
half-hours, 2016–2019; `side_projects/swrc_soil_moisture/`). The project's production series
now subtracts the 8.00 points.

This note compares that production series with a second treatment that does not assume a
fixed offset.

## The series (daily means, 2013–2020)

1. **Production:** tower SWC5 with 8.00 points subtracted over the window above.
2. **Rescaled:** tower SWC5 as delivered by AmeriFlux. Daily values from 2017-03-01 to
   2018-12-31 are mapped linearly so that their 5th and 95th percentiles equal those of all
   other 2013–2020 days.
   - Other days: 5th percentile 2.76%, 95th percentile 19.61%.
   - 2017–2018 days as delivered: 9.31% and 24.14%.
   - Mapping: rescaled = 1.1374 × delivered − 7.836 (`results/B1_rescaling_parameters.csv`).
3. **Met station 5 cm (your file):** **not included in this run.** The workbook
   (`metsoilmoistureWkg.xlsx`) was not available on the analysis machine. The comparisons with
   it, and the check of whether its day-of-year stamps mark the start or end of each
   interval, are still to do.

## How the two series compare

- **Outside 2017-03-01 to 2018-12-31** (2,246 days), the two series are identical except on
  2017-02-28. On that day the last half-hour already carries the +8 offset; the production
  value is 3.67% and the rescaled (as delivered) value is 4.56%.
- **Inside the window** (671 days), rescaled minus production:
  - mean +2.11 points (SD 0.70);
  - 5th to 95th percentile of the daily differences: +1.44 to +3.48;
  - largest daily difference 4.22;
  - correlation between the two series 0.9998.

Figures:
- `results/B2a_daily_series.png`: both series.
- `results/B2b_daily_difference.png`: their difference.
- `results/B2c_annual_floors_medians.png`: the annual values below.

**Dry-season (May–June) floor and median by year** (`results/B2_annual_floors_medians.csv`):

| Year | Floor (5th pct), production | Floor, rescaled | Median, production | Median, rescaled |
|---|---|---|---|---|
| 2013 | 3.96 | 3.96 | 4.27 | 4.27 |
| 2014 | 4.21 | 4.21 | 4.60 | 4.60 |
| 2015 | 5.50 | 5.50 | 5.83 | 5.83 |
| 2016 | 5.52 | 5.52 | 5.85 | 5.85 |
| 2017 | **1.25** | **2.68** | 1.46 | 2.92 |
| 2018 | **1.54** | **3.02** | 1.79 | 3.30 |
| 2019 | 3.47 | 3.47 | 4.45 | 4.45 |
| 2020 | 2.16 | 2.16 | 2.70 | 2.70 |

## Ecosystem respiration models refitted with each series

- **Model:** daily Reco = Fref × ((GPP/GPPmax + n)/(1 + n)) × (SWC/0.10)^a × exp(b4 × T),
  using 5 cm soil temperature and GPP from the same tower.
  - Bounds: a ∈ [0, 3]; n ≥ 1e-4, with no upper bound.
  - Each fit uses 20 random starts.
- **Days:** 2,898, from 2013 to 2020.
- **Three structures:**
  - **Mean:** one fit to all days.
  - **P-NP switch:** separate fits for rain-pulse and other days. A pulse window follows any
    day with more than 5 mm of rain and lasts 8, 14 or 20 days.
  - **SWC threshold switch:** separate fits below and above a soil-moisture cutoff. The
    cutoff is chosen from 0.05–0.30 (step 0.01) by the lowest training RMSE.
- **Validation:** leave one year out, refitting everything on the other years. For the
  threshold switch the cutoff is re-chosen inside each fold (nested CV).
- **AIC:** n·log(RSS/n) + 2k, where k = 4, 8 and 9; the threshold's k includes the cutoff.

| Series | Model | RMSE | R² | MBE | AIC | CV RMSE | Cutoff (full data) | Pulse share of predicted Reco |
|---|---|---|---|---|---|---|---|---|
| Production | Mean | 0.323 | 0.796 | +0.008 | −6539 | 0.326 | | 59.0% |
| Production | P-NP switch | 0.295 | 0.830 | +0.004 | −7059 | 0.302 | | 63.8% |
| Production | SWC threshold | 0.295 | 0.829 | +0.004 | −7050 | 0.309 (nested) | 0.11 | 60.6% |
| Rescaled | Mean | 0.321 | 0.798 | +0.010 | −6576 | 0.325 | | 59.2% |
| Rescaled | P-NP switch | 0.294 | 0.831 | +0.003 | −7086 | 0.299 | | 63.8% |
| Rescaled | SWC threshold | 0.289 | 0.836 | +0.003 | −7168 | 0.296 (nested) | 0.12 | 60.9% |

RMSE, MBE and CV RMSE are in µmol CO₂ m⁻² s⁻¹. The observed pulse share of Reco is 63.5% with
either series, because the observed Reco and the pulse days are the same.

**Cutoff chosen in each held-out-year fold:**

| Held-out year | 2013 | 2014 | 2015 | 2016 | 2017 | 2018 | 2019 | 2020 |
|---|---|---|---|---|---|---|---|---|
| Production | 0.11 | 0.09 | 0.11 | 0.11 | 0.13 | 0.11 | 0.11 | 0.11 |
| Rescaled | 0.12 | 0.12 | 0.12 | 0.12 | 0.12 | 0.12 | 0.12 | 0.12 |

**Fitted parameters** (± SE; `results/B3_reco_params_by_series.csv`). No parameter is at a
bound in either series.

| Series | Fit | Days | Fref | a | b4 | n |
|---|---|---|---|---|---|---|
| Production | All | 2898 | 0.806 ± 0.032 | 0.389 ± 0.014 | 0.0499 ± 0.0013 | 0.334 ± 0.013 |
| Production | Non-pulse | 1774 | 1.195 ± 0.042 | 0.192 ± 0.017 | 0.0398 ± 0.0014 | 0.148 ± 0.005 |
| Production | Pulse | 1124 | 0.722 ± 0.046 | 0.290 ± 0.026 | 0.0518 ± 0.0021 | 0.604 ± 0.038 |
| Production | Below 0.11 | 1870 | 1.117 ± 0.044 | 0.249 ± 0.020 | 0.0462 ± 0.0014 | 0.156 ± 0.006 |
| Production | Above 0.11 | 1028 | 0.399 ± 0.026 | 0.491 ± 0.038 | 0.0682 ± 0.0021 | 0.929 ± 0.072 |
| Rescaled | All | 2898 | 0.726 ± 0.029 | 0.451 ± 0.015 | 0.0515 ± 0.0013 | 0.373 ± 0.015 |
| Rescaled | Non-pulse | 1774 | 1.156 ± 0.042 | 0.237 ± 0.020 | 0.0414 ± 0.0014 | 0.149 ± 0.005 |
| Rescaled | Pulse | 1124 | 0.680 ± 0.045 | 0.329 ± 0.027 | 0.0525 ± 0.0021 | 0.636 ± 0.041 |
| Rescaled | Below 0.12 | 1974 | 1.090 ± 0.042 | 0.340 ± 0.022 | 0.0470 ± 0.0014 | 0.165 ± 0.007 |
| Rescaled | Above 0.12 | 924 | 0.360 ± 0.024 | 0.597 ± 0.042 | 0.0681 ± 0.0022 | 1.013 ± 0.080 |

## Files and reproduction

- `01_swc5_treatments.R` (commit `d3575a0`) builds the series, the comparisons and the refits.
  Run it from the project root:
  `Rscript side_projects/swc5_treatments/01_swc5_treatments.R`.
- It reads `out/derived/years_sum1_DM.csv`, from the production pipeline, and the three
  AmeriFlux half-hourly files.
- `results/`: tables and figures, each with a `.meta.json`. The daily series table
  `B1_daily_series_2013_2020.csv` is regenerated by the script and is not committed.
