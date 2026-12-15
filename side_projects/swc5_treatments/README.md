# US-Wkg 5 cm soil moisture: three daily series compared, 2013–2020

Prepared for Russ Scott, 15 Dec 2026. Results only, with no recommendation. This is
exploratory: the production analysis is not changed by it.

## Background

The AmeriFlux US-Wkg half-hourly record we use has `SWC_1_1_1` (5 cm). From 2017-03-01 00:00 to
2018-12-31 (interval-end times) it equals the SWRC rain gauge 82 5 cm Hydraprobe record plus
exactly 8.00 percentage points. Outside that window the two are identical (69,728 matched
half-hours, 2016–2019; `side_projects/swrc_soil_moisture/`). The project's production series
now subtracts the 8.00 points. This note compares that series with two others.

## The series (daily means, 2013–2020)

1. **Production:** tower SWC5 with 8.00 points subtracted over the window above.
2. **Rescaled:** tower SWC5 as delivered by AmeriFlux. Daily values from 2017-03-01 to
   2018-12-31 are mapped linearly so that their 5th and 95th percentiles equal those of all
   other 2013–2020 days.
   - Other days: 5th percentile 2.76%, 95th percentile 19.61%.
   - 2017–2018 days as delivered: 9.31% and 24.14%.
   - Mapping: rescaled = 1.1374 × delivered − 7.836.
3. **Met station:** your Kendall met-station 5 cm series (`metsoilmoistureWkg.xlsx`),
   converted from fraction to percent. Daily means are taken over the available half-hours.

## Your file (series 3)

- **Layout:** one sheet, no header; 368,208 half-hourly rows. Columns are year, day of year,
  decimal year, 5 cm and 15 cm soil moisture (fractions).
- **Stamps:** every stamp from 2004-01-01 00:00 to 2024-12-31 23:30 is present, at 30-minute
  steps, with no duplicates.
- **Missing values:**
  - 20 at 5 cm and 34 at 15 cm (`results/B0_met_missing_halfhours.csv`).
  - The only ones inside 2013–2020 are on 2017-06-15/16 (14 half-hours, both depths) and
    2017-05-30 (13 half-hours at 15 cm only).
  - The first row, 2004-01-01 00:00, is missing.
- **Sentinels and range:**
  - No sentinel values: nothing negative, above 100% or exactly 0.
  - 5 cm ranges from 0.04% to 37.2%, and 15 cm from 2.75% to 32.3%.
  - All 1,419 half-hours below 1% at 5 cm are in 2006, outside the years used here.
- **Interval start or end: end.**
  - **Test:** compared with the SWRC Kendall met (KNMet) 5 cm record, which is stamped at
    interval end, 2015–2019.
  - **30-minute changes:** they correlate best with the stamps taken as they are: r = 0.35,
    against 0.17 if shifted 30 minutes earlier and 0.18 if 30 minutes later.
  - **Wetting fronts:** of 62 events (a rise of at least 2 points in one half-hour), KNMet's
    first rise of at least 1 point falls at the same stamp for 31. It falls 30 minutes earlier
    for 11 and 30 minutes later for 5 (`results/B0_time_convention_*.csv`).
  - **Consistency check:** the missing first value is the interval that ends at 2004-01-01
    00:00. Each stamp is therefore assigned to the day of (stamp − 1 minute), as for the SWRC
    files.
- **Not the same numbers as KNMet:** only 14% of half-hours agree after rounding to whole
  percent. Over 87,299 paired half-hours, KNMet ≈ 4.06 + 0.468 × met station (R² 0.94); on
  average KNMet is 3.0 points lower (`results/B0_met_vs_KNMet_levels.csv`).

## How the series compare

**Agreement inside and outside 2017-03-01 to 2018-12-31** (`results/B2_agreement.csv`;
differences in percentage points)

| Comparison | Period | Days | Mean difference | SD | RMSD | 5th–95th pct | r |
|---|---|---|---|---|---|---|---|
| Rescaled − production | rest of 2013–2020 | 2246 | +0.000 | 0.02 | 0.02 | 0 to 0 | 1.000 |
| Rescaled − production | 2017-03 to 2018-12 | 671 | +2.11 | 0.70 | 2.22 | +1.44 to +3.48 | 1.000 |
| Production − met station | rest of 2013–2020 | 2246 | −3.01 | 3.99 | 5.00 | −10.66 to +1.11 | 0.829 |
| Production − met station | 2017-03 to 2018-12 | 671 | −6.08 | 3.39 | 6.96 | −12.52 to −2.42 | 0.949 |
| Rescaled − met station | rest of 2013–2020 | 2246 | −3.01 | 3.99 | 5.00 | −10.65 to +1.11 | 0.829 |
| Rescaled − met station | 2017-03 to 2018-12 | 671 | −3.97 | 2.96 | 4.95 | −9.77 to −0.82 | 0.949 |

Outside the window, production and rescaled differ only on 2017-02-28. On that day the last
half-hour already carries the +8 offset: production 3.67%, rescaled (as delivered) 4.56%.

**Tower against the met station, by year** (`results/B2_agreement_by_year.csv`). Production
minus met station:

| Year | 2013 | 2014 | 2015 | 2016 | 2017 | 2018 | 2019 | 2020 |
|---|---|---|---|---|---|---|---|---|
| Mean difference (points) | −2.65 | −1.60 | −0.57 | −0.90 | −5.24 | −6.60 | −5.78 | −6.39 |
| r | 0.92 | 0.92 | 0.78 | 0.94 | 0.92 | 0.95 | 0.93 | 0.94 |
| Slope of tower on met station | 0.65 | 0.75 | 0.71 | 0.77 | 0.74 | 0.60 | 0.59 | 0.47 |

The rescaled series gives −3.65 for 2017 and −4.31 for 2018, and is identical to production in
the other years.

**Dry-season (May–June) floor and median by year** (`results/B2_annual_floors_medians.csv`; %)

| Year | Floor (5th pct): production | Rescaled | Met station | Median: production | Rescaled | Met station |
|---|---|---|---|---|---|---|
| 2013 | 3.96 | 3.96 | 3.09 | 4.27 | 4.27 | 3.93 |
| 2014 | 4.21 | 4.21 | 3.89 | 4.60 | 4.60 | 4.42 |
| 2015 | 5.50 | 5.50 | 5.20 | 5.83 | 5.83 | 5.94 |
| 2016 | 5.52 | 5.52 | 4.31 | 5.85 | 5.85 | 4.96 |
| 2017 | 1.25 | 2.68 | 4.46 | 1.46 | 2.92 | 5.34 |
| 2018 | 1.54 | 3.02 | 3.70 | 1.79 | 3.30 | 4.44 |
| 2019 | 3.47 | 3.47 | 4.69 | 4.45 | 4.45 | 5.81 |
| 2020 | 2.16 | 2.16 | 4.89 | 2.70 | 2.70 | 6.07 |

**Figures** (`results/`):
- `B2a_daily_series.png`: all three series.
- `B2b_daily_difference.png`: the three differences.
- `B2c_annual_floors_medians.png`: the annual values above.
- `B2d_tower_vs_met_scatter.png`: tower against the met station, inside and outside the
  window.

## Ecosystem respiration models refitted with each series

- **Model:** daily Reco = Fref × ((GPP/GPPmax + n)/(1 + n)) × (SWC/0.10)^a × exp(b4 × T),
  using 5 cm soil temperature and GPP from the tower.
  - Bounds: a ∈ [0, 3]; n ≥ 1e-4, with no upper bound.
  - Each fit uses 20 random starts.
- **Three structures:**
  - **Mean:** one fit to all days.
  - **P-NP switch:** separate fits for rain-pulse and other days. A pulse window follows any
    day with more than 5 mm of rain and lasts 8, 14 or 20 days.
  - **SWC threshold switch:** separate fits below and above a soil-moisture cutoff. The
    cutoff is chosen from 0.05–0.30 (step 0.01) by the lowest training RMSE.
- **Validation:** leave one year out, refitting everything on the other years. For the
  threshold switch the cutoff is re-chosen in each fold (nested CV).
- **AIC:** n·log(RSS/n) + 2k, where k = 4, 8 and 9; the threshold's k includes the cutoff.

**Days used.** Each series was fitted on its own available days and on the days common to all
three. These are the same 2,898 days (2013–2020) for every series: the met station has a value
on every day, and the tower series on every day with Reco, GPP and temperature. The two sets of
fits are therefore identical (`results/B3_*` holds both, labelled "own days" and "common
days").

| Series | Model | RMSE | R² | MBE | AIC | CV RMSE | Cutoff | Pulse share of predicted Reco |
|---|---|---|---|---|---|---|---|---|
| Production | Mean | 0.323 | 0.796 | +0.008 | −6539 | 0.326 | | 59.0% |
| Production | P-NP switch | 0.295 | 0.830 | +0.004 | −7059 | 0.302 | | 63.8% |
| Production | SWC threshold | 0.295 | 0.829 | +0.004 | −7050 | 0.309 (nested) | 0.11 | 60.6% |
| Rescaled | Mean | 0.321 | 0.798 | +0.010 | −6576 | 0.325 | | 59.2% |
| Rescaled | P-NP switch | 0.294 | 0.831 | +0.003 | −7086 | 0.299 | | 63.8% |
| Rescaled | SWC threshold | 0.289 | 0.836 | +0.003 | −7168 | 0.296 (nested) | 0.12 | 60.9% |
| Met station | Mean | 0.336 | 0.778 | +0.012 | −6305 | 0.340 | | 58.0% |
| Met station | P-NP switch | 0.304 | 0.818 | +0.005 | −6879 | 0.315 | | 63.7% |
| Met station | SWC threshold | 0.316 | 0.804 | +0.007 | −6657 | 0.335 (nested) | 0.23 | 59.2% |

RMSE, MBE and CV RMSE are in µmol CO₂ m⁻² s⁻¹. The observed pulse share of Reco is 63.5% for
every series.

**Cutoff chosen in each held-out-year fold:**

| Held-out year | 2013 | 2014 | 2015 | 2016 | 2017 | 2018 | 2019 | 2020 |
|---|---|---|---|---|---|---|---|---|
| Production | 0.11 | 0.09 | 0.11 | 0.11 | 0.13 | 0.11 | 0.11 | 0.11 |
| Rescaled | 0.12 | 0.12 | 0.12 | 0.12 | 0.12 | 0.12 | 0.12 | 0.12 |
| Met station | 0.23 | 0.23 | 0.23 | 0.23 | 0.13 | 0.23 | 0.21 | 0.21 |

**Fitted parameters** (± SE; `results/B3_reco_params_by_series.csv`). No parameter is at a
bound for any series.

| Series | Fit | Days | Fref | a | b4 | n |
|---|---|---|---|---|---|---|
| Production | All | 2898 | 0.806 ± 0.032 | 0.390 ± 0.015 | 0.0500 ± 0.0013 | 0.335 ± 0.013 |
| Production | Non-pulse | 1774 | 1.195 ± 0.042 | 0.192 ± 0.018 | 0.0399 ± 0.0014 | 0.149 ± 0.006 |
| Production | Pulse | 1124 | 0.722 ± 0.047 | 0.290 ± 0.026 | 0.0519 ± 0.0021 | 0.604 ± 0.038 |
| Production | Below 0.11 | 1870 | 1.117 ± 0.045 | 0.250 ± 0.020 | 0.0462 ± 0.0015 | 0.156 ± 0.006 |
| Production | Above 0.11 | 1028 | 0.400 ± 0.026 | 0.491 ± 0.038 | 0.0683 ± 0.0021 | 0.930 ± 0.072 |
| Rescaled | All | 2898 | 0.727 ± 0.030 | 0.451 ± 0.016 | 0.0516 ± 0.0013 | 0.373 ± 0.015 |
| Rescaled | Non-pulse | 1774 | 1.157 ± 0.042 | 0.238 ± 0.021 | 0.0414 ± 0.0015 | 0.149 ± 0.006 |
| Rescaled | Pulse | 1124 | 0.680 ± 0.045 | 0.329 ± 0.028 | 0.0526 ± 0.0021 | 0.637 ± 0.041 |
| Rescaled | Below 0.12 | 1974 | 1.090 ± 0.043 | 0.340 ± 0.023 | 0.0470 ± 0.0014 | 0.165 ± 0.007 |
| Rescaled | Above 0.12 | 924 | 0.361 ± 0.025 | 0.598 ± 0.043 | 0.0682 ± 0.0022 | 1.013 ± 0.080 |
| Met station | All | 2898 | 0.770 ± 0.036 | 0.358 ± 0.017 | 0.0480 ± 0.0014 | 0.311 ± 0.014 |
| Met station | Non-pulse | 1774 | 0.960 ± 0.043 | 0.351 ± 0.027 | 0.0453 ± 0.0016 | 0.170 ± 0.007 |
| Met station | Pulse | 1124 | 0.980 ± 0.071 | 0.082 ± 0.029 | 0.0432 ± 0.0022 | 0.460 ± 0.030 |
| Met station | Below 0.23 | 2535 | 0.992 ± 0.047 | 0.251 ± 0.021 | 0.0443 ± 0.0015 | 0.197 ± 0.009 |
| Met station | Above 0.23 | 363 | 0.357 ± 0.070 | 0.236 ± 0.178 | 0.0719 ± 0.0031 | 1.535 ± 0.196 |

The shape-free moisture diagnostics with the met-station series are in
`review/MoistureFunction_2026-12-15/README.md` (section C2).

## Files and reproduction

- `01_swc5_treatments.R` (commit `ca3f570`) does the file checks (B0), builds the series (B1),
  compares them (B2) and refits the models (B3).
- Run it from the project root:
  `Rscript side_projects/swc5_treatments/01_swc5_treatments.R`.
- **Inputs:**
  - `out/derived/years_sum1_DM.csv`, from the production pipeline;
  - the three AmeriFlux half-hourly files;
  - `data/external/met_station/metsoilmoistureWkg.xlsx`;
  - the SWRC KNMet files.

  The last two are kept locally and are not committed.
- `results/`: tables and figures, each with a `.meta.json`. The daily series table
  `B1_daily_series_2013_2020.csv` is regenerated by the script and is not committed.
