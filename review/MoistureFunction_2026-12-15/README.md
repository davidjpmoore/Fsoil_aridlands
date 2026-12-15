# Moisture-form diagnostics, rerun on the Part A data (2026-12-15)

**Exploratory.** No production script changed. This reruns
`R/31_moisture_function_diagnostics.R` (plots 01–05) on the data after the PI decisions of
2026-12-15, writing to this folder; the 14 Dec outputs in `review/MoistureFunction/` are left
as they were. Run: `MF_OUT=review/MoistureFunction_2026-12-15 Rscript R/31_moisture_function_diagnostics.R`
at commit `7939e53`. The script takes its fitting engine, forms and bounds from script 30.

**C2** (Reco plots 01–03 with the met-station 5 cm series) is in `metstation/`; see the last
section.

## What changed in the inputs since the 14 Dec diagnostics

| Input | 14 Dec | Now |
|---|---|---|
| Tower SWC5 (Reco) | As delivered, including the +8 pp offset of 2017-03-01 to 2018-12-31 | Corrected (Rule 11) |
| Upper bound on n | Reco 1, Rsoil 5 | None (Rule 6) |
| Rsoil days | 997 (including 2018-06-18 and 2018-06-26, one port each) | 995 (both dropped, Rule 13) |
| Reco/Rsoil SWC cutoff in plot 05 | Grid, re-selected per fold | Unchanged procedure |

The "Reco excl. Mar 2017–Mar 2019" panel still drops those months. It is unchanged, because the
correction only touches data inside that window.

## Results

### Plot 01: binned (shape-free) moisture multipliers and form fits (`01_form_fits.csv`)

**Reco.** Binned multipliers rise with SWC across the whole observed range in All, NonPulse and
Pulse. Form (c) and form (b) follow the bins; form (a) does not.

| Model | Form (c) exponent a, 14 Dec → now | Form (b) optimum θ, 14 Dec → now | AIC (a) / (b) / (c), now |
|---|---|---|---|
| Reco All | 0.298 → 0.390 | 0.264 → 0.259 | −6052 / −6512 / −6539 |
| Reco NonPulse | 0.103 → 0.192 | 0.300 (bound) → 0.170 | −6020 (c4 at bound) / −6049 / −6053 |
| Reco Pulse | 0.256 → 0.290 | 0.300 (bound) → 0.050 (bound) | −1950 / −1968 / −1967 |

- **Reco Pulse, form (b):** the fit now places θ at its lower bound (0.05). That makes the
  curve rise monotonically over the observed range, the same direction as form (c).
- **Rsoil All:**
  - The binned multipliers rise to about 0.10–0.16 and fall above about 0.18.
  - Form (b): θ 0.130 → 0.123, k at bound before and after.
  - Form (c): a 0.087 → **0.000 (lower bound, no moisture effect)**.
  - AIC (a) / (b) / (c) = −2702 / −2735 / −2630.
- **Rsoil Pulse:** θ 0.143 → 0.141 (k at bound); a 0.186 → 0.107.
- **Rsoil NonPulse:** unchanged (both dropped days are pulse days).

### Plot 02: median residual by SWC bin, per form (`02_residual_vs_SWC.csv`)

The table below gives the median residual (prediction − observation, µmol m⁻² s⁻¹) in the
driest and wettest SWC bins, and the number of bins whose bootstrap 95% CI excludes 0. All-days
models, 14 Dec → now.

| Dataset | Form | Bins | Driest bin | Wettest bin | Bins with CI excluding 0 | Largest abs. median |
|---|---|---|---|---|---|---|
| Reco | (a) | 14 → 13 | +0.122 → +0.110 | −0.131 → −0.201 | 8 → 10 | 0.196 → 0.300 |
| Reco | (c) | 14 → 13 | −0.047 → −0.073 | −0.095 → −0.086 | 7 → 8 | 0.132 → 0.152 |
| Rsoil | (a) | 10 → 10 | +0.056 → +0.031 | −0.081 → −0.087 | 7 → 5 | 0.113 → 0.099 |
| Rsoil | (c) | 10 → 10 | +0.071 → +0.069 | +0.083 → +0.058 | 8 → 8 | 0.106 → 0.091 |

### Plot 03: raw flux against SWC within soil-temperature bands, no model (`03_raw_flux_binned_medians.csv`)

The binned medians now use the corrected SWC5 for Reco and the 995 chamber days for Rsoil. The
table has 83 temperature-band × SWC-bin cells (93 on 14 Dec): the corrected SWC5 no longer
reaches the high values of the offset period.

### Plot 04: Rsoil free-optimum fit, with and without SWC > 0.20 and the two outlier days (`04_rsoil_hump_influence.csv`)

| Variant | N, 14 Dec → now | θ | k | c4 implied | ΔAIC (b − a) | ΔAIC (b − c) |
|---|---|---|---|---|---|---|
| (i) all days | 997 → 995 | 0.130 → 0.123 | 1 (bound) | 52.1 → 47.1 | −43.7 → −33.5 | −80.6 → −105.6 |
| (ii) without SWC > 0.20 | 958 → 956 | 0.130 → 0.123 | 1 (bound) | 52.1 → 47.0 | −41.9 → −32.1 | −61.3 → −80.5 |
| (iii) without 2 outlier days | 995 → 995 | 0.123 → 0.123 | 1 (bound) | 47.1 → 47.1 | −33.5 → −33.5 | −105.5 → −105.6 |
| (iv) without both | 956 → 956 | 0.123 → 0.123 | 1 (bound) | 47.0 → 47.0 | −32.1 → −32.1 | −80.5 → −80.5 |

The outlier days are already removed from the data, so variants (i) = (iii) and (ii) = (iv)
now. The hump stays near θ = 0.12, with k on its bound in every variant.

### Plot 05: nested leave-one-year-out CV against cutoff, per form (`05_threshold_by_form.csv`)

| Dataset | Form | Fold cutoffs, 14 Dec → now | Nested CV RMSE, 14 Dec → now | CV RMSE at 0.15, 14 Dec → now |
|---|---|---|---|---|
| Reco | (a) | 0.16–0.17 → 0.11 in every fold | 0.325 → 0.302 | 0.330 → 0.305 |
| Reco | (b) | 0.17 in every fold → 0.11 (2017: 0.14) | 0.314 → 0.308 | 0.325 → 0.304 |
| Reco | (c) | 0.17 in every fold → 0.11 (2014: 0.09; 2017: 0.13) | 0.312 → 0.309 | 0.326 → 0.305 |
| Rsoil | (a) | 0.14, 0.13, 0.13, 0.13 → same | 0.305 → 0.246 | 0.306 → 0.249 |
| Rsoil | (b) | 0.14, 0.13, 0.13, 0.13 → same | 0.304 → 0.245 | 0.310 → 0.252 |
| Rsoil | (c) | 0.14, 0.13, 0.13, 0.13 → 0.13 in every fold | 0.314 → 0.246 | 0.321 → 0.260 |

Full-data cutoffs now: Reco 0.11 for every form; Rsoil 0.13 for every form.

## C2: Reco plots 01–03 with the Kendall met-station 5 cm series (`metstation/`)

- **Run:** `MF_OUT=review/MoistureFunction_2026-12-15/metstation
  MF_RECO_SWC_CSV=side_projects/swc5_treatments/results/B1_daily_series_2013_2020.csv
  Rscript R/31_moisture_function_diagnostics.R`, at commit `35e97d5`.
- **What changes:** Reco SWC is the daily mean of Russ Scott's met-station 5 cm series
  (interval-end stamps; see `side_projects/swc5_treatments/README.md`) in place of tower SWC5.
  The same 2,898 days are used, and everything else is as above.
- **Not produced:** Rsoil panels and plots 04–05.

**Plot 01: form fits** (`metstation/01_form_fits.csv`; tower values from the main run above,
for comparison)

| Model | Form (c) a, tower → met | Form (b) θ, tower → met | AIC (a) / (b) / (c), met station | Same with tower SWC5 |
|---|---|---|---|---|
| Reco All | 0.390 → 0.358 | 0.259 → 0.227 | −6035 / −6379 / −6305 | −6052 / −6512 / −6539 |
| Reco NonPulse | 0.192 → 0.351 | 0.170 → 0.300 (bound) | −5970 / −6074 / −6080 | −6020 / −6049 / −6053 |
| Reco Pulse | 0.290 → 0.082 | 0.050 (bound) → 0.143 | −1885 / −1885 / −1872 | −1950 / −1968 / −1967 |
| Reco excl. Mar 2017–Mar 2019, All | 0.468 → 0.400 | 0.300 (bound) → 0.300 (bound) | −4541 / −4677 / −4703 | −4500 / −4873 / −4877 |

**Binned multipliers** (`metstation/01_binned_moisture_effect.csv`):
- **Reco All:**
  - They rise from 0.45 (bin at 0.04) to 1.0 at 0.10.
  - Then they rise more slowly, to 1.25 at 0.24–0.28.
  - Form (b) peaks at θ = 0.227, inside the range, and has the lowest AIC (−6379, against −6305
    for form c).
- **Reco NonPulse:** monotonic increase.
- **Reco Pulse:**
  - The multipliers are not monotonic: 1.21 at 0.06, down to 0.96 at 0.14, then up to about
    1.1 at 0.20–0.28. The confidence intervals are wide.
  - The three forms are within 13 AIC units, and form (c) has a = 0.08.
- **Excl. Mar 2017–Mar 2019:** close to the tower result; form (c) has the lowest AIC.

**Plot 02: median residual by SWC bin** (`metstation/02_residual_vs_SWC.csv`). Prediction −
observation in µmol m⁻² s⁻¹.

| Model | Form | Bins | Driest bin | Wettest bin | Bins with CI excluding 0 | Largest abs. median |
|---|---|---|---|---|---|---|
| Reco All | (a) | 13 | +0.197 | −0.121 | 9 | 0.197 |
| Reco All | (b) | 13 | +0.121 | −0.093 | 11 | 0.149 |
| Reco All | (c) | 13 | +0.172 | +0.012 | 7 | 0.172 |
| Reco NonPulse | (c) | 12 | +0.045 | +0.025 | 3 | 0.055 |
| Reco Pulse | (c) | 12 | −0.106 | −0.042 | 6 | 0.195 |

**Plot 03: raw Reco against met-station SWC within soil-temperature bands**
(`metstation/03_raw_flux_binned_medians.csv`, 62 temperature-band × SWC-bin cells). There is no
model in this plot.
