# Moisture-form diagnostics on the production moisture series (2026-12-16)

Diagnostics only; no production script or output changed. This folder answers the open item
"Diagnostics 30, 31, 33 fit Reco on tower SWC5, not H". The PI request of 2026-12-16 (Part 2b)
was to redo them on the production series.

- **Reco:** the two-probe index H (Rule 19), tower ST5, n = 2893 days.
- **Rsoil:** port-paired chamber VWC (Rule 20), chamber Tsoil, n = 992 days.

Scripts and outputs:
- `R/30_explore_moisture_and_threshold.R` at `eb217d0` → `out/model_eval/phase3/`
- `R/31_moisture_function_diagnostics.R` at `d90472f` → this folder
- `R/33_sensitivity_data_mask.R` at `eb217d0` → `review/Sensitivity_DataMask/`, V0 only

Every file has a `.meta.json`. The previous run, on tower SWC5, is in
`review/MoistureFunction_final_2026-12-15/`.

## Forms and settings (choices made for this unattended run)

| | Reco (H) | Rsoil (chamber VWC) |
|---|---|---|
| Reference point x_ref | H_ref = 0.314 (median H; the production reference) | 0.10 |
| (a) fixed optimum | 1 − c4 (H_ref − H)² | 1 − c4 (0.10 − VWC)² (production) |
| (b) free optimum | θ ∈ [0.05, 0.95] | θ ∈ [0.05, 0.30] |
| (c) monotonic | (max(H, 0.01)/H_ref)^a (production) | (VWC/0.10)^a |
| Cutoff grid (threshold switch) | 0.05–0.95 (Rule 2) | 0.05–0.30 |
| Bin width (plots 01–03) | 0.05 (PI decision 2026-12-15 for relative-wetness scales) | 0.02 |

- No PI decision fixes an optimum for form (a) on H. I used H_ref. The H equivalent of
  0.10 VWC (mean over the two probes of (10 − p01)/(p99 − p01)) is about 0.33, close to H_ref.
- The c4 lower bound of −35 is kept as on the VWC scale and is not rescaled to the wider H range.
- The Rule 6 bound D(θ) uses the observed range of each series.
- Form keys in the tables: `a_fixed_opt`, `b_free_opt`, `c_monotonic`.
- The old `MF_RECO_SWC_CSV` option of 31 (Reco on the met-station series alone) is retired.

**Checks:** form (c) on H reproduces 07/07b, and form (a) on chamber VWC reproduces 14
(`review/Sensitivity_DataMask/00_V0_reproduction_check.csv`; 53 of 53 checks pass). Form (b) for
Rsoil gives the same results as `R/36` (`review/rsoil_free_optimum_2026-12-16.md`), which uses a
different parametrisation: Mean RMSE 0.221, P-NP 0.198, threshold 0.177, nested CV 0.186.

## Results

CV is leave-one-year-out with every fit refitted. The threshold CV is nested: the cutoff is
re-selected in each fold. Source: `out/model_eval/phase3/phase3_metrics.csv`.

| Flux | Model | (a) fixed optimum | (b) free optimum | (c) monotonic |
|---|---|---|---|---|
| Reco | Mean: CV RMSE (ΔAIC vs a) | 0.361 (0) | 0.319 (−636) | **0.314** (−663) |
| Reco | P-NP: CV RMSE | 0.315 | 0.312 (Pulse θ at 0.05) | **0.308** |
| Reco | Threshold, nested: CV RMSE (cutoff) | 0.315 (0.45; below c4 at bound) | 0.315 (0.68; bounds) | 0.318 (0.47) |
| Rsoil | Mean: CV RMSE (ΔAIC vs a) | **0.218** (0) | 0.227 (−84) | 0.226 (−31) |
| Rsoil | P-NP: CV RMSE | 0.217 | **0.203** (Pulse c4 at bound) | 0.212 (NonPulse a = 0) |
| Rsoil | Threshold, nested: CV RMSE (cutoff) | 0.191 (0.11) | 0.186 (0.10; bounds) | 0.186 (0.11; below a = 0) |

- **01 shape-free multipliers:**
  - Reco, all days: the multiplier rises with H from 0.36 near H = 0 to 1.45 at H ≈ 0.86, then
    stays at 1.3.
  - Reco, non-pulse days: it rises from 0.66 to 1.44 at H ≈ 0.61, then stays at about 1.3.
  - Reco, pulse days: the rise is weaker, from 0.9 at H ≈ 0.12 to 1.32 at H ≈ 0.86.
  - Form (c) follows the bins closely; form (a), with its optimum fixed at H_ref, cannot.
  - Rsoil, all days and pulse days: the multiplier peaks at 0.14–0.16 VWC (1.13 and 1.23).
  - Rsoil, non-pulse days: the multiplier is 0.96–1.04 from 0.06 to 0.16 VWC, and 1.23–1.24 in
    the driest (0.044) and wettest (0.19) bins.
- **04 Rsoil hump:**
  - The free optimum is θ = 0.144 on all days and 0.149 without the days above 0.20 VWC.
  - Variants (iii) and (iv) equal (i) and (ii): the two former outlier days (2018-06-18,
    2018-06-26) are not in the production data (F1 dates; Rule 13).
- **05 cutoff profile:**
  - Reco, form (c): the full-data cutoff is 0.47, as in production; the fold choices span
    0.43–0.68. The best fixed cutoff by CV is 0.82 (CV 0.304), against 0.307 at 0.47.
  - Rsoil, form (a): the full-data cutoff is 0.11; fold choices span 0.11–0.14.
- **Bins:** values are aggregated per bin only. No daily met-station value is written here.
