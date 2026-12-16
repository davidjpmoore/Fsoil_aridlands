> **2026-12-16: V1, V2 and V3 RETIRED (PI request).** `R/33_sensitivity_data_mask.R` now runs only
> V0, the baseline, on the production moisture series (Reco on H, Rule 19; Rsoil on port-paired
> chamber VWC, Rule 20). It checks V0 against R/30 (Phase 3), the production metrics of 07, 07b
> and 14, and R/19. V1 counted ports with any Rsoil rather than paired ports, and Rule 13 now
> handles the minimum-port question. V2 masked a tower SWC5 offset that Rule 11 now corrects,
> and Reco no longer uses SWC5 alone.
>
> **Current files (V0, 2026-12-16):** `00_V0_reproduction_check.csv`, `sensitivity_summary.csv`,
> `sensitivity_summary.md`, `sensitivity_params.csv`, `sensitivity_cv_folds.csv`,
> `pulse_share_within_season.csv`, `pulse_share_timing.csv`. See "V0 on the production
> moisture series" at the end of this file.
>
> **Retired files, kept unchanged from the 2026-12-15 run (script at `4732aa8`):**
> `00_offset_months.csv`, `00_ports_per_day.csv`, `00_ports_rule_drops.csv`,
> `01_binned_moisture_effect_V3.csv/.png`, `02_Fig9_pulse_share_V3.png` and
> `03_Fig6_residuals_V3.png/_summary.csv`. They and the text below describe the retired
> V1/V2/V3 analysis on tower SWC5. Do not use them.

> **2026-12-15 (final data):** the tables and figures in this folder were rerun on the final data
> (F1–F5, D2) by `R/33_sensitivity_data_mask.R` at `4732aa8`; the text below describes the earlier
> run. After Rule 11 the V2 rule flags only 2017-02 and 2019-03, so V2 drops 2017-02-01 to
> 2019-03-31. Reco here is fitted on tower SWC5, not H. Summary: `review/evidence_2026-12-15.md` §5.

# Sensitivity of the main results to suspect data (2026-12-14)

> **Superseded for the SWC5 question** by the PI-approved correction (Rule 11): see `review/swc5_correction_2026-12-15.md`.

**This is an exploratory sensitivity analysis.** Dropping days departs from the fixed analysis
period (Scientific Rule 7). That is acceptable here only because nothing in the production
analysis changes. No data value was corrected or adjusted. No raw data, production script
(07, 07b, 12_13, 14), figure script or `final/figures` file was touched.

Script: `R/33_sensitivity_data_mask.R` (commit `44c1481`). It reuses the fitting engine of
`R/30` and the binned-multiplier, curve and label functions of `R/31` and `R/116`, all
unchanged. Full tables: `sensitivity_summary.csv`, `sensitivity_summary.md`,
`sensitivity_params.csv`, `sensitivity_cv_folds.csv`, `pulse_share_within_season.csv`,
`pulse_share_timing.csv`. Each file has a `.meta.json` beside it.

Reco fits use only tower data, so they change only under V2. Rsoil fits use only chamber data,
so they change only under V1. V1 therefore leaves Reco at V0, V2 leaves Rsoil at V0, and V3
combines both changes. AIC compares models within a variant only, because N differs between
variants. All CV values are leave-one-year-out, with every fit (and any cutoff) redone on the
training years.

## V0: baseline

V0 reproduces the existing results in 51 of 51 checks (`00_V0_reproduction_check.csv`). The
references are the Phase 3 metrics (all forms and models, including nested-CV threshold
RMSE), the production metric files of 07, 07b and 14, and the Phase 2 within-season shares.
With form (a), the production form:
- **Reco CV RMSE:** P-NP 0.319, 15% switch 0.330, nested-cutoff switch 0.326 (cutoff 0.17),
  Mean 0.362.
- **Rsoil CV RMSE:** SWC switch 0.300 at 0.13 (nested 0.305), P-NP 0.320, Mean 0.328.

## V1: Rsoil minimum-data rule (≥ 3 ports per day)

Ports reporting per chamber day (of 997): 1 port on 2 days; 3 on 32; 4 on 148; 5 on 45; 6 on
138; 7 on 632. No day has exactly 2 ports. Minimums of 2 or 3 ports therefore drop the same 2
days, which are exactly the two single-measurement outliers (2018-06-18 and 2018-06-26). A
minimum of 4 would drop 34 days (`00_ports_rule_drops.csv`).

V1 changes Rsoil only, and strongly:
- **CV RMSE falls 0.05–0.06 for every model:** SWC switch 0.300 → 0.241 at 0.13 (nested 0.305
  → 0.247), P-NP 0.320 → 0.270, Mean 0.328 → 0.271. R² rises: SWC switch 0.766 → 0.851,
  P-NP 0.726 → 0.815, Mean 0.692 → 0.793.
- **The ranking is unchanged**, but P-NP's lead over Mean almost disappears (0.270 vs 0.271,
  against 0.320 vs 0.328 in V0).
- **The cutoff is unchanged:** 0.13, with the same fold choices.
- **Moisture form:** the hump is unchanged (θ 0.123 in the Mean model, 0.141 in the P-NP
  Pulse model; curvature still at the Rule 6 limit). The monotonic form gets worse for the
  Mean model: a goes to 0, i.e. no moisture effect, at ΔAIC +72 against (a).

## V2: tower SWC5 offset period masked

The period comes from `MoistureFunction/06_swc_monthly_minimum_2016_2019.csv`. A month is
flagged when the tower SWC5 monthly minimum exceeds the chamber minimum by more than 2 points.
22 months are flagged, March 2017 to March 2019 (all but December 2017 and January–February
2019), so the masked span is **2017-03-01 to 2019-03-31**. The end date depends on the rule:
with a 3.5-point rule it would end in December 2018 (`00_offset_months.csv`).

All Reco fits lose these days (2137 of 2898 days remain; 2017 keeps 59 days, 2018 none,
2019 keeps 260). The rainfall-event pulse labels are unchanged.
- **CV RMSE falls for every Reco model:** P-NP 0.319 → 0.292, 15% switch 0.330 → 0.294,
  Mean 0.362 → 0.327. P-NP stays the best model, but its lead over the 15% switch shrinks from
  0.011 to 0.002 in CV RMSE. The AIC gap remains large (−5229 vs −5102). R² is unchanged for
  P-NP (0.821) and rises slightly for the switch (0.807 → 0.810).
- **The CV-selected Reco cutoff becomes unstable.** The full-data choice falls from 0.17 to
  0.16, and the fold choices scatter from 0.09 to 0.16 (2013 0.15, 2014 0.16, 2015 0.15,
  2016 0.09, 2017 0.14, 2019 0.12, 2020 0.16), against a steady 0.16–0.17 in V0. The nested
  CV RMSE (0.305) is now worse than the fixed 0.15 switch (0.294). The V0 preference for 0.17
  therefore depended on the offset period.
- **Moisture form:** the monotonic signal is stronger. Against (a), (c) gains ΔAIC −377 in
  the Mean model (V0: −253) and gives the best CV RMSE for Mean (0.312) and P-NP (0.281).
  Free-optimum fits sit on bounds (θ at 0.30, or at 0.05 with a minimum rather than a
  maximum), which again describes a rising curve.
- **Reco pulse share:** observed 63.5% → 62.2%. P-NP predicts 62.5% (V0 63.8%), the switch
  58.0%, Mean 54.7%.
- **Within-season share ratios:** winter 1.20 → 1.17, spring 1.40 → 1.23, summer 1.18 → 1.17,
  annual 1.64 → 1.63; the summer rate ratio stays at 2.3.
- **Timing decomposition (mean over years):**

  | | Pulse share of days | Pulse share of Reco | From timing alone |
  |---|---|---|---|
  | V0 | 38.8% | 62.9% | 54.7% |
  | V2 | 37.8% | 58.4% | 52.0% |

  Timing still explains about two-thirds of the excess (14 of 21 points in V2). Caveat: 2017
  keeps only January–February (winter), which pulls its annual values down, and 2018 is absent.

## V3: V1 + V2 (main test)

Reco is as in V2 and Rsoil as in V1.
- **CV RMSE, form (a):**
  - Reco: P-NP 0.292, 15% switch 0.294, nested switch 0.305, Mean 0.327.
  - Rsoil: SWC switch 0.241 at 0.13 (nested 0.247), P-NP 0.270, Mean 0.271.
- **Figures:**
  - `01_binned_moisture_effect_V3.png`: the shape-free multipliers. Reco rises monotonically
    in all, non-pulse and pulse days (a = 0.47, 0.18, 0.40). Rsoil keeps its hump: All
    θ = 0.123, Pulse θ = 0.141, NonPulse flat.
  - `02_Fig9_pulse_share_V3.png`: the Fig 9 layout with 2017 and 2018 omitted (fewer than 180
    days left). P-NP points sit on or near the observed points; Mean and the 15% switch sit
    below them.
  - `03_Fig6_residuals_V3.png`: the combined Fig 6 layout. The residual pattern matches V0.
    For Reco, Mean over-predicts non-pulse days and under-predicts pulse days, and P-NP has
    the smallest median bias. For Rsoil, all three models are close.

## What holds across all variants, and what changes

**Holds in every variant:**
- **Reco model ranking:** P-NP has the lowest CV RMSE and the lowest AIC; Mean is worst.
- **Rsoil model ranking:** the SWC switch has the lowest CV RMSE and AIC; then P-NP, then Mean.
- **The Reco-versus-Rsoil contrast:** rainfall-event switching is best for Reco, and
  soil-moisture switching is best for Rsoil.
- **Pulse share:** pulse days carry about 62–64% of Reco on about 38–39% of days. Only P-NP
  reproduces the observed share; Mean underestimates it by about 8 points, and the 15% switch
  by about 4.
- **Within-season disproportion:** every season has a share ratio above 1, and season timing
  explains about two-thirds of the annual excess.
- **Moisture form for Reco:** monotonic. Form (a) is worst every time. In the Mean and P-NP
  models, (b) never finds an interior optimum: θ is 0.264 (V0 Mean) or on a bound (0.30, or
  0.05 with a minimum).
- **Moisture form for Rsoil:** a hump near 0.12–0.14, with its curvature at the Rule 6 limit.
  The monotonic form is worst on AIC.
- **Rsoil threshold:** 0.13, chosen identically in every fold.

**Changes:**
- **Size of the Reco P-NP advantage:** large in V0 and V1 (CV 0.319 vs 0.330); almost gone
  by CV in V2 and V3 (0.292 vs 0.294), though still clear by AIC.
- **Reco threshold:** 0.17 with stable folds in V0 and V1. Without the offset period the
  selection is unstable (0.09–0.16), and the fixed 0.15 cross-validates better than the
  selected cutoff.
- **Rsoil error levels:** 16–20% lower once the two single-port days are dropped. P-NP's
  small advantage over Mean disappears (0.270 vs 0.271).
- **Spring share ratio:** 1.40 → 1.23. Spring loses 2017–2018 data, and spring pulse days are
  few.
- **Rsoil moisture form, by CV:** in V1 the three forms tie for the SWC switch (0.246–0.247),
  and (a) beats (b) for Mean. The free optimum still wins on AIC for Mean and P-NP.

---

## V0 on the production moisture series (2026-12-16)

`R/33_sensitivity_data_mask.R` at `eb217d0`. Reco on H (Rule 19), Rsoil on port-paired chamber
VWC (Rule 20). Full tables: `sensitivity_summary.md` and `sensitivity_summary.csv`.

**Reproduction: 53 of 53 checks pass** (`00_V0_reproduction_check.csv`):
- R/30 Phase 3: RMSE, AIC and CV of Mean and P-NP for every form and flux; nested threshold CV.
- 07 and 07b, form (c) on H: Mean RMSE and CV, P-NP RMSE and CV, threshold RMSE at 0.47, nested
  CV and cutoff.
- 14, form (a): Mean, P-NP and threshold RMSE, and nested CV.
- R/19: within-season pulse shares.

Production forms, CV RMSE:

| Flux | Mean | P-NP switch | Threshold switch, nested CV (cutoff) |
|---|---|---|---|
| Reco (form c on H) | 0.314 | 0.308 | 0.318 (0.47) |
| Rsoil (form a on chamber VWC) | 0.218 | 0.217 | 0.191 (0.11) |

The moisture-form comparison on these series is in `review/MoistureFunction_production_2026-12-16/README.md`.
