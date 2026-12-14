# Moisture-function diagnostics and data checks (2026-12-14)

Evidence for and against the three moisture terms in
`R = Fref × ((GPP/GPPmax + n)/(1+n)) × f(SWC) × exp(b4·T)`:

- **(a)** `f = 1 − c4(0.10 − SWC)²`, the fixed 0.10 optimum used in production.
- **(b)** `f = 1 − c4(θ − SWC)²` with a free optimum θ ∈ [0.05, 0.30].
- **(c)** `f = (SWC/0.10)^a`, monotonic with no optimum.

This folder presents evidence; it does not choose a form. The choice, and any
change to 07, 07b, 12_13 or 14, is a PI decision. Nothing in production was changed.

Scripts: `R/31_moisture_function_diagnostics.R` (plots 01–05) and
`R/32_data_checks_swc_outliers.R` (06–07), both at commit `5ceb5f7`.
Script 31 reuses the engine of `R/30_explore_moisture_and_threshold.R` unchanged:
the same data, the same bounds (Rule 6 holds at every observed SWC in all forms),
multi-start nlsLM, and a global GPPmax. Reco uses tower SWC5 and ST5 (2013–2020,
2898 days); Rsoil uses chamber SWC and Tsoil (2017–2020, 997 days). "Pulse" and
"NonPulse" are the P-NP switch components (rainfall-event classification). Each
file has a `.meta.json` beside it.

**Read the data checks (06, 07) first. Two of their findings bear directly on the
moisture question.**

---

## 01 Shape-free moisture effect (`01_binned_moisture_effect.png`, `.csv`, `01_form_fits.csv`)

Each model is refitted with the moisture term replaced by one free multiplier per SWC bin.
Bins are 0.02 wide and centred so that 0.10 is a bin centre; bins with fewer than 20 days
are merged. The GPP and temperature terms are kept, and the bin containing 0.10 is fixed
at 1. Points show the multipliers with 95% CIs (from the Jacobian). Lines show forms
a, b and c fitted to the same days, each scaled to 1 at SWC = 0.10.

- **Reco (all days):** the multipliers rise steadily, from 0.66 at SWC ≈ 0.01 to about
  1.4–1.5 at 0.20–0.24. There is no interior maximum; at most a slight flattening above
  about 0.20. Form (a) bends the wrong way (U-shaped around 0.10). Forms (b) and (c) follow
  the bins: (b) puts θ at 0.264, and (c) has a = 0.30. Both sit somewhat below the bins
  at 0.12–0.24.
- **Reco components:** in the P-NP fits, (b) drives θ to its 0.30 upper bound in both
  components. Pulse a = 0.26; NonPulse a = 0.10, close to flat.
- **Reco without Mar 2017–Mar 2019** (the suspected SWC5 offset period, see 06): the rise is
  steeper (a = 0.47) and closer to linear on the multiplier scale, and θ again runs to 0.30.
- **Rsoil (all days):** the bins rise to about 1.1 at 0.16, then fall to 0.85 at 0.18 and
  0.64 at 0.20 (CIs exclude 1). This is a hump with its peak near 0.14–0.16. Form (b) puts
  θ at 0.130, with k at its Rule 6 limit. Form (c) cannot bend down, so a ≈ 0.09.
- **Rsoil Pulse:** the same hump (peak about 0.16, 0.63 at 0.22); (b) gives θ = 0.143, with
  k at its limit.
- **Rsoil NonPulse:** flat within the CIs; all three forms fit equally (AIC within 2).

AIC on the same days (01_form_fits.csv): Reco All a −6045, b −6306, c −6297; Reco Pulse
a −1914, b −1945, c −1947; Rsoil All a −2176, b −2220, c −2139; Rsoil Pulse a −568, b −599,
c −564.

## 02 Residuals against SWC (`02_residual_vs_SWC.png`, `.csv`)

The plot shows the median residual (predicted − observed) per SWC bin, with a bootstrap 95%
CI (1000 resamples), for each form and model. Rsoil is right-skewed, so median residuals sit
slightly above zero overall; look at the trend across bins, not the level.

- **Reco, form (a):** residuals trend clearly downward with SWC in every model. It
  over-predicts dry days (+0.10 to +0.20 µmol m⁻² s⁻¹ below 0.10) and under-predicts wet
  days. Forms (b) and (c) remove most of the trend: the weighted slope falls from −1.63 to
  −0.67 for All, and from −0.95 to about −0.22 for Pulse. A step remains in the NonPulse
  model across 0.10–0.12.
- **Rsoil, form (c):** the residual rises steeply with SWC in the Pulse model (slope +1.71):
  it over-predicts the wettest pulse days. That is the signature of a monotonic term
  applied to a hump.
- **Rsoil, forms (a) and (b):** smaller trends, in opposite directions.

## 03 Raw flux against SWC within soil-temperature bands (`03_raw_flux_vs_SWC_by_Tband.png`, `03_raw_flux_binned_medians.csv`)

No model. Observed daily flux against SWC within soil-temperature bands (15–20, 20–25,
25–30, > 30 °C), with pulse and non-pulse days shown separately. Lines are medians per 0.02
SWC bin (bins with ≥ 5 days); grey bars are interquartile ranges.

- **Reco:** rises with SWC in every band, with no downturn up to about 0.27.
- **Rsoil:** rises with SWC up to about 0.15. At 25–30 °C the pulse-day median falls from
  2.2 (SWC 0.15) to 1.4 (0.19); at 15–20 °C it drifts down above 0.15. At > 30 °C there are
  no chamber days above 0.13.
- **Pulse vs non-pulse at the same SWC and temperature:** pulse days have up to three times higher
  Reco on dry soil (SWC < 0.10 at > 25 °C). This plot does not separate that
  from moisture history; it overlaps Anastasia's matched comparison and is not analysed here.

## 04 Rsoil hump influence (`04_rsoil_hump_influence.png`, `04_rsoil_hump_influence.csv`)

Form (b) is refitted for Rsoil (All model) on four sets of days:
(i) all days; (ii) without SWC > 0.20 (39 days); (iii) without the two outlier days
(07); (iv) without both. To keep the comparison fair, the Rule 6 bound uses the full
observed SWC range in every variant. AIC can only be compared within a variant, so
ΔAIC against (a) on the same days is given as well.

| Variant | N | θ | ΔAIC (b − a) | ΔAIC (b − c) | RMSE (b) | At bound |
|---|---|---|---|---|---|---|
| (i) all days | 997 | 0.130 | −43.7 | −80.6 | 0.327 | k |
| (ii) without SWC > 0.20 | 958 | 0.130 | −41.9 | −61.3 | 0.332 | k |
| (iii) without 2 outlier days | 995 | 0.123 | −33.5 | −106 | 0.252 | k |
| (iv) without both | 956 | 0.123 | −32.1 | −80.5 | 0.255 | k |

The optimum is stable (0.123–0.130). It survives dropping every day wetter than 0.20, so it
is not produced by the wet tail. It also survives dropping the outliers. In every variant
the curvature sits at the Rule 6 limit (k = 1): the fitted hump falls to zero at the wettest
observed day. The data want at least that much decline, so the curvature is constrained
rather than estimated. The two outlier days are not what drives the hump, but they are
large in the fit: removing them cuts the RMSE from 0.327 to 0.252, so these two
single-measurement days carry about 40% of the residual sum of squares.

## 05 Threshold cutoff against form (`05_threshold_by_form.png`, `05_threshold_by_form.csv`, `_folds.csv`)

The plot shows leave-one-year-out CV RMSE of the SWC threshold switch for each fixed cutoff
(0.05–0.30, step 0.01), one line per form. Every fold refits both sides on its training
years. Open circles mark each fold's own cutoff choice (lowest training RMSE); dashed
verticals mark the cutoff selected on all data; dotted horizontals give the nested CV RMSE.

| Flux | Form | Full-data cutoff | Fold choices | Nested CV RMSE | CV RMSE at 0.15 |
|---|---|---|---|---|---|
| Reco | (a) | 0.17 | 0.17 ×6, 0.16 ×2 | 0.326 | 0.330 |
| Reco | (b) | 0.17 | 0.17 ×8 | 0.315 | 0.325 |
| Reco | (c) | 0.17 | 0.17 ×8 | **0.313** | 0.327 |
| Rsoil | (a) | 0.13 | 0.13 ×3, 0.14 ×1 | **0.305** | 0.306 |
| Rsoil | (b) | 0.13 | 0.13 ×3, 0.14 ×1 | **0.305** | 0.311 |
| Rsoil | (c) | 0.13 | 0.13 ×3, 0.14 ×1 | 0.314 | 0.322 |

The selected cutoff does not depend on the form: 0.17 for Reco and 0.13 for Rsoil. Only
the CV level changes with the form. The Reco curve has a clear minimum at 0.16–0.17. The
Rsoil curve is flat between 0.08 and 0.13, then rises steeply above 0.14.

## 06 Flat SWC5 runs: the Fig 5 "stripes" (`06_swc_flat_runs.png`, `06_swc_flat_runs.csv`, `06_swc_flat_run_days.csv`, `06_swc5_*.csv`, `06_swc_monthly_minimum_2016_2019.csv`)

There are 57 runs (401 days) of five or more days in which daily SWC5 changes by less than
0.1 percentage points. The raw half-hourly files carry **no QC or gap-fill flags** for SWC
or TS (the only flag column is `PPFD_IN_F`), so flags could not be checked. Every run except
December 2017 (below) has diurnal variation in the half-hourly values, and none contains a
day with more than 5 mm of rain.

- **Resolution (main cause):** SWC5 is reported in whole percent in 2016–2018 (100% of
  half-hourly values) and mostly so in 2013–2015 (about 88%). It is at 0.1 points in 2019
  and finer in 2020 (`06_swc5_resolution_by_year.csv`). With 1-point steps, a slowly
  drying soil shows as a flat daily mean for days at a time. All 44 runs from 2013–2018
  are quantised in this way.
- **Real dry floors:** 22 runs at SWC5 ≤ 6% in warm, rainless periods, for example the
  32-day June 2019 run at 3.7% and the 2020 runs at 1–3%. The 2019–2020 runs are at fine
  resolution with diurnal variation, and the second profile (`SWC_2_1_A`) moves by less
  than 1 point over the same days, so these look like genuine dry floors.
- **Stable winter or spring values:** 12 runs, quantised, at cool temperatures with no rain.
- **One suspect stuck run:** 9–15 Dec 2017 has 174 consecutive identical half-hourly
  values (3.6 days) and zero diurnal variance on 3 of its 7 days. At 1-point resolution
  this cannot be told apart from a truly constant soil.
- **Suspected SWC5 offset, March 2017 to March 2019 (the most important finding):** 22 runs
  fall in this window. Through it, the tower SWC5 dry-season floor sits at about 9–10%,
  against about 4–6% in 2013–2016, 2019 and 2020 at the same temperatures. The independent
  chamber probes read 4–6% over the same days. Tower minus chamber, by year: +4.8 (2017),
  +5.4 (2018), −1.4 (2019) and −3.3 (2020) points. The monthly minima show the step
  between February 2017 (4.6%) and March 2017 (10.0%), and its end in April 2019.
  SWC15 and SWC30 also bottom out at exactly 7.0% in late 2017 to early 2018. From late
  2018, SWC15 minima are 20–30% and SWC30 is about 20–28% (2020 dry season included),
  which is implausible for this site. This looks like a sensor change or reinstallation
  and needs the site record.
  - **Why it matters:** it shifts the SWC5 values used by the Reco moisture term and by
    the 15% switch (dry days in 2017–2018 read about 9.5%, closer to the threshold, and
    some wetter days cross it). Fig 5 also uses tower SWC5 for the Rsoil panels, which
    cover exactly this period. **Nothing has been changed**; a correction or exclusion is
    a data decision for the PI (Rule 7).

Verdicts and their reasons for every run are in `06_swc_flat_runs.csv`, columns `verdict`
and `reason`. In Fig 5, days in flat runs are drawn as open symbols.

## 07 Rsoil outliers (`07_rsoil_outliers.md`, `.csv`)

Two days have daily mean Rsoil above 5 µmol m⁻² s⁻¹: **18 June 2018 (5.8)** and
**26 June 2018 (5.4)**. Each rests on **a single measurement from one port** (port 2 and port 7,
one record of 24 that day, all other ports missing). Each is 10 and 15 times that port's
median, and about 10 times the median chamber day. Both fall in pulse windows with no rain
that day. They are flagged, not removed, and are marked in Fig 4b.

---

## Summary of the evidence

**Reco (tower):**
- **For (c), monotonic:**
  - The shape-free multipliers rise monotonically.
  - The raw medians rise with SWC in every temperature band.
  - In (b), θ goes to its 0.30 bound in every component.
  - Form (c) matches (b) on AIC with one parameter fewer, and gives the lowest nested CV
    RMSE for the threshold switch.
- **For (b):** essentially equal fits; its θ = 0.264 in the All model allows a little
  flattening at the wet end, which the bins also hint at.
- **Against (a):**
  - It has the wrong curvature, with a clear residual trend against SWC.
  - It has the worst AIC in every model, by 30–260 units.
- **Caveat:** the March 2017 – March 2019 SWC5 offset is in all Reco fits. Excluding it
  makes the monotonic signal stronger, not weaker.

**Rsoil (chamber):**
- **For a hump with its optimum near 0.12–0.15:**
  - It is in the shape-free bins (for the All and Pulse models), and in the raw 25–30 °C
    medians.
  - It survives dropping days with SWC > 0.20 and the two outlier days.
  - Form (b) improves AIC over (a) by 32–44.
- **Against reading too much into it:**
  - The curvature always sits at the Rule 6 limit.
  - The hump rests on about 120 days at SWC 0.17–0.24, and wet chamber days may differ in
    other ways (light, time since rain) that the model does not capture.
  - CV RMSE of (a) and (b) are tied (0.305).
  - Form (c), monotonic, is worse for Rsoil on every measure (AIC, CV RMSE, and the
    Pulse-model residual trend).
- **Data caveat:** the two single-measurement outlier days carry about 40% of the Rsoil
  residual sum of squares. Whatever the moisture form, they matter more to the fit than
  the choice between (a) and (b).
- **Threshold:** the Rsoil cutoff (0.13) and the Reco cutoff (0.17) do not move with the form.
