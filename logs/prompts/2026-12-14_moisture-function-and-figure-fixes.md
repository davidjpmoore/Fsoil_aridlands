Goal: (A) apply the requested figure fixes; (B) produce diagnostic plots showing the
evidence for and against each moisture-function form; (C) check the Fig 5 "stripes" and
the two Rsoil outlier days. Branch bug-fixes. The moisture form and thresholds are PI
decisions still pending: do not change them in production scripts (07, 07b, 12_13, 14).

Inputs: the current pipeline outputs, R/30_explore_moisture_and_threshold.R (reuse its
fitting engine and forms a/b/c), the raw AmeriFlux half-hourly files in data/, and the
chamber summaries in out/derived/.

A. FIGURE FIXES (production figure scripts; keep the current file names unless stated)
1. Fig 5 (111): remove the "Reco" and "Rsoil" labels from the left margin. Put the flux
   name in each panel title (e.g. "Reco, pulse time") or as strip labels on the right.
   The only y-axis label is "Soil temperature (5 cm, °C)". Update the caption: the grey
   band marks soil moisture below 15% (moisture-limiting), and the Rsoil panels use
   tower SWC5. After C1 below, mark the flat-run days with a distinct open symbol.
2. Figs 6 and 7: combine into one two-panel figure (a Reco, b Rsoil), one legend, shared
   y-axis scale, n per group in the caption (Rsoil 997 days). Output:
   Fig6_Residuals_combined.png plus caption. Keep the single-panel files for now.
3. Figs 8a and 8b: combine into one 2 x 2 figure (top row Reco, bottom row Rsoil). One
   legend placed outside the plotting area so it overlaps no data. Convert the
   cumulative residual to g C m-2 (daily mean umol m-2 s-1 x 1.0368 = g C m-2 d-1) and
   relabel the axis. Output: Fig8_ModelPerformance_combined.png plus caption.
4. Fig 9 (116): move the legend from panel c to the top right of panel b. Label 2020 at
   least (all years if legible).
5. Fig 2 (108): move the legend out of panel c so it sits with panels a and b.
6. Fig 4b (110): mark the two outlier Rsoil days found in C2 with a distinct symbol and
   note them in the caption. Do not drop them.
Follow figure_style_defaults.md. Commit the regenerated final/figures files.

B. MOISTURE-FUNCTION DIAGNOSTICS
New script R/31_moisture_function_diagnostics.R. All outputs go to
review/MoistureFunction/ (force-add; each with a .meta.json). Run separately for Reco
(tower SWC5, ST5) and Rsoil (chamber SWC and Tsoil), and for the P-NP switch components
(pulse and non-pulse fits).
1. Shape-free moisture effect: refit each model with the moisture term replaced by one
   multiplier per SWC bin (0.02 wide; merge bins with fewer than 20 days), keeping the
   temperature and GPP terms. Fix the multiplier at 1 in the bin containing 0.10. Plot
   the binned multipliers with 95% CIs, and overlay forms (a) fixed 0.10 optimum,
   (b) free optimum and (c) monotonic (SWC/0.10)^a, each scaled to 1 at 0.10.
   File: 01_binned_moisture_effect.png.
2. Residuals against SWC: for forms a, b and c, median residual by SWC bin with
   bootstrap 95% CI, one panel per form. File: 02_residual_vs_SWC.png.
3. Raw data, no model: observed flux against SWC within soil-temperature bands
   (15-20, 20-25, 25-30, >30 °C), with pulse and non-pulse days distinguished. Use
   loess or binned medians, not model fits. File: 03_raw_flux_vs_SWC_by_Tband.png.
4. Rsoil hump influence: refit form (b) for Rsoil (i) on all days, (ii) without days
   with SWC > 0.20, (iii) without the two outlier days, (iv) without both. Plot the
   fitted moisture curves and report the fitted optimum and AIC for each.
   File: 04_rsoil_hump_influence.png plus a table.
5. Threshold against form: nested leave-one-year-out CV RMSE against cutoff (0.05 to
   0.30, step 0.01), one line per form (a, b, c), for Reco and Rsoil. Mark each form's
   selected cutoff and the per-fold choices.
   File: 05_threshold_by_form.png plus a table.
Write review/MoistureFunction/README.md: one paragraph per plot saying what it shows,
and a short summary of which form the evidence favours for Reco and for Rsoil. Present
the evidence; do not choose.

C. DATA CHECKS (new script R/32_data_checks_swc_outliers.R; outputs to
review/MoistureFunction/)
1. Stripes in Fig 5: find runs of 5 or more consecutive days where daily SWC5 changes by
   less than 0.1 percentage points. For each run report dates, length, mean SWC5 and
   temperature range. Using the half-hourly raw data, report within-run diurnal
   variance, the count of repeated identical values, and any QC or gap-fill flags. Plot
   SWC5 (with SWC15 and SWC30) over time with the flat runs shaded.
   File: 06_swc_flat_runs.png plus a table. State whether each run looks like a real dry
   floor or stable winter value, or like a stuck or filled sensor, and why.
2. Rsoil outliers: identify the days with observed daily Rsoil above 5 umol m-2 s-1.
   Report date, per-port values, SWC, Tsoil, GPP, rain and pulse status, and whether one
   port drives the mean. File: 07_rsoil_outliers.md. Flag; do not remove.

Commits: figure-script fixes, new analysis scripts, regenerated figures, and
documentation each in separate commits, per CLAUDE.md.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end,
committing and pushing each. Update next_steps.md. Save this prompt as
logs/prompts/2026-12-14_moisture-function-and-figure-fixes.md. Commit and push per
CLAUDE.md.
