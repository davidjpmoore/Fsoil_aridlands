Goal: test whether the main results hold when the suspect data are removed. This is a
sensitivity analysis only. Do not correct or adjust any data values, and do not change
raw data, production scripts (07, 07b, 12_13, 14), figure scripts, or final/figures.
Excluding days departs from the fixed analysis period (Rule 7); that is acceptable here
only because this is exploratory, and the README should say so.

Inputs: the current derived files, the fitting engine in R/30 and R/31 (reuse it
unchanged), and the findings in review/MoistureFunction/ (06 and 07).

Write new script R/33_sensitivity_data_mask.R. Outputs go to review/Sensitivity_DataMask/
(force-add, each with a .meta.json).

VARIANTS
- V0 baseline: current data. Must reproduce the existing metrics; stop and log if not.
- V1 Rsoil minimum-data rule: drop chamber days with fewer than 3 ports reporting. First
  tabulate ports per day, and report how many days >= 2, >= 3 and >= 4 ports would drop.
- V2 SWC5 masked: drop the suspected tower SWC5 offset period from every fit that uses
  tower SWC5 (Reco moisture terms and the Reco SWC threshold). Take the start and end
  dates from review/MoistureFunction/06_swc_monthly_minimum_2016_2019.csv and report
  them. Rainfall-event pulse classification is unchanged.
- V3 combined: V1 + V2. This is the main test.

FOR EACH VARIANT, compare with V0:
1. Reco and Rsoil: CV RMSE (leave-one-year-out), AIC, R2 (r2_nse) and MBE for the Mean,
   P-NP switch and SWC threshold switch. Report the threshold at its fixed cutoff
   (0.15 Reco, 0.13 Rsoil) and with the nested-CV-selected cutoff, with fold choices.
2. Moisture forms (a) fixed 0.10, (b) free optimum, (c) monotonic: AIC and CV RMSE per
   model, the fitted optimum for (b), and any parameters at a bound.
3. Reco pulse share: observed and predicted by each model.
4. Pulse share within season (V2 and V3 only, since they drop days).
Write one comparison table, sensitivity_summary.csv, plus sensitivity_summary.md.

FIGURES (in review/Sensitivity_DataMask/ only):
- 01_binned_moisture_effect_V3.png: the shape-free moisture plot, as in
  MoistureFunction/01, for V3.
- 02_Fig9_pulse_share_V3.png: the Fig 9 layout for V3.
- 03_Fig6_residuals_V3.png: the combined Fig 6 layout for V3.

README.md: one paragraph per variant on what changed relative to V0, then a short list
of which conclusions hold across all variants and which change:
- model rankings for Reco and for Rsoil;
- the Reco-versus-Rsoil contrast;
- the pulse share;
- the moisture form;
- the threshold.
Present the evidence; do not choose.

Commits: the new script, then the outputs and README (docs), separately.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end,
committing and pushing each. Update next_steps.md. Save this prompt as
logs/prompts/2026-12-14_sensitivity-data-mask.md. Commit and push per CLAUDE.md.
