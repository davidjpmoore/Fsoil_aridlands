# Prompt: 2026-12-15, implementation of PI decisions (verbatim)

Implement PI decisions of 15 Dec 2026 (Dave Moore) on branch bug-fixes. Three parts;
do A first. Stop and flag any scientific judgment call not settled below.

PART A. Production changes, then one full rerun.
A1. n bound: remove the upper bound of 1 on n wherever set (07, 07b, 30, helpers).
    Keep the lower bound. Report every n cap found, including any in 12_13/14.
A2. Reco moisture term: replace 1 − c4(0.10 − SWC)² with (SWC/0.10)^a in all 07 and
    07b fits, using the form-(c) parameterisation and bounds already in
    R/30_explore_moisture_and_threshold.R (state them in the report). Rsoil (12_13,
    14) keeps 1 − c4(0.10 − SWC)² and the Rule 6 c4 bound.
A3. Rsoil outliers: in 08_read_chamber.R require at least 2 ports per chamber day.
    Confirm this drops exactly 2018-06-18 and 2018-06-26; if it drops any other day,
    stop and flag.
A4. SWC15 and SWC30 (tower SWC_1_2_1, SWC_1_3_1 or as named in 01_read_eddy.R):
    (i) set to missing for TIMESTAMP_END 2018-08-07 00:00 to 2018-12-31 23:30 (SWRC
        withholds RG82 15/30 cm for these months);
    (ii) in 2019, subtract 2.00 (15 cm) and 6.00 (30 cm) only where the side-project
        comparison shows an exact constant offset against RG82; find the exact start
        and end of each offset and report them;
    (iii) do not correct 2020 or the 2016 30 cm series; flag them in a new column.
    Report every script, figure or table that uses SWC15 or SWC30.
A5. Reco SWC threshold: replace the fixed 15% with a data-selected cutoff using the
    same procedure as Rsoil in script 14 (grid 0.05 to 0.30, step 0.01, lowest
    training RMSE, re-selected inside each leave-one-year-out fold). Production fits
    and figures use the full-data selection; report nested CV RMSE as the headline
    CV for the threshold model. Select after A1 to A4 are in place.
A6. CLAUDE.md: update the model description, Rule 2 (Reco threshold now
    data-selected, procedure as A5), Rule 6 (c4 bound applies to form (a) only; no
    upper bound on n), and add rules for A3 and A4. Cite Zhang et al. 2018 AFM
    259:184-195 Eqs. 6-8 for the model form and note that Roby et al. 2019 Eqs. 2
    and 4 are misprinted (square belongs on the deviation). Record each as a PI
    decision dated 2026-12-15. Change no other rule.
A7. Rerun run_all.R, scripts 106-108 and 110-120, 19 and 30.
A8. Write review/decisions_2026-12-15.md: before (current HEAD) and after tables for
    every Reco and Rsoil model (RMSE, R2, MBE, AIC, CV RMSE, nested CV where used);
    pulse share of annual Reco and Rsoil (observed and each model); the selected Reco
    and Rsoil cutoffs with fold choices; fitted parameters with SEs, any at a bound
    marked; figures changed. State results only.

PART B. Exploratory: SWC5 treatments compared, for Russ Scott. No production change.
Folder: side_projects/swc5_treatments/. Russ's met-station file is at
data/external/met_station/metsoilmoistureWkg.xlsx (gitignored; do not commit).
Columns: year, day of year (e.g. 32.5 = Feb 1 noon), decimal year, 5 cm and 15 cm
soil moisture as fractions; half-hourly 2004-2024. Confirm whether the day-of-year
stamps mark interval start or end, as for the SWRC files.
B1. Build three daily SWC5 series for 2013-2020: (1) production (-8 correction);
    (2) rescaled: tower series as delivered, with the suspect period
    (2017-03-01 to 2018-12-31) mapped linearly so its 5th and 95th percentiles match
    those of the rest of 2013-2020; (3) met-station 5 cm.
B2. Compare: daily time series and differences; annual dry-season floors and medians;
    agreement of (1) and (2) with (3) inside and outside the suspect period.
B3. Rerun the Reco models (Part A settings) with each series: RMSE, AIC, CV RMSE,
    nested CV, selected cutoff with fold choices, pulse share, parameters at bounds.
B4. README.md: results only, written so it can be shared with Russ; no
    recommendation.

PART C. Exploratory: moisture-form diagnostics rerun. No production change.
C1. Rerun R/31_moisture_function_diagnostics.R (plots 01-05) on the Part A data
    (corrected SWC5, n uncapped, outliers dropped). Outputs to
    review/MoistureFunction_2026-12-15/ (do not overwrite review/MoistureFunction/).
C2. Repeat plots 01-03 for Reco with the met-station 5 cm series (B1 series 3).
C3. README.md: what changed from the 14 Dec diagnostics; results only.

Commit code, CLAUDE.md, outputs (with .meta.json) and reports in separate logical
commits, by part.
Write SESSION_LOG entries at the start, if anything goes wrong, and at the end,
committing and pushing each. Update next_steps.md. Save this prompt as
logs/prompts/2026-12-15_decisions-implementation.md. Commit and push per CLAUDE.md.
Never commit raw data. Stop and flag any scientific judgment call.
