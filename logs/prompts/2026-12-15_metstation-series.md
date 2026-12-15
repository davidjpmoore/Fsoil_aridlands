# Prompt: 2026-12-15, met-station series for Part B (3) and Part C2 (verbatim)

Follow-up to logs/prompts/2026-12-15_decisions-implementation.md: finish Part B series
(3) and Part C2 using Russ Scott's met-station file. Exploratory only; no production
change.

0. Russ Scott's file is on branch origin/data-transfer only; do not merge that branch.
   git fetch origin data-transfer
   mkdir -p data/external/met_station
   git show origin/data-transfer:data/external/met_station/metsoilmoistureWkg.xlsx \
     > data/external/met_station/metsoilmoistureWkg.xlsx
   Then add data/external/ to .gitignore on bug-fixes, commit that alone, and confirm
   with git check-ignore that the file is ignored. Never commit it to bug-fixes.
1. Read the file: one sheet, no header; columns are year, day of year (e.g. 32.5 =
   Feb 1 noon), decimal year, 5 cm and 15 cm soil moisture as fractions (convert to
   %), half-hourly 2004-2024. Determine whether the day-of-year stamps mark interval
   start or end (compare with the SWRC KNMet files in
   side_projects/swrc_soil_moisture/data/external/swrc/, which are interval end and
   whole percent) and report how you decided. Report gaps and any sentinel values.
2. Part B series (3): add the met-station 5 cm daily series for 2013-2020 to
   side_projects/swc5_treatments/. Complete B2 (time series and differences against
   series 1 and 2, annual May-June floors and medians, agreement inside and outside
   2017-03-01 to 2018-12-31) and B3 (Reco refits with Part A settings: RMSE, R2, MBE,
   AIC, CV RMSE, nested CV, selected cutoff with fold choices, pulse share, parameters
   at bounds). Fit each series on its own available days and also on the common days
   of all three; report both. Update the README (results only, written so it can be
   shared with Russ).
3. Part C2: rerun Reco plots 01-03 of R/31_moisture_function_diagnostics.R with the
   met-station 5 cm series, writing to review/MoistureFunction_2026-12-15/metstation/.
   Update that folder's README.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end,
committing and pushing each. Update next_steps.md. Save this prompt as
logs/prompts/2026-12-15_metstation-series.md. Commit and push per CLAUDE.md.
Never commit raw data. Stop and flag any scientific judgment call.
