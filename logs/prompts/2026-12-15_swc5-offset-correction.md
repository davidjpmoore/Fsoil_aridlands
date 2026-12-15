# Prompt: 2026-12-15, SWC5 offset correction and full rerun (verbatim)

Production change approved by Dave Moore (PI), 15 Dec 2026: correct the tower SWC5
offset and rerun the main analysis on branch bug-fixes.

Background: side_projects/swrc_soil_moisture/README.md shows that tower SWC_1_1_1
equals the USDA-ARS SWRC rain gauge 82 5 cm record plus exactly 8.00 percentage
points from 2017-03-01 00:00 to 2018-12-31, and is identical outside that window.

1. Record the decision in CLAUDE.md under the data rules (Rule 7 or a new numbered
   data-correction rule): "SWC_1_1_1 (SWC5): subtract 8.00 percentage points from
   2017-03-01 00:00 to 2018-12-31 23:30 inclusive. Source: SWRC rain gauge 82
   comparison, side_projects/swrc_soil_moisture/. PI decision 2026-12-15." Change no
   other Scientific Rule.
2. Apply the correction once, where the eddy data are read (R/01_read_eddy.R), to the
   half-hourly SWC_1_1_1 before any daily aggregation, so every downstream use
   (07, 07b, 12_13, 14, figures, Fig 5 Rsoil panels) gets the corrected series. Add a
   column or attribute marking corrected records. Do not correct SWC15 or SWC30.
3. Check the boundaries before rerunning: confirm the timestamp convention
   (TIMESTAMP_START vs END) and that, using the local SWRC files in
   side_projects/swrc_soil_moisture/data/external/swrc/, corrected tower SWC5 equals
   RG82 5 cm at every matched half-hour 2016 to 2019. Report the count of mismatches;
   stop and flag if any fall at the window edges.
4. Leave the 2017-02-28 daily value (4.56, 39 of 48 half-hours missing) as is, and
   list it in the report.
5. Rerun the full pipeline (run_all.R) with all other settings unchanged: same
   moisture forms, Reco threshold 15%, Rsoil threshold selection, pulse definitions,
   CV scheme. Regenerate Tables 1 and 2 inputs and Figs 1 to 10.
6. Write review/swc5_correction_2026-12-15.md with:
   - a before/after table for every model (RMSE, R2, MBE, AIC, CV RMSE, nested CV
     where used) for Reco and Rsoil, and pulse share of annual Reco (observed and
     each model);
   - fitted parameters before and after, with any at a bound marked;
   - the Rsoil SWC threshold selected before and after, with fold choices;
   - number of Reco days moving across the 15% threshold because of the correction;
   - the boundary check from item 3.
   State results only; do not recommend further changes.
7. Mark review/Sensitivity_DataMask/ as superseded for the SWC5 question in its
   README (one line pointing to this report). Do not delete it.

Commit code, CLAUDE.md, regenerated figures and tables (with .meta.json) and the
report in separate logical commits.
Write SESSION_LOG entries at the start, if anything goes wrong, and at the end,
committing and pushing each. Update next_steps.md. Save this prompt as
logs/prompts/2026-12-15_swc5-offset-correction.md. Commit and push per CLAUDE.md.
Never commit raw data. Stop and flag any scientific judgment call.
