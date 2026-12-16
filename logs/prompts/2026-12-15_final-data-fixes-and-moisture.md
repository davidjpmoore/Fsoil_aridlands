Production run on branch bug-fixes implementing PI decisions of 15 Dec 2026 (Dave
Moore). One run: fixes first, then the two soil-moisture decisions, then one rerun
and one evidence table. Stop and flag any scientific judgment call not settled below.

PART 1. Data fixes.
F1 Chamber dates (08_read_chamber.R): replace round(DOY) with the calendar date of
   each record's time (DOY 1.0 = 1 Jan 00:00, so date = 1 Jan + floor(DOY) - 1).
   Check the timing by comparing hourly chamber Tsoil with tower ST5 (lag of best
   correlation) and report it. If the best-correlation lag is not within one hour
   of zero, stop and flag before changing dates.
F2 Chamber Tsoil: set to missing any port reading more than 10 C from the median of
   the other ports in the same record, or above 60 C. Report counts by port and the
   tower ST5 half-hourly maximum for comparison.
F3 Tower daily means (01_read_eddy.R): require at least 24 of 48 half-hours for
   SWC5 and ST5 daily means; otherwise missing. Report days lost by year.
F4 Remove SWC30 from all derived data products.
F5 Drop chamber port 4 entirely (Rsoil, VWC, Tsoil): its soil sensors are missing on
   about 40% of its flux records and its Tsoil tracks other ports better than its own.
Rule 13 (at least 2 ports per day) still applies.

PART 2. Soil-moisture decisions.
D1 Reco uses the two-probe index H, as built in side_projects/harmonised_swc/:
   W = (SWC - p01)/(p99 - p01) per sensor over 2013-2020; RG82 (tower SWC5 with the
   Rule 11 correction) scaled separately before and from 2017-02-28; MET is Russ
   Scott's met-station 5 cm series (data/external/met_station/, ignored; never
   commit it); H = mean of available W. Moisture term (max(H, 0.01)/H_ref)^a,
   H_ref = median H. Threshold switch: grid on H 0.05-0.95, step 0.01, at least 20
   days per side, nested leave-one-year-out CV. Compute percentiles after F3.
D2 Rsoil uses chamber moisture paired by port (P1): in each record keep port i only
   when Rsoil_i, VWC_i and Tsoil_i are all present (ports 1-3, 5-7); average over
   those ports, then daily means. Form 1 - c4(0.10 - SWC)^2, Rule 6 c4 bound
   recomputed, n uncapped, cutoff grid 0.05-0.30 with nested CV.
Update CLAUDE.md: rules for F1-F5, D1 (Rule 11 stays; H builds on it), D2, Rule 2
(Reco cutoff now on H). Record each as a PI decision dated 2026-12-15.

PART 3. Rerun and evidence.
3a Rerun run_all.R, scripts 106-108 and 110-120, 19, 30, and the diagnostics
   31, 32, 33 on the final data. Figure axes and captions state the moisture units
   (H for Reco, VWC for Rsoil).
3b Write review/evidence_2026-12-15.md: one table, all on the fixed data, for
   Reco under production SWC5, rescaled, met station, H (production), R and M, and
   for Rsoil under pooled P0 (ports 1-3, 5-7), paired P1 (production) and P2. For
   each: RMSE, R2, MBE, AIC, CV RMSE, nested CV, selected cutoff with fold choices,
   observed and predicted pulse share per model, parameters at a bound. Add one
   figure of the shape-free moisture multipliers for each series. Before/after
   table against the current HEAD for the production models. Also report the
   production metrics after each step in turn (F1, F2, F3, F5, D1, D2), so the
   effect of each change can be seen. Results only; no recommendation.

Commit fixes, decisions, outputs (with .meta.json) and the report in separate
logical commits. Do not merge to master.
Write SESSION_LOG entries at the start, if anything goes wrong, and at the end,
committing and pushing each. Update next_steps.md. Save this prompt as
logs/prompts/2026-12-15_final-data-fixes-and-moisture.md. Commit and push per
CLAUDE.md. Never commit raw data. Stop and flag any scientific judgment call.
