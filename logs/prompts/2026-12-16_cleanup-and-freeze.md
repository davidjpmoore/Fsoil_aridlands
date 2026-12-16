# Prompt: 2026-12-16, cleanup, free-optimum test and analysis freeze (verbatim)

Cleanup and one test on branch bug-fixes (PI request 2026-12-16). Unattended run: do
not ask questions mid-run; where a choice is not settled below, take the most
conservative option, record it in the SESSION_LOG and the report, and continue.

PART 1. Test: Rsoil moisture form with a free optimum (report only; no production
change).
The fixed-optimum term 1 - c4(0.10 - SWC)^2 is nearly flat on the port-paired
chamber data, while the shape-free multipliers peak at about 0.14-0.16 VWC. Refit
the Rsoil models in 14 (Mean, P-NP, threshold with nested CV) with the optimum
estimated: 1 - c4(theta - SWC)^2, theta in [0.05, 0.25], c4 bound from Rule 6 using
the fitted theta. Report, against production: RMSE, R2, MBE, AIC, CV RMSE, nested
CV and selected cutoff, pulse share, theta and c4 with SEs, parameters at a bound,
and the shape-free multiplier figure with both fitted curves. Write it to
review/rsoil_free_optimum_2026-12-16.md. Results only.

PART 2. Cleanup.
2a Fig 5: remove the flat-run open circles and their legend entry; move the panel b
   legend off the data. Regenerate with .meta.json.
2b Diagnostics 30, 31, 33: use the production moisture series (H for Reco, paired
   chamber VWC for Rsoil). Retire 33's V1 and V2 (keep the files; mark them retired
   in its README). Rerun 30, 31 and 33.
2c Mark as retired, without deleting: scripts 12_threshold15_RSOIL.R,
   13_chamber_model.R, 99_chamber_model_investigation.R and
   101_ingest_daily_pulses_min.R (101 bypasses Rules 11-20). Add a one-line header
   to each saying so and pointing to the active script.
2d CLAUDE.md: resolve Open Architectural Question 2 (12_13 and 14 are canonical;
   12, 13, 99, 101 retired); update stale notes (branch status, "two decisions
   pending", the claim that raw data files are not in the repo). Change no
   Scientific Rule.
2e Add data/external/README.md: what the met-station file is, that it came from
   Russ Scott (USDA-ARS SWRC), where it must be placed, and that collaborators get
   it from Dave Moore. Commit the README only, never the data.
2f Confirm run_all.R plus the figure scripts reproduce the current production
   metrics exactly after 2a-2d (no number may change except Part 1, which is
   separate).

PART 3. Freeze.
After all commits are pushed, create and push an annotated tag
analysis-freeze-2026-12-16 on bug-fixes, message "Kendall analysis frozen before
FLUXNET record expansion". Do not merge to master.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end,
committing and pushing each. Update next_steps.md. Save this prompt as
logs/prompts/2026-12-16_cleanup-and-freeze.md. Commit and push per CLAUDE.md.
Never commit raw data.
