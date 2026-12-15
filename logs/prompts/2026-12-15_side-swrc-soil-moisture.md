# Prompt: 2026-12-15, side project: SWRC soil moisture check of the SWC5 offset

Saved verbatim. Preceded by a Step 0 prompt (FLUXNET annual repo check, read-only), also
reproduced below.

## Step 0 prompt

Step 0 (before any download): the Mac mini has a separate repository for the FLUXNET
annual analysis that may contain US-Wkg tower data. Locate any US-Wkg files there and
read them only: do not modify that repository, and do not copy its data into this
one. Report each file's product, version and date range, and which soil-moisture
variables and profiles it contains (SWC_1_*, SWC_2_*, SWC_3_*, SWC_F_MDS_*).
Then, for 2016 to 2019:
(a) compare its SWC_1_1_1 (or nearest equivalent) with the series used in this
    project: identical, corrected, gap-filled or flagged in the suspect period?
(b) if another tower profile covers 2017 to 2018, run the step check (item 4) and the
    plots (item 5) against it.
If step 0 settles the question (the step is corrected or flagged in the newer product,
or an independent tower profile clearly shows or rules out the step), write the README
from it and skip the SWRC download. Otherwise continue with the SWRC comparison.

## Main prompt

Side project: independent check of the suspected SWC5 offset (Mar 2017 to Mar 2019).
Work only in side_projects/swrc_soil_moisture/. Do not change any production script,
output, table or figure, and do not change the Scientific Rules.

Step 0 is done (see your report): the FLUXNET v1.3 SWC_F_MDS_1/2/3 are the same series
as ours, not corrected or flagged; the second tower profile (SWC_2_*) starts
2018-12-31, reads 4-7 points below SWC_1_1_1 in Jan-Mar 2019, depths undocumented.
Record these findings in the README as section 1.

1. Data: download the USDA-ARS Southwest Watershed Research Center (SWRC) soil
   moisture records for the Kendall site in Walnut Gulch (Data Access Project,
   tucson.ars.ag.gov/dap/ or the SWRC data portal), 2016 to 2020, at the depths
   closest to 5, 15 and 30 cm. Save them under data/external/swrc/ and do not
   commit them. If you cannot reach the data within 30 minutes, stop, record what
   you tried in the SESSION_LOG and README, and finish.
2. Document each SWRC sensor: location relative to the tower, depth, sensor type,
   units, time step, and any QC flags.
3. Script 01_compare_swrc_tower.R: aggregate to daily means and align with tower
   SWC5, SWC15, SWC30, and SWC_2_* where present, 2016 to 2020.
4. Step check: for each depth, compare dry-season floors (e.g. 5th percentile of
   May-June) and medians by year, and the mean difference tower minus SWRC in
   the 90 days before and after 2017-03-01 and 2019-04-01.
5. Plots: (a) daily time series, tower vs SWRC, by depth, with the suspect period
   shaded; (b) tower minus SWRC difference through time; (c) scatter of tower vs
   SWRC, coloured by inside/outside the suspect period. Save as PNG with .meta.json.
6. README.md: answer one question, "does the independent record show the step
   seen in SWC_1_1_1?", with yes, no or can't tell, and the evidence. Note the
   2017-02-28 one-day input glitch (4.56 vs 11.0) as a separate minor item.
   Do not recommend changes to the main analysis.

Add only a one-line pointer to this side project in next_steps.md.
Write SESSION_LOG entries at the start, if anything goes wrong, and at the end,
committing and pushing each. Save this prompt as
logs/prompts/2026-12-15_side-swrc-soil-moisture.md. Commit and push per CLAUDE.md.
Do not commit raw data. Stop and flag any scientific judgment call.
