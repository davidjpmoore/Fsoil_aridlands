# Next Steps
Last updated: 2026-12-15 (final-data run)

> Every repo-changing session must log to SESSION_LOG.md and push: see CLAUDE.md, "Session record and push (mandatory)".

December 2026 rerun: `review/rerun_2026-12.md` (tables committed under `out/`, `d1f88ec`).
Moisture-function evidence and data checks: `review/MoistureFunction/README.md` (2026-12-14).
Sensitivity to the suspect data (V0–V3): `review/Sensitivity_DataMask/README.md` (2026-12-14).
SWRC independent check of the SWC5 offset (side project): `side_projects/swrc_soil_moisture/README.md` (2026-12-15).
FLUXNET Shuttle inventory of the Scott/Litvak sites (side project): `side_projects/fluxnet_pulse_sites/01_inventory/README.md` (2026-12-15).
SWC5 offset correction, before/after: `review/swc5_correction_2026-12-15.md` (2026-12-15; Rule 11).
PI decisions of 15 Dec implemented, before/after: `review/decisions_2026-12-15.md` (2026-12-15).
SWC5 treatments compared for Russ Scott (side project): `side_projects/swc5_treatments/README.md` (2026-12-15).
Moisture-form diagnostics rerun on the Part A data: `review/MoistureFunction_2026-12-15/README.md` (2026-12-15).
Harmonised SWC index for Reco (side project): `side_projects/harmonised_swc/README.md` (2026-12-15).
Chamber soil moisture paired by port (side project): `side_projects/chamber_port_pairing/README.md` (2026-12-15).
**Final data (F1–F5, D1, D2), evidence, before/after and step-by-step metrics: `review/evidence_2026-12-15.md` (2026-12-15).**

---

## Must do: open items after the final-data run (2026-12-15)

- **Review the evidence report** `review/evidence_2026-12-15.md` (production now Reco on H, Rsoil
  on paired P1; CLAUDE.md Rules 14–20).
- **Fig 5 design:** the Reco row is now on H and the Rsoil row on port-paired chamber VWC, each
  with its own cutoff band (tower ST5 on y throughout). This replaces "tower SWC5 in all four
  panels". Approve or choose another frame.
- **Diagnostics 30, 31, 33 fit Reco on tower SWC5, not H.** Decide whether the moisture-form
  comparison should be redone on H (forms (a)/(b) would need an optimum on the H scale).
- **Script 33 V2** now masks 2017-02-01 to 2019-03-31, set by two isolated flagged months after
  Rule 11. Its V1 counts ports with any Rsoil, not paired ports. Decide whether to redefine or
  retire 33.
- **Production needs the gitignored met-station file** (`data/external/met_station/`) to build H;
  `run_all.R` stops without it. Decide how collaborators get it (never commit it).
- **`101_ingest_daily_pulses_min.R`** (alternative entry point) has F4 only, not F3 or H; retire it
  or bring it in line.
- **Raw data already in git:** 75 files under `data/` are tracked, including the chamber raw file
  (commit `c90cc5e`, 2022). Decide whether to untrack them or rewrite history (PI only).
- **SWC5 resolution:** whole percent in 2013–2018 (the Fig 5 stripes); mention it in the methods.
- **SWC15 in 2020** is flagged, not corrected (Rule 12); SWC30 is gone (Rule 17).
- Earlier review folders (`review/MoistureFunction/` README, `review/MoistureFunction_2026-12-15/`,
  side projects) describe pre-final data.

## Done 2026-12-15 (final data; see `review/evidence_2026-12-15.md`)

- F1 chamber dates by floor(DOY), after a timing check (lag +1.5 h, read as probe depth by the PI).
- F2 chamber Tsoil mask (> 60 °C or > 10 °C from the other ports' median; port 4 excluded).
- F3 ≥ 24 half-hours for tower SWC5/ST5 daily means (5 days lost).
- F4 SWC30 removed; F5 port 4 dropped.
- D1 Reco on the two-probe index H (cutoff 0.47 on H); D2 Rsoil on paired P1 (c4 ≤ 30.09, cutoff 0.11).
- Pipeline, Figs 4–10 and combined 6/8, scripts 19, 30, 31, 32, 33 rerun on the final data.

## Done 2026-12-15 (PI decisions; see `review/decisions_2026-12-15.md`)

- SWC5 −8.00 pp offset corrected (Rule 11).
- Reco moisture term (SWC/0.10)^a; Rsoil keeps the fixed 0.10 optimum (model description, Rule 6).
- No upper bound on n anywhere (Rule 6).
- Reco SWC cutoff selected from the data with nested CV: 0.11 (folds 0.09–0.13) (Rule 2).
- Rsoil: chamber days with Rsoil from fewer than 2 ports dropped (2018-06-18, 2018-06-26) (Rule 13).
- SWC15/SWC30: masked Aug–Dec 2018; 2019 offsets of 2.00 and 6.00 removed (Rule 12).
- Pipeline and Figs 1–10 rerun; CLAUDE.md metric tables refreshed.

---

## Figure follow-ups (after the 2026-12-14 fixes)

- Combined figures now exist: `Fig6_Residuals_combined` (119) and
  `Fig8_ModelPerformance_combined` (120). Approve them, then retire the single-panel
  Fig6/Fig7 (112/113) and Fig8a/8b (114/115) scripts and files.
- Legends in Fig 6 combined and Fig 8 combined sit in a strip below the panels (no free
  corner inside), a documented departure from style Rule 4. Confirm this is acceptable.
- Fig 8 combined: the Rsoil cumulative lines still drop sharply at the end of the record
  (April 2020).
- Fig 5 vs Fig 7 Rsoil day counts (were 1009 vs 995; recount on the final data, 992 model days): the two pulse definitions in use
  (`max_pulse_duration > 0` and `days_since_rain_event < max_pulse_duration`) agree on every
  day. The difference comes from Fig 7 keeping only days complete for the model. Decide
  whether Fig 5 should use the same 995 days.
- Fig 9 axes now run from 15% (both axes, 1:1 line kept) to make room for year labels and
  the panel b legend.

---

## Figure review: awaiting PI and Anastasia feedback (carried over)

Figs 1–10 were regenerated on 2026-12-14 from a full raw-data run, which also clears the
2026-05-16 tick-fix item.

- Fig 3: confirm normalisation (day 0 = 1) is the right choice for showing seasonal pulse shape
- Fig 4: two-panel version approved. Delete single-panel scripts (109_Fig4a_*).
- Fig 5: confirm eddy tower SWC used consistently across all four panels is scientifically
  appropriate
- Figs 6 and 7: confirm whether shared or independent y-axis scales are appropriate
- Fig 8: decide whether to include Reco only, Rsoil only, or both in the paper
- Fig 9: confirm whether manuscript figure or supplementary
- Fig 10 (117) and its presentation version (118): pending PI approval before adding to run_all.R

---

## Scripts to add to run_all.R once approved

- Scripts 106–118 (Stream 3), in order, once figures are approved. 103–105 stay disabled
  pending a decision to refactor or retire.
- `R/19_pulse_share_by_season.R` (Phase 2 descriptive analysis): add if it goes in the paper.
- `R/30_explore_moisture_and_threshold.R`, `R/31_*`, `R/32_*` and `R/33_*` are exploratory or diagnostic;
  do not add them to run_all.R. Note that Fig 5 (111) reads the flat-run days from script 32's
  output in `review/MoistureFunction/`, so script 32 must run before 111.
- New figure scripts 119 and 120: add after 118 once approved.

---

## Open architectural decisions (carried over)

- Scripts 12 and 13: formally retired or still active?
- SWC-threshold Rsoil switch: 14 already provides one (grid-selected cutoff, now CV-nested);
  decide whether 12_13 should too, or whether 12_13 is retired in favour of 14. Note that 12_13's
  single-start fits stop at the c4 bound (All, Pulse), and its P-NP switch is labelled
  "ThresholdSwitch".
- Single-panel Fig 4a scripts (109_*): delete once the two-panel version is confirmed

---

## Deferred infrastructure tasks

- Validation tests on intermediate CSV files
- End-to-end in-memory pipeline: deferred until after manuscript submission
- ggplot2 deprecation warnings (size -> linewidth; numeric passed to scale_x_date in 117/118)
- 14: the NP and P CV values test each subset only against itself; they cannot be compared with the
  All/switch CV values
- figure_style_defaults.md: consider moving to the shared Moore Lab repository
- Untracked renv files (.Rprofile, renv/activate.R, renv/profiles/macos/renv/): commit or ignore
