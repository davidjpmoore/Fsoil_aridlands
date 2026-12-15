# Next Steps
Last updated: 2026-12-15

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

---

## Must do: open items after the 15 Dec decisions

- **Met-station series (Part B series 3, Part C2): done 2026-12-15.** File from
  `origin/data-transfer` (not merged), kept locally in the gitignored `data/external/`. Stamps
  are interval end. Results in `side_projects/swc5_treatments/README.md` and
  `review/MoistureFunction_2026-12-15/README.md` (C2). Relative to the met station, tower SWC5
  reads 0.6–2.7 points low in 2013–2016 and 5.2–6.6 points low in 2017–2020, including 2019–2020
  outside the corrected window; Reco fits with the met series select a cutoff of 0.23.
- **Raw data already in git:** 75 files under `data/` are tracked, including the chamber raw file
  `data/KN_soil_resp17_20_longHead.csv` (added 2022-06-17, commit `c90cc5e`). No session since has
  added raw data. Decide whether to untrack them (`git rm --cached`) or rewrite history (PI only).
- **Chamber dates (found 2026-12-15, not changed):** `08_read_chamber.R` sets date = Jan 1 +
  round(DOY) − 1, so chamber records after noon fall on the next calendar day (tower dates use
  TIMESTAMP_START). Decide whether to keep this. Affects every chamber daily value and its pairing
  with tower GPP and pulse labels.
- **Chamber port map (report only):** port 4's Rsoil correlates better with other ports' Tsoil than
  its own (ρ 0.41 vs 0.56 raw), and port 4 has the most Rsoil records without VWC/Tsoil. No pair of
  ports looks swapped. See `side_projects/chamber_port_pairing/README.md` (2a).
- **SWC5 resolution:** whole percent in 2013–2018 (the Fig 5 stripes); mention it in the methods.
- **SWC15/SWC30 in 2020 and the 2016 30 cm series** are flagged, not corrected (Rule 12); no
  RG82 record to check 2020 against.
- Scripts 32 and 33 (and `review/Sensitivity_DataMask/`, `review/MoistureFunction/`) describe
  earlier data and settings; they were not rerun.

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
- Fig 5 vs Fig 7 Rsoil day counts (1009 vs 995 after Rule 13; were 1011 vs 997): the two pulse definitions in use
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
