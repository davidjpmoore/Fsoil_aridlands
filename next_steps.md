# Next Steps
Last updated: 2026-12-15

> Every repo-changing session must log to SESSION_LOG.md and push: see CLAUDE.md, "Session record and push (mandatory)".

December 2026 rerun: `review/rerun_2026-12.md` (tables committed under `out/`, `d1f88ec`).
Moisture-function evidence and data checks: `review/MoistureFunction/README.md` (2026-12-14).
Sensitivity to the suspect data (V0–V3): `review/Sensitivity_DataMask/README.md` (2026-12-14).
SWRC independent check of the SWC5 offset (side project): `side_projects/swrc_soil_moisture/README.md` (2026-12-15).
FLUXNET Shuttle inventory of the Scott/Litvak sites (side project): `side_projects/fluxnet_pulse_sites/01_inventory/README.md` (2026-12-15).
SWC5 offset correction, before/after: `review/swc5_correction_2026-12-15.md` (2026-12-15; Rule 11).

---

## Must do: data decisions from the 2026-12-14 data checks (script 32)

- **SWC5 offset: corrected (PI decision 2026-12-15, Rule 11).** −8.00 pp on half-hours with
  TIMESTAMP_END 2017-03-01 00:00 to 2018-12-31 23:30 (`R/01_read_eddy.R`). The pipeline was
  rerun; see `review/swc5_correction_2026-12-15.md`.
  - The window convention departs from item 4 of the prompt: the 2017-02-28 daily value becomes
    3.667, not 4.56.
  - New parameters at a bound: the above-15% n (= 1) and the P-NP NonPulse c4 (= 28.13).
  - The CV-selected Reco cutoff (exploratory) moves 0.17 → 0.11.
  - Still open: SWC15/SWC30 look wrong from late 2018 (minima of 20–30%), and the SWRC archive
    has no RG82 15/30 cm data for 2018-08-07 to 2018-12-31. Not corrected.
  - Scripts 31–33 and `review/MoistureFunction/` describe the uncorrected series.
- **SWC5 resolution:** whole percent in 2013–2018, so day-to-day changes below 1 pp do not
  register (the Fig 5 stripes). There is no correction to make; mention it in the methods.
- **Two Rsoil outlier days** (18 and 26 June 2018, 5.8 and 5.4 µmol m⁻² s⁻¹): each is a single
  measurement from one port, and they carry about 40% of the Rsoil RSS. Decide whether to keep
  them, and whether to set a minimum ports-per-day rule in `08_read_chamber.R`.
  Sensitivity (V1): no day has exactly 2 ports, so a ≥ 2 or ≥ 3 ports rule drops exactly these
  2 days (≥ 4 would drop 34). Rsoil CV RMSE falls 16–20% for every model; the ranking and the
  0.13 cutoff are unchanged.

---

## Must do: PI decisions from the December 2026 rerun (Phase 3)

- **Moisture term (item 8).** Options run in `R/30_explore_moisture_and_threshold.R`
  (outputs in `out/model_eval/phase3/`). Recommendation: monotonic `(SWC/0.10)^a` for Reco
  (best CV in all three structures; a free optimum runs to its 0.30 bound). Keep the fixed
  0.10 optimum for Rsoil until the wettest chamber days (SWC > 0.2) are checked; the
  free-optimum Rsoil fits hit the Rule 6 curvature limit. Rankings do not change under any
  form. Once decided, update 07, 07b, 14 and the CLAUDE.md model description and Rule 6.
  The wet-day check is now done (`review/MoistureFunction/`, plots 01–04): the Rsoil hump
  (optimum 0.12–0.13) survives dropping SWC > 0.20 and the outliers, but its curvature stays
  at the Rule 6 limit. Reco is monotonic, more so without the SWC5 offset period.
- **Reco threshold (item 9).** CV-selected cutoff is 0.17 (folds 0.16–0.17); CV RMSE 0.326
  vs 0.330 at 0.15. Recommendation: keep 0.15 (Rule 2) and report 0.17 as a sensitivity
  result. If the cutoff moves, revisit the Reco `n` upper bound (1), which binds above 0.17.
  The data-mask sensitivity weakens the case for 0.17: without the SWC5 offset period the
  selection scatters (0.09–0.16), and the fixed 0.15 cross-validates better (0.294 vs 0.305).
- After the decisions, rerun `run_all.R` + scripts 106–118 and refresh the CLAUDE.md metric tables.

## Figure follow-ups (after the 2026-12-14 fixes)

- Combined figures now exist: `Fig6_Residuals_combined` (119) and
  `Fig8_ModelPerformance_combined` (120). Approve them, then retire the single-panel
  Fig6/Fig7 (112/113) and Fig8a/8b (114/115) scripts and files.
- Legends in Fig 6 combined and Fig 8 combined sit in a strip below the panels (no free
  corner inside), a documented departure from style Rule 4. Confirm this is acceptable.
- Fig 8 combined: the Rsoil Mean cumulative line still drops sharply at the end of the record
  (April 2020), and the Reco SWC-switch line peaks in 2018–2019, inside the SWC5 offset period.
- Fig 5 vs Fig 7 Rsoil day counts (1011 vs 997): the two pulse definitions in use
  (`max_pulse_duration > 0` and `days_since_rain_event < max_pulse_duration`) agree on every
  day. The difference comes from Fig 7 keeping only days complete for the model. Decide
  whether Fig 5 should use the same 997 days.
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
