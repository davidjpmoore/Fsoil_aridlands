# Next Steps
Last updated: 2026-12-14

> Every repo-changing session must log to SESSION_LOG.md and push: see CLAUDE.md, "Session record and push (mandatory)".

Full write-up of this session: `review/rerun_2026-12.md` (Phases 1–3 of the
December 2026 rerun, before/after tables, commit list).

---

## Must do: record-keeping follow-up

- Decide whether to retroactively commit the December rerun outputs that
  `review/rerun_2026-12.md` cites (`out/derived/*metrics*`, `params_RECO_*`,
  `pulse_share_by_season*`, `out/model_eval/phase3/*`, `out/model_eval/chamber/14/*`), each
  with a `.meta.json`, per the new CLAUDE.md rule.

## Must do: PI decisions from the December 2026 rerun (Phase 3)

- **Moisture term (item 8).** Options run in `R/30_explore_moisture_and_threshold.R`
  (outputs in `out/model_eval/phase3/`). Recommendation: monotonic `(SWC/0.10)^a` for Reco
  (best CV in all three structures; a free optimum runs to its 0.30 bound). Keep the fixed
  0.10 optimum for Rsoil until the wettest chamber days (SWC > 0.2) are checked; the
  free-optimum Rsoil fits hit the Rule 6 curvature limit. Rankings do not change under any
  form. Once decided, update 07, 07b, 14 and the CLAUDE.md model description and Rule 6.
- **Reco threshold (item 9).** CV-selected cutoff is 0.17 (folds 0.16–0.17); CV RMSE 0.326
  vs 0.330 at 0.15. Recommendation: keep 0.15 (Rule 2) and report 0.17 as a sensitivity
  result. If the cutoff moves, revisit the Reco `n` upper bound (1), which binds above 0.17.
- After the decisions, rerun `run_all.R` + scripts 106–118 and refresh the CLAUDE.md metric tables.

## Figure issues found during the rerun

- Figs 6 and 7: single-panel files carrying "a"/"b" labels. Either combine them into one
  two-panel figure or drop the labels (figure_style_defaults.md Rule 3).
- Fig 8b panel b: legend overlaps the lines; the Mean cumulative line drops sharply at the end
  of the record (April 2020).
- Fig 5 vs Fig 7 Rsoil day counts differ (1011 vs 997; pulse 394 vs 381). Fig 5 uses the
  chamber pulse files, Fig 7 the tower pulse labels after model filtering. Align them.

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
- `R/30_explore_moisture_and_threshold.R` is exploratory; do not add it to run_all.R.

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
