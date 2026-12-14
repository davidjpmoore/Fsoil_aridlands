# Session Log

Newest entries first. Each entry: date, branch, what was done, decisions made,
open items, commits. Full detail for a session lives in the files it points to.

---

## 2026-12-14 — Session record and push rule (START)

**Goal:** make a SESSION_LOG entry and a push mandatory for every repo-changing session, by
updating CLAUDE.md (documentation only; no code, scripts or Scientific Rules change).
**Branch:** `bug-fixes` (pulled from origin; already up to date) · **HEAD:** `83ec50b`
**Prompt:** `logs/prompts/2026-12-14_session-log-and-push-rule.md`

**Open items carried in (from next_steps.md and the previous entry):**
- PI decisions from the December rerun: moisture term form (Reco monotonic recommended;
  Rsoil keep fixed 0.10 for now) and Reco threshold (keep 0.15, report 0.17 as sensitivity).
- Figure issues: Figs 6/7 panel labels on single-panel files; Fig 8b legend overlap;
  Fig 5 vs Fig 7 Rsoil day counts (1011 vs 997).
- Figure review backlog (Figs 3–10), wiring 106–118 and 19 into run_all.R, scripts 12/13
  retirement, deferred infrastructure tasks, untracked renv files.

**Plan:** save prompt → edit CLAUDE.md (new mandatory section, replace Session Continuity,
Rule 9 sentence) → pointer in next_steps.md → end entry with CLAUDE.md diff. Push after each step.
No merge to master; default branch unchanged.

---

## 2026-12-14 — December 2026 rerun (Phases 1–3)

**Branch:** `bug-fixes` · **Run by:** Claude Code (Opus 5.5) for D. Moore
**Report:** `review/rerun_2026-12.md` · **Open items:** `next_steps.md`

### What was done
- Baseline: full `run_all.R` at `1e88897` reproduced the CLAUDE.md metric tables exactly.
- **Phase 1 (fixes):**
  1. Rsoil figures (109, 110, 113, 115, 15) and the 14 summary use one row per day
     (`Bounds == "12"`); captions now say n = 997 (was 1994).
  2. Script 14 threshold CV re-selects the SWC cutoff inside each leave-one-year-out fold.
     CV RMSE 0.298 → 0.305; fold cutoffs 0.14/0.13/0.13/0.13.
  3. One R² definition (`r2_nse`, 1 − SSE/SST) everywhere; MBE added to Reco metrics.
  4. 07/07b c4 upper bound computed from tower SWC5: 1/(0.295 − 0.1)² = 26.24.
  5. Reco coefficients with SEs and n_obs written to `params_RECO_15.csv` / `params_RECO_PNP.csv`.
  6. Script 14 scales GPP by the global max (Rule 4).
  - Also: AIC sample-size bug fixed in 12_13/14; switch-model AIC added; at-bound flags in 14.
  - Full raw-data rerun and Figs 1–10 regenerated (scripts 106–118).
- **Phase 2:** `R/19_pulse_share_by_season.R`. Pulse days over-contribute within every season
  (ratio 1.18–1.40) but about two-thirds of the annual excess (ratio 1.64) comes from pulses
  falling in the monsoon summer.
- **Phase 3 (exploratory, no production change):** `R/30_explore_moisture_and_threshold.R`.
  Moisture term: monotonic `(SWC/0.10)^a` gives the best Reco CV in all structures; Rsoil
  prefers the current fixed 0.10 form. Reco threshold by nested CV: 0.17 (folds 0.16–0.17).

### Parameters at a bound
07 below-15% c4 (26.24); 14 Thr_low c4 (35); 12_13 All and Pulse c4 (35, single-start fits).

### Decisions pending (PI)
- Moisture term form for Reco (recommend monotonic) and Rsoil (recommend keep fixed 0.10 for now).
- Reco threshold: keep 0.15 (Rule 2) and report 0.17 as sensitivity (recommended), or change.
- Figs 6/7 panel labels on single-panel files; Fig 8b legend overlap; Fig 5 vs Fig 7 Rsoil counts.

### Commits
`f05080d` `6dc9322` `505f1cc` `7bba082` `07b1dee` `36846d5` `51f46e5` `bb0a52e` (fixes) ·
`e0f881b` (caption docs) · `813e5a4` (figures) · `70688e6` `41d0c30` (analysis scripts) ·
`c43cc55` (report, next_steps, CLAUDE.md) · this log in a separate docs commit.
