# Session Log

Newest entries first. Each entry: date, branch, what was done, decisions made,
open items, commits. Full detail for a session lives in the files it points to.

---

## 2026-12-14 — Moisture-function diagnostics, data checks and figure fixes (START)

**Goal:** (A) figure fixes to Figs 2, 4b, 5, 6+7 (combined), 8a+8b (combined), 9; (B) diagnostic
plots of the evidence for and against moisture forms a/b/c (new script 31); (C) checks of the
Fig 5 SWC "stripes" and the two Rsoil outlier days (new script 32). Production model scripts
(07, 07b, 12_13, 14) and their moisture form and thresholds are not changed.
**Branch:** `bug-fixes` (pulled; up to date) · **HEAD:** `30b581b`
**Prompt:** `logs/prompts/2026-12-14_moisture-function-and-figure-fixes.md`

**Open items carried in:** Phase 3 PI decisions (moisture term, Reco threshold); figure issues
(Figs 6/7 labels, Fig 8b legend, Fig 5 vs 7 Rsoil counts), now partly addressed by this
prompt; figure review backlog; run_all.R wiring; scripts 12/13; merge to master (PI).

**Plan:** C first (A1 and A6 need its results) → B → A. Commits: figure-script fixes, new
analysis scripts, regenerated figures, documentation (review outputs + .meta.json, README,
log), each separate and pushed.

---

## 2026-12-14 — Retroactive commit of December rerun outputs (END)

**What changed and why:** the tables cited by `review/rerun_2026-12.md` were only on local disk
(`out/` is gitignored). They are now on GitHub with retroactive provenance, so the report can be
reviewed from GitHub.

**Committed (`d1f88ec`, force-added, 15 tables + 15 `.meta.json`):**
- Produced by the Phase 1 raw-data run at `e0f881b`: `out/derived/metrics_RECO_15.csv`,
  `metrics_RECO_PNP.csv`, `params_RECO_15.csv`, `params_RECO_PNP.csv`;
  `out/model_eval/chamber/14/params_metrics.csv`, `threshold_cv_folds_12.csv`;
  `out/model_eval/chamber/params_metrics_12_13.csv`.
- Phase 2, produced by script 19 = `70688e6`: `out/derived/pulse_share_by_season.csv`,
  `_pooled.csv`, `pulse_share_timing_decomposition.csv`, `pulse_share_by_season_summary.md`.
- Phase 3, produced by script 30 = `41d0c30`: `out/model_eval/phase3/phase3_metrics.csv`,
  `phase3_params.csv`, `phase3_cv_folds.csv`, `reco_threshold_profile.csv`.
- Excluded: `phase3_predictions.csv` (3.6 MB daily), all derived daily files, `data/`. Also not
  added: `threshold_cv_folds_13.csv` (bounds style 13 is not reported).

**How the producing commit was established (checks):**
- File mtimes vs commit times: pipeline tables 14:48:47–14:48:58, after `e0f881b` (14:48:37) and
  before the next commit, with a clean working tree; Phase 2 tables 14:50:49, script committed
  14:50:53 (`70688e6`); Phase 3 tables 14:53:05, script committed 14:53:46 (`41d0c30`).
- Phase 2 and 3 scripts were run from the working tree just before being committed, with no
  edits in between (per the session record); each `.meta.json` notes the HEAD at run time.
- `git diff <producing commit> HEAD` on every producing script (00, 01, 02, 07, 07b, 08,
  12_13, 14, 19, 30): empty, so the committed code still matches.
- Each `.meta.json`: `retroactive: true`, `run_time` = file mtime, `code_commit` (full hash),
  script, inputs, notes.

**Commits:** `291b3ca` (start entry and prompt), `d1f88ec` (tables and meta), and this entry. All
pushed. **Scripts run / outputs regenerated:** none (no rerun, so mtimes were preserved).
**Parameters at a bound:** n/a. **Decisions left for the PI:** Phase 3 (moisture term, Reco
threshold), figure issues, merge to master / default branch.

---

## 2026-12-14 — Retroactive commit of December rerun outputs (START)

**Goal:** commit the tables cited by `review/rerun_2026-12.md` (metrics files, `params_RECO_*.csv`,
`params_metrics.csv`, Phase 2 and Phase 3 outputs), each with a retroactive `.meta.json`
(producing commit, file mtime as run time). No large daily derived files, nothing from `data/`.
**Branch:** `bug-fixes` (pulled; up to date) · **HEAD:** `1921e8d`
**Prompt:** `logs/prompts/2026-12-14_retroactive-output-commit.md`

**Open items carried in:** this follow-up (from next_steps.md); Phase 3 PI decisions (moisture
term, Reco threshold); figure issues (Figs 6/7 labels, Fig 8b legend, Fig 5 vs 7 counts); merge to
master / default branch (PI to decide).

**Plan:** match each file's mtime to the commit whose code produced it → write `.meta.json` →
force-add as one documentation commit → end entry → push.

---

## 2026-12-14 — Session record and push rule (END)

**What changed and why:** CLAUDE.md now makes a session record and a push mandatory for every
repo-changing session, so the PI can review from GitHub rather than the terminal.
- New section "Session record and push (mandatory)" near the top: SESSION_LOG entries at start /
  on failure or plan change / at end, each committed and pushed; push after every commit group,
  stop and log if a push fails; prompts saved verbatim under `logs/prompts/`; reviewer-facing
  files from `out/` and `review/` force-added with a `.meta.json`; read-only sessions exempt;
  no printing in place of committing; `bug-fixes` is the working branch, `master` out of date.
- "Session Continuity" no longer blocks: read next_steps.md and the newest log entry, record the
  open items, proceed; stop only when the prompt asks for acknowledgement or a scientific
  judgment call comes up.
- Rule 9: log, prompt and `.meta.json` files are documentation commits.
- next_steps.md: one-line pointer to the new section, plus one follow-up item (below).

**Commits:** `e007ea9` (start entry and prompt), `4ac59f0` (CLAUDE.md and next_steps.md), and this
entry. All pushed to `origin/bug-fixes`. No merge to master; default branch unchanged.
**Scripts run / outputs regenerated:** none (documentation only).
**Checks:** branch confirmed `bug-fixes`; `git pull` up to date; `git status` showed the branch
level with origin after each push.
**Parameters at a bound:** n/a (no models run).
**Decisions left for the PI:**
- The December rerun report (`review/rerun_2026-12.md`) predates the `.meta.json` rule, and the
  tables and figures it cites in `out/` are not committed. Add them retroactively?
- Merge `bug-fixes` to `master` and the default-branch question (you said you would decide separately).
- The Phase 3 decisions listed in the start entry below are still open.

**CLAUDE.md diff (`e007ea9..4ac59f0`):**

```diff
diff --git a/CLAUDE.md b/CLAUDE.md
index fe29689..b860b73 100644
--- a/CLAUDE.md
+++ b/CLAUDE.md
@@ -1,12 +1,33 @@
 # CLAUDE.md — Project Context for Fsoil_aridlands
 
+## Session record and push (mandatory)
+
+**Working branch: `bug-fixes`.** `master` is out of date; do not work on it, merge into it,
+or change the GitHub default branch without explicit PI instruction.
+
+Every session that changes code, documentation, figures or outputs must leave a record
+on GitHub. The PI reviews from GitHub, not the terminal.
+
+1. **SESSION_LOG.md entries** (repo root, newest first, each under a dated heading):
+   - (a) **Start:** goal, branch, HEAD commit, and the open items from `next_steps.md`.
+   - (b) **Whenever something fails or the plan changes:** what happened and what changes.
+   - (c) **End:** what changed and why, the commits made, scripts run, outputs regenerated,
+     checks run with their results, parameters at a bound, and decisions left for the PI.
+   - Commit and push after each entry.
+2. **Push after every group of commits.** Never end a session with unpushed commits. If a
+   push fails, record the failure in SESSION_LOG.md and stop.
+3. **Save each prompt verbatim** as `logs/prompts/YYYY-MM-DD_<short-name>.md` and commit it.
+4. **Commit what a reviewer needs.** `out/` and `review/` are gitignored, so force-add
+   (`git add -f`) the report, tables and figures a reviewer needs. Put a `.meta.json` beside
+   each one with: run time, commit hash of the code that produced it, script, inputs, notes.
+5. **Read-only sessions** (no file changes) need no log entry.
+6. **Never print what you will commit to the terminal in place of committing it.**
+
 ## Session Continuity
 
-At the start of every session, read `next_steps.md` in the project root.
-Compare the timestamp in the file header to the current date.
-If the file is from a previous session, summarise the open items to the PI
-before doing anything else. Do not begin new work until the PI has
-acknowledged the outstanding items.
+At the start of every session, read `next_steps.md` and the newest `SESSION_LOG.md`
+entry. Record the open items in the session's start entry, then proceed. Stop for the
+PI only if the prompt asks for PI acknowledgement or a scientific judgment call comes up.
 
 ---
 
@@ -151,6 +172,7 @@ These rules encode scientific decisions made by the research team. They are not
 
 9. **Bug fixes and documentation changes must be in separate commits.**
    Never mix scientific corrections with cosmetic edits, comment changes, or documentation updates in the same commit.
+   `SESSION_LOG.md`, `logs/prompts/` and `.meta.json` files are documentation commits, kept separate from bug fixes.
 
 10. **Confirm the active branch before running any script that writes output files.**
     Before running any script that produces output in `out/`, confirm the active branch and verify it is not `master`.
```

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
