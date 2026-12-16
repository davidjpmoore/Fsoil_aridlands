# Session Log

Newest entries first. Each entry: date, branch, what was done, decisions made,
open items, commits. Full detail for a session lives in the files it points to.

---

## 2026-12-16 — Cleanup, Rsoil free-optimum test, analysis freeze (END)

**What changed and why (PI request 2026-12-16, unattended):**
- **Part 1, free optimum for Rsoil.** Test only, no production change. `R/36` refits 14's Mean,
  P-NP and threshold models with 1 − c4(θ − SWC)², θ ∈ [0.05, 0.25]. The Rule 6 bound at the
  fitted θ is kept exact by reparametrising c4. Report: `review/rsoil_free_optimum_2026-12-16.md`.
  The fixed mode reproduces 14 (9 of 9 checks, < 1e-16).
- **2a.** Fig 5 no longer has the flat-run open symbols or the panel b key; the figure is regenerated.
- **2b.** Scripts 30, 31 and 33 now use Reco on H and Rsoil on paired chamber VWC. 33 keeps V0
  only. V1, V2 and V3 are retired; their files are kept and marked retired in the README.
- **2c.** Scripts 12, 13, 99 and 101 have a one-line RETIRED header. Nothing was deleted.
- **2d.** CLAUDE.md: Open Question 2 is resolved (12_13 and 14 canonical); the branch status,
  "pending decisions" and raw-data notes are updated. The Scientific Rules section is unchanged
  (diffed).
- **2e.** `data/external/README.md` added. `.gitignore` now tracks only that README in
  `data/external/`; the met-station file stays ignored.
- **2f.** Reproduction confirmed (see Checks).

**Results:**
- **Part 1, Rsoil, fixed → free θ.** RMSE, CV:
  - Mean: 0.231 → 0.221; CV 0.218 → 0.227 (worse).
  - P-NP: 0.221 → 0.198; CV 0.217 → 0.203.
  - Threshold: 0.181 → 0.177; nested CV 0.191 → 0.186. The cutoff moves from 0.11 to 0.10.
  - Mean θ = 0.144 ± 0.004, c4 = 36.3 ± 3.6, no parameter at a bound. In P-NP and threshold, c4
    is at a bound in both components (−35 or K(θ)).
  - Pulse share predicted 0.465–0.489, against 0.483 observed.
- **Diagnostics on H, CV RMSE:**
  - Reco Mean: (c) 0.314 is best; (b) 0.319 with θ = 0.84; (a) 0.361.
  - Reco P-NP: (c) 0.308 is best.
  - Reco nested threshold: (a) 0.315, (b) 0.315, (c) 0.318.
  - Rsoil: as in Part 1 for (a)/(b); (c) gives Mean 0.226, P-NP 0.212, threshold 0.186.

**Choices made without the PI (most conservative option; also in the reports):**
- Fig 5: panel b's only key was the flat-run key, so panel b now has no legend. The size key
  stays in panel d.
- Form (a) on H has its optimum at H_ref (0.314); the H equivalent of 0.10 VWC is about 0.33.
  Form (b) on H uses θ ∈ [0.05, 0.95]. The c4 lower bound −35 is not rescaled.
- Part 1 uses bounds style "12" only (the headline). In the free fits the c4 lower bound is −35;
  in 30's form (b) it is −35·D(0.10)/D(θ). The two give the same Mean, P-NP and threshold metrics.
- 31's MF_RECO_SWC_CSV option is retired. Its outlier-day variants (iii) and (iv) equal (i) and
  (ii), because those dates are not in the production data.
- `102_qc_plots_min.R` (companion of 101) was not retired; this is left to the PI.

**Things that went wrong:**
- The first 2f launch in a git worktree used the system R library: the worktree has no
  `.Rprofile`. It was relaunched with `R_LIBS` set to the project renv library (same versions;
  nothing installed). Logged in `b60aa5d`.
- Script 36's first figure had its colours swapped; fixed in `899313d` and rerun.

**Scripts run (branch `bug-fixes`):**
- 36 at `e312257`, then at `899313d`.
- 111 at `741ea7d`.
- 30 at `eb217d0`.
- 31 at `eb217d0`, then at `d90472f` (title only).
- 33 at `eb217d0`.
- `run_all.R` and figure scripts 106–108, 110–120 and 19, in a clean worktree at `847ead4`
  (since removed).

**Outputs regenerated:**
- `review/rsoil_free_optimum_2026-12-16/`
- `final/figures/Fig5_EnvControls*`
- `out/model_eval/phase3/`
- `review/MoistureFunction_production_2026-12-16/`
- the V0 files in `review/Sensitivity_DataMask/`
- `review/reproduction_check_2026-12-16.csv`

All have a `.meta.json`.

**Checks:**
- 2f: every `out/` CSV written by the pipeline is byte-identical to the snapshot taken at
  session start, and every `final/figures` PNG and caption is byte-identical to the committed
  version. 70 of 70; no number changed.
- 33 V0: 53 of 53 checks against 30, 07, 07b, 14 and 19 (e.g. 07 nested CV 0.31796 vs 0.31796;
  14 nested CV 0.19064 vs 0.19064).
- 36 fixed mode = 14 (9 of 9).

**Parameters at a bound:**
- Production: none (unchanged).
- Part 1, free θ: NonPulse and Thr_low c4 = −35; Pulse and Thr_high c4 = K(θ).
- Diagnostics: see `phase3_metrics.csv`, column `params_at_bound`.

**Commits (all pushed):**
- Docs: `56a7f88`, `16a5465`, `a5cf80d`, `83c8b83`, `847ead4`, `b60aa5d`, `4df26a6`,
  `883dece`, this entry.
- Code: `e312257`, `899313d`.
- Figures: `741ea7d`.
- Diagnostics: `eb217d0`, `d90472f`.
- Outputs: `f7f52bc`, `e4521ca`, `61136c3`, `593d17f`, `295527b`.
- No bug-fix commits.

**Freeze:** the annotated tag `analysis-freeze-2026-12-16` ("Kendall analysis frozen before FLUXNET
record expansion") goes on the commit that adds this entry, after it is pushed. No merge to master.

**Raw data:** nothing raw committed. The met-station file, and the daily files holding its values,
stay gitignored. The worktree copy was deleted with the worktree.

**Decisions left for the PI:**
- Keep the fixed 0.10 Rsoil optimum or adopt a free θ (Part 1).
- Confirm the H choices for forms (a) and (b) in the diagnostics.
- Approve the Fig 5 frame.
- Retire 102 or not.
- Tracked raw data in git.
- Figure approvals (carried over).
- Merge to master (not done).

---

## 2026-12-16 — Cleanup and freeze: worktree run used the wrong R library (PLAN CHANGE)

**What happened:** for 2f I run `run_all.R` and the figure scripts in a temporary git worktree at
`847ead4`. That keeps the run from racing with scripts 30 and 31, which were reading
`out/derived` in the main tree at the same time. The first launch stopped in `00_setup.R`
("could not find function theme_set"). The worktree has no `.Rprofile` (it is untracked), so R
used the system library instead of the project's renv library.

**Change:** the run is relaunched with `R_LIBS` set to the main tree's renv library. ggplot2
4.0.3 and minpack.lm 1.2.4 now match the main tree. Nothing was installed (Rule 8). The met-station
file is copied into the worktree's gitignored `data/external/` folder only.

**Choices made so far (unattended run, most conservative option):**
- Fig 5: panel b's only legend was the flat-run key, so removing that entry removes the legend
  from panel b. The size key stays in panel d, clear of the data.
- Diagnostics on H: the fixed optimum of form (a) and the reference of form (c) are both H_ref
  (0.314). The H equivalent of 0.10 VWC is about 0.33. Form (b) uses θ ∈ [0.05, 0.95], bins
  of 0.05, and the cutoff grid 0.05–0.95 (Rule 2). The c4 lower bound of −35 is not rescaled.
- Part 1 is a separate script (`R/36`), using the bounds style "12" of 14 only. The c4 bound at
  the fitted θ is kept exact by reparametrising c4.

---

## 2026-12-16 — Cleanup, Rsoil free-optimum test, analysis freeze (START)

**Goal:** PI request 2026-12-16 (`logs/prompts/2026-12-16_cleanup-and-freeze.md`), unattended.
Part 1: test the Rsoil moisture term with a free optimum, 1 − c4(θ − SWC)², θ ∈ [0.05, 0.25]
(report only, `review/rsoil_free_optimum_2026-12-16.md`; no production change). Part 2: Fig 5
cleanup; diagnostics 30, 31, 33 on the production moisture series (H, paired chamber VWC);
retire 33's V1/V2 and scripts 12, 13, 99, 101 (headers only, no deletion); CLAUDE.md Open
Question 2 and stale notes (no Scientific Rule changed); `data/external/README.md`; confirm
production metrics reproduce exactly. Part 3: annotated tag `analysis-freeze-2026-12-16` on
`bug-fixes` after everything is pushed. No merge to master.

**Branch:** `bug-fixes`. **HEAD:** `c14cd0a`.

**Open items from `next_steps.md` (2026-12-15):** review the evidence report; Fig 5 frame
(H / chamber VWC rows); whether 30, 31, 33 move to H; redefine or retire 33's V1/V2; met-station
file access for collaborators; retire or update 101; raw data tracked in git (PI only);
SWC5 whole-percent resolution in the methods; SWC15 2020 flagged; earlier review folders describe
pre-final data; figure approvals and run_all.R additions (carried over); scripts 12/13 retired or
active; deferred infrastructure items. This session addresses the Fig 5 legend items, 30/31/33,
33 V1/V2, the met-station README, 101, and scripts 12/13/99.

---

## 2026-12-15 — Final data fixes (F1–F5) and moisture decisions (D1, D2) (END)

**What changed and why:** the PI decisions of 15 Dec are implemented in production, one commit
each. Rules 14–20 are added to CLAUDE.md, and Rules 2, 6, 12 and 13 are updated.
- F1: chamber dates by floor(DOY), after the timing check and PI approval.
- F2: chamber Tsoil mask; port 4 is excluded from the medians (PI).
- F3: tower SWC5/ST5 daily means need ≥ 24 half-hours.
- F4: SWC30 removed.
- F5: port 4 dropped.
- D1: Reco on the two-probe index H.
- D2: Rsoil on port-paired chamber VWC; the c4 bound is computed from the data.
Report: `review/evidence_2026-12-15.md`.

**Results (final data; RMSE / CV, threshold CV nested):**
- Reco, n = 2893:
  - Mean: 0.314 / 0.314;
  - P-NP: 0.299 / 0.308;
  - H threshold: 0.299 / 0.318 (cutoff 0.47; fold cutoffs 0.43–0.68).
  - Before (HEAD `885a21c`): 0.323 / 0.326, 0.295 / 0.302, 0.295 / 0.309 (cutoff 0.11 on SWC5).
- Rsoil, n = 992:
  - Mean: 0.231 / 0.218;
  - P-NP: 0.221 / 0.217;
  - threshold: 0.181 / 0.191 (cutoff 0.11).
  - Before: 0.256 / 0.271, 0.242 / 0.270, 0.217 / 0.247 (cutoff 0.13).
- Steps:
  - Rsoil changes mostly at F1 (threshold CV 0.247 → 0.228) and F5 (0.228 → 0.186); D2 moves it
    to 0.191;
  - F2 changes Rsoil metrics by about 1e-5;
  - Reco changes at D1; F3 is small.
- No parameter is at a bound in any production or evidence fit.
- Evidence series (Reco threshold nested CV): SWC5 0.310, rescaled 0.296, met 0.335, H 0.318,
  R 0.298, M 0.334. Rsoil threshold nested CV: P0 0.186, P1 0.191, P2 0.186.

**Things that went wrong or changed the plan:**
- F1 check failed the ±1 h rule (+1.5 h); I stopped and asked. The PI approved floor(DOY).
- 3 chamber records (DOY 366.01 in non-leap years) are 1 Jan of the next year; they are now kept.
- The first step-run launch did not start (zsh did not split words); relaunched with bash.
- Script 32 failed because no Rsoil day is now > 5; fixed (`c4f0a2d`).
- Script 33 checked against a `Combined15` model and 30 rows that no longer exist (it was already
  broken after the earlier 15 Dec decisions); its checks were narrowed (`4732aa8`). Its V2 window
  is now set by two isolated months (2017-02, 2019-03): reported, not changed.
- Fig 5: I moved the Reco row to H and the Rsoil row to paired chamber VWC, since the H cutoff
  band cannot sit on an SWC5 axis. This is a design change, left for the PI.
- Script 31's output goes to the new `review/MoistureFunction_final_2026-12-15/`.
- The outputs of the timing check were regenerated once so that .meta.json names the code commit.

**Scripts run:**
- `R/34` (at `af68e1b`).
- Step runs of 01, 02, 07, 07b, 08 and 14 at `885a21c`, `44fc382`, `864129b`, `56828f0`,
  `579cd24`, `27f0bbd` and `becf682`, in temporary git worktrees (removed afterwards).
- `run_all.R` (`96834a4`); figures 106–108, 110–120 and script 19 (`96834a4`; Fig 5 final at
  `953b39b`).
- 32 (`c4f0a2d`); 30 and 31 (`953b39b`); 33 (`4732aa8`).
- 35 (`197bdfb`, rerun at `84c1ebb`; tables identical); 35b (`3775060`).

**Checks:**
- Step "base" reproduces the CLAUDE.md metrics.
- The main-tree run equals step D2 byte for byte (metrics, params, daily chamber and tower files).
- Evidence H and P1 reproduce 07, 07b and 14 (12 checks, all < 1e-4).
- The P1 rebuild matches `All_summary_chamber.csv` on 992 days.
- Script 33 V0: 46 checks passed.
- The H scaling reproduces the side project (4.04/24.18, 0.80/20.23, 3.17/28.24).

**Commits (all pushed):**
- Docs:
  - `ae9b2e2`, `6806b3e`, `369963f`: log entries;
  - `cf9b26a`: CLAUDE.md;
  - `d5bb027`: report;
  - `00d86f5`: next_steps;
  - this entry.
- Fixes: `44fc382` (F1), `864129b` (F2), `56828f0` (F3), `07ff08f` (F4), `579cd24` (F5),
  `27f0bbd` (D1), `becf682` (D2), `c4f0a2d` (32), `4732aa8` (33).
- Figures: `96834a4`, `953b39b`.
- Code: `af68e1b`, `197bdfb`, `3775060`, `84c1ebb`.
- Outputs: `8d86977`, `43512e3`, `8a896f8`, `6450a31`.

**Raw data:** nothing raw committed. The met-station file and every daily file holding met values
(`years_sum1_DM.csv`, `USWkg12_20_summary.csv`, `evidence_reco_daily_series.csv`) stay gitignored.

**Decisions left for the PI:**
- Fig 5 frame (H / chamber VWC rows);
- whether 30, 31 and 33 should move to H;
- redefine or retire 33's V1/V2;
- access to the met-station file for collaborators;
- retire or update 101;
- tracked raw data in git;
- figure approvals (carried over);
- merge to master (not done).

---

## 2026-12-15 — Final data fixes: PI answers; run resumes (PLAN CHANGE)

**PI answers (2026-12-15):**
- F1: apply floor(DOY) as planned; the 1.5–2 h lag is read as probe depth, not a clock error.
- F2: the median of "the other ports" excludes port 4, so port 4 never enters another port's
  median. In the step-by-step table, F2 is evaluated with this rule while port 4 is still in
  the data (its own readings are checked against the median of ports 1–3 and 5–7).

**Plan:** one commit per fix (F1, F2, F3, F4, F5, D1, D2), so each step's production metrics
can be run at its own commit in a separate git worktree (scripts 01, 02, 07, 07b, 08, 14). Then
the full production rerun on the final commit, the evidence script, and the report.

---

## 2026-12-15 — Final data fixes: F1 timing check fails the ±1 h rule; stopped (PLAN CHANGE)

**What happened:** the F1 check (prompt: "if the best-correlation lag is not within one hour of
zero, stop and flag before changing dates") gives a best lag of **+1.5 h** at half-hour steps
and **+2 h** at hourly steps (raw and within-day anomalies agree). Positive = tower ST5 peaks
after chamber Tsoil. Chamber dates are **not changed**; no production script or output changed.
I stopped the run here, before F2–F5, D1 and D2, because the prompt runs them as one sequence.

**Evidence** (`R/34_chamber_timing_check.R`, outputs in `review/chamber_timing_2026-12-15/`):

| Quantity | Value |
|---|---|
| Best lag, chamber Tsoil vs ST5, half-hourly (h) | +1.5 (r within-day 0.948; 0.822 at lag 0) |
| Best lag, hourly (h) | +2 (+1 and +2 tie to 3 d.p.: 0.943) |
| By year | 2017: +1; 2018: +2; 2019: +2; 2020: +1 |
| By month | +1 in Nov–Mar, Jul–Aug; +2 in Apr–Jun, Sep–Oct |
| By port | +1 (ports 2, 4, 5, 7); +2 (ports 1, 3, 6) |
| Diurnal range, chamber Tsoil / tower ST5 | 17.4 / 9.2 °C |
| Hour of maximum: chamber Tsoil / ST5 / tower surface T_CANOPY | 14 / 16 / 13 |
| Chamber Tsoil vs tower: T_CANOPY, TA, SW_IN, G, ST15 | −1, −1, −3, −3, +4 h |
| Tower ST5 vs the same | −3, −2, −4, −4, +2 h |

Reading (no change made): the chamber probe has about twice the diurnal range of ST5 and peaks
between the tower surface temperature and ST5, as a shallower probe would. The lag shifts between
+1 and +2 h by season rather than by a fixed step, and Arizona has no daylight saving. The
records are hourly; 49% fall at or after 12:00 (their date changes from round to floor), and 8%
fall in 22:00–24:00 (the dates that a 2 h clock error would move).

**Also checked while stopped:**
- MET daily means: no 2013–2020 day has fewer than 24 half-hours, so F3 has no effect there.
- F2 depends on whether port 4's Tsoil counts among "the other ports" in the median:
  - with port 4: masked by port 26/0/18/1/2/22/31;
  - without it: 22/0/19/0/5/22/34;
  - 23 port-records differ on ports 1–3 and 5–7.
  - Six readings above 60 °C (max 70.2) are on ports 1, 3 and 7. Tower ST5 max, 2017–2020: 46.3 °C.

**Questions for the PI:** F1 (apply floor(DOY) despite the 1.5–2 h lag, or not); F2 median with or
without port 4.

**Commits:** `af68e1b` (code), `8d86977` (outputs), this entry.

---

## 2026-12-15 — Final data fixes (F1–F5) and moisture decisions (D1, D2) (START)

**Goal:** implement the PI decisions of 15 Dec: chamber dates by floor(DOY) after a timing check
(F1), chamber Tsoil outlier mask (F2), ≥ 24 half-hours for tower SWC5/ST5 daily means (F3),
remove SWC30 from derived products (F4), drop chamber port 4 (F5); Reco on the two-probe index H
(D1); Rsoil on port-paired chamber moisture P1 (D2). Then rerun the pipeline and figures and
write `review/evidence_2026-12-15.md`.

**Branch:** `bug-fixes`. **HEAD:** `885a21c`.

**Open items from `next_steps.md`:**
- raw data already tracked in git (75 files under `data/`; PI decision on untracking);
- chamber date convention (addressed by F1 this session);
- chamber port map / port 4 (addressed by F5 this session);
- SWC5 whole-percent resolution in 2013–2018 (methods note);
- SWC15/SWC30 2020 and 2016 30 cm flagged, not corrected;
- scripts 32 and 33 not rerun on current data (rerun this session);
- figure approvals (Figs 1–10, combined Figs 6 and 8), scripts to add to run_all.R;
- scripts 12/13 retirement, 12_13 vs 14;
- deferred infrastructure tasks; untracked renv files.

**Prompt:** `logs/prompts/2026-12-15_final-data-fixes-and-moisture.md`.

---

## 2026-12-15 — Harmonised SWC index (Part 1) and chamber port pairing (Part 2) (END)

**What changed and why:** exploratory side projects; no production script, output or rule
changed.

**PI answers (asked before coding):**
- P2 form (a) optimum θ_W = the W equivalent of 0.10 VWC (mean over ports; 0.332).
- Shape-free multipliers on W use 0.05 bins with the reference bin at W_ref (H: 0.313; P2: θ_W).

**Part 1** (`side_projects/harmonised_swc/`)
- RG82 scaling: p01/p99 = 4.04/24.18% before and 0.80/20.23% from 2017-02-28. MET 3.17/28.24%.
- Floored days (W < 0.01): H 42, R 57, M 45.
- W_RG82 − W_MET: −0.028 before 2017-02-28, −0.074 from it.
- Reco CV RMSE (Mean / P-NP / SWC threshold nested):
  - H 0.314 / 0.308 / 0.318 (cutoff 0.47);
  - R 0.306 / 0.302 / 0.298 (0.44);
  - M 0.332 / 0.316 / 0.333 (0.73);
  - production 0.326 / 0.302 / 0.309 (0.11).
- No parameter is at a bound.
- H multipliers rise monotonically.

**Part 2** (`side_projects/chamber_port_pairing/`)
- P0 rebuilt from raw equals production; the P0 refit reproduces 14 exactly.
- P1/P2: 994 days, 24 of them with 2 paired ports.
- Rsoil CV (Mean / P-NP / threshold nested):
  - P0 0.271 / 0.270 / 0.247;
  - P1 0.289 / 0.291 / 0.270 (cutoff 0.13);
  - P2 0.291 / 0.294 / 0.266 (W 0.38).
- At a bound: P0 Thr_low c4 = 35; P1 NonPulse c4 = −35.
- P1 keeps the plateau at 0.08–0.16 VWC and the drop above 0.18. On W, P2 is flat at W 0.23–0.73
  and lower at both ends.

**Found, not changed:** 08 dates chamber records with round(DOY), so afternoon records fall on the
next day (in `next_steps.md`). Port 4 is flagged in the port map check.

**Process notes**
- Bug: the first presence table used a reused column name. It was fixed before the outputs were
  committed.
- I added a within-day anomaly version of the own-vs-other-port test, alongside the raw-record
  version.
- The shared helper `side_projects/common/shapefree_multipliers.R` reproduces script 31's
  multipliers to within 0.02 (bin-edge floating point).

**Commits (all pushed)**
- Docs:
  - `66267d8`: start entry and prompt;
  - `ee31364`: questions;
  - `3c2654f`: Part 1 README;
  - `8810b01`: Part 2 README;
  - this entry plus `next_steps.md`.
- Code:
  - `4a41316`: Part 1 script and shared helper;
  - `5111449`: Part 2 script.
- Outputs:
  - `74b0dd5`: Part 1;
  - `ef0512c`: Part 2.

**Scripts run:** `01_harmonised_swc.R` at `4a41316`; `01_port_pairing.R` at `5111449`.

**Raw data:** `data/external/` and the chamber raw file are not committed; the daily series tables
are gitignored.

**Decisions left for the PI:** the chamber date convention; the port 4 check; figure approvals;
merge to master.

---

## 2026-12-15 — Harmonised SWC / port pairing: questions before coding (PLAN CHANGE)

Two settings in the prompt are not settled, so I am asking the PI before writing code:
1. **P2 Rsoil form (a) on a relative-wetness scale.** Form (a) is `1 − c4(0.10 − SWC)²`, with
   the optimum fixed at 0.10 VWC. With W (each port's p01–p99 scaling), W = 0.10 is a different
   moisture state. Where the fixed optimum should sit on W needs a decision.
2. **Shape-free multipliers on W (1f, 2d P2).** Script 31 bins VWC in 0.02 steps, with the
   reference bin at 0.10. The W-scale bin width and reference need a decision.

Settled without asking (stated in the READMEs):
- the Rsoil c4 bound per Rule 6 from each series' own maximum (P0 reproduces production's 35);
- GPPmax = global maximum over the production chamber days (Rule 4);
- Rule 13 applied to the ports actually used (P1/P2: paired ports).

---

## 2026-12-15 — Harmonised SWC index (Part 1) and chamber port pairing (Part 2) (START)

**Goal:** exploratory, no production change. Part 1 (`side_projects/harmonised_swc/`): relative
wetness of RG82 (tower, regime-split scaling) and the met station, index variants H, R, M,
comparisons, Reco refits with Part A settings and a W-grid threshold, and shape-free
multipliers for H. Part 2 (`side_projects/chamber_port_pairing/`): port map check, three daily
chamber series (P0 production, P1 paired, P2 paired relative wetness), Rsoil refits with 14
settings, and shape-free multipliers for P1/P2.
Prompt: `logs/prompts/2026-12-15_harmonised-swc-port-pairing.md`.

**Branch:** `bug-fixes`. **HEAD:** `47fb464`.

**Open items from `next_steps.md`:** SWC5 whole-percent resolution (methods); SWC15/SWC30 2020
and 2016 30 cm flagged; scripts 32/33 not rerun; figure approvals; merge to master (PI only).

---

## 2026-12-15 — Met-station series: Part B series (3) and Part C2 (END)

**What changed and why:** Part B and Part C of the 15 Dec decisions prompt are finished with
Russ Scott's met-station file. Exploratory only; no production script or output changed.
- **File:** taken from `origin/data-transfer` with `git show`. The branch was not merged.
  `data/external/` was added to `.gitignore` (commit `912089f`, alone), and `git check-ignore`
  confirms the file is ignored. The file is not committed.
- **Reading:** one sheet, 368,208 half-hourly rows, 2004–2024, complete 30-min stamps. 20
  missing at 5 cm and 34 at 15 cm; no sentinels. All 1,419 half-hours below 1% at 5 cm are in
  2006.
- **Stamps are interval end.** Against SWRC KNMet (interval end), 30-min changes correlate best
  at lag 0 (0.35, against 0.17/0.18 at ±30 min). Of 62 wetting fronts, 31 coincide at the same
  stamp, against 11 at −30 min and 5 at +30. The first row (2004-01-01 00:00) is missing.
- **Not KNMet:** KNMet ≈ 4.06 + 0.468 × met (R² 0.94); KNMet averages 3.0 points lower.
- **B2:** production − met averages −3.0 points outside 2017-03 to 2018-12 and −6.1 inside;
  rescaled − met −4.0 inside. By year, production − met is −0.6 to −2.7 in 2013–2016 and −5.2 to
  −6.6 in 2017–2020.
- **B3:** own days = common days = 2,898 for every series, so the two sets of fits are
  identical. With the met series, CV RMSE is: P-NP 0.315, SWC threshold 0.335 (nested; cutoff
  0.23, folds 0.13–0.23), Mean 0.340. No parameter is at a bound.
- **C2:** Reco plots 01–03 with the met series, in `review/MoistureFunction_2026-12-15/metstation/`.
  Form (b) has θ = 0.227 for All, with the lowest AIC (−6379 against −6305 for c). Pulse-day
  multipliers are not monotonic.

**Raw data check:** the first output listed missing half-hours with their values from the file.
I changed it to stamps and flags only before committing (`74cf35f`), so no raw values from the
met file are committed.

**Commits (all pushed)**
- Docs:
  - `e1fbc6d`: start entry and prompt;
  - `4fa7c4f`: C README;
  - `46eefa1`: B README;
  - this entry plus `next_steps.md`.
- `.gitignore`: `912089f`.
- Code:
  - `0cae5c2`, `74cf35f`, `ca3f570`: the Part B script;
  - `35e97d5`: script 31 `MF_RECO_SWC_CSV` option, default unchanged.
- Outputs:
  - `1c19b28`, `943717a`: Part B;
  - `1b01e77`: C2.

**Scripts run:** `side_projects/swc5_treatments/01_swc5_treatments.R` (final at `ca3f570`);
`R/31_moisture_function_diagnostics.R` with `MF_OUT` and `MF_RECO_SWC_CSV` at `35e97d5`.

**Parameters at a bound**
- B3: none.
- C2 exploratory: NonPulse and the excl.-2017–2019 subset, form (b) θ = 0.30 (bound).

**Decisions left for the PI:** none raised; figure approvals and the merge to master remain.

---

## 2026-12-15 — Met-station series: Part B series (3) and Part C2 (START)

**Goal:** fetch Russ Scott's met-station workbook from `origin/data-transfer` (not merged),
gitignore `data/external/`, read it (time convention, gaps, sentinels), add it as series (3) in
`side_projects/swc5_treatments/` (B2, B3; own days and common days), and rerun Reco plots 01–03
of script 31 with it (`review/MoistureFunction_2026-12-15/metstation/`). Exploratory; no
production change. Prompt: `logs/prompts/2026-12-15_metstation-series.md`.

**Branch:** `bug-fixes`. **HEAD:** `ad98d4c`.

**Open items from `next_steps.md`:** met-station file for B series (3) and C2 (this session);
SWC5 whole-percent resolution (methods); SWC15/SWC30 2020 and 2016 30 cm flagged; scripts 32/33
not rerun; figure approvals; merge to master (PI only).

---

## 2026-12-15 — Implementing the PI decisions of 15 Dec (END)

**What changed and why:** the PI decisions of 15 Dec were implemented in production (Part A).
Two exploratory pieces followed (Parts B and C).
- **Part A**, report `review/decisions_2026-12-15.md`:
  - n uncapped everywhere.
  - Reco moisture form (SWC/0.10)^a, with 20-start fits.
  - Reco SWC cutoff selected from the data, with nested CV.
  - Rsoil ≥ 2 ports per day.
  - SWC15/SWC30 mask and 2019 offsets.
  - CLAUDE.md: model description, Rules 2, 6, 12 and 13, metric tables.
- **Part B** (`side_projects/swc5_treatments/`): production and rescaled SWC5 compared, and Reco
  refitted with each. Series (3) (met station) is not done: the file is missing.
- **Part C1** (`review/MoistureFunction_2026-12-15/`): script 31 rerun on the Part A data. C2 is
  not done (same missing file).

**PI answers during the session:** remove all n caps (Rsoil included); subtract the 2019
offsets over the whole span (15 cm all of 2019; 30 cm to END 2019-08-27 23:30); start the
SWC15/SWC30 mask at END 2018-08-06 21:30; run Part B with series (1) and (2) only.

**Interpretations stated in the report and the rules:**
- A3 is applied to days with Rsoil: 0-port days are left as before, and exactly the 2 required
  days are dropped.
- 07 and 07b use multi-start fits.
- Figure labels now read "SWC threshold", and the Fig 5 band follows the selected cutoff.

**Commits (all pushed)**
- Docs:
  - `6170ccb`: start entry and prompt;
  - `3476949`: questions;
  - `877d6b9`: CLAUDE.md rules and SESSION_LOG;
  - `c00efbe`: Part A report;
  - `840c610`: CLAUDE.md metric tables;
  - `a762937`: missing-file entry;
  - `3d33023`: C3 README;
  - `4aff6d1`, `7e1efa4`: B4 README;
  - this entry plus `next_steps.md`.
- Code:
  - `4635a58`: Rsoil n caps;
  - `ea2ba81`: Reco form (c), n, cutoff;
  - `032ec2e`: ports rule;
  - `b680241`: SWC15/SWC30;
  - `1023fb2`: figure labels;
  - `7f443db`: 14 writes SEs;
  - `08841e3`: Fig 5 caption;
  - `7939e53`: 31 output folder;
  - `d3575a0`: Part B script.
- Outputs:
  - `a2f1b5d`: Part A tables and figures;
  - `4cac22e`: C1;
  - `8718dac`: B.

**Scripts run**
- Before baseline at `3476949` (code stashed): `run_all.R`, 106–120, 19 and 30. It reproduced
  the committed outputs byte for byte.
- After, at `877d6b9`: the same sequence minus 109.
- 14 alone at `7f443db` (SE columns only; the other columns were checked identical).
- 111 alone at `08841e3`.
- 31 with `MF_OUT` at `7939e53`.
- The Part B script at `d3575a0`.

**Checks**
- A3 drops exactly 2018-06-18 and 2018-06-26 (1,074 → 1,072 summary rows).
- A4:
  - 15 cm 2019 is within ±0.05 of RG82;
  - 30 cm 2019 is 0.0 or −0.1 from RG82;
  - 2017–2018 at 15 and 30 cm is still exactly equal to RG82;
  - SWC5 has 0 mismatches.
- The 07 nested CV (0.309, folds 0.09–0.13) equals script 30's form (c) grid run.
- Part B series (1) reproduces production 07/07b exactly.

**Results (headline)**
- Reco CV RMSE: P-NP 0.302 < SWC switch (0.11, nested) 0.309 < Mean 0.326.
- Rsoil CV RMSE: switch 0.247 (nested) < P-NP 0.270 ≈ Mean 0.271 (995 days).

**Parameters at a bound**
- Reco (form c): none.
- Rsoil: Thr_low c4 = 35 (as before); style 13 NonPulse c4 = 0.
- 12_13: All and Pulse c4 = 35.
- Phase 3 / 31 exploratory: Rsoil form (c) a = 0; form (b) k at its bound.

**Left for the PI:** the met-station file (B series 3, C2); figure approvals; merge to master.

---

## 2026-12-15 — Decisions implementation: Part A done; met-station file missing (FAILURE / PLAN CHANGE)

**Part A complete and pushed:** code `4635a58`, `ea2ba81`, `032ec2e`, `b680241`, `1023fb2`,
`7f443db` (14 writes SEs), `08841e3` (Fig 5 caption); CLAUDE.md `877d6b9`, `840c610`; outputs
`a2f1b5d`; report `c00efbe` (`review/decisions_2026-12-15.md`).

**Failure:** Russ Scott's met-station file `data/external/met_station/metsoilmoistureWkg.xlsx`
does not exist. The folder `data/external/met_station/` is absent, and a Spotlight search of the
whole disk finds no file named metsoilmoisture*. Part B series (3) (B1–B3) and Part C2 need it.

**Plan:** do Part C1, which does not need the file, then ask the PI whether to wait for the file
or run Part B with series (1) and (2) only.

---

## 2026-12-15 — Decisions implementation: PI answers; Part A code committed (PLAN CHANGE)

**PI answers to the four questions:** remove every n cap (Reco and Rsoil); subtract 2.00 (15 cm)
over END 2019-01-01 00:00 to 2019-12-31 23:30 and 6.00 (30 cm) over END 2019-01-01 00:00 to
2019-08-27 23:30; start the SWC15/SWC30 mask at END 2018-08-06 21:30.

**A3 interpretation:** a literal "fewer than 2 ports" also removes 63 chamber days with no Rsoil at
all (0 ports; already excluded from every Rsoil fit). The rule is applied to days with Rsoil, so
it drops exactly 2018-06-18 and 2018-06-26, as the prompt requires. Stated in Rule 13.

**Fitting:** 07 and 07b now use 20-start multi-start fits (the start ranges and bounds of script 30)
so that the grid search and the P-NP fits do not depend on one start.

Code commits: `4635a58` (A1 Rsoil n), `ea2ba81` (A1/A2/A5 Reco), `032ec2e` (A3), `b680241` (A4),
`1023fb2` (figure labels and captions). CLAUDE.md (A6) in the next commit.

---

## 2026-12-15 — Decisions implementation: stopped for PI questions before Part A edits (PLAN CHANGE)

Reading the code and checking SWC15/SWC30 against RG82 (half-hourly, joined on TIMESTAMP_END)
raised four points the prompt does not settle. No code has been changed.

1. **n caps.** n ≤ 1 in 07, 07b and 30 (Reco). n ≤ 5 in 12_13, 14 (both bound styles), 13
   (not in the pipeline) and 30 (Rsoil). A1 says remove "the upper bound of 1"; A6 says Rule 6
   becomes "no upper bound on n". Whether the Rsoil cap of 5 also goes is unclear.
2. **15 cm, 2019:** no exactly constant offset. The tower reports 0.1 %, RG82 0.01 %; tower −
   RG82 lies in [1.95, 2.05] at all 17,370 paired half-hours (END 2019-01-01 00:30 to
   2019-12-31 23:00); tower = round(RG82 + 2, 1) at 94.7 % of them.
3. **30 cm, 2019:** tower − RG82 = 6.0 at 10,338 and 5.9 at 1,129 paired half-hours (both series
   0.1 % resolution), END 2019-01-01 00:30 to 2019-08-27 23:30; the 5.9 cases are scattered (no
   run longer than 3). Tower 30 cm is missing after END 2019-08-27 23:30 in 2019.
4. **Mask window start (A4 i):** RG82 15/30 cm is withheld from END 2018-08-06 21:30, but the
   window starts at END 2018-08-07 00:00. Tower 30 cm has 5 half-hours in between, including a
   28 % spike at END 2018-08-06 21:30 (neighbours 12–13 %). Tower 15 cm is already missing then.

Asking the PI before editing.

---

## 2026-12-15 — Implementing the PI decisions of 15 Dec (START)

**Goal:** Part A (production): remove the n upper bound; Reco moisture term (SWC/0.10)^a;
Rsoil ≥ 2 ports per day; SWC15/SWC30 masking and 2019 offsets; data-selected Reco threshold
(nested CV); CLAUDE.md rules; one full rerun; `review/decisions_2026-12-15.md`. Part B
(exploratory, `side_projects/swc5_treatments/`): three SWC5 treatments compared, for Russ Scott.
Part C (exploratory): moisture-form diagnostics rerun into `review/MoistureFunction_2026-12-15/`.
Prompt: `logs/prompts/2026-12-15_decisions-implementation.md`.

**Branch:** `bug-fixes`. **HEAD:** `6a8f757`.

**Open items from `next_steps.md`** (most addressed by this session):
- Moisture term form (item 8) and Reco threshold (item 9): decided, implemented here (A2, A5).
- Rsoil outlier days and the minimum-ports rule: decided (A3).
- SWC15/SWC30 problems: decided (A4).
- New bound hits after the SWC5 correction (above-15% n, P-NP NonPulse c4): addressed by A1/A2.
- Figure approvals; merge to master (PI only): not in scope.

---

## 2026-12-15 — SWC5 offset correction and full rerun (END)

**What changed and why:** the PI approved correcting the tower SWC5 +8.00 pp offset found by
the SWRC side project.
- Applied once, in `R/01_read_eddy.R`, to half-hourly SWC_1_1_1 before daily aggregation; the
  new column `SWC5_corrected` marks the records.
- Recorded as Scientific Rule 11 in CLAUDE.md, with the PI's text verbatim plus the timestamp
  convention. No other Scientific Rule changed.
- The full pipeline was rerun with all other settings unchanged.
- The report is `review/swc5_correction_2026-12-15.md`. `review/Sensitivity_DataMask/README.md`
  is marked superseded for SWC5.

**Plan change during the session:** the boundary check found that the window, read on
TIMESTAMP_START, leaves 1 offset record uncorrected (START 2017-02-28 23:30) and would lower
1 record with no offset (START 2018-12-31 23:30). I stopped and asked. The PI chose the
TIMESTAMP_END reading. As a result, the 2017-02-28 daily SWC5 becomes 3.667, a departure from
item 4's "leave 4.56 as is" (in the report).

**Commits (all pushed)**
- `46c12ac`: start entry and prompt (docs)
- `c601d2f`: plan-change entry, boundary-check stop (docs)
- `abb1458`: fix, the SWC5 correction in `01_read_eddy.R`
- `f3e1328`: CLAUDE.md Rule 11 and the window-decision entry (docs)
- `58601cd`: regenerated Reco tables, Phase 3 tables and figures, with `.meta.json` (outputs)
- `3c64291`: report and the Sensitivity_DataMask superseded line (docs)
- `f04078a`: CLAUDE.md Reco metric table and c4 bound note (docs)
- this entry plus `next_steps.md` (docs)

**Scripts run**
- Before, at `c601d2f`: `run_all.R`, 106–120, 19 and 30. This reproduced every committed
  output byte for byte. 109 also regenerated the retired Fig 4a single-panel files; I deleted
  them, and 109 was left out of the after run.
- After, with R/ at `abb1458`: `run_all.R`, then 106–108, 110–120, 19 and 30.

**Checks**
- Corrected SWC5 equals RG82 5 cm at all 69,728 matched half-hours, 2016–2019 (0 mismatches);
  32,052 half-hours changed.
- END − START = 30 min on every row, with no duplicate stamps.
- Rsoil outputs (12_13, 14) are identical before and after (they use chamber VWC).

**Results** (report sections 4–9)
- 216 Reco days moved from ≥ 15% to < 15% (48 in 2017, 168 in 2018).
- CV RMSE: P-NP 0.319 → 0.304; 15% switch 0.330 → 0.305; Mean 0.362 → 0.355.
- RMSE: P-NP 0.303 → 0.297; 15% switch 0.314 → 0.302.
- Pulse share: observed 63.5%; P-NP 63.7%; 15% switch 59.1%.
- The Rsoil threshold (0.13) and its fold choices (0.14, 0.13, 0.13, 0.13) are unchanged.

**Parameters at a bound**
- c4_max (computed from the data, Rule 6) is now 28.13 (was 26.24).
- At a bound after the correction: below-15% c4 (28.13, as before); above-15% n (1, new); P-NP
  NonPulse c4 (28.13, new).
- Rsoil is unchanged: Thr_low c4 = 35.

**Decisions left for the PI** (stated in the report; no recommendation made)
- The new bound hits.
- The exploratory Reco grid cutoff now selects 0.11 (before 0.17).
- SWC15/SWC30 are not corrected.
- Scripts 31–33 were not rerun.
- Earlier open items are unchanged: Rsoil outlier days, moisture term form, Reco threshold,
  figure approvals, merge to master.

---

## 2026-12-15 — SWC5 offset correction: PI chose the window convention (PLAN CHANGE)

The PI chose to match the offset exactly: the window is read on `TIMESTAMP_END`
(END 2017-03-01 00:00 to 2018-12-31 23:30 = START 2017-02-28 23:30 to 2018-12-31 23:00).
Consequence: the 2017-02-28 daily SWC5 becomes 3.667 (not 4.56 as item 4 expected), because
its 23:30 half-hour is in the offset. This departure from item 4 will be listed in the report.
Recorded as Scientific Rule 11 in CLAUDE.md (PI text verbatim plus the convention).

---

## 2026-12-15 — SWC5 offset correction: stopped at the boundary check (PLAN CHANGE)

**What happened:** item 3 (boundary check, before any code change) found that the approved
window does not line up exactly with the offset under the pipeline's timestamp convention.
- `R/01_read_eddy.R` dates records by `TIMESTAMP_START`. SWRC stamps are interval ends, and
  tower = RG82 exactly when joined on `TIMESTAMP_END` (69,728 matched half-hours, 2016–2019).
- The +8.00 pp offset starts at the record with START 2017-02-28 23:30 (END 2017-03-01 00:00).
  The last offset record with data is START 2018-12-31 00:30. START 2018-12-31 01:00–23:00 is
  missing. START 2018-12-31 23:30 (first row of the 2019 file, 12.5%) has no RG82 value, but the
  rows after it equal RG82 with no offset.
- **Window read on TIMESTAMP_START** (literal reading): 1 mismatch, at the start edge
  (START 2017-02-28 23:30 left at 11 against RG82 3). The START 2018-12-31 23:30 record would
  be lowered to 4.5, against 12.5 for the next half-hours. Daily values: 2017-02-28 stays 4.556
  (as item 4 expects); 2018-12-31 (n = 3) becomes 10.17.
- **Window read on TIMESTAMP_END:** 0 mismatches in 69,728 matched half-hours. But 2017-02-28
  becomes 3.667 (contradicting item 4's "leave 4.56 as is"); 2018-12-31 becomes 12.83.
- Either way 32,052 half-hours change.

Both discrepancies fall at the window edges, so per item 3 I stopped. No code, CLAUDE.md or
output has been changed. Waiting for the PI to choose the convention.

---

## 2026-12-15 — SWC5 offset correction and full rerun (START)

**Goal:** apply the PI-approved SWC5 correction (subtract 8.00 pp from 2017-03-01 00:00 to
2018-12-31 23:30, half-hourly, in `R/01_read_eddy.R`), record it in CLAUDE.md, check the window
boundaries against the SWRC rain gauge 82 record, rerun `run_all.R` and Figs 1–10 with all other
settings unchanged, and write `review/swc5_correction_2026-12-15.md` (before/after).
Prompt: `logs/prompts/2026-12-15_swc5-offset-correction.md`.

**Branch:** `bug-fixes`. **HEAD:** `12e70ac`.

**Open items from `next_steps.md`:**
- SWC5 offset (this session); SWC15/SWC30 problems (not corrected here, per the prompt).
- Rsoil outlier days and a minimum-ports rule.
- Moisture term form (item 8) and Reco threshold (item 9).
- Figure approvals (Fig 6/8 combined, Fig 5 day counts, Figs 3–7 review items).
- Merge to master (PI only).

---

## 2026-12-15 — Side project: FLUXNET pulse-site inventory (END)

**What changed and why:** a read-only inventory of the FLUXNET Shuttle snapshot (20 Sep 2026)
for the Scott and Litvak sites, in `side_projects/fluxnet_pulse_sites/01_inventory/` only (script,
README, 8 item CSVs, `.meta.json` beside each). No production script, output, table, figure or
Scientific Rule was changed. `next_steps.md` gained one pointer line. The FLUXNET repository
(`~/Research/R/fluxnet-annual-2026`, commit `b989555`) was only read; nothing was copied from it,
and its `git status` is unchanged. Its DuckDB was opened read-only through its own renv library;
nothing was installed.

**Findings**
- **Sites:** 14 sites in the snapshot have Scott or Litvak as PI, exactly the 14 listed. No 15th
  site appears in this snapshot, in the BIF team rows, or in any of the 28 snapshots in that
  repository.
- **Files:** all 14 sites are `v1.3_r1`, with DD, MM and YY only. HH is not present locally
  (the zips were deleted after extraction). No site has raw `P`; only `P_F` and `P_ERA`.
- **Litvak sites** (Mpj, Seg, Ses, Vcm, Vcp, Wjs): no TS or SWC variables at any resolution.
- **US-Whs:** every VUT column (NEE, RECO, GPP) is empty; CUT is populated.
- **Partitioning:** US-MtB and US-Vcm have no DT partitioning.
- **SWC_F_MDS_1:**
  - Whole-number in 2008–2018 at both US-Wkg and US-Whs.
  - US-Wkg floor step in 2017–2018 (the +8 pp offset).
  - US-Whs has one day at 177% (2024-12-07).
  - US-SRM 2017–2018 is mostly gap-filled, with a repeating plateau.
  - US-CMW's only SWC probe is at 65 cm, and its floor shifts +2 pp from 2016.
- **US-SRG:** TS_F_MDS_1 is gap-filled in 2017–2024.
- **DD units:** RECO and GPP are `gC m-2 d-1` at all sites.

**Commits (all pushed)**
- `dfb2062`: start entry and prompt (docs)
- `0d42c09`: `side_projects/fluxnet_pulse_sites/01_inventory/01_inventory.R`
- `3d2121e`: README, 8 CSVs, 9 `.meta.json` files (docs)
- `5b8e2f5`: README corrections (docs)
- this entry plus the `next_steps.md` pointer (docs)

**Failure during the session:** the README check found errors:
- ONEFlux versions: 1 site used 1.3.6-rc, not 3.
- Several P_F "otherwise" bounds were too low.
- The US-SRG TS_1 wording was wrong for 2016 and 2025.

My correction script stopped on a text-match error without writing anything. But the same shell
command went on to commit and push, so `3d2121e` holds the uncorrected README. `5b8e2f5` fixes it.
The CSVs were not affected.

**Scripts run:** `01_inventory.R`. Development runs came before the script commit; the
committed outputs are from `0d42c09` (`git diff 0d42c09` on the script is empty).

**Checks**
- The whole-number test matches the known US-Wkg resolution (2008–2018 score 0.81–0.91; 2019 on
  0.03–0.09).
- On every QC = 0 day at every site, P_F equals P_ERA.
- README figures were checked against the CSVs.
- No raw data are staged.

**Parameters at a bound:** none (no model fitting).

**Decisions left for the PI** (README, "Choices that need a PI decision"; no recommendation
made):
1. How to define a "measured" day from DD QC; HH would be needed for an exact count.
2. Whether CUT may stand in for the empty VUT at US-Whs.
3. The SWC screening thresholds (they miss the US-CMW shift and the US-SRM plateau).
4. US-CMW's 65 cm-only SWC.

---

## 2026-12-15 — Side project: FLUXNET pulse-site inventory (START)

**Goal:** read-only inventory of the FLUXNET Shuttle snapshot (20 Sep 2026) in
`~/Research/R/fluxnet-annual-2026` for 14 named southwestern sites plus any other site with
Russ Scott or Marcy Litvak as PI. Outputs go to `side_projects/fluxnet_pulse_sites/01_inventory/`
(CSVs, README, `.meta.json`). No model fitting, no site recommendations, no data copied,
the FLUXNET repository is not modified. Prompt: `logs/prompts/2026-12-15_side-fluxnet-inventory.md`.

**Branch:** `bug-fixes`. **HEAD:** `5811118`.

**Open items from `next_steps.md`** (unchanged by this session):
- SWC5 offset decision (now with the exact +8 pp period, 2017-03-01 to 2018-12-31, from the SWRC check); SWC15/SWC30 problems.
- Rsoil outlier days and a minimum-ports rule.
- Moisture term form (item 8) and Reco threshold (item 9).
- Figure approvals (Fig 6/8 combined, Fig 5 day counts, Figs 3–7 review items).
- Merge to master (PI only).

---

## 2026-12-15 — Side project: SWRC soil moisture check of the SWC5 offset (END)

**What changed and why:** an independent check of the suspected tower SWC5 offset, in
`side_projects/swrc_soil_moisture/` only (script, README, tables, three figures,
`.meta.json` files). No production script, output, table, figure or Scientific Rule was
changed. `next_steps.md` gained one pointer line.

**Data:** SWRC DAP file server (`https://www.tucson.ars.ag.gov/metDAP/`), reached in about 5 minutes.
- Kendall met station soil files (`ks15`–`ks19`: SM5 and SM15, ThetaProbe, 3 m from the
  tower).
- Rain gauge 82 files (`rg82vt*`: 5, 15 and 30 cm, Hydraprobe, 85 m away).
- No 2020 files exist for either, so the comparison covers 2016–2019.
- Saved in `side_projects/swrc_soil_moisture/data/external/swrc/` (gitignored, not
  committed).

**Answer to "does the independent record show the step seen in SWC_1_1_1?": No.**
- The Kendall met 5 cm May–June floor is 4.6–5.8% every year, against 9.3 and 9.5% on the
  tower in 2017 and 2018.
- The tower 5 cm series is the SWRC rain gauge 82 record with exactly +8.00 pp added from
  2017-03-01 00:00 to 2018-12-31, and identical otherwise.
- That sensor dropped by about 8 pp relative to Kendall met on the afternoon of 2017-02-28,
  so the tower step relative to the independent sensor falls at 2019-01-01 (−8.05 pp), not
  at 2017-03-01 (−0.07 pp).
- At 15 and 30 cm the tower also equals RG82, except:
  - the SWRC archive has no RG82 15 and 30 cm data for 2018-08-07 to 2018-12-31 (the
    implausible tower months);
  - the tower is RG82 +2 (15 cm) and +6 (30 cm) in 2019;
  - in 2016 the tower 30 cm series is not RG82.
- The 2017-02-28 glitch (4.56 vs 11.0) is the mean of 9 non-missing half-hours at the
  sensor drop; FLUXNET's 11.0 is gap-filled.

**Commits (all pushed)**
- `badf435`: start entry and prompt (docs)
- `58fc9ba`: `side_projects/swrc_soil_moisture/01_compare_swrc_tower.R`
- `b188998`: README, 8 tables, 3 figures, 11 `.meta.json` files (docs)
- this entry plus the `next_steps.md` pointer (docs)

**Scripts run:** `01_compare_swrc_tower.R`, from the committed version (`58fc9ba`) for the
committed outputs. Earlier runs during development failed on SWRC file-format differences
(end-of-file marker line; the 2018 files are comma-separated); these were fixed before the
script commit. I did not log those failures as they happened.

**Checks**
- The 5 cm segments cover all 69,728 matched half-hours.
- `git diff 58fc9ba` on the script is empty.
- No raw data are staged.
- Read-only access to the FLUXNET annual repository (Step 0).

**Parameters at a bound:** none (no model fitting).

**Decisions left for the PI** (README section 6; no recommendation made):
1. The exact offset period, 2017-03-01 to 2018-12-31, differs from the V2 mask (to
   2019-03-31).
2. Which 2017–2018 value is right is not settled. Against Kendall met, raw RG82 reads about
   0–6 pp low and the +8 tower series about 2–8 pp high. The source of the +8 is
   undocumented.
3. The 15 and 30 cm offsets and gaps listed above.

---

## 2026-12-15 — Side project: SWRC soil moisture check of the SWC5 offset (START)

**Goal:** an independent check of the suspected tower SWC5 offset (March 2017 to March 2019)
against USDA-ARS SWRC soil moisture at Kendall, 2016–2020. All work is in
`side_projects/swrc_soil_moisture/`. No production script, output, table, figure or Scientific
Rule changes. Raw SWRC data go in `side_projects/swrc_soil_moisture/data/external/swrc/`,
which is gitignored. Prompt: `logs/prompts/2026-12-15_side-swrc-soil-moisture.md`.

**Branch / HEAD:** `bug-fixes` at `47585a5`, level with `origin/bug-fixes`.

**Step 0 (read-only, done before this entry):**
- The FLUXNET annual repo holds AmeriFlux FLUXNET v1.3 r1 (2004–2025, daily only; SWC is
  `SWC_F_MDS_1/2/3` only).
- `SWC_F_MDS_1` matches our `meanSWC5` (1452/1460 days within 0.05 pp; QC = 1 throughout).
  The suspect period is not corrected or flagged.
- No independent tower profile covers 2017–2018. `SWC_2_*` in our own 2019–2020 files
  starts 2018-12-31.

**Open items from next_steps.md:**
- Data decisions: SWC5 offset, SWC15/30 from late 2018, two Rsoil outlier days and a
  minimum-ports rule.
- Phase 3 decisions: moisture form, Reco threshold.
- Figure approvals: combined Figs 6/8, legend strip, Fig 5 day count.
- Architectural questions; merge to master.

---

## 2026-12-14 — Sensitivity to suspect data: SWC5 offset period and thin chamber days (END)

**What changed and why:** new exploratory script `R/33_sensitivity_data_mask.R` tests whether
the main results hold without the suspect data. Outputs are in `review/Sensitivity_DataMask/`
(README, tables, three V3 figures, a `.meta.json` per file). No data values, production
scripts, figure scripts or `final/figures` were changed. Dropping days departs from the fixed
analysis period (Rule 7); the README says this is acceptable only because the analysis is
exploratory.

**Masks:**
- V1 (≥ 3 ports) drops 2 chamber days, the two single-measurement outliers. A ≥ 2 rule drops
  the same 2 days, because no day has exactly 2 ports; ≥ 4 would drop 34.
- V2 drops 2017-03-01 to 2019-03-31 from all Reco fits: 22 months where the tower SWC5 monthly
  minimum exceeds the chamber minimum by > 2 pp; 2137 of 2898 Reco days remain. A 3.5 pp rule
  would end the period in Dec 2018.
- V3 = V1 + V2.

**Results**
- **Holds in every variant:**
  - Reco: P-NP is best by CV and AIC.
  - Rsoil: the SWC switch is best, then P-NP, then Mean.
  - P-NP alone reproduces the observed Reco pulse share (about 62–64%).
  - Every season's share ratio is above 1, and season timing explains about two-thirds of the
    annual excess.
  - Reco moisture is monotonic, and form (a) is worst.
  - Rsoil shows a hump near 0.12–0.14 with its curvature at the Rule 6 limit.
  - The Rsoil cutoff is 0.13 in every fold.
- **Changes:**
  - Without the offset period, Reco P-NP's CV lead over the 15% switch shrinks from 0.011 to
    0.002 (AIC gap still large).
  - The CV-selected Reco cutoff becomes unstable (folds 0.09–0.16), and the fixed 0.15
    cross-validates better than the selected cutoff.
  - Without the two single-port days, Rsoil CV RMSE falls 16–20%, and P-NP's lead over Mean
    disappears (0.270 vs 0.271).
  - The spring share ratio falls from 1.40 to 1.23.

**Commits (all pushed)**
- `d5f7811`: start entry and prompt (docs)
- `fa8e3c5`: in-progress entry logging the Fig 9 V3 plotting failure (docs)
- `44c1481`: script 33
- `dea94a4`: outputs, README and 16 `.meta.json` files (docs)
- this entry plus next_steps.md (docs)

**Scripts run:** `R/33_sensitivity_data_mask.R`, twice (about 90 s each). The second run came
after the Fig 9 fix.

**Outputs:** `review/Sensitivity_DataMask/*` only.

**Checks and results**
- The V0 reproduction check passed: 51 of 51 against the Phase 3 metrics, 07, 07b and 14.
- V0 within-season shares match `pulse_share_by_season_pooled.csv` exactly.
- `git diff 44c1481` on scripts 30, 31, 33 and 116 is empty, so the outputs come from the
  committed code.
- All three figures were viewed after the fix.
- Every README number was checked against the tables. Two overstatements were corrected: the
  Reco free optimum is not always on a bound (θ = 0.264 in the V0 Mean model), and the Rsoil
  error drop is 16–20%, not 20%.

**Failure during session:** Fig 9 V3 drew no points (`colour = NA`). It was logged in
`fa8e3c5` at the time and fixed before the outputs were committed.

**Parameters at a bound (sensitivity fits only):**
- Reco, form (a): below-15% c4 in every variant; NonPulse c4 in V2 and V3 (P-NP).
- Reco, upper n bound (1): in the above-cutoff threshold-switch fits, at the nested-CV cutoff
  in every variant and at the fixed 0.15 cutoff in V2 and V3 (not in V0 and V1).
- Reco, form (b): θ on a bound in most fits.
- Rsoil, form (b): k at the Rule 6 limit in every variant.
- Rsoil, form (c): a = 0 in the V1 Mean model.
- Full list in `sensitivity_summary.csv`.

**Decisions left for the PI:** unchanged from the previous entry. The new results bear on:
- the Reco threshold: they weaken the case for 0.17;
- the minimum-ports rule: its practical effect is to drop the two outlier days;
- the SWC5 offset: the conclusions are robust, but the size of the P-NP advantage depends on it.

---

## 2026-12-14 — Sensitivity to suspect data (IN PROGRESS: failure logged)

- **Status:**
  - First full run of `R/33_sensitivity_data_mask.R` (uncommitted) completed in 88 s.
  - The V0 reproduction check passed: 51 of 51 checks against phase3_metrics.csv,
    metrics_RECO_15/PNP.csv and 14/params_metrics.csv. The within-season shares also
    match pulse_share_by_season_pooled.csv.
- **Failure:** figure `02_Fig9_pulse_share_V3.png` drew no points. `geom_point(colour = NA)`
  makes ggplot drop every row as missing; only the year labels appeared. The footnote also
  listed 2017 but not 2018, which has no days left after the mask.
- **Fix:** draw the points with a black outline, and list every year with fewer than 180
  days (including years with none). Rerun before committing. No other outputs are affected.
- **Masks as applied:**
  - V1 drops 2 days (2018-06-18 and 2018-06-26, each with 1 port). Minimums of 2 and 3 ports
    drop the same 2 days; a minimum of 4 would drop 34.
  - V2 drops 2017-03-01 to 2019-03-31 (22 months flagged at > 2 pp). With a 3.5 pp rule the
    period would end in Dec 2018.

---

## 2026-12-14 — Sensitivity to suspect data: SWC5 offset period and thin chamber days (START)

**Goal:** a sensitivity analysis (new `R/33_sensitivity_data_mask.R`, outputs in
`review/Sensitivity_DataMask/`) of whether the main results hold when the suspect data are
dropped. Variants: V0 baseline; V1 Rsoil days with ≥ 3 ports; V2 tower SWC5 offset period
masked from fits that use tower SWC5; V3 = V1 + V2. No data values, production scripts,
figure scripts or final/figures change. Dropping days departs from the fixed analysis
period (Rule 7); acceptable only as exploratory, as the PI's prompt states.
**Branch:** `bug-fixes` (pulled; up to date) · **HEAD:** `31fb0f0`
**Prompt:** `logs/prompts/2026-12-14_sensitivity-data-mask.md`

**Open items carried in:**
- The suspected SWC5 offset (Mar 2017 – Mar 2019) and the SWC15/30 problems.
- The two single-measurement Rsoil days.
- Moisture form and Reco threshold decisions.
- Approval of the combined Figs 6 and 8.
- Fig 5 day set.
- Merge to master.

**Plan:**
1. Tabulate chamber ports per day.
2. Write script 33, reusing the engine of 30 and 31 unchanged.
3. Check that V0 reproduces the existing metrics; stop and log if it does not.
4. Run V1–V3 and the three figures, then write the README.
5. Commit the script, then the docs (outputs and README), each pushed.

---

## 2026-12-14 — Moisture-function diagnostics, data checks and figure fixes (END)

**What changed and why**
- **C, data checks (new `R/32_data_checks_swc_outliers.R`):**
  - The Fig 5 "stripes" are 57 runs (401 days) of flat daily SWC5. All 44 runs in 2013–2018
    come from whole-percent sensor resolution, 22 are real dry floors (≤ 6%; the 2019–2020 runs
    are at fine resolution), and one run (Dec 2017, 3.6 days of identical values) is a
    suspect stuck sensor.
  - The raw files have no QC or gap-fill flags for SWC.
  - **New finding:** a suspected tower SWC5 offset from about Mar 2017 to Mar 2019. The dry
    floor is 9–10% against 4–6% elsewhere and on the chamber probes (tower minus chamber +4.8
    and +5.4 pp in 2017 and 2018). SWC15 and SWC30 look implausible from late 2018.
  - The two Rsoil outlier days (18 and 26 Jun 2018) are each a single measurement from one port.
  - Flagged only; no data were changed.
- **B, moisture-function evidence (new `R/31_moisture_function_diagnostics.R`, reusing the
  engine of script 30 unchanged; plots 01–05):**
  - Reco is monotonic in the shape-free bins and the raw data, and more so without the
    offset period.
  - Rsoil has a hump near 0.12–0.16 that survives dropping SWC > 0.20 and the outliers, but
    its curvature sits at the Rule 6 limit.
  - The selected threshold does not move with the form (Reco 0.17, Rsoil 0.13).
  - The README presents this evidence without choosing a form.
- **A, figure fixes:**
  - Fig 5 has panel titles, no row labels, open symbols for flat-run days, and a revised
    caption.
  - New combined figures: Fig 6 (residuals, 119) and Fig 8 (2 × 2, cumulative residual in
    g C m⁻², 120).
  - Fig 9: the legend is at the top right of panel b, with year labels on every point.
  - Fig 2: the legend sits above panels a and b.
  - Fig 4b: the outlier days are circled and dated, and R² keeps two decimals.
  - Production model scripts (07, 07b, 12_13, 14) are untouched.

**Commits (all pushed to `origin/bug-fixes`)**
- `df4ccf4`: start entry and prompt (docs)
- `5ceb5f7`: new analysis scripts 31, 32
- `4f105ce`: figure-script fixes (108, 110, 111, 116) and new 119, 120
- `96c82d2`: regenerated figures (Figs 2, 4, 5, 9; new combined Figs 6 and 8)
- `e5eba1e`: review/MoistureFunction outputs, README and 22 `.meta.json` files (docs)
- this entry plus next_steps.md (docs)

**Scripts run:** 32, then 31, then 111, 119, 120, 116, 108 and 110. `run_all.R` was not
rerun, because no pipeline or model script changed.

**Outputs regenerated:**
- `final/figures`: Fig2, Fig4, Fig5, Fig9 (png and caption); new Fig6_Residuals_combined and
  Fig8_ModelPerformance_combined.
- `review/MoistureFunction/*`.

**Checks and results**
- Both pulse definitions in use (`max_pulse_duration > 0` and `days_since_rain_event <
  max_pulse_duration`) agree on all 2921 days. The Fig 5 vs Fig 7 count difference (1011 vs
  997) comes from Fig 7 using model-complete days only.
- Every regenerated figure was viewed. Fig 9 labels were checked against the data for
  correct attribution (an earlier diagonal placement was ambiguous and was removed).
- Script 31's form-(a) fits match the production AIC (Reco All −6045, Rsoil All −2176).
- Each README number was checked against its table; two slips were corrected (a run count
  and one wording).

**Problems during the session (all fixed before commit; no separate failure entries were
written at the time, which CLAUDE.md asks for):**
1. Script 32: a join error (duplicate `max_pulse_duration`).
2. Script 32: the offset bar leaked into every facet.
3. Script 31: bin counts were reported as 1 (a tibble scoping bug; the fits were unaffected).
4. Figure placement passes: Fig 5 legend fill; Fig 6 and Fig 9 legend overlap; Fig 9 label
   collisions.

**Parameters at a bound (diagnostic fits only; production fits unchanged):**
- Reco form (b): θ = 0.30 (upper) in NonPulse, Pulse, and All without the offset period.
- Rsoil form (b): k = 1 (Rule 6 limit) in All and Pulse, and in all four hump-influence
  variants.

**Decisions left for the PI**
1. The suspected SWC5 offset (Mar 2017 – Mar 2019) and the SWC15/30 problems: check the site
   record, then correct, exclude or caveat.
2. Whether to keep the two single-measurement Rsoil days, and whether to add a minimum
   ports-per-day rule.
3. The moisture form for Reco and for Rsoil (evidence in `review/MoistureFunction/README.md`).
4. The Reco threshold (0.15 vs the CV-selected 0.17).
5. Approve the combined Figs 6 and 8, and the legend-below placement.
6. Whether Fig 5 should use the 997 model-complete chamber days.
7. Merging to master (unchanged).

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
