# Rsoil moisture term with a free optimum: test against production (2026-12-16)

Test only; no production script or output changed. PI request 2026-12-16, Part 1
(`logs/prompts/2026-12-16_cleanup-and-freeze.md`).

- Script: `R/36_rsoil_free_optimum_2026-12-16.R`, run at commit `899313d`.
- Outputs: `review/rsoil_free_optimum_2026-12-16/`. Each file has a `.meta.json`.
- Inputs: the production chamber files (`out/derived/All_summary_chamber.csv`, `NonPulse_sum_chamber.csv`
  and `Pulse_sum_chamber.csv`; port-paired VWC, Rule 20). There are 992 days, 381 of them pulse days.

## What was fitted

| | Production (`fixed`) | Test (`free`) |
|---|---|---|
| Moisture term | 1 − c4 (0.10 − SWC)² | 1 − c4 (θ − SWC)², θ ∈ [0.05, 0.25] |
| c4 bounds | [−35, 30.09] | [−35, K(θ)], K(θ) = 1/max((θ − SWC)²) over the 992 observed daily SWC values (Rule 6 at the fitted θ) |
| Other parameters | Fref [0, 5], b4 [0, 0.2], n [0, ∞) | same |

The remaining settings are the same in both runs and follow script 14 with bounds style "12", the production
headline:
- GPPmax is the global maximum (Rule 4).
- Each fit uses 30 random starts with seed 2025.
- Mean and P-NP are cross-validated by warm-start leave-one-year-out (LOYO) refits.
- The threshold switch is cross-validated by nested LOYO: the cutoff is re-selected inside each fold from the grid
  0.05–0.30 on chamber VWC, with at least 20 days on each side.
- P-NP uses rainfall-event labels (Rule 1); the threshold switch uses chamber VWC (Rule 2).

**Reparametrisation of c4.** To keep the Rule 6 bound exact while θ moves, the free fit uses
c4 = −35 + (K(θ) + 35)·s with s ∈ [0, 1]. The reported c4 and its standard error are on the c4 scale. The SE comes
from the delta method on vcov(s, θ). "c4 at a bound" means s = 0 (c4 = −35) or s = 1 (c4 = K(θ)).

**Check:** the fixed run reproduces production 14 (`params_metrics.csv`, Bounds 12) on all 9 quantities, to
< 1e-16 (`production_reproduction_check.csv`). The quantities are the RMSE, CV and AIC of Mean, P-NP and threshold,
the cutoff, and the Mean c4.

## Metrics (all 992 days)

| Model | Optimum | k | RMSE | R² | MBE | AIC | CV RMSE | Cutoff (fold cutoffs) | Pulse share pred (obs 0.483) | Parameters at a bound |
|---|---|---|---|---|---|---|---|---|---|---|
| Mean | fixed 0.10 | 4 | 0.231 | 0.798 | 0.0035 | −2899.3 | 0.218 | | 0.465 | none |
| Mean | free | 5 | 0.221 | 0.814 | 0.0056 | −2983.7 | **0.227** | | 0.489 | none |
| P-NP switch | fixed 0.10 | 8 | 0.221 | 0.814 | 0.0053 | −2975.0 | 0.217 | | 0.485 | none |
| P-NP switch | free | 10 | 0.198 | 0.852 | 0.0061 | −3196.7 | 0.203 | | 0.486 | NonPulse c4 (−35); Pulse c4 (= K(θ)) |
| Threshold switch | fixed 0.10 | 9 | 0.181 | 0.876 | 0.0042 | −3372.3 | 0.191 (nested) | 0.11 (2017 0.13, 2018 0.11, 2019 0.14, 2020 0.11) | 0.484 | none |
| Threshold switch | free | 11 | 0.177 | 0.881 | 0.0043 | −3415.5 | 0.186 (nested) | 0.10 (2017 0.11, 2018 0.10, 2019 0.10, 2020 0.10) | 0.483 | below c4 (−35); above c4 (= K(θ)) |

- Columns: MBE = mean(pred − obs). AIC = n·log(RSS/n) + 2k on the 992 days. Pulse share = Σ pred on pulse days /
  Σ pred, against the observed share of 0.483.
- k: the switches count both components; the threshold switch also counts its cutoff.
- AIC compares within this table only.
- Mean and P-NP CV are warm-start LOYO. The threshold CV is nested.
- In the free nested CV, the 2018 fold's below-cutoff θ sits at its upper bound, 0.25
  (`threshold_nested_cv_folds.csv`).

## Parameters (SE in brackets)

| Model | Optimum | Fref | c4 | c4 bound K(θ) | b4 | n | θ | Min. moisture term over observed SWC | At bound |
|---|---|---|---|---|---|---|---|---|---|
| Mean | fixed | 0.955 (0.045) | 7.35 (3.32) | 30.09 | 0.0357 (0.0016) | 0.291 (0.011) | 0.10 | 0.756 | |
| Mean | free | 0.715 (0.035) | 36.25 (3.65) | 52.27 | 0.0455 (0.0016) | 0.492 (0.030) | 0.144 (0.004) | 0.307 | |
| NonPulse | fixed | 1.198 (0.044) | −32.65 (9.79) | 30.09 | 0.0314 (0.0012) | 0.186 (0.009) | 0.10 | 1 | |
| NonPulse | free | 1.220 (0.046) | −35.00 (10.05) | 34.35 | 0.0299 (0.0015) | 0.181 (0.009) | 0.112 (0.007) | 1 | c4 |
| Pulse | fixed | 0.712 (0.068) | 2.65 (5.14) | 30.09 | 0.0436 (0.0030) | 0.466 (0.042) | 0.10 | 0.912 | |
| Pulse | free | 0.454 (0.038) | 59.98 (6.62) | 59.98 | 0.0605 (0.0029) | 0.873 (0.089) | 0.155 (0.004) | 0 | c4 |
| Below cutoff | fixed (< 0.11) | 1.204 (0.055) | −25.44 (14.09) | 30.09 | 0.0280 (0.0015) | 0.225 (0.014) | 0.10 | 1 | |
| Below cutoff | free (< 0.10) | 1.270 (0.073) | −35.00 (32.32) | 31.37 | 0.0270 (0.0015) | 0.202 (0.012) | 0.104 (0.032) | 1 | c4 |
| Above cutoff | fixed (≥ 0.11) | 0.211 (0.016) | −1.24 (3.71) | 30.09 | 0.0831 (0.0024) | 1.914 (0.239) | 0.10 | 1 | |
| Above cutoff | free (≥ 0.10) | 0.238 (0.016) | 53.49 (9.92) | 53.49 | 0.0809 (0.0022) | 1.773 (0.198) | 0.163 (0.004) | 0 | c4 |

- SEs of parameters at a bound are not meaningful.
- The minimum moisture term is taken over all 992 observed SWC values, including values outside a component's own
  days. A minimum of 0 means c4 = K(θ): the term reaches zero at the observed SWC extreme farthest from θ.
- Negative c4 gives a U shape with a minimum at θ (term ≥ 1).

## Figure

![Shape-free multipliers with fixed and free optimum](rsoil_free_optimum_2026-12-16/shapefree_multipliers_fixed_vs_free.png)

The figure shows shape-free moisture multipliers for chamber VWC on all 992 days, using the evidence-report method
(`side_projects/common/shapefree_multipliers.R`): bins of 0.02 merged to at least 20 days, reference bin at 0.10.
Table: `shapefree_multipliers_P1.csv`.
- Green: production Mean-model term (θ = 0.10, c4 = 7.35).
- Orange: free-optimum Mean-model term (θ = 0.144, c4 = 36.25), divided by its value at 0.10 so both curves equal 1
  in the reference bin.
- The binned multipliers peak at 0.14–0.16 VWC (1.10–1.13).

## Results

- Mean, free optimum: the optimum is estimated at θ = 0.144 ± 0.004, and no parameter is at a bound. The fit
  improves (RMSE 0.231 → 0.221, AIC −84), but the LOYO CV RMSE is worse: 0.218 → 0.227.
- P-NP, free optimum: RMSE 0.221 → 0.198 and CV 0.217 → 0.203. Both components have c4 at a bound: NonPulse at −35
  (U shape around θ = 0.11) and Pulse at K(θ) (θ = 0.155).
- Threshold, free optimum: RMSE 0.181 → 0.177; nested CV 0.191 → 0.186. The cutoff is 0.10 (folds 0.10–0.11),
  against 0.11 in production (folds 0.11–0.14). Both components have c4 at a bound: below at −35, above at K(θ)
  (θ = 0.163).
- Pulse shares are within 0.465–0.489 in both runs, against 0.483 observed.
- Production numbers are unchanged; this report changes no production output.
