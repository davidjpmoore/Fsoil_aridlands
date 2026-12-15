# Chamber soil moisture paired by port (exploratory)

Part 2 of `logs/prompts/2026-12-15_harmonised-swc-port-pairing.md`. Results only; no
production change. Script: `01_port_pairing.R` (commit `5111449`). Outputs are in `results/`,
each with a `.meta.json`. The raw chamber file and the daily series table are not committed.

The raw file `data/KN_soil_resp17_20_longHead.csv` has 26,083 hourly records from 2017-01-01 to
2020-04-28. Each of 7 ports has Rsoil, VWC (fraction) and Tsoil columns.

**Dates follow production (08):** date = 1 January + round(DOY) − 1. Records after noon
therefore fall on the next calendar day. This is reported, not changed.

## 2a. Port map check (report only)

**Presence by port (records)** (`results/2a_presence_by_port.csv`):

| Port | Rsoil | VWC | Tsoil | All three | Rsoil without VWC | Rsoil without Tsoil | VWC and Tsoil without Rsoil | First date with data |
|---|---|---|---|---|---|---|---|---|
| 1 | 22708 | 25505 | 23295 | 20197 | 212 | 2480 | 2852 | 2017-01-01 |
| 2 | 22428 | 22564 | 20295 | 16461 | 3175 | 5395 | 3054 | 2017-01-01 |
| 3 | 23234 | 20300 | 19496 | 17360 | 4879 | 5830 | 1878 | 2017-01-01 |
| 4 | 19236 | 13883 | 13149 | 10885 | 7108 | 8024 | 1712 | 2017-01-01 |
| 5 | 17193 | 21666 | 19518 | 14776 | 561 | 2415 | 4733 | 2017-06-17 |
| 6 | 15112 | 21938 | 20487 | 13420 | 296 | 1662 | 7017 | 2017-06-17 |
| 7 | 12607 | 20167 | 19024 | 10279 | 1408 | 2326 | 8742 | 2017-06-17 |

**VWC response to rain** (`results/2a_rain_event_VWC_rise_*.csv`):
- **Events:** onset days with more than 5 mm after a day with 5 mm or less.
- **Rise:** the highest daily VWC on the onset day and the 2 days after, minus the day before.

| Port | Events with data | Median rise | Median rise of the other ports (same events) | Share of events rising ≥ 0.01 | r with the other ports' rise |
|---|---|---|---|---|---|
| 1 | 45 | 0.071 | 0.042 | 0.98 | 0.76 |
| 2 | 40 | 0.068 | 0.046 | 1.00 | 0.87 |
| 3 | 45 | 0.058 | 0.042 | 1.00 | 0.90 |
| 4 | 25 | 0.037 | 0.043 | 0.96 | 0.92 |
| 5 | 43 | 0.041 | 0.049 | 0.86 | 0.81 |
| 6 | 43 | 0.031 | 0.048 | 0.86 | 0.93 |
| 7 | 43 | 0.049 | 0.043 | 0.93 | 0.88 |

**Correlations between ports (daily means)** (`results/2a_cor_daily_VWC.csv`,
`results/2a_cor_daily_Tsoil.csv`):
- VWC: r = 0.90–0.98 between all pairs (lowest: ports 2 and 4, 0.897).
- Tsoil: r = 0.97–0.99.

**Each port's VWC range** (`results/2b_port_VWC_percentiles.csv`):

| Port | p01 | p99 |
|---|---|---|
| 1 | 0.035 | 0.248 |
| 2 | 0.030 | 0.242 |
| 3 | 0.015 | 0.247 |
| 4 | 0.049 | 0.252 |
| 5 | 0.053 | 0.193 |
| 6 | 0.028 | 0.156 |
| 7 | 0.071 | 0.234 |

**Does each port's Rsoil co-vary more with its own VWC/Tsoil than with other ports'?**
(`results/2a_Rsoil_own_vs_other_port_drivers.csv`, Spearman ρ over records). Two versions are
given: raw record values, and within-day anomalies (each record minus that port's daily mean).

| Driver | Values | Port(s) whose own sensor is the highest | Largest shortfall of own ρ below the best other port |
|---|---|---|---|
| VWC | raw records | port 5 only | port 7: −0.145 own vs +0.071 (port 2) |
| VWC | within-day | port 6 only | port 4: 0.614 own vs 0.711 (port 6) |
| Tsoil | raw records | port 7 only | port 4: 0.411 own vs 0.563 (port 7) |
| Tsoil | within-day | port 3 only | port 4: 0.639 own vs 0.724 (port 6) |

The full 7 × 7 matrices are in `results/2a_spearman_Rsoil_vs_*.csv`.
- **Raw records:** Rsoil–VWC ρ is weak (|ρ| ≤ 0.17).
- **Within-day anomalies:** Rsoil–VWC ρ is positive for every pair of ports (0.42–0.74).
- **Tsoil:** for raw records, port 7's Tsoil is the best non-own Tsoil for ports 1–6.

**Items flagged** (observations, not conclusions):
1. **Own sensors rarely correlate best.** Ports' own VWC and Tsoil are seldom their Rsoil's
   best correlate, but the margins are mostly ≤ 0.05.
   - Port 4: 0.15 (raw Tsoil), 0.09 (within-day Tsoil) and 0.10 (within-day VWC).
   - Port 7, raw VWC: 0.22, between two weak correlations (−0.145 own, +0.071 port 2).
2. **Port 4 has the most incomplete records.** It has the most Rsoil records without VWC
   (7,108) or without Tsoil (8,024), and the fewest rain events with VWC data (25).
3. **Ports 5 and 6** rise ≥ 0.01 in fewer events (86%) and have smaller median rises than the
   other ports on the same events. Port 6 also has the narrowest VWC range (p99 0.156).
4. **Port 1** has the largest median rise (0.071) but the lowest correlation of its rises with
   the other ports' (0.76).
5. **Tsoil reaches 52–70 °C** on some records at every port (maximum 70.2 °C at port 7).

None of the tests singles out a pair of ports with swapped columns.

## 2b. Daily series

- **P0:** production, `out/derived/All_summary_chamber.csv`. Rebuilt from the raw file it
  matches production on all 1,072 days (largest difference about 5e-14;
  `results/2b_P0_rebuild_check.csv`).
- **P1:** paired. Port i is kept in a record only when Rsoil_i, VWC_i and Tsoil_i are all
  present. Means are taken over those ports, then daily means.
- **P2:** as P1, with each port's VWC converted to W_i = (VWC_i − p01_i)/(p99_i − p01_i)
  before averaging.
- **Rule 13** (at least 2 ports with Rsoil per day) is applied to the ports used. Days with
  GPP, Rsoil, moisture and temperature all present (`results/2b_days_and_ports.csv`):

| Series | Days | Pulse days | Days with 2 / 3 / 4 / 5 / 6 / 7 ports | Mean ports per day | Moisture range |
|---|---|---|---|---|---|
| P0 | 995 | 379 | 0 / 32 / 148 / 45 / 138 / 632 | 6.20 | 0.030–0.269 VWC |
| P1 | 994 | 378 | 24 / 55 / 117 / 130 / 377 / 291 | 5.66 | 0.031–0.271 VWC |
| P2 | 994 | 378 | 24 / 55 / 117 / 130 / 377 / 291 | 5.66 | −0.030–1.11 W |

- For P0, "ports" counts ports with Rsoil; VWC and Tsoil may come from other ports.
- The day P1 loses relative to P0 is a pulse day.

## 2c. Rsoil refits (production 14 settings)

- **Model:** form (a), 1 − c4(θ − x)².
  - Bounds: Fref [0, 5], c4 [−35, c4_max], b4 [0, 0.2], n [0, ∞).
  - Fits: 30 starts, seed 2025.
  - CV: warm-started refits for Mean, P-NP and the NP/P components, as in 14; nested CV for
    the threshold switch.
- **Optimum θ:** 0.10 VWC for P0 and P1. For P2, θ_W = 0.332, the mean over ports of the W
  equivalent of 0.10 VWC (PI decision 2026-12-15).
- **c4_max** (Rule 6, 1/D², with D the largest |θ − x| in the series): P0 35 (production),
  P1 34.1, P2 1.66 (W units).
- **Cutoff grid:** 0.05–0.30 VWC for P0 and P1; 0.05–0.95 W for P2.
- **Check:** P0 reproduces the production values of script 14 exactly.

| Series | Model | RMSE | R² | MBE | AIC | CV RMSE | Cutoff | Pulse share (pred) |
|---|---|---|---|---|---|---|---|---|
| P0 | Mean | 0.256 | 0.793 | +0.000 | −2702 | 0.271 | | 46.6% |
| P0 | P-NP switch | 0.242 | 0.815 | +0.004 | −2807 | 0.270 | | 48.6% |
| P0 | SWC threshold | 0.217 | 0.851 | +0.004 | −3022 | 0.247 (nested) | 0.13 | 48.5% |
| P1 | Mean | 0.262 | 0.789 | +0.000 | −2653 | 0.289 | | 46.5% |
| P1 | P-NP switch | 0.250 | 0.808 | +0.003 | −2743 | 0.291 | | 48.1% |
| P1 | SWC threshold | 0.225 | 0.844 | +0.002 | −2946 | 0.270 (nested) | 0.13 | 48.0% |
| P2 | Mean | 0.265 | 0.784 | +0.001 | −2636 | 0.291 | | 46.6% |
| P2 | P-NP switch | 0.253 | 0.803 | +0.003 | −2720 | 0.294 | | 48.2% |
| P2 | SWC threshold | 0.226 | 0.843 | +0.005 | −2941 | 0.266 (nested) | 0.38 (W) | 48.3% |

Observed pulse share: P0 48.5%, P1 and P2 48.1%. NP and P components (CV on their own days
only, as in 14):
- P0: NP 0.211, P 0.329.
- P1: NP 0.245, P 0.328.
- P2: NP 0.247, P 0.333.

**Cutoff chosen in each held-out-year fold** (`results/2c_rsoil_cv_folds.csv`):

| Series | 2017 | 2018 | 2019 | 2020 |
|---|---|---|---|---|
| P0 | 0.14 | 0.13 | 0.13 | 0.13 |
| P1 | 0.13 | 0.10 | 0.09 | 0.13 |
| P2 (W) | 0.43 | 0.35 | 0.37 | 0.43 |

The P2 full-data cutoff W = 0.38 corresponds to VWC 0.077 at port 6, 0.103–0.126 at ports 1–5
and 0.133 at port 7 (from `results/2b_port_VWC_percentiles.csv`).

**Fitted parameters** (± SE; `results/2c_rsoil_params.csv`). **(bound)** marks a value on a
bound; SEs at a bound are not meaningful. P2's c4 is in W units.

| Series | Fit | Days | Fref | c4 | b4 | n |
|---|---|---|---|---|---|---|
| P0 | All | 995 | 1.257 ± 0.062 | 32.17 ± 3.47 | 0.0310 ± 0.0016 | 0.246 ± 0.010 |
| P0 | NonPulse | 616 | 1.673 ± 0.071 | −14.00 ± 10.70 | 0.0264 ± 0.0014 | 0.137 ± 0.008 |
| P0 | Pulse | 379 | 0.919 ± 0.083 | 26.16 ± 5.10 | 0.0388 ± 0.0029 | 0.425 ± 0.039 |
| P0 | Below 0.13 | 672 | 1.419 ± 0.066 | 35.00 **(bound)** | 0.0275 ± 0.0015 | 0.214 ± 0.013 |
| P0 | At/above 0.13 | 323 | 0.278 ± 0.028 | 31.34 ± 4.44 | 0.0783 ± 0.0030 | 2.082 ± 0.382 |
| P1 | All | 994 | 1.158 ± 0.059 | 28.15 ± 3.35 | 0.0340 ± 0.0017 | 0.248 ± 0.011 |
| P1 | NonPulse | 616 | 1.526 ± 0.074 | −35.00 **(bound)** | 0.0300 ± 0.0017 | 0.130 ± 0.009 |
| P1 | Pulse | 378 | 0.873 ± 0.081 | 23.11 ± 4.74 | 0.0410 ± 0.0030 | 0.404 ± 0.036 |
| P1 | Below 0.13 | 671 | 1.363 ± 0.074 | 13.41 ± 16.73 | 0.0292 ± 0.0018 | 0.204 ± 0.014 |
| P1 | At/above 0.13 | 323 | 0.236 ± 0.022 | 25.01 ± 4.11 | 0.0843 ± 0.0029 | 1.943 ± 0.308 |
| P2 | All | 994 | 1.146 ± 0.059 | 0.866 ± 0.123 | 0.0342 ± 0.0017 | 0.245 ± 0.011 |
| P2 | NonPulse | 616 | 1.513 ± 0.075 | −0.085 ± 0.537 | 0.0304 ± 0.0017 | 0.146 ± 0.010 |
| P2 | Pulse | 378 | 0.822 ± 0.078 | 0.568 ± 0.178 | 0.0426 ± 0.0030 | 0.406 ± 0.037 |
| P2 | Below 0.38 | 589 | 1.554 ± 0.084 | −0.330 ± 0.719 | 0.0263 ± 0.0019 | 0.165 ± 0.013 |
| P2 | At/above 0.38 | 405 | 0.329 ± 0.027 | 0.406 ± 0.145 | 0.0718 ± 0.0025 | 1.074 ± 0.110 |

## 2d. Shape-free multipliers: does the hump survive pairing?

`results/2d_binned_multipliers.png` and `.csv`. Plot 01 logic of script 31 (GPP and temperature
terms kept), via `side_projects/common/shapefree_multipliers.R`:
- P1 on VWC: 0.02 bins, reference bin at 0.10.
- P2 on W: 0.05 bins, reference bin at θ_W = 0.332 (PI decision 2026-12-15).
- Bins are merged to at least 20 days.

Binned multipliers, Rsoil All. P0 values are from `review/MoistureFunction_2026-12-15/`.

| VWC bin centre | 0.044 | 0.06 | 0.08 | 0.10 | 0.12 | 0.14 | 0.16 | 0.18 | 0.20 | 0.23 |
|---|---|---|---|---|---|---|---|---|---|---|
| P0 (production) | 0.73 | 0.79 | 1.03 | 1 (ref) | 1.02 | 1.04 | 1.05 | 0.83 | 0.63 | 0.67 |
| P1 (paired) | 0.80 | 0.82 | 1.04 | 1 (ref) | 1.04 | 1.02 | 1.04 | 0.80 | 0.89 | 0.65 |

- **P1 All:** the plateau at 0.08–0.16 and the drop above it remain. The 95% CIs for 0.18 and
  0.23 lie below 1 (0.72–0.87 and 0.47–0.81). The 0.20 bin's CI (0.75–1.02) includes 1.
- **P1 Pulse:**
  - 0.75 at 0.07;
  - 1.05–1.10 at 0.12–0.16 (P0: 1.01–1.12);
  - 0.85–0.66 at 0.18–0.23 (P0: 0.87–0.62).
- **P1 NonPulse:**
  - 1.31 at 0.046 and 1.37 at 0.19;
  - 1.05–1.14 between those;
  - P0 NonPulse is 0.93–1.16.
- **P2 All (W):**
  - 0.58 at W 0.04, rising to 1.03 at W 0.18;
  - 0.92–1.04 from W 0.23 to 0.73;
  - 0.82–0.84 above W 0.78.
- **P2 Pulse:**
  - 0.71 at W 0.20;
  - 0.96–1.11 at W 0.28–0.73;
  - 0.88–0.89 above W 0.78.
- **P2 NonPulse:** 0.92–1.11 throughout.
