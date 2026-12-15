# Prompt: 2026-12-15, harmonised soil moisture index and chamber port pairing (verbatim)

Exploratory, no production change, on branch bug-fixes. Two parts. Stop and flag any
scientific judgment call not settled below.

PART 1. Harmonised soil moisture index for the tower Reco models.
Folder: side_projects/harmonised_swc/ (script 01_harmonised_swc.R).
Rationale: Reco integrates a footprint of tens to hundreds of metres; no single probe
measures it. Combine the two probes that cover 2013-2020.
1a. Inputs (daily means, 2013-2020):
    - RG82: production tower SWC5 (Rule 11 corrected), from out/derived.
    - MET: Russ Scott's met-station 5 cm series, as built in
      side_projects/swc5_treatments/ (interval-end stamps).
1b. Relative wetness W for each sensor (DEFINED CHOICE):
    W = (SWC - p01) / (p99 - p01), using the 1st and 99th percentiles of that
    sensor's daily means over 2013-2020. For RG82, compute p01 and p99 separately for
    days before and from 2017-02-28 (the date of the persistent level change), and
    report both pairs. Do not clip except as in 1c.
1c. Index variants (report all):
    H  = mean of W_RG82 and W_MET (mean of whichever is available);
    R  = W_RG82 alone (regime-split scaling);
    M  = W_MET alone.
    For the moisture term use (max(W, 0.01) / W_ref)^a, W_ref = median of that
    index (DEFINED CHOICE); report how many days are floored.
1d. Compare H, R and M with each other and with production SWC5: time series,
    pairwise r and mean differences by year, and agreement between W_RG82 and W_MET
    before and after 2017-02-28.
1e. Refit Reco with each index using the Part A settings of
    logs/prompts/2026-12-15_decisions-implementation.md (form c, n uncapped,
    20 starts, leave-one-year-out CV). Threshold switch: grid on W from 0.05 to 0.95,
    step 0.01, at least 20 days per side, nested CV. Report for H, R, M and production:
    RMSE, R2, MBE, AIC, CV RMSE, nested CV, selected cutoff (and its equivalent in
    each sensor's % VWC), fold choices, pulse share of predicted Reco, parameters
    with SEs and any at a bound.
1f. Rerun the shape-free moisture multipliers (plot 01 logic of script 31) for Reco
    All, NonPulse and Pulse with index H.

PART 2. Chamber soil moisture paired by port.
Folder: side_projects/chamber_port_pairing/ (script 01_port_pairing.R).
2a. Port map check (report only; do not conclude): from
    data/KN_soil_resp17_20_longHead.csv, for each port report records with Rsoil,
    VWC and Tsoil present together and separately; each port's VWC response to rain
    events (>5 mm) versus the other ports; the correlation matrix of port VWC and of
    port Tsoil; and whether each port's Rsoil co-varies more with its own VWC/Tsoil
    than with other ports'. Flag anything suggesting a column mix-up.
2b. Build daily chamber series three ways (Rule 13 minimum-ports rule applied):
    P0 production (all reporting probes averaged, as in 08);
    P1 paired: per record keep port i only when Rsoil_i, VWC_i and Tsoil_i are all
       present; average Rsoil, VWC and Tsoil over those ports; then daily means;
    P2 paired as P1, but with each port's VWC converted to relative wetness
       (its own p01 to p99 over the record) before averaging (DEFINED CHOICE).
    Report days kept and the number of ports per day for each.
2c. Refit the Rsoil models (production 14 settings: form a, Rule 6 c4 bound, n
    uncapped, cutoff grid with nested CV; for P2 the grid is on W, 0.05-0.95) for
    P0, P1, P2: RMSE, R2, MBE, AIC, CV RMSE, nested CV, selected cutoff with folds,
    pulse share, parameters with SEs and any at a bound.
2d. Rerun the shape-free multipliers (plot 01 logic) for Rsoil All, NonPulse and
    Pulse with P1 and P2, to see whether the hump near 0.12-0.14 survives pairing.

Each folder gets a README with results only, figures and tables with .meta.json.
Never commit raw data (data/external/ and the chamber raw file stay uncommitted).
Write SESSION_LOG entries at the start, if anything goes wrong, and at the end,
committing and pushing each. Update next_steps.md. Save this prompt as
logs/prompts/2026-12-15_harmonised-swc-port-pairing.md. Commit and push per
CLAUDE.md. Stop and flag any scientific judgment call.
