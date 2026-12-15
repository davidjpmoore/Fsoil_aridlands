# Prompt: 2026-12-15, side project: FLUXNET pulse-site inventory (verbatim)

Exploratory, read only. Inventory the FLUXNET Shuttle snapshot (20 Sep 2026) in
~/Research/R/fluxnet-annual-2026 for these sites: US-CMW, US-LS1, US-LS2, US-MtB,
US-SRG, US-SRM, US-Whs, US-Wkg, US-Mpj, US-Seg, US-Ses, US-Vcm, US-Vcp, US-Wjs,
plus any other site in the snapshot with Russ Scott or Marcy Litvak as PI (I count
15 sites but listed 14; report the missing one). Do not modify that repository and
do not copy its data into Fsoil_aridlands.

For each site report:
1. Products, versions and resolutions present (HH, DD, MM, YY), with paths.
2. Years present, and per year the fraction of days with measured (not gap-filled)
   RECO, GPP, TS_1, SWC_1 and P, using the _QC columns.
3. Which of these exist: RECO_NT_VUT_REF, RECO_DT_VUT_REF, GPP_NT_VUT_REF,
   GPP_DT_VUT_REF, TS_F_MDS_1, SWC_F_MDS_1 (and _2, _3), P, P_F, P_ERA, with units.
4. Soil moisture probe depths and sensor info from the BIF/BIFVARINFO files.
5. Per year, the share of annual P_F that comes from gap-filling (P_F vs P, P_F_QC).
6. Flags for anything odd in SWC_F_MDS_1: whole-number resolution, step changes in
   the dry-season floor between years, values outside 0 to 50%.
7. Whether the DD product alone carries what a daily pulse analysis needs
   (daily P, RECO, GPP, TS, SWC), and RECO/GPP units in DD.

Write the results to side_projects/fluxnet_pulse_sites/01_inventory/ in
Fsoil_aridlands: one CSV per item where tabular, a README.md summarising each site
in a few lines, and .meta.json beside each output. Do not fit any model and do not
make recommendations about which sites to include.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end,
committing and pushing each. Add a one-line pointer in next_steps.md. Save this
prompt as logs/prompts/2026-12-15_side-fluxnet-inventory.md. Commit and push per
CLAUDE.md. Never commit raw data. Stop and flag any scientific judgment call.
