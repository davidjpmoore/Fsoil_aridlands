# FLUXNET pulse-site inventory (read-only)

Inventory of the FLUXNET Shuttle snapshot of 20 Sep 2026
(`data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv`, 781 sites) held in the separate
repository `~/Research/R/fluxnet-annual-2026` (commit `b989555`). That repository was only read.
No data were copied from it; the CSVs here are summaries. No model was fitted, and the
inventory makes no recommendation about which sites to include.

Script: `01_inventory.R` (commit `0d42c09`). Prompt: `logs/prompts/2026-12-15_side-fluxnet-inventory.md`.

## Sites: 14, not 15

The snapshot has **14** sites with Russ/Russell Scott or Marcy Litvak in a PI role. They are
exactly the 14 listed in the prompt: Scott at US-CMW, US-LS1, US-LS2, US-MtB (co-PI with
Barron-Gafford), US-SRG, US-SRM, US-Whs and US-Wkg; Litvak at US-Mpj, US-Seg, US-Ses, US-Vcm,
US-Vcp and US-Wjs.
- No other site lists either of them as PI, in the snapshot listing or in the team-member rows
  of any extracted BIF file. Neither appears in any other team role either.
- None of the 28 snapshots in that repository (March to September 2026) lists a further
  Scott or Litvak site.
- So the 15th site is not in this snapshot. Nearby sites present under other PIs include US-SRC
  (Santa Rita Creosote, PI Shirley Papuga) and US-Fuf/Fmf/Fwf (Flagstaff, PIs Dore and Kolb).
  The inventory does not cover them.

Table: `item0_sites.csv`.

## What is in the snapshot (all sites)

- **Product:** AmeriFlux FLUXNET (ONEFlux) `v1.3_r1` for all 14 sites. ONEFlux code
  `1.3.5-rc` at 13 sites, processed 28 Mar to 13 Apr 2026; US-LS2 used `1.3.6-rc`, processed
  2 Jun 2026 (`item1_products.csv`).
- **Files present per site:**
  - FLUXMET DD, MM and YY;
  - ERA5 DD, MM and YY (1981–2025);
  - BIF;
  - BIFVARINFO DD, MM and YY.
- **HH is not present for any site.** The repository extracts DD, MM and YY only and deletes the
  zips after extraction. Its DuckDB has no hourly rows for these sites (its `daily` table has
  rows for all 14; not compared further). Anything below that needs HH could not be done.
- **No raw `P` (measured only) at any resolution, for any site.** Precipitation is `P_F`
  (consolidated) and `P_ERA`.
- **Units in DD** (BIFVARINFO, same at all 14 sites): RECO and GPP `gC m-2 d-1`, P_F and P_ERA
  `mm d-1`, TS `deg C`, SWC `%`. YY units are `gC m-2 y-1` and `mm y-1`.

## Item by item

1. **Products and paths:** `item1_products.csv`. One row per file, with years, row count, first
   and last timestamp, ONEFlux version, processing date and path. Placeholder rows mark HH, HR
   and WW as not present.
2. **Fraction of days measured, by year:** `item2_qc_by_year.csv`.
   - DD `_QC` is the fraction of half-hours that were *measured or good-quality gap-fill*
     (BIFVARINFO definition). DD therefore cannot separate measured from good-quality filled
     half-hours; that needs HH.
   - RECO and GPP have no `_QC` of their own, so `NEE_VUT_REF_QC` is used for both. P uses
     `P_F_QC`.
   - The table gives the share of days with QC = 1, ≥ 0.75, ≥ 0.5 and = 0, and the mean QC. It
     does not choose one.
   - Rows marked *supplementary* give the CUT realisation; see US-Whs below.
3. **Variables and units:** `item3_variables.csv`, with presence by resolution, the share of DD
   days non-missing, and units.
   - RECO/GPP NT_VUT_REF and P_F/P_ERA are at all 14 sites.
   - DT_VUT_REF is missing at US-MtB and US-Vcm.
   - TS_F_MDS_1 and SWC_F_MDS_1 are at the 8 Scott sites only. SWC_F_MDS_2 and _3 are at 7 of
     them (US-CMW has one SWC probe).
   - A column can be present but empty: all VUT columns at US-Whs.
4. **Soil probes:** `item4_soil_sensors.csv` (from BIFVARINFO; the BIF files have no soil or
   sensor groups). Depths below are SWC; TS depths are in the table.
   - Every SWC is labelled `SWC-TDR`.
   - The six Litvak sites have no soil variables at all.
5. **P_F from gap-filling, by year:** `item5_precip_gapfill_by_year.csv`.
   - Raw P is absent, so the share is bracketed from daily P_F and P_F_QC: lower = days with
     QC = 0; upper = days with QC < 1; weighted = Σ P_F × (1 − QC), which assumes rain is spread
     evenly within a day.
   - On every QC = 0 day at every site P_F equals P_ERA, so the fill is ERA5.
6. **SWC_F_MDS_1 flags, by year:** `item6_swc1_flags_by_year.csv`.
   - **Whole-number test:** DD values carry 3 decimals, so a daily mean of 48 whole-percent
     half-hours lands on k/48 within rounding; random values do so about 5% of the time.
     `flag_whole_number` is set when ≥ 50% of QC = 1 days do.
     - Checked against US-Wkg, where the answer is known: whole percent in 2008–2018 (scores
       0.81–0.91), and 2019–2025 scores 0.03–0.09.
   - **Floors:** 5th percentiles, annual and May–June, on all days and on QC = 1 days only.
     `flag_floor_step` is set when the annual floor is ≥ 3 pp from the site's median annual
     floor.
   - `flag_out_of_range` marks any day below 0 or above 50%.
7. **DD alone for a daily pulse analysis:** `item7_dd_sufficiency.csv`.
   - DD carries daily P_F, RECO, GPP, TS and SWC at the 8 Scott sites, and P_F, RECO and GPP
     only at the 6 Litvak sites.
   - RECO/GPP units in DD are `gC m-2 d-1` (the Fsoil pipeline reads half-hourly values in
    umol m-2 s-1).
   - DD does not carry measured-only P, or the half-hourly timing of rain.

## Site summaries

**Scott sites (Arizona)**

- **US-CMW** Charleston Mesquite Woodland, DBF, 2001–2021.
  - Probes: one SWC probe, at **65 cm**; TS at 5–65 cm.
  - All five daily variables are present on 98.6% of days.
  - SWC_F_MDS_1 is not whole-number.
  - The SWC floor runs 4.0–5.8% until 2015, then 6.1–6.4% from 2016 to 2021 (a +2 pp shift that
    the 3 pp screen does not flag).
  - P_F filled share ≤ 8.5% per year.
- **US-LS1** San Pedro Lewis Springs Sacaton grassland, GRA, 2003–2007.
  - Probes: SWC and TS at 5, 10, 20, 30, 50 and 80 cm.
  - All five present on 91% of days.
  - The 2007 floor is 5.7% against 3.1–3.5% in 2004–2006.
  - P_F filled share ≤ 13%.
- **US-LS2** San Pedro Lewis Springs savanna, SAV, 2003–2007.
  - Probes: same depths as LS1.
  - All five present on 91% of days.
  - No SWC flags.
  - P_F filled share ≤ 16%.
- **US-MtB** Mt Bigelow, ENF, 2009–2024.
  - Probes: SWC at 5, 15, 25 and 50 cm; TS at 1–64 cm.
  - No DT partitioning.
  - RECO/GPP present on 86% of days; 2009 has none. The share of days with NEE QC = 1 is
    0.1–0.3 in most years.
  - P_F is 83% ERA-filled in 2009.
  - No SWC flags.
- **US-SRG** Santa Rita Grassland, GRA, 2008–2025.
  - Probes: SWC at 5, 10, 20, 30, 45 and 75 cm.
  - All five present on 94% of days.
  - **TS_F_MDS_1 (4 cm) has QC = 0 on 72% of 2016 days and on almost every day of 2017–2024**
    (mean QC ≤ 0.0001): the 4 cm soil temperature is gap-filled in those years. In 2025 it has
    values on only 4% of days, all with QC = 0.
  - No SWC flags.
  - P_F filled share ≤ 19%.
- **US-SRM** Santa Rita Mesquite, WSA, 2004–2025.
  - Probes: SWC and TS at 5–130 cm (8 depths).
  - All five present on every day.
  - **SWC_F_MDS_1 is gap-filled (QC = 0) on 47% of 2017 and 94% of 2018 days.**
    - The fill repeats a weekly 8.19 / 8.07 / 7.84% pattern through April–July 2018.
    - This gives a May–June 2018 floor of 7.8% against 1.3–2.6% in other years.
  - P_F filled share ≤ 1%.
- **US-Whs** Walnut Gulch Lucky Hills shrubland, OSH, 2007–2025.
  - Probes: SWC and TS at 5, 12, 30, 50, 75 and 100 cm. BIFVARINFO dates the 50–100 cm
    entries 2019-06-30.
  - **Every VUT column (NEE, RECO, GPP; NT and DT) is empty.** The CUT realisation is
    populated: NEE_CUT_REF on 98% of days, RECO/GPP_NT_CUT_REF on 84%. With VUT, days with all
    five present = 0.
  - SWC_F_MDS_1 is **whole-number in 2008–2018** (0.55 in 2018, then chance level from 2019).
  - Floors are 0–0.2% in 2007–2014, 1.0–3.2% in 2015–2019, and 0.2–0.9% from 2020.
  - **One day above 50%:** 177.3% on 2024-12-07, with QC = 1. One negative day in 2020 (min
    −0.11%).
  - P_F is 35% filled in 2007, 0 otherwise.
- **US-Wkg** Walnut Gulch Kendall grassland, GRA, 2004–2025. This is the Fsoil site.
  - Probes: SWC and TS at 5, 15 and 30 cm (labelled TDR; the SWRC side project found SWC_1 is
    the rain gauge 82 Hydraprobe record).
  - All five present on 98.6% of days.
  - Whole-number in 2008–2018.
  - **Floor step flagged in 2017 and 2018** (9.1 and 9.5% against a site median of 3.5%). This
    is the +8 pp offset documented in `side_projects/swrc_soil_moisture/`.
  - 2004–2007 floors are about 0%: 100 days in 2005–2006 read exactly 0. These years are also
    flagged.
  - P_F is 38% filled in 2004, ≤ 1% otherwise.

**Litvak sites (New Mexico)**: no TS or SWC of any kind in any file (FLUXMET DD, MM and YY, or
BIFVARINFO). Each has P_F, P_ERA, RECO/GPP NT_VUT_REF, and G_F_MDS (soil heat flux).

- **US-Mpj** Mountainair pinyon-juniper, WSA, 2008–2025.
  - NT and DT present.
  - P_F filled 23% in 2008, ≤ 16% otherwise.
- **US-Seg** Sevilleta grassland, GRA, 2007–2025.
  - P_F is all ERA in 2007 and 68% in 2008; ≤ 14% after.
- **US-Ses** Sevilleta shrubland, OSH, 2007–2025.
  - P_F is 87% ERA in 2007; ≤ 28% after.
- **US-Vcm** Valles Caldera mixed conifer, ENF, 2007–2025.
  - No DT partitioning.
  - P_F is all ERA in 2007–2009, and **≥ 20% filled in 12 of 19 years** (e.g. 77–97% in 2013,
    2014 and 2025).
- **US-Vcp** Valles Caldera ponderosa pine, ENF, 2007–2025.
  - P_F is all ERA in 2007–2009 and 65% in 2010; ≤ 34% after.
- **US-Wjs** Willard juniper savanna, SAV, 2007–2025.
  - P_F filled 46% in 2007, 20% in 2008 and 21% in 2025.

## Choices that need a PI decision

The following are reported, not resolved.

1. **"Measured" days.** DD QC cannot separate measured from good-quality filled half-hours, and
   any threshold (QC = 1, ≥ 0.75, ≥ 0.5) is a choice. All are tabulated. An exact count needs
   HH, which is not in the snapshot copy.
2. **US-Whs VUT vs CUT.** The requested VUT variables are empty. Whether CUT may stand in is a
   scientific choice. CUT coverage is reported as supplementary only.
3. **SWC screening thresholds** (k/48 share ≥ 50%; floor ≥ 3 pp from the site median) are
   mine.
   - They catch US-Wkg 2017–2018 and the whole-percent periods.
   - They miss the +2 pp US-CMW shift from 2016 and the US-SRM 2018 gap-fill plateau, both
     described above.
   - Floors on all days and on QC = 1 days are both given.
4. **Probe depth.** US-CMW's only SWC probe is at 65 cm, unlike the 5 cm used at US-Wkg.

## Reproduce

From the Fsoil_aridlands root, with `~/Research/R/fluxnet-annual-2026/data/extracted` present:

```
Rscript side_projects/fluxnet_pulse_sites/01_inventory/01_inventory.R
```

Uses dplyr, readr, tidyr and jsonlite; reads only; writes only into this folder.
