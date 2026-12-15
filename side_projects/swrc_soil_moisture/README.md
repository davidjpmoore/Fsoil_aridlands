# Side project: independent check of the suspected tower SWC5 offset

**Question:** does the independent record show the step seen in SWC_1_1_1?

**Answer: No.** The independent SWRC sensor at the Kendall met station, 3 m from the tower,
has the same dry-season floor in every year (5th percentile of May–June daily means:
4.6, 5.4, 4.9 and 5.8% in 2016–2019). The tower's floor rises from 5.5% in 2016 to 9.3% and
9.5% in 2017 and 2018, then drops to 3.5% in 2019. The step is in the tower record, not in
the soil.

The tower's 5 cm series turns out to be the SWRC rain gauge 82 sensor record with exactly
+8.00 percentage points added from 2017-03-01 00:00 to 2018-12-31. Outside that period the
two are identical. The details are in section 4.

This is a side project. It changes no production script, output, table or figure, and it
makes no recommendation for the main analysis. Scientific judgement calls are listed in
section 6 for the PI.

Script: `01_compare_swrc_tower.R` (run from the project root). Outputs: `results/`.
Raw SWRC files are in `data/external/swrc/`, which is gitignored.

---

## 1. Step 0: the FLUXNET annual repository (read only)

The FLUXNET annual repository on this machine (`~/Research/R/fluxnet-annual-2026`) holds
two US-Wkg products. It was read, not modified, and nothing was copied from it.

| Product | Version | Dates | Soil moisture variables |
|---|---|---|---|
| AmeriFlux FLUXNET (ONEFlux), `AMF_US-Wkg_FLUXNET_*_2004-2025_v1.3_r1` | v1.3 r1 | 2004–2025 (SWC from 2004-04-22); daily, monthly and yearly only | `SWC_F_MDS_1/2/3` (5, 15, 30 cm, TDR, gap-filled) with `_QC`. No `SWC_1_*`, `SWC_2_*` or `SWC_3_*`. |
| FLUXNET2015 FULLSET, `FLX_US-Wkg_FLUXNET2015_*_2004-2014_1-4` | 1-4 | 2004–2014 | Does not reach 2016–2019. |

- **Same series as ours.** `SWC_F_MDS_1` matches this project's daily `meanSWC5` on 1452 of
  1460 days (2016–2019) to within 0.05 percentage points (pp), with r ≥ 0.997 in every year.
- **Not corrected or flagged.** The suspect period is present unchanged in v1.3, and QC is
  1.0 (all measured) throughout. The 15 and 30 cm series are also identical to ours.
- **No independent tower profile covers 2017–2018.**
  - A second profile, `SWC_2_1_A` to `SWC_2_6_A`, appears only in this project's own
    2019–2020 tower files and starts on 2018-12-31.
  - In January to March 2019 it reads 4–7 pp below `SWC_1_1_1` (mean `SWC_1_1_1 − SWC_2_1_A`
    is +5.2 pp), and +2.6 pp from April 2019 to 2020.
  - Its depths are not documented (`results/tower_SWC1_minus_SWC2.csv`).

Step 0 did not settle the question, so the SWRC comparison went ahead.

## 2. Data obtained

The data were reached within about 5 minutes, well inside the 30-minute limit, from the SWRC
Data Access Project file server at <https://www.tucson.ars.ag.gov/metDAP/>. It was
downloaded on 2026-12-15.

| Files | What they are |
|---|---|
| `MeteorologicalSiteData/ks15.out` … `ks19.out` | Kendall met station (site 3002) soil hydrology: SHF, SM5, SM15, ST1, ST2, ST6, STsur |
| `RaingageSiteData/rg82vt15.out` … `rg82vt19.OUT` | Rain gauge 82 soil moisture and temperature, 5 cm |
| `rg82vt1515.out` … `rg82vt1915.OUT` | Rain gauge 82, 15 cm |
| `rg82vt1530.out` … `rg82vt1930.OUT` | Rain gauge 82, 30 cm |
| `MetandSoil_ColumnHeaders.pdf`, `dap/dap_docs/soil.html`, `meteorological.html` | Column definitions, sensor tables, QA/QC description |

Things that were not available:
- **2020:** neither series has a 2020 file on the server. The last file is 2019, so the
  comparison runs from 2016 to 2019.
- **Trench profiles:** the Kendall TDR trench profiles (5, 15 and 30 cm, 225–366 m from the
  tower) are on the server only for 2004–2007.
- **Rain gauge 83** has 15 and 30 cm probes but is 10.6 km away, so it was not used.

## 3. SWRC sensors

The tower position is 31.7365 N, 109.9419 W, from the AmeriFlux BIF, which is UTM 12N 600231 E,
3511716 N. The SWRC positions come from Keefer et al. (2008) Table 1, as given on the SWRC
soil documentation page.

| Series | Site | Position relative to the tower | Depth | Sensor | Units | Time step | QC |
|---|---|---|---|---|---|---|---|
| `KNMet_5`, `KNMet_15` | Kendall met station (KNMet, site 3002), UTM 600231 E, 3511719 N | 3 m (co-located; coordinates are to the nearest metre) | 5 and 15 cm | Delta-T ThetaProbe ML3, ±5% | % VWC, whole percent | 30 min, stamped at the end of the interval | No flag column; missing = 6999 |
| `RG82_5`, `RG82_15`, `RG82_30` | Rain gauge 82, UTM 600154 E, 3511680 N, grass, Elgin-Stronghold soil | 85 m, bearing 245° (WSW) | 5, 15 and 30 cm | Stevens Hydraprobe, ±5% | % VWC: whole percent to 2018, one decimal in 2019 | 30 min, end of interval | No flag column; missing = 6999 |

- **SWRC QA/QC** (documentation page): data from periods when a sensor was known to be
  inoperable are set to missing. Physically impossible values (for example negative soil
  moisture) are set to missing. The data are screened quarterly. There is no per-record
  quality flag.
- **File quirks:**
  - The formats change from year to year: whitespace-separated to 2017, comma-separated in
    2018, and comma-separated without site and year columns in 2019.
  - Most files end with an end-of-file marker line.
  - The `ks` files repeat 221 timestamps; these are averaged.
- **Different instruments.** `KNMet` is a different sensor type from the tower's
  `SWC_1_1_1`. Its daily means agree with the tower on 0.4% of days, with r = 0.78
  (`results/same_sensor_check.csv`).

## 4. Evidence

### 4a. The tower series is the rain gauge 82 record with fixed offsets

Tower minus RG82 was computed at each half-hour, matched on interval end and rounded to
0.01 (`results/tower_minus_RG82_segments.csv`, `results/tower_vs_RG82_by_period.csv`).

| Depth | 2016-01-01 to 2017-02-28 | 2017-03-01 to 2018-08-06 | 2018-08-07 to 2018-12-31 | 2019 |
|---|---|---|---|---|
| 5 cm | 0.00 exactly | **+8.00 exactly** (from 2017-03-01 00:00) | **+8.00 exactly** (to 2018-12-31) | 0.00 exactly |
| 15 cm | 0.00 exactly | 0.00 exactly | SWRC has no data (0 of 6912 half-hours); the tower has 6216 | +2.00 (1.95–2.05) |
| 30 cm | not equal: RG82 reads about 0 until 2017-01-15; tower median difference +13.2 | 0.00 exactly (from 2017-01-16) | SWRC has no data; the tower has 7007 | +6.00 (SD 0.004) |

- **5 cm:** three constant segments cover all 69,728 matched half-hours.
- **Resolution:** RG82 reports whole percent to 2018, which explains the whole-percent
  resolution of the tower SWC5 noted in the 2026-12-14 data checks.
- **Not independent:** rain gauge 82 is therefore not an independent check of the tower;
  it is the tower's own sensor.
- **Late 2018 at 15 and 30 cm:** the tower values that looked implausible (minima of
  20–30%) fall in the months that the SWRC archive leaves empty.

### 4b. The independent sensor (KNMet) does not show the step

**5 cm, tower minus KNMet and RG82 minus KNMet, by period** (pp; daily means; from
`results/daily_aligned_2016_2020.csv`, which is not committed):

| Period | Tower − KNMet | RG82 − KNMet | May–Jun 5th pct: KNMet / tower / RG82 |
|---|---|---|---|
| 2016-01 to 2017-02 | +2.0 | +2.0 | 2016: 4.6 / 5.5 / 5.5 |
| 2017-03 to 2017-12 | +3.8 | −4.2 | 2017: 5.4 / 9.3 / 1.3 |
| 2018 | +5.0 | −3.0 | 2018: 4.9 / 9.5 / 1.5 |
| 2019 | −1.5 | −1.5 | 2019: 5.8 / 3.5 / 3.5 |

Annual medians at 5 cm (`results/step_by_year.csv`), 2016 to 2019:

| Series | 2016 | 2017 | 2018 | 2019 |
|---|---|---|---|---|
| KNMet | 9.3 | 7.9 | 10.1 | 11.4 |
| Tower | 10.3 | 10.9 | 15.4 | 10.1 |
| RG82 | 10.3 | 3.0 | 7.4 | 10.1 |

**Mean difference in the 90 days before and after each date** (`results/step_windows_90d.csv`).
The prompt set the dates 2017-03-01 and 2019-04-01. The date 2019-01-01 was added because
section 4a shows the offset ends there.

| Date | Tower − KNMet before → after | RG82 − KNMet before → after | Tower − RG82 before → after |
|---|---|---|---|
| 2017-03-01 | +2.27 → +2.20 (change −0.07) | +2.36 → −5.80 (**−8.16**) | 0 → 8 |
| 2019-01-01 | +5.94 → −2.11 (**−8.05**) | −2.06 → −2.11 (−0.05) | 8 → 0 |
| 2019-04-01 | −2.11 → −1.21 (+0.90) | −2.11 → −1.21 (+0.90) | 0 → 0 |

What this shows:
- **2017-03-01.** On the afternoon of 2017-02-28, the RG82 5 cm reading fell from 19% to 0%
  and then settled at 3–4% within two hours, while KNMet stayed near 11%. The tower's +8
  starts at midnight on 2017-03-01. So the tower shows no jump relative to KNMet on that
  date: the +8 roughly cancels the sensor's drop.
- **2017–2018.** RG82 − KNMet moves from −5.8 (spring 2017) to about −2 (late 2018). A fixed
  +8 therefore places the tower increasingly above KNMet, most of all in dry periods.
  - The tower's dry-season floor sits 3.9–4.7 pp above KNMet in 2017–2018, against +1.0 pp in
    2016.
  - The raw RG82 floor sits 3.4–4.2 pp below KNMet in 2017–2018.
- **2019-01-01.** The step in the tower happens here, when the +8 is removed. The sensor
  itself does not change relative to KNMet (−0.05), but the tower drops by 8.05 pp against
  KNMet.
- **2019-04-01.** Nothing happens on this date (+0.9 pp, within normal seasonal wander).
  The end of the suspect period was estimated earlier from monthly minima as March 2019;
  section 4a puts it at 2018-12-31.

**15 cm.** At 15 cm, tower minus KNMet is about −1 pp in 2016–2017 (annual means −0.99 and
−0.97), +3.2 in 2018 (driven by August to December), and −2.6 in 2019. There is no step
at 2017-03-01 (−0.05 → −1.89, a seasonal change matched by RG82 − KNMet, −0.03 → −1.89).
The 15 cm anomaly is confined to August to December 2018 plus the 2019 +2 offset.

**30 cm.** At 30 cm there is no independent SWRC sensor near the tower, so RG82 is the only
reference, and it is the tower's own sensor.

### Figures

- `results/fig_a_timeseries.png`: daily series by depth, tower against KNMet and RG82
  (and `SWC_2_1_A` and `SWC_2_2_A`), with the suspect period shaded.
- `results/fig_b_difference.png`: tower minus each SWRC series through time, with a 30-day
  running median.
- `results/fig_c_scatter.png`: tower against SWRC daily means, inside and outside the suspect
  period.

## 5. Minor, separate item: the 2017-02-28 one-day input glitch

This project's daily `meanSWC5` for 2017-02-28 is 4.56; FLUXNET v1.3 has 11.0.

- **Our input file:** 39 of the 48 half-hours that day are −9999. The remaining 9 are the
  sensor's post-drop readings (3–4%) plus the first +8-adjusted value (11) at 23:30. Their
  mean is 4.56.
- **FLUXNET:** its 11.0 is MDS gap-filled.
- **Scope:** this is one day at the moment the 5 cm sensor dropped and the offset began. It
  is separate from the offset question.

## 6. For the PI (judgement calls, not resolved here)

1. **Mask dates.** The exact tower offset runs from 2017-03-01 00:00 to 2018-12-31. The
   data-mask sensitivity (V2) used 2017-03-01 to 2019-03-31. In January to March 2019 the
   tower 5 cm series is the unadjusted RG82 record.
2. **Which value is right in 2017–2018 cannot be settled from these data.**
   - Against KNMet, the raw RG82 reads about 0–6 pp low and the +8 tower series reads about
     2–8 pp high (30-day running medians, Fig b).
   - KNMet is a different sensor type (ThetaProbe, ±5%) at a different microsite. Before
     2017-03 RG82 read about 2 pp above it, and in 2019 about 1.5 pp below.
   - Who added the +8, and why, is not recorded in any file found here. The SWRC archive
     holds the record without it. The AmeriFlux record (this project's input and FLUXNET
     v1.3) holds it with the +8.
3. **15 and 30 cm.**
   - The SWRC archive withholds RG82 15 and 30 cm for 2018-08-07 to 2018-12-31, the period
     of the implausible tower values.
   - In 2019 the tower adds +2 at 15 cm and +6 at 30 cm.
   - In 2016 the tower 30 cm series is not RG82 at all; RG82 30 cm reads about 0 then.

## 7. Reproduce

```bash
# from the project root, with the SWRC files in side_projects/swrc_soil_moisture/data/external/swrc/
Rscript side_projects/swrc_soil_moisture/01_compare_swrc_tower.R
```

Source: USDA-ARS Southwest Watershed Research Center Data Access Project. Data are public
domain. SWRC asks to be acknowledged in any publication that uses them (see the DAP data use
agreement).
