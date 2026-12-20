# RapidRail Member 2: Data Analytics Pipeline

Spatiotemporal analysis of Klang Valley urban rail demand, 2023–2026 (Member 2, Data Analyst).
The pipeline reads Member 1's four handover files in `data/` and produces every table, figure, map,
model and validation log in `outputs/`.

## How to run

1. Open `RapidRail_Member2.Rproj` in RStudio (this sets the working folder), then run `source("main_member2.R")`.
2. Or from PowerShell, inside this folder: `& "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" --vanilla main_member2.R`
3. To run only some phases, add their numbers, e.g. `... main_member2.R 33 34`. Phase 30 always runs first.

A full run takes about 3 minutes. Check `outputs/logs/execution_log.csv` and `outputs/logs/final_validation.txt` afterwards.

The code is grouped into seven phase files in `scripts/`. Inside each file, a `# PART:` banner marks every
analysis step, so each step can still be found and explained on its own.

| File | Purpose |
|---|---|
| `30_setup_and_validation.R` | Packages, config, theme, input fingerprints; data understanding; 20 data-quality checks; analytical populations |
| `31_spark_sql.R` | Apache Spark SQL queries, execution plans, Spark-vs-R cross-check |
| `32_descriptive_temporal.R` | Descriptive statistics; daily, monthly, annual, weekday and holiday patterns; STL, ACF, lags |
| `33_spatial_spatiotemporal.R` | Station and line rankings, maps, growth, heatmaps; Global and local Moran's I |
| `34_disruption.R` | Announcement coverage, categories, exposure mechanisms, disruption–ridership relationships |
| `35_statistics_sensitivity.R` | Correlations, fixed-effects association models, sensitivity analysis |
| `36_export_and_validation.R` | Exports, output manifest, final validation |

## Spark on Windows (31_spark_sql.R)

Spark SQL runs on Apache Spark 3.5.9 in local mode with Java 17. On 6 December 2026, all 7 queries ran and
the Spark-vs-R cross-check passed (outputs in `outputs/spark_execution_plans/` and `outputs/tables/spark_*.csv`).

On Windows Spark needs Hadoop's `winutils.exe`, either in `<spark home>\tmp\hadoop\bin\` or in
`%HADOOP_HOME%\bin\`, and Java 17 (set `JAVA_HOME`, or edit `java_home` in `config/analysis_config.R`).
On a computer without winutils, `31_spark_sql.R` is skipped (the log says so) and the rest still runs.

## Report figures

Run these after `main_member2.R`, from this folder:

| Script | Output |
|---|---|
| `scripts/report_figure_demand_map.R` | `outputs/report_figures/station_demand_map.png` |
| `scripts/report_figure_adjusted_associations.R` | `outputs/report_figures/adjusted_associations.png` |
| `scripts/report_figure_weekly_and_stations.R` | `outputs/report_figures/weekly_cycle.png`, `top10_stations.png` |

## Data

The input files in `data/` come from the data engineering stage and are not stored in this folder of the
repository. Place the four handover files (`rapidrail_integrated_station_daily_2023_2026.parquet`,
`rapidrail_integrated_feature_dictionary.csv`, `rapidrail_integrated_predictor_groups.rds`,
`rapidrail_final_integration_audit.rds`) in `data/` before running.

---

## Key findings (numbers are from the actual run)

**Data quality and populations (AO1, RQ1)**
- All 20 validation checks pass: 221,116 rows × 280 columns, 166 stations, 1,376 dates, no duplicate keys,
  no missing or negative ridership, all stored lags match the reference day, regional features constant within each date.
- 200,554 eligible station-days (744.8 M recorded trips). The common report period covers the whole study,
  so the disruption population equals the eligible population.
- Balanced panel: **123 of 166 stations** have all 280 matched days (1 Jan – 7 Oct) in every year. 2025 has only 146 stations in the data.
- Ridership is strongly right-skewed: mean 3,713, median 2,566, skewness 2.97, max 52,397. Only 132 zeros (0.07%).
  1,352 station-days (0.67%) are flagged as unusual by a within-station IQR rule. They were kept, not removed.

**Temporal (AO2–AO3, RQ2–RQ3)**
- Demand grows every year under both like-for-like definitions:
  comparable period +14.1% (2024), +9.7% (2025), +0.5% (2026); balanced panel +16.1%, +9.0%, +2.2%. Growth slows sharply in 2026.
- Weekly cycle: Tue–Fri are 0.4–2.5% above the weekday average, Monday is about 5% lower,
  Saturday is 26% lower and Sunday 35% lower. Adjusted for station and month: weekend **−36%** (95% CI −39 to −33).
- Public holidays: **−33%** adjusted (CI −37 to −28). Holiday weekdays look like ordinary weekends (about −33% vs an ordinary weekday).
- STL seasonal strength is 0.73 (strong weekly seasonality). The ACF peaks at every multiple of 7 days, even after detrending.
- Demand is most closely tied to the same weekday a week earlier (lag-7): pooled Spearman 0.96, median within-station 0.75 (lag-1 within-station is only 0.56).

**Spatial and spatiotemporal (AO4–AO5, RQ4–RQ5)**
- Busiest stations: KG18 Bukit Bintang (23,472/day), KJ10 KLCC (21,412), KJ15 KL Sentral (19,802),
  KG20 TRX (12,734). Demand concentrates in the city centre.
- LRT Kelana Jaya carries 35.0% of trips and MRT Kajang 29.4%. MRT Kajang has the highest mean per station-day (5,484).
  MRT Putrajaya has the lowest (1,368) but is still ramping up.
- Strongest 2023→2026 growth (balanced panel): Pusat Bandar Damansara +221%, Sultan Ismail +218%, TRX +216%.
- Demand is spatially clustered. Global Moran's I on log demand is 0.34–0.45 across 4/6/8-NN and a 2 km band (all p ≤ 0.002).
  LISA finds 2 High-High and 5 Low-Low locations after BH correction.

**Disruption evidence (AO6–AO8, RQ6–RQ8)**
- Collected announcements cover only 265 publication dates and 273 event dates out of 1,376 (about 19%).
  Zero reports means "none collected", not "no disruption".
- 4.7% of station-days are linked to a primary/other report. Most of these links are line-level (9,150 station-days).
  Local-issue (21), station-mention (310) and bus mechanisms (3–247) are very sparse.
- The top categories are service delay (230), technical (169) and maintenance (130). No rail-local category has
  enough support for its own model, so all 14 were skipped and documented.
- **Simpson's-paradox-style result:** unadjusted, report days look *busier* (+8% within-station). This is because
  reports fall on busy weekdays and in later, busier years. After station + month + weekday fixed effects,
  the primary-report association is **−2.9%** (CI −5.7 to 0.0, p = 0.0505, not significant). Under alternative specifications it stays
  negative but is not consistently significant (exact-date FE −2.4%, Poisson −0.6%, dropping the top-10 exposed stations −3.4%).
- Bus exposure has no robust association. Its direction changes across mechanisms and every interval includes zero.
  The rail×bus interaction (−12%) rests on only 54 station-days over 3 dates. Treat it as unreliable.

**Limitations to state in the report:** observational data (association, not causation); incomplete Facebook coverage;
2026 is a partial year; station openings change coverage; current-GTFS geography; sparse disruption mechanisms;
Spark ran in local mode, which is not a cluster.
