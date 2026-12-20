# Klang Valley Rapid Rail Big Data Analytics

## Project Title

**Spatiotemporal Analysis and Prediction of Urban Rail Travel Demand
in Klang Valley Using Big Data Analytics (2023–2026)**

## 1. Project Overview

This project investigates spatial and temporal patterns in urban rail
travel demand in Klang Valley, examines the association between
transport disruption announcements and ridership, and compares
Multiple Linear Regression (MLR) and XGBoost for predicting daily
station-level ridership.

The project integrates large-scale ridership records, public holiday
information, transport network references and disruption announcement
text into a unified analytical dataset.

Apache Spark SQL is used for large-scale data processing, aggregation
and integration, while R is used for data preprocessing, statistical
analysis, predictive modelling and visualization.

## 2. Project Objectives

1. Integrate heterogeneous transport datasets using big data
   processing techniques.

2. Investigate spatial and temporal patterns in urban rail travel
   demand across Klang Valley.

3. Examine the association between reported transport disruptions
   and station-level ridership.

4. Develop and compare Multiple Linear Regression and XGBoost
   models for predicting daily station-level ridership.

## 3. Data Sources

Six main source datasets are used in this project.

| Dataset | Purpose |
|---|---|
| Rapid Rail Origin-Destination Ridership | Historical travel demand |
| Malaysian Public Holidays | Holiday-related travel patterns |
| Rapid Rail GTFS | Railway stations, coordinates and network information |
| Rapid KL Bus GTFS | Bus routes, stops and bus–rail connectivity |
| MRT Feeder Bus GTFS | Feeder bus routes and railway connectivity |
| Rapid KL Facebook Announcements | Transport disruption information |

### 3.1 Rapid Rail Origin-Destination Ridership

Source: Malaysia's Official Open Data Portal (data.gov.my).

Data catalogue:

https://data.gov.my/data-catalogue/ridership_od_rapidrail_daily

Annual Parquet datasets:

- [2023](https://storage.data.gov.my/transportation/rail/rapidrail_2023_daily.parquet)
- [2024](https://storage.data.gov.my/transportation/rail/rapidrail_2024_daily.parquet)
- [2025](https://storage.data.gov.my/transportation/rail/rapidrail_2025_daily.parquet)
- [2026](https://storage.data.gov.my/transportation/rail/rapidrail_2026_daily.parquet)

The analytical study period is restricted to 1 January 2023
through 7 October 2026.

### 3.2 Malaysian Public Holidays

Public holiday information for Kuala Lumpur, Putrajaya and Selangor
was compiled into a manually prepared reference workbook.

Required input:

    01_data/manual/PublicHoliday_Malaysia_2023_Nov2026.xlsx

### 3.3 Rapid Rail GTFS

https://api.data.gov.my/gtfs-static/prasarana?category=rapid-rail-kl

Provides railway station coordinates, route identifiers and
railway network information.

### 3.4 Rapid KL Bus GTFS

https://api.data.gov.my/gtfs-static/prasarana?category=rapid-bus-kl

Provides bus routes, bus stops and route-stop relationships.

### 3.5 MRT Feeder Bus GTFS

https://api.data.gov.my/gtfs-static/prasarana?category=rapid-bus-mrtfeeder

Provides feeder bus routes, stops and railway connectivity information.

Official GTFS API documentation:

https://developer.data.gov.my/realtime-api/gtfs-static.en

### 3.6 Rapid KL Facebook Announcements

Transport disruption announcements were collected from the official [Rapid KL Facebook page](https://www.facebook.com/myrapid) using keyword-based searches and JavaScript executed through the browser's Developer Tools (DevTools) Console.

Three Malay search keywords were used:

- `kemaskini` — service updates
- `gangguan` — service disruptions
- `kelewatan` — service delays

Searches were conducted separately for each year from 2023 to 2026. A JavaScript-based collection mechanism using `MutationObserver` captured dynamically loaded posts as the search results were scrolled. The collected records were exported into separate JSON files according to their search year and keyword.

A total of **1,566 raw records across 12 JSON files** were collected.

The collected announcements were imported into R for preprocessing and manual verification, including recovery of missing publication dates, source URLs and incomplete announcement text. Subsequent processing involved text normalization, date extraction, deduplication, evidence screening, disruption classification and geographical entity extraction.

As the collection relied on Facebook search results rather than a complete historical archive, the collected announcements may not represent every transport disruption that occurred during the study period.

**Required inputs:**

- `01_data/raw/disruption_raw/`
- `01_data/manual/disruption_manual_verification (done).xlsx`

These supplementary inputs are provided separately in `RapidRail_Required_Inputs.zip`.

The project combines structured datasets (ridership records and GTFS feeds) with unstructured sources (the official holiday document and the announcement text, stored as JSON files).

## 4. Technologies and Tools

| Technology | Application |
|---|---|
| R and RStudio | Data processing, analysis and modelling |
| Apache Spark SQL | Large-scale data aggregation and integration |
| sparklyr and DBI | R–Spark connectivity and SQL execution |
| Apache Arrow and Parquet | Efficient data reading, storage and export |
| dplyr, stringr and purrr | Data manipulation and text processing |
| openxlsx | Excel workbook processing |
| geosphere | Geographical distance calculations |
| GTFS | Transport network representation |
| Haversine and Karney | Spatial distance algorithm comparison |
| fixest | Statistical association analysis |
| ggplot2 | Data visualization |
| Multiple Linear Regression | Statistical predictive modelling |
| XGBoost | Machine learning regression |

## 5. Project Structure

    BDA/
    |
    |-- main_data_engineering.R     # Data engineering pipeline (Scripts 00–29)
    |-- main_data_analysis.R        # Data analysis pipeline (Scripts 30–36)
    |-- main_machine_learning.R     # Predictive modelling pipeline (Steps 02–08)
    |-- README.md
    |-- .gitignore
    |-- BDA.Rproj
    |
    |-- 01_data/
    |   |-- raw/                    # not in repository
    |   |-- manual/                 # not in repository
    |   |-- intermediate/           # created when the pipeline runs
    |   |-- processed/              # final analytical Parquet dataset
    |   |-- reference/              # predictor groups
    |
    |-- 02_code/
    |   |-- setup/                  # Script 00
    |   |-- ingestion/              # Scripts 01–06
    |   |-- preprocessing/          # Scripts 07–15
    |   |-- processing/             # Scripts 16–28
    |   |-- integration/            # Script 29
    |   |-- machine_learning/       # Predictive modelling scripts 02–08
    |
    |-- 03_outputs/
    |   |-- Group_7_Dashboard.html  # final interactive dashboard
    |   |-- audit/                  # final integration audit
    |   |-- logs/                   # created when the pipeline runs
    |   |-- machine_learning/       # created by the predictive modelling run
    |
    |-- 04_documentation/
    |   |-- data_dictionary/        # feature dictionary
    |
    |-- data_analysis_code/
        |-- main_member2.R          # Member 2's runner for Scripts 30–36; called by main_data_analysis.R
        |-- config/
        |-- scripts/                # Analysis scripts 30–36 and report figures
        |-- outputs/                # tables, figures, maps, logs, Spark execution plans
        |-- README.md

Raw data, manually prepared inputs and intermediate files are
excluded from the GitHub repository. Folders marked "created when
the pipeline runs" are generated automatically.

The three parts use separate script numbering: data engineering
uses 00–29, data analysis continues with 30–36, and predictive
modelling uses its own steps 02–08.

## 6. Project Pipelines

The project runs as three pipelines in sequence. Data engineering
builds the final analytical dataset, which the data analysis and
predictive modelling pipelines then use independently.

### 6.1 Data Engineering Pipeline (Scripts 00–29)

The data engineering pipeline consists of 30 sequential scripts,
organized according to their processing responsibilities and
executed through `main_data_engineering.R`.

| Scripts | Processing Stage |
|---|---|
| 00 | Environment and Spark setup |
| 01–06 | Multi-source data ingestion |
| 07–15 | Data preprocessing |
| 16–28 | Data processing and feature engineering |
| 29 | Final Spark SQL integration and validation |

The pipeline includes:

1. Environment and Spark configuration.
2. Multi-source data ingestion.
3. Ridership data cleaning and standardization.
4. Disruption announcement verification and deduplication.
5. Station-level daily ridership aggregation.
6. Disruption category and transport entity extraction.
7. Railway and bus network mapping using GTFS.
8. Haversine and Karney distance algorithm comparison.
9. Geographical disruption exposure classification.
10. Temporal and operational eligibility assessment.
11. Calendar, holiday and historical ridership feature engineering.
12. Retrospective and publication-aware disruption feature engineering.
13. Final Spark SQL integration.
14. Independent data validation and analytical dataset export.

### 6.2 Data Analysis Pipeline (Scripts 30–36)

The data analysis pipeline consists of seven sequential scripts in
`data_analysis_code/scripts/`, executed through `main_data_analysis.R`.

| Script | Analysis Stage |
|---|---|
| 30 | Environment setup, data understanding, quality validation and analytical populations |
| 31 | Apache Spark SQL analysis and Spark–R cross-check |
| 32 | Descriptive, temporal and time-series analysis |
| 33 | Spatial, spatiotemporal and spatial statistical analysis |
| 34 | Disruption coverage, descriptive and relationship analysis |
| 35 | Statistical associations and sensitivity analysis |
| 36 | Export of results and final validation |

Three additional scripts in the same folder produce the figures used
in the technical report (`report_figure_*.R`).

### 6.3 Predictive Modelling Pipeline (Steps 02–08)

The predictive modelling pipeline consists of six sequential scripts
in `02_code/machine_learning/`, executed through
`main_machine_learning.R`. Steps 03 and 04 share one script.

| Step | Modelling Stage |
|---|---|
| 02 | Data inspection, modelling eligibility and predictor screening |
| 03–04 | Final predictor selection and chronological data preparation |
| 05 | Multiple Linear Regression: validation on 2025 and refit on 2023–2025 |
| 06 | XGBoost: chronological validation, parameter selection and final refit |
| 07 | Final model comparison on the 2026 test period |
| 08 | Model interpretation and residual diagnostics |

## 7. Final Analytical Dataset

| Attribute | Value |
|---|---|
| Total observations | 221,116 |
| Total variables | 280 |
| Railway station identifiers | 166 |
| Calendar dates | 1,376 |
| Modelling-eligible observations | 200,554 |
| Excluded observations | 20,562 |
| Study period | 1 January 2023 – 7 October 2026 |
| Observation unit | Station-day |
| Primary key | date + origin |
| Prediction target | daily_ridership |
| File format | Parquet |

Each row represents one railway station on one calendar date.

Daily ridership represents recorded trips originating from a
station, rather than the number of unique passengers.

### Annual Observation Distribution

| Year | Station-Day Observations | Stations |
|---|---:|---:|
| 2023 | 60,590 | 166 |
| 2024 | 60,756 | 166 |
| 2025 | 53,290 | 146 |
| 2026 | 46,480 | 166 |
| Total | 221,116 | 166 unique identifiers |

### Feature Composition

| Feature Family | Variables |
|---|---:|
| Temporal key | 1 |
| Prediction target | 1 |
| Station identifiers | 3 |
| Spatial references | 2 |
| Calendar features | 16 |
| Public holiday features | 7 |
| Historical ridership features | 4 |
| Retrospective station disruption features | 103 |
| Retrospective regional disruption features | 20 |
| Publication-aware station disruption features | 58 |
| Publication-aware regional disruption features | 37 |
| Descriptive and quality metadata | 28 |
| Total | 280 |

The integrated dataset contains candidate variables for multiple
analytical purposes. Not all 280 variables are used in the final
statistical analysis or predictive models.

## 8. Member Responsibilities

### Jacqueline Nicole James (Member 1) – Data Engineering

- Multi-source data collection and ingestion.
- Data cleaning, preprocessing and validation.
- Apache Spark SQL processing.
- Disruption announcement processing.
- Spatial and temporal integration.
- GTFS network mapping and spatial distance comparison.
- Feature engineering.
- Final analytical dataset preparation.
- Feature dictionary and integration audit.

### Nur Allyssa binti Roslan Sah (Member 2) – Exploratory and Statistical Analysis

- Descriptive and statistical analysis.
- Temporal ridership analysis.
- Spatial ridership analysis.
- Disruption announcement analysis.
- Assessment of disruption-ridership associations.
- Data visualization and dashboard development.

### Batrisyia Balqis binti Begurdy (Member 3) – Predictive Modelling

- Feature selection and preparation.
- Time-based training, validation and testing split.
- Multiple Linear Regression modelling.
- XGBoost modelling.
- Hyperparameter tuning.
- Model performance evaluation using MAE, RMSE and R-squared.
- Predictive model comparison.

## 9. System Requirements

### Software Environment

The data engineering pipeline was developed using:

- Windows 11
- R 4.3.3
- RStudio
- Java Development Kit 17
- Apache Spark 3.5.9

Other operating systems may require adjustments to local file
paths, Java configuration and Spark settings.

### R Packages

Install the core R packages if they are not already available:

```r
install.packages(c(
  "sparklyr",
  "DBI",
  "arrow",
  "dplyr",
  "stringr",
  "purrr",
  "openxlsx",
  "geosphere",
  "fixest",
  "ggplot2",
  "xgboost"
))
```

Additional dependencies are identified in the library declarations
of the individual scripts.

Java and Spark are required for rebuilding the data engineering
pipeline but are not required merely to load the final Parquet
dataset for downstream analysis.

## 10. How to Run

The project supports two usage paths depending on whether
the user intends to rebuild the analytical dataset or conduct
downstream analysis using the existing dataset.

### Option A – Use the Final Analytical Dataset

This is the recommended starting point for exploratory analysis,
statistical analysis, visualization and predictive modelling.

1. Clone or obtain the repository.
2. Open BDA.Rproj in RStudio.
3. Ensure that the working directory is the project root.
4. Install the required R packages.
5. Load the final analytical dataset.

```r
library(arrow)
library(dplyr)

rapidrail <- read_parquet(
  "01_data/processed/rapidrail_integrated_station_daily_2023_2026.parquet"
)

dim(rapidrail)

View(head(rapidrail, 5))
```

Expected dimensions:

    221116    280

For operational ridership analysis, retain observations that
satisfy the operational modelling eligibility requirements:

```r
rapidrail_eda <- rapidrail %>%
  filter(eligible_for_modelling == TRUE)

nrow(rapidrail_eda)
```

Expected number of eligible observations:

    200554

The original data engineering pipeline does not need to be
rerun when using the existing final analytical dataset.

### Option B – Run the Complete Data Engineering Pipeline

Before executing the pipeline:

1. Obtain the source datasets listed in Section 3.
2. Restore the required manually prepared input files.
3. Restore the collected disruption JSON files.
4. Ensure the project directory structure is correct.
5. Configure Java 17 and Apache Spark 3.5.x.
6. Install all required R packages.
7. Open BDA.Rproj in RStudio.

The required manually prepared inputs include:

    01_data/manual/PublicHoliday_Malaysia_2023_Nov2026.xlsx
    01_data/manual/disruption_manual_verification (done).xlsx
    01_data/raw/disruption_raw/

Set the working directory to the project root if required:

```r
setwd("path/to/BDA")
```

Execute the main data engineering pipeline:

```r
required_dirs <- c(
  "01_data/raw",
  "01_data/manual",
  "01_data/intermediate",
  "01_data/processed",
  "01_data/reference",
  "03_outputs/audit",
  "03_outputs/logs",
  "03_outputs/figures",
  "04_documentation/data_dictionary",
  "04_documentation/references"
)

for (d in required_dirs) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

source("main_data_engineering.R")
```

Alternatively, execute Scripts 00 through 29 sequentially
in the same R session.

Start with:

```r
source("02_code/setup/00_setup.R")
```

Continue with the remaining scripts in numerical order until
the final integration script:

```r
source("02_code/integration/29_rapidrail_final_integration.R")
```

Each processing script depends on outputs generated by earlier
scripts. Therefore, scripts should be executed in the intended
pipeline order.

### Option C – Run the Data Analysis Pipeline

From the project root, with the final analytical dataset in place:

```r
source("main_data_analysis.R")
```

This runs Scripts 30–36 (Section 6.2), then the weekly-pattern and
busiest-station report figures. A full run takes about 4 minutes. Results are written to
`data_analysis_code/outputs/`.
See `data_analysis_code/README.md` for details. Spark SQL needs
Java 17 and, on Windows, `winutils.exe`; without it the Spark step
is skipped and the rest still runs.

### Option D – Run the Predictive Modelling Pipeline

From the project root, with the final analytical dataset and feature
dictionary in place:

```r
source("main_machine_learning.R")
```

This runs Steps 02–08 in order (Section 6.3).

The predictive modelling pipeline requires the `arrow`, `ggplot2`
and `xgboost` packages. Both models are evaluated using MAE, RMSE
and R-squared.

Results are written to `03_outputs/machine_learning/`, including
trained models, hyperparameter tuning results, prediction results,
performance comparisons, feature importance, residual diagnostics
and supporting visualizations. Existing results are backed up
before a new run.

## 11. Pipeline Outputs

Successful pipeline execution produces the following
analytical and supporting files.

### Final Analytical Dataset

    01_data/processed/
    rapidrail_integrated_station_daily_2023_2026.parquet

Contains the complete integrated station-day analytical dataset.

### Feature Dictionary

    04_documentation/data_dictionary/
    rapidrail_integrated_feature_dictionary.csv

Provides individual variable descriptions, data types, feature
families, analytical usage and availability notes.

Load the feature dictionary:

```r
feature_dictionary <- read.csv(
  "04_documentation/data_dictionary/rapidrail_integrated_feature_dictionary.csv"
)

View(feature_dictionary)
```

### Predictor Groups

    01_data/reference/
    rapidrail_integrated_predictor_groups.rds

Contains predefined candidate feature groups generated during
data engineering.

These groups document the engineered analytical possibilities
rather than the final predictors selected for the implemented
MLR and XGBoost models.

```r
predictor_groups <- readRDS(
  "01_data/reference/rapidrail_integrated_predictor_groups.rds"
)

names(predictor_groups)
```

### Integration Audit

    03_outputs/audit/
    rapidrail_final_integration_audit.rds

Contains dataset validation results, coverage summaries,
feature sparsity, operational eligibility statistics and
the Spark execution plan.

```r
integration_audit <- readRDS(
  "03_outputs/audit/rapidrail_final_integration_audit.rds"
)

integration_audit$dataset_summary
integration_audit$annual_summary
integration_audit$modelling_population
```

### Execution Logs

Generated pipeline logs, SQL integration queries and Spark
execution plans are stored in:

    03_outputs/logs/

Additional intermediate datasets and validation audits are
generated throughout the pipeline.

### Dashboard

    03_outputs/
    Group_7_Dashboard.html

A self-contained, 12-page interactive dashboard summarising the
data engineering, data analysis and predictive modelling results.
All charts, fonts and images are embedded in the file, so it works
offline. GitHub displays HTML files as code, so download the file
and open it in a web browser.

### Analysis and Modelling Outputs

Data analysis results are written to `data_analysis_code/outputs/`.
Predictive modelling results are written to
`03_outputs/machine_learning/`.

## 12. Analytical Guidelines

### 12.1 Operational Eligibility

Operational ridership analysis should account for station
opening dates and reporting reliability.

Preopening observations and uncertain initial reporting
periods should not be treated as ordinary operational
passenger demand.

### 12.2 Disruption Features

Retrospective disruption features describe collected reports
associated with the event date.

Publication-aware features describe previously published
announcements and advance scheduled disruptions.

Disruption features were constructed during data engineering
to support analytical investigation and potential predictive use.

In the implemented project, disruption information is examined
through statistical association analysis and is not included
as an input in the final MLR and XGBoost predictive models.

A disruption count of zero indicates that no corresponding
qualifying collected announcement was detected. It does not
establish the absence of actual disruptions.

Multiple disruption categories and geographical exposure types
may describe the same announcement.

Regional report counts are repeated across station observations
sharing the same date and must not be summed across stations
when calculating regional announcement totals.

### 12.3 Historical Ridership Features

Historical ridership lags represent recorded trips at the
same station exactly 1, 7, 14 or 28 calendar days earlier.

A seven-day lag represents the ridership value on one specific
earlier date, rather than the accumulated ridership over seven days.

Missing historical ridership observations should not automatically
be replaced with zero.

### 12.4 Predictive Modelling

The predictive analysis compares Multiple Linear Regression
and XGBoost using time-based data partitioning.

Feature selection and hyperparameter tuning should avoid
using information from the held-out test period.

Predictive performance is evaluated using:

- Mean Absolute Error (MAE).
- Root Mean Squared Error (RMSE).
- Coefficient of Determination (R-squared).

## 13. Research Limitations

- Collected disruption announcements may not represent every
  transport disruption that occurred.

- Announcement frequency is not equivalent to actual
  disruption frequency.

- Current GTFS references are used for historical
  geographical mapping.

- The primary spatial proximity threshold of 400 metres
  represents potential connectivity rather than verified
  passenger transfer behaviour or walking distance.

- Geographical exposure does not establish that every
  associated station was directly affected by a disruption.

- Historical ridership publication latency has not been
  independently verified.

- Some engineered disruption features are highly sparse
  or entirely zero.

- Statistical associations between disruption announcements
  and ridership do not establish causation.

- The 2026 study period ends on 7 October. Therefore, its
  annual ridership totals are not directly comparable
  with complete calendar years.

## 14. Reproducibility and Data Availability

All 30 data engineering scripts were executed successfully
in numerical order, including final dataset integration,
validation and export.

The `main_data_engineering.R` script provides a centralized
entry point for executing the data engineering pipeline.

The repository provides the data engineering source code,
final analytical dataset and supporting documentation.

Raw datasets, manually prepared inputs and intermediate
processing files are excluded from version control to
avoid unnecessary storage and distribution of source records.

The complete data engineering pipeline requires access to
the original input files, including the public holiday
workbook, collected disruption JSON files and manual
verification workbook. These files must be obtained
separately from the project team.

The exported analytical Parquet file serves as the
supported starting point for downstream analysis,
visualization and predictive modelling.

The data analysis and predictive modelling pipelines can be
reproduced directly from this repository, because they only need
the final analytical dataset and supporting files already included.
The XGBoost model uses a fixed random seed (44103). The Spark SQL
step of the data analysis requires Java 17 and, on Windows,
`winutils.exe`.

Online ridership datasets and GTFS feeds may be updated
over time. Exact reproduction of the submitted dataset
requires the original source snapshots used during
project development.

### Supplementary Input Files

The required manual workbooks and collected disruption JSON
files are submitted separately in
`RapidRail_Required_Inputs.zip`.

Extract the ZIP into the project root directory to restore
the required input folder structure before rebuilding the
data engineering pipeline.

## 15. AI Assistance

AI-assisted code is acknowledged in the relevant script comments.

## 16. Academic Project

**Course:** KD44103 – Big Data Analytics

**Faculty:** Faculty of Computing and Informatics

**University:** Universiti Malaysia Sabah
