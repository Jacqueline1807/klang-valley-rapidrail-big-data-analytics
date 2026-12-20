# =============================================================
# 31_spark_sql.R
# Phase 2 - Apache Spark SQL analysis and Spark-vs-R cross-check
# Merged from original scripts: 34_spark_sql_analysis.R
# =============================================================
# AI assistance: this script was written with the help of Claude (Anthropic) and reviewed by Member 2.


# #############################################################
# PART: 34_spark_sql_analysis
# #############################################################
# =============================================================
# Script 34 - Apache Spark SQL analysis
# Purpose: run the main aggregations as Spark SQL queries on the
#          integrated Parquet file, save execution plans, and
#          cross-check Spark results against R (dplyr).
# Note: this is local-mode Spark (one machine). It shows continuity
#       with the project's Big Data architecture; it is NOT evidence
#       of a multi-node cluster. The 2.7 MB file does not need one.
# =============================================================

# Spark 3.5 needs Java 8/11/17 - point it at the installed JDK 17
Sys.setenv(JAVA_HOME = analysis_config$java_home)

spark_config_local <- spark_config()
spark_config_local$`sparklyr.shell.driver-memory` <- "2g"
spark_config_local$spark.sql.session.timeZone <- "UTC"

sc <- spark_connect(master = "local[*]", version = analysis_config$spark_version,
                    config = spark_config_local)
# (connection is closed explicitly with spark_disconnect() at the end of this part)

spark_environment <- data.frame(
  spark_version = as.character(spark_version(sc)),
  java_home     = Sys.getenv("JAVA_HOME"),
  master        = sc$master
)
save_table(spark_environment, "spark_environment.csv")

# ---- 11.2 Register the Parquet file as a Spark SQL table -----------
rapidrail_spark <- spark_read_parquet(
  sc, name = "rapidrail_integrated",
  path = normalizePath(input_path("rapidrail_integrated_station_daily_2023_2026.parquet"),
                       winslash = "/", mustWork = TRUE),
  memory = FALSE
)
spark_tables <- DBI::dbListTables(sc)

# ---- 11.3 - 11.7 Analytical SQL queries ----------------------------
spark_queries <- list(

  daily = "
SELECT date,
       SUM(daily_ridership)   AS total_ridership,
       AVG(daily_ridership)   AS mean_station_ridership,
       COUNT(DISTINCT origin) AS stations_covered,
       COUNT(*)               AS observations
FROM rapidrail_integrated
WHERE eligible_for_modelling = TRUE
GROUP BY date
ORDER BY date",

  monthly = "
SELECT year, month,
       SUM(daily_ridership)   AS monthly_ridership,
       AVG(daily_ridership)   AS mean_station_day,
       COUNT(DISTINCT date)   AS observed_days,
       COUNT(DISTINCT origin) AS stations_covered
FROM rapidrail_integrated
WHERE eligible_for_modelling = TRUE
GROUP BY year, month
ORDER BY year, month",

  station = "
SELECT origin, rail_line,
       SUM(daily_ridership)         AS total_ridership,
       AVG(daily_ridership)         AS average_ridership,
       STDDEV_SAMP(daily_ridership) AS sd_ridership,
       COUNT(DISTINCT date)         AS observed_days
FROM rapidrail_integrated
WHERE eligible_for_modelling = TRUE
GROUP BY origin, rail_line
ORDER BY average_ridership DESC",

  line = "
SELECT rail_line, year, month,
       SUM(daily_ridership)   AS total_ridership,
       AVG(daily_ridership)   AS mean_station_day,
       COUNT(DISTINCT origin) AS stations
FROM rapidrail_integrated
WHERE eligible_for_modelling = TRUE
GROUP BY rail_line, year, month
ORDER BY rail_line, year, month",

  weekday = "
SELECT day_of_week, weekday_name,
       CASE WHEN holiday_any_region = 1 THEN 'Public holiday' ELSE 'Non-holiday' END AS holiday_status,
       COUNT(*)                           AS observations,
       AVG(daily_ridership)               AS mean_ridership,
       PERCENTILE_APPROX(daily_ridership, 0.5) AS approx_median
FROM rapidrail_integrated
WHERE eligible_for_modelling = TRUE
GROUP BY day_of_week, weekday_name,
         CASE WHEN holiday_any_region = 1 THEN 'Public holiday' ELSE 'Non-holiday' END
ORDER BY day_of_week, holiday_status",

  disruption = "
SELECT rail_line,
       CASE WHEN retro_station_primary_other_report_count > 0 THEN 'Report present'
            WHEN retro_station_primary_other_report_count = 0 THEN 'No collected report'
            ELSE 'Unknown' END AS report_status,
       COUNT(*)             AS observations,
       AVG(daily_ridership) AS average_ridership
FROM rapidrail_integrated
WHERE eligible_for_modelling = TRUE AND in_common_report_period = TRUE
GROUP BY rail_line,
         CASE WHEN retro_station_primary_other_report_count > 0 THEN 'Report present'
              WHEN retro_station_primary_other_report_count = 0 THEN 'No collected report'
              ELSE 'Unknown' END
ORDER BY rail_line, report_status",

  # Window function: each station's rank within its line, by mean demand
  station_rank_window = "
WITH station_avg AS (
  SELECT origin, rail_line, AVG(daily_ridership) AS average_ridership
  FROM rapidrail_integrated
  WHERE eligible_for_modelling = TRUE
  GROUP BY origin, rail_line
)
SELECT rail_line, origin, average_ridership,
       RANK() OVER (PARTITION BY rail_line ORDER BY average_ridership DESC) AS rank_in_line,
       average_ridership / SUM(average_ridership) OVER (PARTITION BY rail_line) AS share_of_line
FROM station_avg
ORDER BY rail_line, rank_in_line"
)

spark_results <- list()
query_timings <- data.frame(query = character(), rows_returned = integer(), seconds = numeric())
for (q in names(spark_queries)) {
  t0 <- Sys.time()
  spark_results[[q]] <- DBI::dbGetQuery(sc, spark_queries[[q]])
  query_timings <- rbind(query_timings, data.frame(
    query = q, rows_returned = nrow(spark_results[[q]]),
    seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2)))
  save_table(spark_results[[q]], paste0("spark_", q, "_results.csv"))
  writeLines(spark_queries[[q]], file.path("outputs/spark_execution_plans", paste0(q, "_query.sql")))

  # ---- 11.8 Save the extended execution plan for each query --------
  plan <- DBI::dbGetQuery(sc, paste("EXPLAIN EXTENDED", spark_queries[[q]]))
  writeLines(as.character(plan[[1]]),
             file.path("outputs/spark_execution_plans", paste0(q, "_query_plan.txt")))
}
save_table(query_timings, "spark_query_timings.csv")

daily_spark <- spark_results$daily

# ---- 11.9 Cross-check Spark vs R -----------------------------------
daily_r_check <- rapidrail_eda %>%
  group_by(date) %>%
  summarise(total_ridership_r = sum(daily_ridership), observations_r = n(), .groups = "drop")

spark_r_check <- daily_spark %>%
  mutate(date = as.Date(date)) %>%
  full_join(daily_r_check, by = "date") %>%
  mutate(ridership_difference   = total_ridership - total_ridership_r,
         observation_difference = observations - observations_r)
save_table(spark_r_check, "spark_r_validation.csv")

station_r_check <- rapidrail_eda %>%
  group_by(origin) %>% summarise(total_r = sum(daily_ridership), .groups = "drop") %>%
  full_join(spark_results$station %>% select(origin, total_ridership), by = "origin")

spark_validation_summary <- data.frame(
  check = c("Daily dates match", "Daily totals match", "Daily row counts match",
            "Station totals match", "Grand total matches"),
  passed = c(
    all(!is.na(spark_r_check$ridership_difference)),
    all(abs(spark_r_check$ridership_difference) < 1e-6, na.rm = TRUE),
    all(spark_r_check$observation_difference == 0, na.rm = TRUE),
    all(abs(station_r_check$total_r - station_r_check$total_ridership) < 1e-6),
    isTRUE(all.equal(sum(daily_spark$total_ridership), sum(rapidrail_eda$daily_ridership)))
  )
)
save_table(spark_validation_summary, "spark_r_validation_summary.csv")
stopifnot(all(spark_validation_summary$passed))

spark_disconnect(sc)
log_note("Script 34: ", length(spark_queries), " Spark SQL queries run on Spark ",
         spark_environment$spark_version, "; Spark vs R cross-check passed.")
