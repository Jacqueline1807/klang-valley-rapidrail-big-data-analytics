# =============================================================
# 32_descriptive_temporal.R
# Phase 3 - Descriptive, temporal and time-series analysis
# Merged from original scripts: 35_descriptive_analysis.R 36_temporal_analysis.R 37_time_series_analysis.R
# =============================================================
# AI assistance: this script was written with the help of Claude (Anthropic) and reviewed by Member 2.


# #############################################################
# PART: 35_descriptive_analysis
# #############################################################
# =============================================================
# Script 35 - Descriptive statistical analysis
# RQ1: What are the distribution, variability and coverage
#      characteristics of recorded rail demand?
# Population: rapidrail_eda (modelling-eligible station-days)
# =============================================================

# ---- 12.1 Overall descriptive statistics ---------------------------
ridership_summary <- rapidrail_eda %>%
  summarise(
    observations = n(),
    stations     = n_distinct(origin),
    total_trips  = sum(daily_ridership),
    mean         = mean(daily_ridership),
    median       = median(daily_ridership),
    sd           = sd(daily_ridership),
    minimum      = min(daily_ridership),
    maximum      = max(daily_ridership),
    Q1           = quantile(daily_ridership, 0.25),
    Q3           = quantile(daily_ridership, 0.75),
    IQR          = IQR(daily_ridership),
    p95          = quantile(daily_ridership, 0.95),
    p99          = quantile(daily_ridership, 0.99),
    skewness     = mean((daily_ridership - mean(daily_ridership))^3) / sd(daily_ridership)^3,
    zero_count   = sum(daily_ridership == 0),
    zero_pct     = mean(daily_ridership == 0) * 100
  )
save_table(ridership_summary, "overall_ridership_statistics.csv")

# ---- 12.2 Distribution: original and log scale ---------------------
ridership_histogram <- ggplot(rapidrail_eda, aes(daily_ridership)) +
  geom_histogram(bins = 60, fill = "#2878B5", colour = "white") +
  geom_vline(xintercept = ridership_summary$median, colour = "#C76B40", linetype = "dashed") +
  geom_vline(xintercept = ridership_summary$mean, colour = "black", linetype = "dotted") +
  scale_x_continuous(labels = comma) +
  scale_y_continuous(labels = comma) +
  labs(title = "Distribution of Daily Station Ridership",
       subtitle = sprintf("Median %s (dashed) vs mean %s (dotted); skewness %.2f",
                          comma(round(ridership_summary$median)),
                          comma(round(ridership_summary$mean)),
                          ridership_summary$skewness),
       x = "Recorded daily trips per station", y = "Station-day observations")
save_plot(ridership_histogram, "02_ridership_histogram.png")

ridership_log_histogram <- ggplot(rapidrail_eda, aes(log1p(daily_ridership))) +
  geom_histogram(bins = 60, fill = "#279589", colour = "white") +
  scale_y_continuous(labels = comma) +
  labs(title = "Log-Transformed Ridership Distribution",
       x = "log(1 + daily ridership)", y = "Station-day observations")
save_plot(ridership_log_histogram, "03_log_ridership_distribution.png")

ridership_boxplot <- ggplot(filter(rapidrail_eda, daily_ridership > 0), aes(rail_line, daily_ridership, fill = rail_line)) +
  geom_boxplot(outlier.alpha = 0.05, outlier.size = 0.4) +
  scale_y_log10(labels = comma) +
  scale_fill_manual(values = line_colours) +
  labs(title = "Station-Day Ridership Variability by Railway Line",
       subtitle = "Log scale (132 zero-ridership station-days not shown); boxes show the middle 50%",
       x = NULL, y = "Daily ridership (log scale)") +
  theme(legend.position = "none")
save_plot(ridership_boxplot, "03b_ridership_boxplot_by_line.png")

# ---- 12.3 Extremes ---------------------------------------------------
top_demand <- rapidrail_eda %>%
  select(date, weekday_label, origin, rail_line, daily_ridership, holiday_any_region, holiday_name) %>%
  arrange(desc(daily_ridership)) %>% slice_head(n = 20)
lowest_demand <- rapidrail_eda %>%
  select(date, weekday_label, origin, rail_line, daily_ridership, ridership_observation_status) %>%
  arrange(daily_ridership) %>% slice_head(n = 20)
save_table(top_demand, "highest_demand_observations.csv")
save_table(lowest_demand, "lowest_demand_observations.csv")

zero_ridership_summary <- rapidrail_eda %>%
  filter(daily_ridership == 0) %>%
  count(origin, rail_line, ridership_observation_status, name = "zero_days") %>%
  arrange(desc(zero_days))
save_table(zero_ridership_summary, "zero_ridership_summary.csv")

# ---- 12.4 Station-specific unusual observations (IQR rule) ---------
station_thresholds <- rapidrail_eda %>%
  group_by(origin) %>%
  summarise(
    Q1 = quantile(daily_ridership, 0.25),
    Q3 = quantile(daily_ridership, 0.75),
    station_IQR = Q3 - Q1,
    lower = Q1 - 1.5 * station_IQR,
    upper = Q3 + 1.5 * station_IQR,
    .groups = "drop"
  )

unusual_demand <- rapidrail_eda %>%
  left_join(station_thresholds, by = "origin") %>%
  filter(station_IQR > 0, daily_ridership < lower | daily_ridership > upper) %>%
  mutate(direction = if_else(daily_ridership > upper, "High", "Low")) %>%
  select(date, weekday_label, origin, rail_line, daily_ridership, lower, upper,
         direction, holiday_any_region, holiday_name, retro_station_primary_other_report_count)
save_table(unusual_demand, "station_unusual_demand.csv")

# Which dates produce the most unusual observations across the network?
unusual_by_date <- unusual_demand %>%
  count(date, weekday_label, direction, holiday_name, name = "unusual_stations") %>%
  arrange(desc(unusual_stations)) %>% slice_head(n = 30)
save_table(unusual_by_date, "unusual_demand_top_dates.csv")

log_note("Script 35: ", nrow(unusual_demand), " station-specific unusual station-days flagged (",
         round(100 * nrow(unusual_demand) / nrow(rapidrail_eda), 2), "%). Not removed.")


# #############################################################
# PART: 36_temporal_analysis
# #############################################################
# =============================================================
# Script 36 - Temporal analysis
# RQ2: When does rail demand increase or decrease?
# Population: rapidrail_eda; comparable + balanced for annual change
# =============================================================

# ---- 13.1 Daily trend + station coverage ---------------------------
daily_trend <- rapidrail_eda %>%
  group_by(date) %>%
  summarise(
    total_ridership        = sum(daily_ridership),
    mean_station_ridership = mean(daily_ridership),
    stations_covered       = n_distinct(origin),
    observations           = n(),
    .groups = "drop"
  ) %>%
  arrange(date)
save_table(daily_trend, "daily_ridership_trend.csv")

daily_plot <- ggplot(daily_trend, aes(date, total_ridership)) +
  geom_line(colour = "#2878B5", linewidth = 0.3) +
  geom_smooth(method = "loess", span = 0.15, se = FALSE, colour = "#C76B40", linewidth = 0.8) +
  scale_y_continuous(labels = comma) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
  labs(title = "Daily Urban Rail Ridership",
       subtitle = "Modelling-eligible stations, 1 Jan 2023 - 7 Oct 2026 (orange: smoothed trend)",
       x = "Date", y = "Recorded daily trips")
save_plot(daily_plot, "04_daily_ridership_trend.png")

coverage_plot <- ggplot(daily_trend, aes(date, stations_covered)) +
  geom_step(colour = "#1B3F66") +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
  labs(title = "Eligible Stations Covered per Day",
       subtitle = "Changes in coverage affect network totals independently of passenger behaviour",
       x = "Date", y = "Stations with eligible records")
save_plot(coverage_plot, "04b_daily_station_coverage.png", height = 5)

# ---- 13.2 Monthly trend --------------------------------------------
monthly_trend <- daily_trend %>%
  mutate(month_date = floor_date(date, "month")) %>%
  group_by(month_date) %>%
  summarise(
    total_monthly_trips      = sum(total_ridership),
    average_daily_trips      = mean(total_ridership),
    average_station_day      = sum(total_ridership) / sum(observations),
    average_station_coverage = mean(stations_covered),
    observed_days            = n(),
    expected_days            = days_in_month(first(month_date)),
    .groups = "drop"
  ) %>%
  mutate(complete_month = observed_days == expected_days)
save_table(monthly_trend, "monthly_ridership_trend.csv")

monthly_plot <- ggplot(monthly_trend, aes(month_date, average_daily_trips)) +
  geom_line(colour = "#2878B5", linewidth = 0.8) +
  geom_point(aes(shape = complete_month), size = 2.2, colour = "#2878B5") +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1),
                     labels = c(`TRUE` = "Complete", `FALSE` = "Partial")) +
  scale_y_continuous(labels = comma) +
  scale_x_date(date_breaks = "3 months", date_labels = "%b\n%Y") +
  labs(title = "Monthly Average Daily Rail Demand",
       subtitle = "Open point = partial month (October 2026)",
       x = "Month", y = "Average daily trips (network)", shape = NULL)
save_plot(monthly_plot, "05_monthly_ridership_trend.png")

# ---- 13.3 Annual: observed, comparable, balanced -------------------
annual_summary <- function(data) {
  data %>%
    group_by(year) %>%
    summarise(
      total_trips         = sum(daily_ridership),
      observed_days       = n_distinct(date),
      stations            = n_distinct(origin),
      station_days        = n(),
      average_daily_trips = total_trips / observed_days,
      mean_station_day    = mean(daily_ridership),
      .groups = "drop"
    ) %>%
    arrange(year) %>%
    mutate(
      yoy_growth_station_day_pct = (mean_station_day / lag(mean_station_day) - 1) * 100,
      yoy_growth_daily_trips_pct = (average_daily_trips / lag(average_daily_trips) - 1) * 100
    )
}
annual_observed   <- annual_summary(rapidrail_eda)
annual_comparable <- annual_summary(rapidrail_comparable)
annual_balanced   <- annual_summary(rapidrail_balanced)
save_table(annual_observed, "annual_observed.csv")
save_table(annual_comparable, "annual_comparable.csv")
save_table(annual_balanced, "annual_balanced.csv")

annual_compare_long <- bind_rows(
  annual_observed   %>% mutate(specification = "1. Observed (all eligible, full years)"),
  annual_comparable %>% mutate(specification = "2. Comparable period (1 Jan - 7 Oct)"),
  annual_balanced   %>% mutate(specification = paste0("3. Balanced panel (same ",
                                                         length(balanced_station_ids), " stations)"))
)
annual_plot <- ggplot(annual_compare_long,
                      aes(factor(year), mean_station_day, fill = specification)) +
  geom_col(position = position_dodge(0.85), width = 0.8) +
  geom_text(aes(label = comma(round(mean_station_day))),
            position = position_dodge(0.85), vjust = -0.4, size = 3) +
  scale_fill_manual(values = c("#9BB7D4", "#2878B5", "#1B3F66")) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Annual Demand Under Three Comparison Definitions",
       subtitle = "Mean ridership per station-day",
       x = "Year", y = "Mean daily trips per station", fill = NULL) +
  guides(fill = guide_legend(ncol = 1))
save_plot(annual_plot, "05b_annual_demand_comparison.png")

# ---- 13.4 Weekly pattern -------------------------------------------
weekday_summary <- rapidrail_eda %>%
  group_by(weekday_label) %>%
  summarise(
    observations     = n(),
    mean_ridership   = mean(daily_ridership),
    median_ridership = median(daily_ridership),
    sd_ridership     = sd(daily_ridership),
    .groups = "drop"
  ) %>%
  mutate(index_vs_weekday_mean = mean_ridership /
           mean(mean_ridership[weekday_label %in% weekday_labels[1:5]]) * 100)
save_table(weekday_summary, "weekday_summary.csv")

weekday_plot <- ggplot(filter(rapidrail_eda, daily_ridership > 0), aes(weekday_label, daily_ridership, fill = day_type)) +
  geom_boxplot(outlier.alpha = 0.03, outlier.size = 0.3) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 2.5, fill = "white") +
  scale_y_log10(labels = comma) +
  scale_fill_manual(values = c("Weekday" = "#2878B5", "Weekend" = "#C76B40")) +
  labs(title = "Ridership Distribution by Day of Week",
       subtitle = "Log scale (zero-ridership station-days not shown); diamond = mean",
       x = NULL, y = "Daily station ridership (log scale)", fill = NULL)
save_plot(weekday_plot, "06_weekday_demand.png")

# ---- 13.5 Holiday vs weekend ---------------------------------------
rapidrail_eda <- rapidrail_eda %>%
  mutate(calendar_condition = case_when(
    is_weekend == 0 & holiday_any_region == 0 ~ "Ordinary weekday",
    is_weekend == 0 & holiday_any_region == 1 ~ "Holiday weekday",
    is_weekend == 1 & holiday_any_region == 0 ~ "Ordinary weekend",
    is_weekend == 1 & holiday_any_region == 1 ~ "Holiday weekend"
  ),
  calendar_condition = factor(calendar_condition, levels = c(
    "Ordinary weekday", "Holiday weekday", "Ordinary weekend", "Holiday weekend")))

holiday_comparison <- rapidrail_eda %>%
  group_by(calendar_condition) %>%
  summarise(
    observations     = n(),
    distinct_dates   = n_distinct(date),
    mean_ridership   = mean(daily_ridership),
    median_ridership = median(daily_ridership),
    .groups = "drop"
  ) %>%
  mutate(pct_vs_ordinary_weekday =
           (mean_ridership / mean_ridership[calendar_condition == "Ordinary weekday"] - 1) * 100)
save_table(holiday_comparison, "holiday_comparison.csv")

holiday_plot <- ggplot(holiday_comparison,
                       aes(calendar_condition, mean_ridership, fill = calendar_condition)) +
  geom_col() +
  geom_text(aes(label = paste0(comma(round(mean_ridership)), "\n(",
                               sprintf("%+.0f%%", pct_vs_ordinary_weekday), ")")),
            vjust = -0.2, size = 3.5) +
  scale_fill_manual(values = c("#2878B5", "#86B4DD", "#C76B40", "#E9A985")) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.2))) +
  labs(title = "Mean Station-Day Ridership by Calendar Condition",
       subtitle = "Percentage relative to an ordinary weekday",
       x = NULL, y = "Mean daily trips per station") +
  theme(legend.position = "none")
save_plot(holiday_plot, "06b_holiday_weekend_comparison.png")

# ---- 13.6 Named holidays -------------------------------------------
holiday_name_summary <- rapidrail_eda %>%
  filter(holiday_any_region == 1) %>%
  group_by(holiday_name) %>%
  summarise(
    mean_ridership   = mean(daily_ridership),
    median_ridership = median(daily_ridership),
    distinct_dates   = n_distinct(date),
    weekend_share    = mean(is_weekend),
    observations     = n(),
    .groups = "drop"
  ) %>%
  mutate(pct_vs_ordinary_weekday = (mean_ridership /
           holiday_comparison$mean_ridership[holiday_comparison$calendar_condition == "Ordinary weekday"] - 1) * 100) %>%
  arrange(mean_ridership)
save_table(holiday_name_summary, "holiday_name_summary.csv")

named_holiday_plot <- ggplot(holiday_name_summary,
                             aes(reorder(holiday_name, pct_vs_ordinary_weekday), pct_vs_ordinary_weekday)) +
  geom_col(aes(fill = pct_vs_ordinary_weekday < 0)) +
  coord_flip() +
  scale_fill_manual(values = c(`TRUE` = "#C76B40", `FALSE` = "#2878B5"), guide = "none") +
  labs(title = "Mean Ridership on Named Public Holidays",
       subtitle = "Difference from an ordinary weekday station-day (all study years pooled)",
       x = NULL, y = "Difference from ordinary weekday (%)") +
  theme(axis.text.y = element_text(size = 7))
save_plot(named_holiday_plot, "06c_named_holiday_comparison.png", height = 9)

# ---- 13.7 Monthly seasonality heatmap ------------------------------
monthly_heatmap_data <- daily_trend %>%
  mutate(year = year(date), month = month(date)) %>%
  group_by(year, month) %>%
  summarise(average_daily_trips = mean(total_ridership),
            mean_station_day = sum(total_ridership) / sum(observations),
            observed_days = n(), .groups = "drop")

monthly_heatmap <- ggplot(monthly_heatmap_data,
                          aes(factor(month, levels = 1:12, labels = month.abb),
                              factor(year), fill = mean_station_day)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = comma(round(mean_station_day))), size = 3, colour = "white") +
  scale_fill_viridis_c(labels = comma, option = "D") +
  labs(title = "Monthly Seasonality of Rail Demand",
       subtitle = "Mean ridership per station-day; Oct 2026 partial (7 days); Nov-Dec 2026 not observed",
       x = "Month", y = "Year", fill = "Mean trips per station-day")
save_plot(monthly_heatmap, "07_monthly_seasonality.png", height = 5)

# ---- 13.8 Weekday x month ------------------------------------------
weekday_month_summary <- rapidrail_eda %>%
  group_by(month, weekday_label) %>%
  summarise(mean_ridership = mean(daily_ridership), observations = n(), .groups = "drop")
save_table(weekday_month_summary, "weekday_month_summary.csv")

weekday_month_heatmap <- ggplot(weekday_month_summary,
                                aes(factor(month, levels = 1:12, labels = month.abb),
                                    weekday_label, fill = mean_ridership)) +
  geom_tile(colour = "white") +
  scale_fill_viridis_c(labels = comma) +
  scale_y_discrete(limits = rev) +
  labs(title = "Weekday-by-Month Demand Pattern",
       subtitle = "Mean ridership per station-day, all years pooled",
       x = "Month", y = NULL, fill = "Mean trips")
save_plot(weekday_month_heatmap, "07b_weekday_month_heatmap.png", height = 5)


# #############################################################
# PART: 37_time_series_analysis
# #############################################################
# =============================================================
# Script 37 - Time-series analysis
# RQ3: Does rail demand show recurring weekly/seasonal patterns
#      and temporal dependence?
# Uses stations with complete eligible coverage over the full
# study period so the daily series is regular and gap-free.
# =============================================================

all_study_dates <- seq.Date(analysis_config$study_start, analysis_config$study_end, by = "day")

continuous_station_ids <- rapidrail_eda %>%
  group_by(origin) %>%
  summarise(observed_days = n_distinct(date), .groups = "drop") %>%
  filter(observed_days == length(all_study_dates)) %>%
  pull(origin)

continuous_daily <- rapidrail_eda %>%
  filter(origin %in% continuous_station_ids) %>%
  group_by(date) %>%
  summarise(total_ridership = sum(daily_ridership), .groups = "drop") %>%
  arrange(date)

stopifnot(
  nrow(continuous_daily) > 14,
  length(continuous_daily$date) == length(all_study_dates),
  all(continuous_daily$date == all_study_dates),
  all(is.finite(continuous_daily$total_ridership))
)
log_note("Script 37: continuous series uses ", length(continuous_station_ids),
         " stations with all ", length(all_study_dates), " days.")

# ---- 14.2 STL decomposition (weekly period) ------------------------
ridership_ts <- ts(continuous_daily$total_ridership, frequency = analysis_config$seasonal_period)
stl_result <- stl(ridership_ts, s.window = "periodic", robust = TRUE)

stl_data <- data.frame(
  date      = continuous_daily$date,
  observed  = continuous_daily$total_ridership,
  trend     = as.numeric(stl_result$time.series[, "trend"]),
  seasonal  = as.numeric(stl_result$time.series[, "seasonal"]),
  remainder = as.numeric(stl_result$time.series[, "remainder"])
)
save_table(stl_data, "stl_components.csv")

# Strength of seasonality/trend (Wang, Smith & Hyndman 2006 measures)
stl_strength <- data.frame(
  seasonal_strength = max(0, 1 - var(stl_data$remainder) / var(stl_data$seasonal + stl_data$remainder)),
  trend_strength    = max(0, 1 - var(stl_data$remainder) / var(stl_data$trend + stl_data$remainder)),
  weekly_seasonal_amplitude = diff(range(stl_data$seasonal[1:7]))
)
weekly_seasonal_profile <- stl_data %>%
  mutate(weekday = factor(wday(date, week_start = 1), levels = 1:7, labels = weekday_labels)) %>%
  group_by(weekday) %>%
  summarise(seasonal_effect = mean(seasonal), .groups = "drop")
save_table(stl_strength, "stl_strength.csv")
save_table(weekly_seasonal_profile, "stl_weekly_seasonal_profile.csv")

stl_plot <- stl_data %>%
  pivot_longer(-date, names_to = "component", values_to = "value") %>%
  mutate(component = factor(component, levels = c("observed", "trend", "seasonal", "remainder"))) %>%
  ggplot(aes(date, value)) +
  geom_line(colour = "#2878B5", linewidth = 0.3) +
  facet_wrap(~ component, ncol = 1, scales = "free_y") +
  scale_y_continuous(labels = comma) +
  labs(title = "Weekly Seasonal Decomposition (STL) of Rail Demand",
       subtitle = sprintf("%d continuously observed stations; seasonal strength %.2f, trend strength %.2f",
                          length(continuous_station_ids), stl_strength$seasonal_strength,
                          stl_strength$trend_strength),
       x = "Date", y = "Daily trips")
save_plot(stl_plot, "08_STL_decomposition.png", height = 10)

# ---- 14.3 ACF: original and detrended ------------------------------
make_acf <- function(x, label) {
  a <- acf(x, lag.max = 56, plot = FALSE)
  data.frame(lag = as.numeric(a$lag), correlation = as.numeric(a$acf), series = label) %>%
    filter(lag > 0)
}
acf_data <- bind_rows(
  make_acf(continuous_daily$total_ridership, "Original series"),
  make_acf(stl_data$observed - stl_data$trend, "Detrended series (observed - trend)")
)
save_table(acf_data, "acf_values.csv")
acf_bound <- qnorm(0.975) / sqrt(nrow(continuous_daily))

acf_plot <- ggplot(acf_data, aes(lag, correlation, fill = lag %% 7 == 0)) +
  geom_col() +
  geom_hline(yintercept = 0) +
  geom_hline(yintercept = c(-acf_bound, acf_bound), linetype = "dashed", colour = "grey40") +
  facet_wrap(~ series, ncol = 1) +
  scale_fill_manual(values = c(`FALSE` = "#2878B5", `TRUE` = "#C76B40")) +
  scale_x_continuous(breaks = seq(0, 56, 7)) +
  labs(title = "Autocorrelation of Daily Rail Demand",
       subtitle = "Orange bars = multiples of 7 days; dashed lines = approximate 95% bounds",
       x = "Lag (days)", y = "Autocorrelation") +
  theme(legend.position = "none")
save_plot(acf_plot, "09_ridership_acf.png", height = 8)

# ---- 14.4 Historical lag features vs target ------------------------
lag_columns <- paste0("ridership_lag_", analysis_config$lag_days, "d")

lag_relationships <- bind_rows(lapply(lag_columns, function(v) {
  valid <- complete.cases(rapidrail_eda$daily_ridership, rapidrail_eda[[v]])
  data.frame(
    variable           = v,
    valid_observations = sum(valid),
    pearson  = cor(rapidrail_eda$daily_ridership[valid], rapidrail_eda[[v]][valid]),
    spearman = cor(rapidrail_eda$daily_ridership[valid], rapidrail_eda[[v]][valid], method = "spearman")
  )
}))

# Within-station correlations remove persistent station-size differences
within_station_lag_cor <- bind_rows(lapply(lag_columns, function(v) {
  rapidrail_eda %>%
    group_by(origin) %>%
    summarise(
      pairs = sum(complete.cases(daily_ridership, .data[[v]])),
      spearman = if (pairs >= analysis_config$min_corr_pairs &&
                     sd(daily_ridership, na.rm = TRUE) > 0 &&
                     sd(.data[[v]], na.rm = TRUE) > 0) {
        cor(daily_ridership, .data[[v]], method = "spearman", use = "complete.obs")
      } else NA_real_,
      .groups = "drop"
    ) %>%
    mutate(variable = v)
}))
save_table(within_station_lag_cor, "station_lag_correlations.csv")

lag_relationships <- lag_relationships %>%
  left_join(within_station_lag_cor %>%
              group_by(variable) %>%
              summarise(stations_assessed = sum(!is.na(spearman)),
                        median_within_station_spearman = median(spearman, na.rm = TRUE),
                        .groups = "drop"),
            by = "variable")
save_table(lag_relationships, "lag_relationships.csv")

lag_plot <- ggplot(within_station_lag_cor %>% filter(!is.na(spearman)),
                   aes(factor(variable, levels = lag_columns), spearman)) +
  geom_boxplot(fill = "#86B4DD", outlier.size = 0.8) +
  geom_point(data = lag_relationships, aes(y = spearman), colour = "#C76B40", size = 3, shape = 18) +
  labs(title = "Historical Ridership Lags vs Same-Day Demand",
       subtitle = "Boxes: within-station Spearman correlations; orange diamond: pooled Spearman",
       x = NULL, y = "Spearman correlation")
save_plot(lag_plot, "09b_lag_correlations.png")
