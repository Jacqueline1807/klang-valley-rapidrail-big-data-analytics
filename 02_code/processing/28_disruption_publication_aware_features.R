
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 28_disruption_publication_aware_features.R
# Purpose: Construct publication-aware forecasting predictors
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(tidyr)
library(stringr)
library(purrr)


# 1. Load disruption and operational datasets ---------------

eligible_disruption_post_days <- readRDS(
  "01_data/intermediate/disruption_eligible_post_days.rds"
)

geographical_exposure_reference <- readRDS(
  "01_data/intermediate/disruption_geographical_exposure_reference.rds"
)

daily_exposure_primary_operational <- readRDS(
  "01_data/intermediate/disruption_daily_exposure_primary_operational.rds"
)

station_operation_reference <- readRDS(
  "01_data/reference/rail_station_operation_reference.rds"
)

ridership_station_day_eligibility <- readRDS(
  "01_data/intermediate/ridership_station_day_eligibility.rds"
)

post_category_reference <- readRDS(
  "01_data/intermediate/disruption_post_category_reference.rds"
)

category_audit <- readRDS(
  "03_outputs/audit/disruption_final_category_feature_audit.rds"
)

category_levels <- category_audit$category_dictionary$category_key

study_start <- min(ridership_station_day_eligibility$date)
study_end <- max(ridership_station_day_eligibility$date)

exposure_levels <- c(
  "rail_local_issue_candidate",
  "rail_station_mention",
  "rail_line_report",
  "bus_stop_text_reference",
  "bus_stop_proximity",
  "bus_route_proximity",
  "bus_route_historical"
)

primary_report_groups <- c(
  "primary_other_report",
  "planned",
  "recovery_or_mixed"
)


# 2. Construct publication reference ------------------------

# An announcement may describe several event dates,
# but it must be counted only once on its publication date.

publication_reference_all <- eligible_disruption_post_days %>%
  distinct(
    representative_post_id, record_id,
    verified_publication_date, report_group
  )

stopifnot(
  anyDuplicated(
    publication_reference_all$representative_post_id
  ) == 0L
)

# Restrict forecasting evidence to primary announcements
# with a uniquely verified publication date.
publication_reference_primary <- publication_reference_all %>%
  filter(
    !is.na(verified_publication_date),
    report_group %in% primary_report_groups
  )

publication_reference_excluded <- publication_reference_all %>%
  anti_join(
    publication_reference_primary,
    by = "representative_post_id"
  )

stopifnot(nrow(publication_reference_primary) > 0L)

publication_reference_summary <- tibble(
  eligible_announcement_days = nrow(eligible_disruption_post_days),
  distinct_announcements = nrow(publication_reference_all),
  primary_publication_announcements = nrow(publication_reference_primary),
  excluded_publication_announcements = nrow(publication_reference_excluded),
  earliest_primary_publication = min(
    publication_reference_primary$verified_publication_date
  ),
  latest_primary_publication = max(
    publication_reference_primary$verified_publication_date
  )
)

print(publication_reference_summary, width = Inf)


# 3. Prepare publication-level disruption categories -------

# Count each category once per published announcement.
# Historical category features use primary other reports.

publication_category_reference <- post_category_reference %>%
  distinct(representative_post_id, category_key) %>%
  inner_join(
    publication_reference_primary %>%
      select(
        representative_post_id,
        verified_publication_date,
        report_group
      ),
    by = "representative_post_id",
    relationship = "many-to-one"
  ) %>%
  filter(report_group == "primary_other_report")

stopifnot(
  all(publication_category_reference$category_key %in% category_levels)
)


# 4. Construct geographical publication evidence ------------

# Use geographical evidence directly instead of future
# event-day ridership availability.
# This avoids conditioning publication history on whether
# a future event-date observation exists.

station_publication_reference <- geographical_exposure_reference %>%
  filter(!spatial_evidence | coalesce(eligible_400m, FALSE)) %>%
  inner_join(
    publication_reference_primary %>%
      select(
        representative_post_id,
        verified_publication_date,
        report_group
      ),
    by = "representative_post_id",
    relationship = "many-to-one"
  ) %>%
  left_join(
    station_operation_reference %>%
      select(origin, operational_start_in_study),
    by = "origin",
    relationship = "many-to-one"
  ) %>%
  mutate(
    station_operational_at_publication =
      verified_publication_date >= operational_start_in_study,
    
    # TRX Putrajaya Line membership began in Phase 2.
    shared_line_unavailable_at_publication =
      exposure_type == "rail_line_report" &
      coalesce(route_code == "PYL", FALSE) &
      station_code == "KG20" &
      verified_publication_date < as.Date("2023-03-16")
  )

stopifnot(
  !anyNA(station_publication_reference$operational_start_in_study)
)

station_publication_eligibility_audit <- station_publication_reference %>%
  count(
    station_operational_at_publication,
    shared_line_unavailable_at_publication
  )

station_publication_eligible <- station_publication_reference %>%
  filter(
    station_operational_at_publication,
    !shared_line_unavailable_at_publication
  ) %>%
  distinct(
    representative_post_id,
    verified_publication_date,
    origin,
    exposure_type,
    report_group
  )


# 5. Define historical forecasting feature groups ----------

station_history_feature_levels <- c(
  "station_total",
  paste0("station_group_", primary_report_groups),
  paste0("station_exposure_", exposure_levels),
  paste0("station_cat_", category_levels)
)

regional_history_feature_levels <- c(
  "regional_total",
  paste0("regional_group_", primary_report_groups),
  paste0("regional_cat_", category_levels)
)

# Generate distinct station-level historical evidence.
station_history_evidence <- bind_rows(
  
  station_publication_eligible %>%
    transmute(
      origin, representative_post_id,
      publication_date = verified_publication_date,
      feature = "station_total"
    ),
  
  station_publication_eligible %>%
    transmute(
      origin, representative_post_id,
      publication_date = verified_publication_date,
      feature = paste0("station_group_", report_group)
    ),
  
  station_publication_eligible %>%
    transmute(
      origin, representative_post_id,
      publication_date = verified_publication_date,
      feature = paste0("station_exposure_", exposure_type)
    ),
  
  station_publication_eligible %>%
    distinct(
      origin,
      representative_post_id,
      verified_publication_date
    ) %>%
    inner_join(
      publication_category_reference %>%
        select(
          representative_post_id,
          verified_publication_date,
          category_key
        ),
      by = c(
        "representative_post_id",
        "verified_publication_date"
      ),
      relationship = "many-to-many"
    ) %>%
    transmute(
      origin, representative_post_id,
      publication_date = verified_publication_date,
      feature = paste0("station_cat_", category_key)
    )
  
) %>%
  distinct()

# Regional history is counted directly from announcements,
# rather than summing station-level counts.
regional_history_evidence <- bind_rows(
  
  publication_reference_primary %>%
    transmute(
      representative_post_id,
      publication_date = verified_publication_date,
      feature = "regional_total"
    ),
  
  publication_reference_primary %>%
    transmute(
      representative_post_id,
      publication_date = verified_publication_date,
      feature = paste0("regional_group_", report_group)
    ),
  
  publication_category_reference %>%
    transmute(
      representative_post_id,
      publication_date = verified_publication_date,
      feature = paste0("regional_cat_", category_key)
    )
  
) %>%
  distinct()

stopifnot(
  all(station_history_evidence$feature %in% station_history_feature_levels),
  all(regional_history_evidence$feature %in% regional_history_feature_levels),
  !anyNA(station_history_evidence$publication_date),
  !anyNA(regional_history_evidence$publication_date)
)


# 6. Construct historical publication windows --------------

# A published announcement contributes to the next seven
# calendar days, but never to its own publication date.

expand_publication_history <- function(data) {
  
  data %>%
    uncount(weights = 7L, .id = "days_after_publication") %>%
    mutate(
      date = publication_date + days_after_publication
    ) %>%
    filter(date >= study_start, date <= study_end)
}

operational_station_keys <- ridership_station_day_eligibility %>%
  filter(is_operational) %>%
  distinct(date, origin)

station_history_expanded <- expand_publication_history(
  station_history_evidence
) %>%
  semi_join(
    operational_station_keys,
    by = c("date", "origin")
  )

regional_history_expanded <- expand_publication_history(
  regional_history_evidence
)

# Confirm historical information precedes the prediction date.
stopifnot(
  all(
    station_history_expanded$publication_date <
      station_history_expanded$date
  ),
  
  all(
    regional_history_expanded$publication_date <
      regional_history_expanded$date
  ),
  
  all(station_history_expanded$days_after_publication %in% 1:7),
  all(regional_history_expanded$days_after_publication %in% 1:7)
)


# 7. Aggregate previous-day and previous-seven-day counts ---

aggregate_publication_history <- function(
    data, key_columns, feature_levels
) {
  
  data %>%
    group_by(across(all_of(key_columns)), feature) %>%
    summarise(
      prior1d = n_distinct(
        representative_post_id[days_after_publication == 1L]
      ),
      
      prior7d = n_distinct(representative_post_id),
      
      .groups = "drop"
    ) %>%
    mutate(
      feature = factor(feature, levels = feature_levels)
    ) %>%
    pivot_wider(
      names_from = feature,
      values_from = c(prior1d, prior7d),
      names_glue = "{.value}_{feature}_count",
      names_expand = TRUE,
      values_fill = 0L
    )
}

station_historical_forecast_features <- aggregate_publication_history(
  station_history_expanded,
  c("date", "origin"),
  station_history_feature_levels
)

regional_historical_forecast_features <- aggregate_publication_history(
  regional_history_expanded,
  "date",
  regional_history_feature_levels
)


# 8. Identify advance-known planned disruptions ------------

# Include planned reports only when published before the
# event date. Do not infer additional disruption dates.

advance_planned_post_days <- eligible_disruption_post_days %>%
  filter(
    report_group == "planned",
    !is.na(verified_publication_date),
    verified_publication_date < event_date
  )

advance_planned_summary <- advance_planned_post_days %>%
  summarise(
    distinct_announcements = n_distinct(representative_post_id),
    planned_announcement_days = n(),
    planned_calendar_dates = n_distinct(event_date),
    earliest_planned_date = if (n() > 0L) {
      min(event_date)
    } else {
      as.Date(NA)
    },
    latest_planned_date = if (n() > 0L) {
      max(event_date)
    } else {
      as.Date(NA)
    }
  )

# Use operationally eligible station exposure candidates
# and the primary 400m spatial threshold.
advance_planned_station_reference <- daily_exposure_primary_operational %>%
  semi_join(
    advance_planned_post_days,
    by = c("representative_post_id", "event_date")
  ) %>%
  distinct(
    representative_post_id,
    verified_publication_date,
    event_date,
    origin,
    exposure_type
  )

stopifnot(
  all(
    advance_planned_post_days$verified_publication_date <
      advance_planned_post_days$event_date
  ),
  
  all(
    advance_planned_station_reference$verified_publication_date <
      advance_planned_station_reference$event_date
  )
)

print(advance_planned_summary, width = Inf)


# 9. Generate advance-known forecasting features -----------

scheduled_station_feature_levels <- c(
  "scheduled_station_total_count",
  paste0("scheduled_station_", exposure_levels, "_count")
)

scheduled_station_evidence <- bind_rows(
  
  advance_planned_station_reference %>%
    transmute(
      date = event_date,
      origin,
      representative_post_id,
      feature = "scheduled_station_total_count"
    ),
  
  advance_planned_station_reference %>%
    transmute(
      date = event_date,
      origin,
      representative_post_id,
      feature = paste0(
        "scheduled_station_", exposure_type, "_count"
      )
    )
  
) %>%
  distinct()

station_scheduled_forecast_features <- scheduled_station_evidence %>%
  group_by(date, origin, feature) %>%
  summarise(
    announcement_count = n_distinct(representative_post_id),
    .groups = "drop"
  ) %>%
  mutate(
    feature = factor(
      feature, levels = scheduled_station_feature_levels
    )
  ) %>%
  pivot_wider(
    names_from = feature,
    values_from = announcement_count,
    names_expand = TRUE,
    values_fill = 0L
  )

regional_scheduled_forecast_features <- advance_planned_post_days %>%
  group_by(event_date) %>%
  summarise(
    scheduled_regional_total_count = n_distinct(representative_post_id),
    .groups = "drop"
  ) %>%
  rename(date = event_date)


# 10. Combine historical and scheduled features ------------

expected_station_forecast_columns <- c(
  paste0("prior1d_", station_history_feature_levels, "_count"),
  paste0("prior7d_", station_history_feature_levels, "_count"),
  scheduled_station_feature_levels
)

expected_regional_forecast_columns <- c(
  paste0("prior1d_", regional_history_feature_levels, "_count"),
  paste0("prior7d_", regional_history_feature_levels, "_count"),
  "scheduled_regional_total_count"
)

# Preserve feature columns even when a particular evidence
# combination has no collected announcements.
combine_forecast_features <- function(
    historical, scheduled, keys, expected_columns
) {
  
  result <- full_join(
    historical,
    scheduled,
    by = keys,
    relationship = "one-to-one"
  )
  
  for (column in setdiff(expected_columns, names(result))) {
    result[[column]] <- rep(0L, nrow(result))
  }
  
  result %>%
    mutate(
      across(all_of(expected_columns), ~ coalesce(.x, 0L))
    ) %>%
    select(all_of(c(keys, expected_columns))) %>%
    arrange(across(all_of(keys)))
}

daily_station_forecast_features <- combine_forecast_features(
  station_historical_forecast_features,
  station_scheduled_forecast_features,
  c("date", "origin"),
  expected_station_forecast_columns
)

daily_regional_forecast_features <- combine_forecast_features(
  regional_historical_forecast_features,
  regional_scheduled_forecast_features,
  "date",
  expected_regional_forecast_columns
)


# 11. Validate historical forecasting windows --------------

# Every previous-day count must be less than or equal
# to its corresponding previous-seven-day count.

validate_history_windows <- function(data, feature_levels) {
  
  all(vapply(
    feature_levels,
    function(feature) {
      
      one_day <- paste0("prior1d_", feature, "_count")
      seven_days <- paste0("prior7d_", feature, "_count")
      
      all(data[[one_day]] <= data[[seven_days]])
    },
    logical(1)
  ))
}

stopifnot(
  validate_history_windows(
    daily_station_forecast_features,
    station_history_feature_levels
  ),
  
  validate_history_windows(
    daily_regional_forecast_features,
    regional_history_feature_levels
  )
)

# Independently recalculate one regional forecasting record
# using the original verified publication dates.
forecast_test_row <- daily_regional_forecast_features %>%
  filter(prior1d_regional_total_count > 0L) %>%
  slice_head(n = 1)

stopifnot(nrow(forecast_test_row) == 1L)

forecast_test_date <- forecast_test_row$date[1]

expected_prior1d_count <- publication_reference_primary %>%
  filter(verified_publication_date == forecast_test_date - 1L) %>%
  summarise(expected = n_distinct(representative_post_id)) %>%
  pull(expected)

expected_prior7d_count <- publication_reference_primary %>%
  filter(
    verified_publication_date >= forecast_test_date - 7L,
    verified_publication_date < forecast_test_date
  ) %>%
  summarise(expected = n_distinct(representative_post_id)) %>%
  pull(expected)

forecast_feature_test <- tibble(
  prediction_date = forecast_test_date,
  expected_prior1d = expected_prior1d_count,
  generated_prior1d = forecast_test_row$prior1d_regional_total_count,
  expected_prior7d = expected_prior7d_count,
  generated_prior7d = forecast_test_row$prior7d_regional_total_count
)

stopifnot(
  forecast_feature_test$expected_prior1d ==
    forecast_feature_test$generated_prior1d,
  
  forecast_feature_test$expected_prior7d ==
    forecast_feature_test$generated_prior7d
)

print(forecast_feature_test, width = Inf)


# 12. Construct temporal report coverage reference ----------

# A date without a collected announcement does not prove
# that no disruption occurred.
# Coverage flags are audit metadata, not model predictors.

all_publication_dates <- publication_reference_all %>%
  filter(!is.na(verified_publication_date)) %>%
  pull(verified_publication_date) %>%
  unique()

primary_publication_dates <- unique(
  publication_reference_primary$verified_publication_date
)

event_report_dates <- unique(
  eligible_disruption_post_days$event_date
)

last_collected_publication_date <- max(all_publication_dates)
last_collected_event_date <- max(event_report_dates)

temporal_report_coverage_reference <- tibble(
  date = seq.Date(study_start, study_end, by = "day")
) %>%
  mutate(
    collected_publication_present =
      date %in% all_publication_dates,
    
    primary_publication_present =
      date %in% primary_publication_dates,
    
    collected_event_report_present =
      date %in% event_report_dates,
    
    year = format(date, "%Y"),
    month = format(date, "%Y-%m"),
    
    after_last_collected_publication =
      date > last_collected_publication_date,
    
    after_last_collected_event =
      date > last_collected_event_date
  )

# Summarise collected announcement coverage across time.
summarise_coverage <- function(data, period) {
  
  data %>%
    group_by(across(all_of(period))) %>%
    summarise(
      calendar_days = n(),
      days_with_publications = sum(collected_publication_present),
      days_with_primary_publications = sum(primary_publication_present),
      days_with_event_reports = sum(collected_event_report_present),
      event_report_coverage_pct = round(
        100 * days_with_event_reports / calendar_days, 2
      ),
      days_after_last_publication = sum(after_last_collected_publication),
      .groups = "drop"
    )
}

annual_report_coverage_audit <- summarise_coverage(
  temporal_report_coverage_reference, "year"
)

monthly_report_coverage_audit <- summarise_coverage(
  temporal_report_coverage_reference, "month"
)

temporal_coverage_end_summary <- tibble(
  ridership_study_end = study_end,
  last_collected_publication = last_collected_publication_date,
  last_collected_event = last_collected_event_date,
  days_after_last_publication = sum(
    temporal_report_coverage_reference$after_last_collected_publication
  ),
  days_after_last_event = sum(
    temporal_report_coverage_reference$after_last_collected_event
  )
)

print(annual_report_coverage_audit, width = Inf)
print(temporal_coverage_end_summary, width = Inf)


# 13. Audit forecasting feature sparsity --------------------

eligible_modelling_keys <- ridership_station_day_eligibility %>%
  filter(eligible_for_modelling) %>%
  distinct(date, origin)

profile_forecast_features <- function(data, columns, denominator) {
  
  map_dfr(columns, function(column) {
    
    x <- data[[column]]
    
    tibble(
      feature = column,
      total_count = sum(x),
      nonzero_observations = sum(x > 0),
      maximum_count = max(c(0, x)),
      nonzero_percentage = round(
        100 * sum(x > 0) / denominator, 5
      ),
      all_zero = all(x == 0)
    )
  })
}

station_forecast_profile <- profile_forecast_features(
  daily_station_forecast_features %>%
    semi_join(
      eligible_modelling_keys,
      by = c("date", "origin")
    ),
  expected_station_forecast_columns,
  nrow(eligible_modelling_keys)
)

regional_forecast_profile <- profile_forecast_features(
  daily_regional_forecast_features,
  expected_regional_forecast_columns,
  n_distinct(ridership_station_day_eligibility$date)
)

forecast_feature_count_summary <- tibble(
  station_forecast_features = length(expected_station_forecast_columns),
  regional_forecast_features = length(expected_regional_forecast_columns),
  station_nonzero_features = sum(!station_forecast_profile$all_zero),
  regional_nonzero_features = sum(!regional_forecast_profile$all_zero),
  station_all_zero_features = sum(station_forecast_profile$all_zero),
  regional_all_zero_features = sum(regional_forecast_profile$all_zero)
)

print(forecast_feature_count_summary, width = Inf)


# 14. Validate forecasting feature integrity ----------------

valid_forecast_counts <- function(data, columns) {
  
  all(vapply(
    data[columns],
    function(x) {
      is.numeric(x) &&
        !anyNA(x) &&
        all(is.finite(x)) &&
        all(x >= 0) &&
        all(x == floor(x))
    },
    logical(1)
  ))
}

stopifnot(
  nrow(publication_reference_primary) +
    nrow(publication_reference_excluded) ==
    nrow(publication_reference_all),
  
  anyDuplicated(
    daily_station_forecast_features[c("date", "origin")]
  ) == 0L,
  
  anyDuplicated(daily_regional_forecast_features$date) == 0L,
  
  nrow(anti_join(
    daily_station_forecast_features,
    operational_station_keys,
    by = c("date", "origin")
  )) == 0L,
  
  all(daily_station_forecast_features$date >= study_start),
  all(daily_station_forecast_features$date <= study_end),
  
  all(daily_regional_forecast_features$date >= study_start),
  all(daily_regional_forecast_features$date <= study_end),
  
  sum(
    daily_regional_forecast_features$scheduled_regional_total_count
  ) == nrow(advance_planned_post_days),
  
  valid_forecast_counts(
    daily_station_forecast_features,
    expected_station_forecast_columns
  ),
  
  valid_forecast_counts(
    daily_regional_forecast_features,
    expected_regional_forecast_columns
  )
)

if (
  length(expected_station_forecast_columns) != 58L |
  length(expected_regional_forecast_columns) != 37L |
  nrow(advance_planned_post_days) != 13L
) {
  warning("Forecasting feature coverage differs from expected counts.")
}


# 15. Export forecasting datasets and audit -----------------

saveRDS(
  publication_reference_primary,
  "01_data/intermediate/disruption_primary_publication_reference.rds"
)

saveRDS(
  publication_reference_excluded,
  "01_data/intermediate/disruption_excluded_publication_reference.rds"
)

saveRDS(
  station_history_evidence,
  "01_data/intermediate/disruption_station_publication_evidence.rds"
)

saveRDS(
  regional_history_evidence,
  "01_data/intermediate/disruption_regional_publication_evidence.rds"
)

saveRDS(
  advance_planned_post_days,
  "01_data/intermediate/disruption_advance_planned_post_days.rds"
)

saveRDS(
  advance_planned_station_reference,
  "01_data/intermediate/disruption_advance_planned_station_reference.rds"
)

saveRDS(
  daily_station_forecast_features,
  "01_data/processed/disruption_daily_station_forecast_features.rds"
)

saveRDS(
  daily_regional_forecast_features,
  "01_data/processed/disruption_daily_regional_forecast_features.rds"
)

saveRDS(
  temporal_report_coverage_reference,
  "01_data/reference/disruption_temporal_report_coverage.rds"
)

saveRDS(
  list(
    publication_summary = publication_reference_summary,
    station_publication_eligibility = station_publication_eligibility_audit,
    advance_planned_summary = advance_planned_summary,
    forecast_feature_test = forecast_feature_test,
    annual_report_coverage = annual_report_coverage_audit,
    monthly_report_coverage = monthly_report_coverage_audit,
    temporal_coverage_end = temporal_coverage_end_summary,
    station_feature_profile = station_forecast_profile,
    regional_feature_profile = regional_forecast_profile,
    feature_count_summary = forecast_feature_count_summary,
    prediction_horizon_days = 1L,
    historical_windows_days = c(1L, 7L),
    primary_spatial_threshold_m = 400
  ),
  "03_outputs/audit/disruption_forecast_feature_audit.rds"
)

message("Publication-aware forecasting features completed.")
message("Station predictors: ", length(expected_station_forecast_columns))
message("Regional predictors: ", length(expected_regional_forecast_columns))
