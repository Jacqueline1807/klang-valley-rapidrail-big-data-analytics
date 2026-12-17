
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 27_disruption_daily_feature_engineering.R
# Purpose: Generate daily retrospective disruption features
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(tidyr)
library(stringr)
library(purrr)


# 1. Load temporally eligible datasets ----------------------

eligible_disruption_post_days <- readRDS(
  "01_data/intermediate/disruption_eligible_post_days.rds"
)

daily_exposure_primary_operational <- readRDS(
  "01_data/intermediate/disruption_daily_exposure_primary_operational.rds"
)

ridership_station_day_eligibility <- readRDS(
  "01_data/intermediate/ridership_station_day_eligibility.rds"
)

exposure_levels <- c(
  "rail_local_issue_candidate",
  "rail_station_mention",
  "rail_line_report",
  "bus_stop_text_reference",
  "bus_stop_proximity",
  "bus_route_proximity",
  "bus_route_historical"
)

report_group_levels <- c(
  "primary_other_report",
  "planned",
  "recovery_or_mixed",
  "secondary"
)

stopifnot(
  anyDuplicated(
    eligible_disruption_post_days[
      c("representative_post_id", "event_date")
    ]
  ) == 0L,
  all(eligible_disruption_post_days$report_group %in% report_group_levels)
)


# 2. Generate station-level exposure features ---------------

# Count each announcement once per station, date,
# exposure type and report group.
daily_station_report_reference <- daily_exposure_primary_operational %>%
  distinct(
    event_date, origin, representative_post_id,
    exposure_type, report_group
  )

stopifnot(
  all(daily_station_report_reference$exposure_type %in% exposure_levels),
  all(daily_station_report_reference$report_group %in% report_group_levels)
)

# Generate all 7 exposure types x 4 report groups.
# Factor levels preserve features even when no report
# belongs to a particular combination.
daily_station_features <- daily_station_report_reference %>%
  mutate(
    exposure_type = factor(exposure_type, levels = exposure_levels),
    report_group = factor(report_group, levels = report_group_levels)
  ) %>%
  group_by(event_date, origin, exposure_type, report_group) %>%
  summarise(
    announcement_count = n_distinct(representative_post_id),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = c(exposure_type, report_group),
    values_from = announcement_count,
    names_glue = "{exposure_type}_{report_group}_count",
    names_expand = TRUE,
    values_fill = 0L
  ) %>%
  rename(date = event_date)


# 3. Generate distinct station and regional report counts ---

# A single announcement can contribute to several exposure
# types. Count distinct announcements to avoid inflation.
summarise_report_counts <- function(data, grouping_keys, prefix) {
  
  data %>%
    group_by(across(all_of(grouping_keys))) %>%
    summarise(
      total_report_count = n_distinct(representative_post_id),
      
      primary_other_report_count = n_distinct(
        representative_post_id[report_group == "primary_other_report"]
      ),
      
      planned_report_count = n_distinct(
        representative_post_id[report_group == "planned"]
      ),
      
      recovery_report_count = n_distinct(
        representative_post_id[report_group == "recovery_or_mixed"]
      ),
      
      secondary_report_count = n_distinct(
        representative_post_id[report_group == "secondary"]
      ),
      
      .groups = "drop"
    ) %>%
    rename_with(
      ~ paste0(prefix, "_", .x),
      ends_with("_count")
    ) %>%
    rename(date = event_date)
}

daily_station_totals <- summarise_report_counts(
  daily_station_report_reference,
  c("event_date", "origin"),
  "station"
)

daily_station_features <- daily_station_features %>%
  left_join(
    daily_station_totals,
    by = c("date", "origin"),
    relationship = "one-to-one"
  )

# Regional counts are derived directly from announcements,
# not by summing station-level counts.
daily_regional_report_reference <- eligible_disruption_post_days %>%
  left_join(
    daily_station_report_reference %>%
      distinct(representative_post_id, event_date) %>%
      mutate(eligible_geographical_evidence = TRUE),
    by = c("representative_post_id", "event_date"),
    relationship = "one-to-one"
  ) %>%
  mutate(
    eligible_geographical_evidence = coalesce(
      eligible_geographical_evidence, FALSE
    )
  )

daily_regional_features <- summarise_report_counts(
  daily_regional_report_reference,
  "event_date",
  "regional"
)

# Preserve announcements without resolved station exposure.
regional_unlocalized_counts <- daily_regional_report_reference %>%
  group_by(event_date) %>%
  summarise(
    regional_unlocalized_report_count = n_distinct(
      representative_post_id[!eligible_geographical_evidence]
    ),
    .groups = "drop"
  ) %>%
  rename(date = event_date)

daily_regional_features <- daily_regional_features %>%
  left_join(
    regional_unlocalized_counts,
    by = "date",
    relationship = "one-to-one"
  )

stopifnot(
  ncol(daily_station_features) == 35L,
  ncol(daily_regional_features) == 7L
)


# 4. Prepare disruption category reference ------------------

# Preserve all extracted NLP categories.
# Announcements without recognised categories remain
# available under the label "unclassified".
prepare_report_categories <- function(x) {
  x <- unique(str_trim(as.character(x)))
  x <- x[!is.na(x) & nzchar(x)]
  
  if (length(x) == 0L) "unclassified" else sort(x)
}

post_category_reference <- eligible_disruption_post_days %>%
  select(
    representative_post_id, record_id, event_date,
    report_group, disruption_categories
  ) %>%
  mutate(
    disruption_categories = map(
      disruption_categories, prepare_report_categories
    )
  ) %>%
  unnest_longer(
    disruption_categories,
    values_to = "report_category"
  ) %>%
  distinct()

# Convert category labels into consistent feature names.
report_category_dictionary <- post_category_reference %>%
  distinct(report_category) %>%
  mutate(
    category_key = report_category %>%
      str_to_lower() %>%
      str_replace_all("[^a-z0-9]+", "_") %>%
      str_remove("^_+") %>%
      str_remove("_+$")
  ) %>%
  arrange(category_key)

stopifnot(
  !anyNA(report_category_dictionary$category_key),
  all(report_category_dictionary$category_key != ""),
  anyDuplicated(report_category_dictionary$category_key) == 0L
)

post_category_reference <- post_category_reference %>%
  left_join(
    report_category_dictionary,
    by = "report_category",
    relationship = "many-to-one"
  )

category_levels <- report_category_dictionary$category_key


# 5. Construct category-specific geographical evidence ------

# Group related geographical evidence into five scopes
# to avoid unnecessary duplication of category features.
scope_levels <- c(
  "rail_local",
  "rail_station_mention",
  "rail_line",
  "bus_stop",
  "bus_route"
)

station_category_report_reference <- daily_station_report_reference %>%
  inner_join(
    post_category_reference %>%
      select(
        representative_post_id, event_date,
        report_group, category_key
      ),
    by = c(
      "representative_post_id", "event_date", "report_group"
    ),
    relationship = "many-to-many"
  ) %>%
  mutate(
    evidence_scope = case_when(
      exposure_type == "rail_local_issue_candidate" ~ "rail_local",
      exposure_type == "rail_station_mention" ~ "rail_station_mention",
      exposure_type == "rail_line_report" ~ "rail_line",
      
      exposure_type %in% c(
        "bus_stop_text_reference", "bus_stop_proximity"
      ) ~ "bus_stop",
      
      exposure_type %in% c(
        "bus_route_proximity", "bus_route_historical"
      ) ~ "bus_route",
      
      TRUE ~ NA_character_
    )
  ) %>%
  distinct(
    event_date, origin, representative_post_id,
    report_group, evidence_scope, category_key
  )

stopifnot(
  !anyNA(station_category_report_reference$evidence_scope)
)


# 6. Aggregate daily disruption categories ------------------

# Retain all report groups in long-format datasets.
daily_station_categories_long <- station_category_report_reference %>%
  group_by(
    event_date, origin, evidence_scope,
    category_key, report_group
  ) %>%
  summarise(
    announcement_count = n_distinct(representative_post_id),
    .groups = "drop"
  )

daily_regional_categories_long <- post_category_reference %>%
  group_by(event_date, category_key, report_group) %>%
  summarise(
    announcement_count = n_distinct(representative_post_id),
    .groups = "drop"
  )

# Wide-format category features use primary other reports.
# Planned, recovery and secondary category evidence remains
# available in the long-format reference datasets.
daily_station_category_features <- daily_station_categories_long %>%
  filter(report_group == "primary_other_report") %>%
  select(-report_group) %>%
  mutate(
    evidence_scope = factor(evidence_scope, levels = scope_levels),
    category_key = factor(category_key, levels = category_levels)
  ) %>%
  pivot_wider(
    names_from = c(evidence_scope, category_key),
    values_from = announcement_count,
    names_glue = "cat_{evidence_scope}_{category_key}_report_count",
    names_expand = TRUE,
    values_fill = 0L
  ) %>%
  rename(date = event_date)

daily_regional_category_features <- daily_regional_categories_long %>%
  filter(report_group == "primary_other_report") %>%
  select(-report_group) %>%
  mutate(
    category_key = factor(category_key, levels = category_levels)
  ) %>%
  pivot_wider(
    names_from = category_key,
    values_from = announcement_count,
    names_glue = "cat_regional_{category_key}_report_count",
    names_expand = TRUE,
    values_fill = 0L
  ) %>%
  rename(date = event_date)


# 7. Combine geographical and category features -------------

# Zero represents no collected report of that category,
# not confirmation that no disruption occurred.
daily_station_disruption_features_final <- daily_station_features %>%
  left_join(
    daily_station_category_features,
    by = c("date", "origin"),
    relationship = "one-to-one"
  ) %>%
  mutate(
    across(starts_with("cat_"), ~ coalesce(.x, 0L))
  ) %>%
  arrange(date, origin)

daily_regional_disruption_features_final <- daily_regional_features %>%
  left_join(
    daily_regional_category_features,
    by = "date",
    relationship = "one-to-one"
  ) %>%
  mutate(
    across(starts_with("cat_"), ~ coalesce(.x, 0L))
  ) %>%
  arrange(date)

station_feature_columns <- setdiff(
  names(daily_station_disruption_features_final),
  c("date", "origin")
)

regional_feature_columns <- setdiff(
  names(daily_regional_disruption_features_final),
  "date"
)


# 8. Audit category coverage and feature sparsity -----------

category_overview <- post_category_reference %>%
  group_by(report_category) %>%
  summarise(
    distinct_announcements = n_distinct(representative_post_id),
    announcement_days = n_distinct(representative_post_id, event_date),
    calendar_dates = n_distinct(event_date),
    .groups = "drop"
  ) %>%
  arrange(desc(announcement_days))

category_scope_summary <- station_category_report_reference %>%
  group_by(evidence_scope, category_key, report_group) %>%
  summarise(
    announcements = n_distinct(representative_post_id),
    rail_stations = n_distinct(origin),
    station_days = n_distinct(event_date, origin),
    announcement_station_days = n_distinct(
      representative_post_id, event_date, origin
    ),
    .groups = "drop"
  )

category_scope_overview <- station_category_report_reference %>%
  group_by(evidence_scope) %>%
  summarise(
    distinct_categories = n_distinct(category_key),
    announcements = n_distinct(representative_post_id),
    rail_stations = n_distinct(origin),
    station_days = n_distinct(event_date, origin),
    .groups = "drop"
  )

eligible_modelling_keys <- ridership_station_day_eligibility %>%
  filter(eligible_for_modelling) %>%
  select(date, origin)

# Profile sparsity relative to the complete modelling
# population, including station-days without reports.
profile_report_features <- function(data, columns, denominator) {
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

station_feature_profile <- profile_report_features(
  daily_station_disruption_features_final %>%
    semi_join(eligible_modelling_keys, by = c("date", "origin")),
  station_feature_columns,
  nrow(eligible_modelling_keys)
)

regional_feature_profile <- profile_report_features(
  daily_regional_disruption_features_final,
  regional_feature_columns,
  n_distinct(ridership_station_day_eligibility$date)
)

# Retain sparse and all-zero features for later selection.
station_all_zero_features <- station_feature_profile %>%
  filter(all_zero)

regional_all_zero_features <- regional_feature_profile %>%
  filter(all_zero)


# 9. Validate daily feature integrity -----------------------

valid_count_columns <- function(data, columns) {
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
  # Ensure unique analytical keys.
  anyDuplicated(
    daily_station_disruption_features_final[c("date", "origin")]
  ) == 0L,
  
  anyDuplicated(
    daily_regional_disruption_features_final$date
  ) == 0L,
  
  # Category joins must not introduce additional rows.
  nrow(daily_station_disruption_features_final) ==
    nrow(daily_station_features),
  
  nrow(daily_regional_disruption_features_final) ==
    nrow(daily_regional_features),
  
  # Every eligible announcement-day has category evidence.
  nrow(anti_join(
    eligible_disruption_post_days,
    post_category_reference,
    by = c("representative_post_id", "event_date")
  )) == 0L,
  
  # Every assigned station-day must exist and be operational.
  nrow(anti_join(
    daily_station_disruption_features_final,
    ridership_station_day_eligibility %>% filter(is_operational),
    by = c("date", "origin")
  )) == 0L,
  
  # Preserve all eligible announcement-days.
  sum(
    daily_regional_disruption_features_final$regional_total_report_count
  ) == nrow(eligible_disruption_post_days),
  
  # Distinct report groups must reconcile with total counts.
  all(
    daily_station_features$station_total_report_count ==
      rowSums(daily_station_features %>%
                select(
                  station_primary_other_report_count,
                  station_planned_report_count,
                  station_recovery_report_count,
                  station_secondary_report_count
                ))
  ),
  
  all(
    daily_regional_features$regional_total_report_count ==
      rowSums(daily_regional_features %>%
                select(
                  regional_primary_other_report_count,
                  regional_planned_report_count,
                  regional_recovery_report_count,
                  regional_secondary_report_count
                ))
  ),
  
  # Validate numerical feature values.
  valid_count_columns(
    daily_station_disruption_features_final,
    station_feature_columns
  ),
  
  valid_count_columns(
    daily_regional_disruption_features_final,
    regional_feature_columns
  ),
  
  # Preserve the expected category feature structure.
  sum(startsWith(station_feature_columns, "cat_")) ==
    length(scope_levels) * length(category_levels),
  
  sum(startsWith(regional_feature_columns, "cat_")) ==
    length(category_levels)
)

feature_count_summary <- tibble(
  category_labels = length(category_levels),
  station_feature_rows = nrow(daily_station_disruption_features_final),
  regional_feature_rows = nrow(daily_regional_disruption_features_final),
  station_predictor_candidates = length(station_feature_columns),
  regional_predictor_candidates = length(regional_feature_columns),
  station_all_zero_features = nrow(station_all_zero_features),
  regional_all_zero_features = nrow(regional_all_zero_features)
)

print(category_overview, n = Inf)
print(category_scope_overview, width = Inf)
print(feature_count_summary, width = Inf)


# 10. Export retrospective disruption features --------------

saveRDS(
  post_category_reference,
  "01_data/intermediate/disruption_post_category_reference.rds"
)

saveRDS(
  daily_station_categories_long,
  "01_data/intermediate/disruption_daily_station_categories_long.rds"
)

saveRDS(
  daily_regional_categories_long,
  "01_data/intermediate/disruption_daily_regional_categories_long.rds"
)

saveRDS(
  daily_station_disruption_features_final,
  "01_data/processed/disruption_daily_station_features_final.rds"
)

saveRDS(
  daily_regional_disruption_features_final,
  "01_data/processed/disruption_daily_regional_features_final.rds"
)

saveRDS(
  list(
    category_dictionary = report_category_dictionary,
    category_overview = category_overview,
    category_scope_summary = category_scope_summary,
    category_scope_overview = category_scope_overview,
    station_feature_profile = station_feature_profile,
    regional_feature_profile = regional_feature_profile,
    station_all_zero_features = station_all_zero_features,
    regional_all_zero_features = regional_all_zero_features,
    feature_count_summary = feature_count_summary
  ),
  "03_outputs/audit/disruption_final_category_feature_audit.rds"
)

message("Daily retrospective disruption features completed.")
