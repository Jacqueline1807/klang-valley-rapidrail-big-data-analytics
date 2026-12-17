
# ============================================================
# BIG DATA ANALYTICS GROUP PROJECT
# Script: 26_disruption_temporal_eligibility.R
# Purpose: Validate disruption dates and station availability
# AI-assisted (ChatGPT), 6 December 2026
# ============================================================

library(dplyr)
library(tidyr)
library(stringr)
library(purrr)
library(arrow)


# 1. Load disruption, geographical and ridership data -------

event_classified <- readRDS(
  "01_data/intermediate/disruption_event_classified_refined.rds"
)

geographical_exposure_reference <- readRDS(
  "01_data/intermediate/disruption_geographical_exposure_reference.rds"
)

rail_station_crosswalk_refined <- readRDS(
  "01_data/reference/gtfs_rail_station_crosswalk_refined.rds"
)

daily_origin <- read_parquet(
  "01_data/processed/rapidrail_daily_origin_2023_2026.parquet"
) %>%
  mutate(date = as.Date(date))

stopifnot(
  nrow(daily_origin) > 0L,
  !anyNA(daily_origin[c("date", "origin")]),
  anyDuplicated(daily_origin[c("date", "origin")]) == 0L
)

# Derive the study period from actual ridership observations.
study_start <- min(daily_origin$date)
study_end <- max(daily_origin$date)

ridership_temporal_audit <- daily_origin %>%
  summarise(
    total_observations = n(),
    first_date = min(date),
    last_date = max(date),
    calendar_dates = n_distinct(date),
    station_identifiers = n_distinct(origin),
    missing_ridership = sum(is.na(daily_ridership)),
    zero_ridership = sum(daily_ridership == 0, na.rm = TRUE)
  )

print(ridership_temporal_audit, width = Inf)


# 2. Establish station observation periods ------------------

# First recorded observation and first positive ridership
# are not necessarily the public opening date.
station_temporal_reference <- daily_origin %>%
  group_by(origin) %>%
  summarise(
    first_observed_date = min(date),
    last_observed_date = max(date),
    observed_days = n_distinct(date),
    positive_ridership_days = sum(daily_ridership > 0, na.rm = TRUE),
    
    first_positive_date = if (any(daily_ridership > 0, na.rm = TRUE)) {
      min(date[daily_ridership > 0], na.rm = TRUE)
    } else {
      as.Date(NA)
    },
    
    .groups = "drop"
  ) %>%
  left_join(
    rail_station_crosswalk_refined %>%
      select(origin, station_code, station_prefix),
    by = "origin",
    relationship = "many-to-one"
  )

stopifnot(
  !anyNA(station_temporal_reference$station_code),
  anyDuplicated(station_temporal_reference$origin) == 0L
)


# 3. Establish documented station operational dates ---------

# References:
# MRT Putrajaya Line Phase 1 and Phase 2:
# https://www.mymrt.com.my/projects/putrajaya-line/
#
# Shah Alam Line opening:
# https://www.bernama.com/en/general/news.php?id=2574012
#
# Putrajaya station code sequence:
# https://klrailguide.com/lines/putrajaya-line/

station_operation_reference <- station_temporal_reference %>%
  mutate(
    station_number = as.integer(str_extract(station_code, "[0-9]+")),
    
    operational_group = case_when(
      station_prefix == "SA" ~ "Shah Alam Line",
      
      station_prefix %in% c("PYL", "PY") &
        station_number >= 14L ~ "Putrajaya Phase 2",
      
      station_prefix %in% c("PYL", "PY") &
        station_number <= 13L ~ "Putrajaya Phase 1",
      
      TRUE ~ "Existing rail network"
    ),
    
    public_opening_date = case_when(
      operational_group == "Shah Alam Line" ~ as.Date("2026-06-29"),
      operational_group == "Putrajaya Phase 2" ~ as.Date("2023-03-16"),
      operational_group == "Putrajaya Phase 1" ~ as.Date("2022-06-16"),
      TRUE ~ as.Date(NA)
    ),
    
    # Existing lines are assumed operational at study commencement.
    # Their actual historical opening dates are not assigned.
    operational_date_basis = case_when(
      operational_group == "Existing rail network" ~
        "Assumed operational at study commencement",
      TRUE ~ "Documented public opening date"
    ),
    
    operational_start_in_study = pmax(
      study_start,
      coalesce(public_opening_date, study_start)
    ),
    
    days_between_opening_and_first_positive = as.integer(
      first_positive_date - public_opening_date
    ),
    
    first_positive_timing = case_when(
      is.na(public_opening_date) ~ "Exact opening date not assigned",
      is.na(first_positive_date) ~ "No positive ridership observed",
      first_positive_date < public_opening_date ~
        "Positive ridership before public opening",
      first_positive_date == public_opening_date ~
        "First positive on public opening date",
      TRUE ~ "First positive after public opening"
    )
  )

stopifnot(
  !anyNA(station_operation_reference$operational_start_in_study)
)

station_operation_summary <- station_operation_reference %>%
  count(
    operational_group,
    public_opening_date,
    operational_date_basis,
    name = "station_identifiers"
  )

station_opening_comparison <- station_operation_reference %>%
  filter(operational_group != "Existing rail network") %>%
  select(
    station_code, origin, operational_group,
    public_opening_date, first_positive_date,
    days_between_opening_and_first_positive,
    first_positive_timing
  )

print(station_operation_summary, width = Inf)


# 4. Determine ridership observation eligibility ------------

# Preserve every ridership observation while distinguishing
# operational observations from pre-opening records.

ridership_station_day_eligibility <- daily_origin %>%
  left_join(
    station_operation_reference %>%
      select(
        origin, station_code, station_prefix,
        operational_group, public_opening_date,
        operational_start_in_study, first_positive_date
      ),
    by = "origin",
    relationship = "many-to-one"
  ) %>%
  mutate(
    is_operational = date >= operational_start_in_study,
    
    preopening_zero =
      !is_operational & daily_ridership == 0,
    
    preopening_positive =
      !is_operational & daily_ridership > 0,
    
    # The initial Shah Alam reporting gap is uncertain.
    # Zero records do not necessarily mean no passengers travelled.
    initial_coverage_uncertain =
      operational_group == "Shah Alam Line" &
      is_operational &
      (is.na(first_positive_date) | date < first_positive_date),
    
    ridership_observation_status = case_when(
      is.na(daily_ridership) ~ "Missing ridership value",
      preopening_positive ~ "Positive record before public opening",
      preopening_zero ~ "Pre-operational zero",
      !is_operational ~ "Other pre-operational record",
      initial_coverage_uncertain ~ "Operational - initial coverage uncertain",
      daily_ridership < 0 ~ "Invalid negative ridership",
      daily_ridership == 0 ~ "Operational zero ridership",
      daily_ridership > 0 ~ "Operational positive ridership",
      TRUE ~ "Other unresolved observation"
    ),
    
    eligible_for_modelling =
      is_operational &
      !initial_coverage_uncertain &
      !is.na(daily_ridership) &
      daily_ridership >= 0
  )

stopifnot(
  nrow(ridership_station_day_eligibility) == nrow(daily_origin),
  identical(
    ridership_station_day_eligibility$daily_ridership,
    daily_origin$daily_ridership
  ),
  !anyNA(ridership_station_day_eligibility$eligible_for_modelling)
)


# 5. Prepare disruption event and publication dates ---------

# Accept a publication date only when exactly one distinct
# verified date is available. Do not substitute the event date.
get_single_verified_date <- function(x) {
  x <- unique(as.Date(x[!is.na(x)]))
  
  if (length(x) == 1L) {
    as.character(x)
  } else {
    NA_character_
  }
}

disruption_post_days <- event_classified %>%
  mutate(
    event_date = as.Date(event_date),
    
    verified_publication_date = as.Date(
      map_chr(parsed_verified_post_date, get_single_verified_date)
    ),
    
    within_ridership_period =
      event_date >= study_start & event_date <= study_end,
    
    publication_date_available = !is.na(verified_publication_date),
    
    known_before_event_day =
      publication_date_available &
      verified_publication_date < event_date,
    
    # Separate verification tiers and announcement phases.
    report_group = case_when(
      verification_tier == "Secondary" ~ "secondary",
      
      announcement_phase %in% c(
        "Restoration or recovery mention",
        "Mixed phase evidence"
      ) ~ "recovery_or_mixed",
      
      analytical_evidence %in% c(
        "Scheduled dated evidence",
        "Anticipated dated evidence"
      ) |
        announcement_phase == "Planned or anticipated" ~ "planned",
      
      TRUE ~ "primary_other_report"
    ),
    
    main_temporal_eligible =
      within_ridership_period &
      !is.na(date_text_conflict) &
      !date_text_conflict
  )

stopifnot(
  !anyNA(disruption_post_days$event_date),
  anyDuplicated(
    disruption_post_days[c("representative_post_id", "event_date")]
  ) == 0L
)

eligible_disruption_post_days <- disruption_post_days %>%
  filter(main_temporal_eligible)

excluded_disruption_post_days <- disruption_post_days %>%
  filter(!coalesce(main_temporal_eligible, FALSE))


# 6. Expand geographical evidence across event dates --------

# One announcement can describe several event dates and
# several railway stations. Expand only eligible event dates.
dated_geographical_exposure <- geographical_exposure_reference %>%
  inner_join(
    eligible_disruption_post_days %>%
      select(
        representative_post_id, record_id, event_date,
        verification_tier, analytical_evidence,
        announcement_phase, report_group,
        verified_publication_date, known_before_event_day
      ),
    by = "representative_post_id",
    relationship = "many-to-many"
  )

ridership_station_days <- daily_origin %>%
  distinct(date, origin) %>%
  mutate(observed_station_day = TRUE)


# 7. Validate station-day operational availability ----------

# A geographical connection is eligible only if the station
# was operational and a corresponding station-day exists.

dated_geographical_exposure <- dated_geographical_exposure %>%
  left_join(
    ridership_station_days,
    by = c("event_date" = "date", "origin"),
    relationship = "many-to-one"
  ) %>%
  left_join(
    station_operation_reference %>%
      select(
        origin, first_observed_date, last_observed_date,
        first_positive_date, operational_group,
        public_opening_date, operational_start_in_study
      ),
    by = "origin",
    relationship = "many-to-one"
  ) %>%
  mutate(
    observed_station_day = coalesce(observed_station_day, FALSE),
    
    operational_on_event_date =
      event_date >= operational_start_in_study,
    
    # TRX served the Kajang Line before Putrajaya Phase 2.
    # Its Putrajaya Line membership must not be applied
    # to disruptions before 16 March 2023.
    shared_line_not_yet_operational =
      exposure_type == "rail_line_report" &
      coalesce(route_code == "PYL", FALSE) &
      station_code == "KG20" &
      event_date < as.Date("2023-03-16"),
    
    revised_station_day_status = case_when(
      !operational_on_event_date ~
        "Before documented public operations",
      
      shared_line_not_yet_operational ~
        "Shared line membership not yet operational",
      
      !observed_station_day ~
        "Station-day absent from ridership data",
      
      TRUE ~ "Operational observed station-day"
    ),
    
    revised_station_day_eligible =
      revised_station_day_status == "Operational observed station-day"
  )

stopifnot(
  !anyNA(dated_geographical_exposure$operational_on_event_date),
  !anyNA(dated_geographical_exposure$revised_station_day_eligible)
)

eligible_dated_exposure_operational <- dated_geographical_exposure %>%
  filter(revised_station_day_eligible)

excluded_dated_exposure_operational <- dated_geographical_exposure %>%
  filter(!revised_station_day_eligible)

# Apply the primary 400m spatial threshold.
# Preserve wider connectivity for sensitivity analysis.
daily_exposure_primary_operational <- eligible_dated_exposure_operational %>%
  filter(!spatial_evidence | coalesce(eligible_400m, FALSE))


# 8. Audit temporal and operational coverage ----------------

disruption_date_eligibility_audit <- disruption_post_days %>%
  summarise(
    total_post_days = n(),
    eligible_post_days = sum(main_temporal_eligible),
    outside_ridership_period = sum(!within_ridership_period),
    conflicting_event_dates = sum(date_text_conflict, na.rm = TRUE),
    verified_publication_available = sum(publication_date_available),
    known_before_event_day = sum(known_before_event_day),
    same_day_publication = sum(
      verified_publication_date == event_date, na.rm = TRUE
    ),
    retrospective_publication = sum(
      verified_publication_date > event_date, na.rm = TRUE
    )
  )

report_group_summary <- disruption_post_days %>%
  count(report_group, main_temporal_eligible)

ridership_eligibility_summary <- ridership_station_day_eligibility %>%
  count(
    ridership_observation_status,
    eligible_for_modelling,
    name = "observations"
  ) %>%
  mutate(percentage = round(100 * observations / sum(observations), 2))

ridership_eligibility_by_group <- ridership_station_day_eligibility %>%
  group_by(operational_group) %>%
  summarise(
    total_observations = n(),
    preoperational_observations = sum(!is_operational),
    preopening_positive_records = sum(preopening_positive, na.rm = TRUE),
    uncertain_coverage_records = sum(initial_coverage_uncertain),
    eligible_observations = sum(eligible_for_modelling),
    excluded_from_modelling = sum(!eligible_for_modelling),
    .groups = "drop"
  )

preopening_positive_review <- ridership_station_day_eligibility %>%
  filter(preopening_positive)

operational_exposure_summary <- dated_geographical_exposure %>%
  count(revised_station_day_status, sort = TRUE)

print(disruption_date_eligibility_audit, width = Inf)
print(report_group_summary)
print(ridership_eligibility_summary, width = Inf)
print(ridership_eligibility_by_group, width = Inf)
print(operational_exposure_summary, width = Inf)


# 9. Audit Shah Alam Line reporting coverage ----------------

# Construct an audit calendar to distinguish absent records
# from recorded zero ridership. No artificial observations
# are added to the actual ridership dataset.

shah_alam_coverage_reference <- expand_grid(
  date = seq.Date(study_start, study_end, by = "day"),
  
  origin = station_operation_reference %>%
    filter(operational_group == "Shah Alam Line") %>%
    pull(origin)
) %>%
  left_join(
    daily_origin %>% mutate(observation_present = TRUE),
    by = c("date", "origin"),
    relationship = "one-to-one"
  ) %>%
  mutate(
    observation_present = coalesce(observation_present, FALSE),
    year = format(date, "%Y"),
    
    period = case_when(
      date < as.Date("2026-06-29") ~ "Before public opening",
      date < as.Date("2026-08-01") ~ "Initial operational coverage period",
      TRUE ~ "Positive ridership reporting period"
    )
  )

shah_alam_coverage_summary <- shah_alam_coverage_reference %>%
  group_by(year, period) %>%
  summarise(
    expected_station_days = n(),
    observed_station_days = sum(observation_present),
    absent_station_days = sum(!observation_present),
    
    recorded_zero_days = sum(
      observation_present & daily_ridership == 0, na.rm = TRUE
    ),
    
    recorded_positive_days = sum(
      observation_present & daily_ridership > 0, na.rm = TRUE
    ),
    
    .groups = "drop"
  )

print(shah_alam_coverage_summary, width = Inf)


# 10. Validate final eligibility decisions ------------------

stopifnot(
  nrow(eligible_disruption_post_days) +
    nrow(excluded_disruption_post_days) ==
    nrow(disruption_post_days),
  
  nrow(eligible_dated_exposure_operational) +
    nrow(excluded_dated_exposure_operational) ==
    nrow(dated_geographical_exposure),
  
  all(eligible_dated_exposure_operational$operational_on_event_date),
  
  all(eligible_dated_exposure_operational$observed_station_day),
  
  !any(
    eligible_dated_exposure_operational$shared_line_not_yet_operational
  ),
  
  identical(ridership_station_day_eligibility$date, daily_origin$date),
  
  identical(ridership_station_day_eligibility$origin, daily_origin$origin)
)

# Compare dataset dimensions against expected study coverage.
eligibility_summary <- tibble(
  total_ridership_rows = nrow(ridership_station_day_eligibility),
  modelling_eligible_rows = sum(
    ridership_station_day_eligibility$eligible_for_modelling
  ),
  eligible_announcement_days = nrow(eligible_disruption_post_days),
  primary_exposure_relationships = nrow(daily_exposure_primary_operational)
)

print(eligibility_summary, width = Inf)

if (
  eligibility_summary$total_ridership_rows != 226926L |
  eligibility_summary$modelling_eligible_rows != 206364L |
  eligibility_summary$eligible_announcement_days != 533L |
  eligibility_summary$primary_exposure_relationships != 20018L
) {
  warning("Temporal eligibility results differ from expected counts.")
}


# 11. Export temporal and operational datasets --------------

saveRDS(
  station_temporal_reference,
  "01_data/reference/ridership_station_temporal_reference.rds"
)

saveRDS(
  station_operation_reference,
  "01_data/reference/rail_station_operation_reference.rds"
)

saveRDS(
  ridership_station_day_eligibility,
  "01_data/intermediate/ridership_station_day_eligibility.rds"
)

saveRDS(
  eligible_disruption_post_days,
  "01_data/intermediate/disruption_eligible_post_days.rds"
)

saveRDS(
  excluded_disruption_post_days,
  "01_data/intermediate/disruption_excluded_post_days.rds"
)

saveRDS(
  eligible_dated_exposure_operational,
  "01_data/intermediate/disruption_eligible_dated_exposure_operational.rds"
)

saveRDS(
  excluded_dated_exposure_operational,
  "01_data/intermediate/disruption_excluded_dated_exposure_operational.rds"
)

saveRDS(
  daily_exposure_primary_operational,
  "01_data/intermediate/disruption_daily_exposure_primary_operational.rds"
)

saveRDS(
  list(
    ridership_temporal_audit = ridership_temporal_audit,
    station_operation_summary = station_operation_summary,
    station_opening_comparison = station_opening_comparison,
    disruption_date_eligibility = disruption_date_eligibility_audit,
    report_group_summary = report_group_summary,
    ridership_eligibility_summary = ridership_eligibility_summary,
    ridership_eligibility_by_group = ridership_eligibility_by_group,
    shah_alam_coverage_summary = shah_alam_coverage_summary,
    preopening_positive_review = preopening_positive_review,
    operational_exposure_summary = operational_exposure_summary,
    eligibility_summary = eligibility_summary
  ),
  "03_outputs/audit/rail_operational_eligibility_audit.rds"
)

message("Temporal and operational eligibility completed.")
