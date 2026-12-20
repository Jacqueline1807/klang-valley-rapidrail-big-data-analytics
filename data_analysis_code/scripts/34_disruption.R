# =============================================================
# 34_disruption.R
# Phase 5 - Disruption coverage, descriptive and relationship analysis
# Merged from original scripts: 40_disruption_coverage_analysis.R 41_disruption_descriptive_analysis.R 42_disruption_relationship_analysis.R
# =============================================================
# AI assistance: this script was written with the help of Claude (Anthropic) and reviewed by Member 2.


# #############################################################
# PART: 40_disruption_coverage_analysis
# #############################################################
# =============================================================
# Script 40 - Announcement coverage analysis
# RQ6 (part 1): When is collected disruption evidence available?
# =============================================================

coverage_variables <- c(
  "collected_publication_present", "primary_publication_present",
  "collected_event_report_present", "after_last_collected_publication",
  "after_last_collected_event", "in_common_report_period",
  "prior7d_window_within_report_period"
)

# Coverage flags are date-level: keep one record per date
report_coverage_daily <- rapidrail_raw %>%
  select(date, all_of(coverage_variables)) %>%
  distinct() %>%
  arrange(date)
stopifnot(!anyDuplicated(report_coverage_daily$date))

report_coverage_summary <- report_coverage_daily %>%
  summarise(
    observed_dates            = n(),
    publication_dates         = sum(collected_publication_present, na.rm = TRUE),
    primary_publication_dates = sum(primary_publication_present, na.rm = TRUE),
    event_report_dates        = sum(collected_event_report_present, na.rm = TRUE),
    common_period_dates       = sum(in_common_report_period, na.rm = TRUE),
    first_publication = min(date[collected_publication_present]),
    last_publication  = max(date[collected_publication_present]),
    first_event       = min(date[collected_event_report_present]),
    last_event        = max(date[collected_event_report_present])
  ) %>%
  mutate(publication_date_pct = publication_dates / observed_dates * 100,
         event_date_pct = event_report_dates / observed_dates * 100)
save_table(report_coverage_summary, "report_coverage_summary.csv")

monthly_report_coverage <- report_coverage_daily %>%
  mutate(month_date = floor_date(date, "month")) %>%
  group_by(month_date) %>%
  summarise(
    observed_dates      = n(),
    publication_dates   = sum(collected_publication_present, na.rm = TRUE),
    primary_pub_dates   = sum(primary_publication_present, na.rm = TRUE),
    event_dates         = sum(collected_event_report_present, na.rm = TRUE),
    common_period_dates = sum(in_common_report_period, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(publication_share = publication_dates / observed_dates,
         event_share = event_dates / observed_dates)
save_table(monthly_report_coverage, "monthly_report_coverage.csv")

low_coverage_months <- monthly_report_coverage %>%
  filter(event_share < 0.25 | publication_share < 0.25)
save_table(low_coverage_months, "low_report_coverage_months.csv")

coverage_timeline <- monthly_report_coverage %>%
  select(month_date, `Dates with a collected publication` = publication_share,
         `Dates with a collected event report` = event_share) %>%
  pivot_longer(-month_date) %>%
  ggplot(aes(month_date, value, colour = name)) +
  geom_line(linewidth = 0.9) + geom_point(size = 1.4) +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  scale_colour_manual(values = c("#2878B5", "#C76B40")) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
  labs(title = "Collected Rapid KL Announcement Coverage by Month",
       subtitle = "Share of calendar dates with at least one collected announcement (publication vs event date)",
       x = "Month", y = "Share of dates", colour = NULL,
       caption = "A date with no collected report does not prove that no disruption occurred.")
save_plot(coverage_timeline, "13c_announcement_coverage_timeline.png")

log_note("Script 40: publication on ", report_coverage_summary$publication_dates, " of ",
         report_coverage_summary$observed_dates, " dates; event reports on ",
         report_coverage_summary$event_report_dates, " dates.")


# #############################################################
# PART: 41_disruption_descriptive_analysis
# #############################################################
# =============================================================
# Script 41 - Descriptive disruption analysis
# RQ6: Which report groups, categories, lines and exposure
#      mechanisms are most represented in the collected evidence?
# Population: rapidrail_disruption (retrospective features)
# =============================================================

# ---- 18.2 Exposure indicators (groups may overlap) -----------------
rapidrail_disruption <- rapidrail_disruption %>%
  mutate(
    any_report       = retro_station_total_report_count > 0,
    primary_report   = retro_station_primary_other_report_count > 0,
    planned_report   = retro_station_planned_report_count > 0,
    recovery_report  = retro_station_recovery_report_count > 0,
    secondary_report = retro_station_secondary_report_count > 0
  )

# ---- 18.3 Prevalence -------------------------------------------------
exposure_summary <- function(data, variables) {
  bind_rows(lapply(variables, function(v) {
    exposure <- data[[v]]
    known <- !is.na(exposure)
    exposed <- known & exposure > 0
    data.frame(
      variable             = v,
      total_observations   = nrow(data),
      known_observations   = sum(known),
      exposed_observations = sum(exposed),
      exposed_stations     = n_distinct(data$origin[exposed]),
      exposed_dates        = n_distinct(data$date[exposed]),
      unknown_observations = sum(!known),
      exposure_pct = if (any(known)) mean(exposure[known] > 0) * 100 else NA_real_
    )
  }))
}

report_group_variables <- c(
  "retro_station_total_report_count", "retro_station_primary_other_report_count",
  "retro_station_planned_report_count", "retro_station_recovery_report_count",
  "retro_station_secondary_report_count"
)
report_group_summary <- exposure_summary(rapidrail_disruption, report_group_variables) %>%
  mutate(label = c("Any report", "Primary / other", "Planned", "Recovery", "Secondary"))
save_table(report_group_summary, "disruption_report_group_prevalence.csv")

report_group_plot <- ggplot(report_group_summary, aes(reorder(label, exposure_pct), exposure_pct)) +
  geom_col(fill = "#C76B40") +
  geom_text(aes(label = sprintf("%.2f%%  (%s station-days)", exposure_pct, comma(exposed_observations))),
            hjust = -0.05, size = 3.4) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.6))) +
  labs(title = "Station-Days Linked to a Collected Report, by Announcement Group",
       subtitle = "Retrospective (event-date) station features; groups overlap",
       x = NULL, y = "Share of eligible station-days (%)")
save_plot(report_group_plot, "13d_report_group_prevalence.png", height = 5)

# ---- 18.4 Regional counts: one row per date ------------------------
regional_disruption_daily <- rapidrail_disruption %>%
  select(date, starts_with("retro_regional_"), starts_with("retro_cat_regional_")) %>%
  distinct()
stopifnot(!anyDuplicated(regional_disruption_daily$date))

regional_group_summary <- regional_disruption_daily %>%
  summarise(across(starts_with("retro_regional_"),
                   list(dates_with_reports = ~ sum(.x > 0, na.rm = TRUE),
                        report_date_count  = ~ sum(.x, na.rm = TRUE)))) %>%
  pivot_longer(everything())
save_table(regional_group_summary, "regional_report_summary.csv")

# ---- 18.5 Fourteen disruption categories ---------------------------
regional_category_variables <- grep("^retro_cat_regional_.*_report_count$",
                                    names(regional_disruption_daily), value = TRUE)
stopifnot(length(regional_category_variables) == 14)

regional_category_summary <- regional_disruption_daily %>%
  summarise(across(all_of(regional_category_variables),
                   list(count = ~ sum(.x, na.rm = TRUE), dates = ~ sum(.x > 0, na.rm = TRUE)))) %>%
  pivot_longer(everything(), names_to = c("category", ".value"),
               names_pattern = "^retro_cat_regional_(.*)_report_count_(count|dates)$") %>%
  rename(report_date_category_count = count, dates_with_category = dates) %>%
  mutate(category = gsub("_", " ", category)) %>%
  arrange(desc(report_date_category_count))
save_table(regional_category_summary, "regional_category_summary.csv")

category_plot <- ggplot(regional_category_summary,
                        aes(reorder(category, report_date_category_count), report_date_category_count)) +
  geom_col(fill = "#C76B40") +
  geom_text(aes(label = comma(report_date_category_count)), hjust = -0.15, size = 3.3) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Collected Disruption Categories (Regional, Event Date)",
       subtitle = "Report-date category counts; one announcement can carry several categories or dates",
       x = NULL, y = "Report-date category count")
save_plot(category_plot, "14_disruption_categories.png")

# ---- 18.6 Seven geographical exposure mechanisms -------------------
mechanism_names <- c("rail_local_issue_candidate", "rail_station_mention", "rail_line_report",
                     "bus_stop_text_reference", "bus_stop_proximity", "bus_route_proximity",
                     "bus_route_historical")
exposure_mechanisms <- paste0("retro_", mechanism_names, "_primary_other_report_count")
stopifnot(all(exposure_mechanisms %in% names(rapidrail_disruption)))

mechanism_summary <- exposure_summary(rapidrail_disruption, exposure_mechanisms) %>%
  mutate(mechanism = gsub("_", " ", mechanism_names),
         mode = if_else(grepl("^rail", mechanism_names), "Rail", "Bus"))
save_table(mechanism_summary, "exposure_mechanism_summary.csv")

mechanism_plot <- ggplot(mechanism_summary,
                         aes(reorder(mechanism, exposed_observations), exposed_observations, fill = mode)) +
  geom_col() +
  geom_text(aes(label = paste0(comma(exposed_observations), " (", exposed_stations, " stn, ",
                               exposed_dates, " dates)")), hjust = -0.05, size = 3.2) +
  coord_flip() +
  scale_y_continuous(trans = "log10", labels = comma, expand = expansion(mult = c(0, 0.5))) +
  scale_fill_manual(values = c(Rail = "#2878B5", Bus = "#C76B40")) +
  labs(title = "Exposed Station-Days by Geographical Exposure Mechanism",
       subtitle = "Primary/other reports; log scale - local, stop and route mechanisms are very sparse",
       x = NULL, y = "Exposed station-days (log scale)", fill = NULL)
save_plot(mechanism_plot, "14b_exposure_mechanisms.png", height = 5.5)

# ---- 18.7 Overlap between mechanisms (station-day level) -----------
exposure_binary <- rapidrail_disruption %>%
  select(all_of(exposure_mechanisms)) %>%
  mutate(across(everything(), ~ as.integer(.x > 0))) %>%
  drop_na()
overlap_counts <- crossprod(as.matrix(exposure_binary))
dimnames(overlap_counts) <- list(mechanism_names, mechanism_names)
write.csv(overlap_counts, "outputs/statistics/exposure_overlap_matrix.csv")

overlap_plot <- as.data.frame(as.table(overlap_counts)) %>%
  ggplot(aes(Var1, Var2, fill = log10(Freq + 1))) +
  geom_tile(colour = "white") +
  geom_text(aes(label = comma(Freq)), size = 3) +
  scale_fill_viridis_c(guide = "none") +
  labs(title = "Station-Day Overlap Between Exposure Mechanisms",
       subtitle = "Diagonal = exposed station-days; off-diagonal = station-days exposed to both",
       x = NULL, y = NULL) +
  theme(axis.text.x = element_text(angle = 35, hjust = 1))
save_plot(overlap_plot, "14c_exposure_overlap.png", height = 7)

# ---- 18.8 Exposure by railway line ---------------------------------
line_disruption_summary <- rapidrail_disruption %>%
  group_by(rail_line) %>%
  summarise(
    observations            = n(),
    stations                = n_distinct(origin),
    primary_exposed_days    = sum(primary_report, na.rm = TRUE),
    primary_exposure_pct    = mean(primary_report, na.rm = TRUE) * 100,
    any_report_exposure_pct = mean(any_report, na.rm = TRUE) * 100,
    .groups = "drop"
  ) %>% arrange(desc(primary_exposure_pct))
save_table(line_disruption_summary, "line_disruption_exposure.csv")

line_exposure_plot <- ggplot(line_disruption_summary,
                             aes(reorder(rail_line, primary_exposure_pct), primary_exposure_pct, fill = rail_line)) +
  geom_col() +
  geom_text(aes(label = sprintf("%.1f%%", primary_exposure_pct)), hjust = -0.15, size = 3.4) +
  coord_flip() +
  scale_fill_manual(values = line_colours) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Primary Report Exposure Rate by Railway Line",
       subtitle = "Share of eligible station-days linked to a collected primary/other report",
       x = NULL, y = "Exposed station-days (%)") +
  theme(legend.position = "none")
save_plot(line_exposure_plot, "14d_line_disruption_exposure.png", height = 5)

# ---- 18.9 Station exposure map -------------------------------------
station_exposure <- rapidrail_disruption %>%
  group_by(origin, station_name, rail_line, latitude, longitude) %>%
  summarise(observed_days = n(),
            primary_exposed_days = sum(primary_report, na.rm = TRUE),
            primary_exposure_pct = mean(primary_report, na.rm = TRUE) * 100,
            .groups = "drop")
save_table(station_exposure, "station_exposure.csv")

exposure_sf <- st_as_sf(station_exposure, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
exposure_map <- ggplot(exposure_sf) +
  geom_sf(aes(colour = primary_exposure_pct, size = primary_exposure_pct), alpha = 0.85) +
  scale_colour_viridis_c(option = "magma", direction = -1, name = "Exposed days (%)") +
  scale_size_continuous(range = c(1, 6), guide = "none") +
  labs(title = "Collected Disruption Exposure Map",
       subtitle = "Share of each station's eligible days linked to a collected primary/other report",
       caption = "Reflects collected Facebook announcements, not confirmed disruption frequency.")
ggsave("outputs/maps/station_disruption_exposure_map.png", exposure_map, width = 12, height = 10,
       dpi = analysis_config$figure_dpi, bg = "white")


# #############################################################
# PART: 42_disruption_relationship_analysis
# #############################################################
# =============================================================
# Script 42 - Disruption relationship analysis
# RQ7/RQ8: How is collected disruption evidence associated with
#          historical rail demand (rail and bus mechanisms)?
# Descriptive / unadjusted - see script 43 for adjusted models.
# =============================================================

# ---- 19.1 Pooled comparison ----------------------------------------
primary_report_comparison <- rapidrail_disruption %>%
  filter(!is.na(primary_report)) %>%
  group_by(primary_report) %>%
  summarise(observations = n(), mean_ridership = mean(daily_ridership),
            median_ridership = median(daily_ridership), sd_ridership = sd(daily_ridership),
            .groups = "drop")
save_table(primary_report_comparison, "primary_report_comparison.csv")

disruption_boxplot <- ggplot(rapidrail_disruption %>% filter(daily_ridership > 0),
                             aes(factor(primary_report), daily_ridership, fill = factor(primary_report))) +
  geom_boxplot(outlier.alpha = 0.03, outlier.size = 0.3) +
  scale_y_log10(labels = comma) +
  scale_x_discrete(labels = c(`FALSE` = "No collected primary report", `TRUE` = "Collected primary report")) +
  scale_fill_manual(values = c("#9BB7D4", "#C76B40")) +
  labs(title = "Ridership by Primary Report Presence (Unadjusted)",
       subtitle = "Pooled across stations; station size and calendar effects not yet controlled",
       x = NULL, y = "Daily station ridership (log scale)") +
  theme(legend.position = "none")
save_plot(disruption_boxplot, "15_primary_report_ridership_comparison.png")

# ---- 19.2 Within-station comparison --------------------------------
within_station_compare <- function(data, indicator) {
  data %>%
    mutate(exposed = .data[[indicator]]) %>%
    filter(!is.na(exposed)) %>%
    group_by(origin, rail_line, exposed) %>%
    summarise(mean_ridership = mean(daily_ridership), observations = n(), .groups = "drop") %>%
    pivot_wider(names_from = exposed, values_from = c(mean_ridership, observations), names_sep = "_") %>%
    filter(!is.na(mean_ridership_TRUE), !is.na(mean_ridership_FALSE)) %>%
    mutate(absolute_difference = mean_ridership_TRUE - mean_ridership_FALSE,
           percentage_difference = if_else(mean_ridership_FALSE > 0,
                                           absolute_difference / mean_ridership_FALSE * 100, NA_real_),
           indicator = indicator)
}
within_station_disruption <- within_station_compare(rapidrail_disruption, "primary_report")
save_table(within_station_disruption, "within_station_comparison.csv")

within_station_summary <- within_station_disruption %>%
  summarise(stations = n(),
            median_pct_difference = median(percentage_difference, na.rm = TRUE),
            mean_pct_difference = mean(percentage_difference, na.rm = TRUE),
            stations_lower_when_exposed = sum(percentage_difference < 0, na.rm = TRUE))
save_table(within_station_summary, "within_station_summary.csv")

within_plot <- ggplot(within_station_disruption, aes(percentage_difference)) +
  geom_histogram(bins = 40, fill = "#2878B5", colour = "white") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = within_station_summary$median_pct_difference, colour = "#C76B40", linewidth = 1) +
  labs(title = "Within-Station Ridership Difference on Report-Linked Days",
       subtitle = sprintf("%d stations; median difference %.1f%% (orange); unadjusted for calendar",
                          within_station_summary$stations, within_station_summary$median_pct_difference),
       x = "Report-day mean vs no-report-day mean (%)", y = "Stations")
save_plot(within_plot, "15b_within_station_comparison.png")

# ---- 19.3 Each announcement group / mechanism ----------------------
compare_exposure <- function(data, variable) {
  data %>%
    mutate(exposed = .data[[variable]] > 0) %>%
    filter(!is.na(exposed)) %>%
    group_by(exposed) %>%
    summarise(observations = n(), stations = n_distinct(origin),
              mean_ridership = mean(daily_ridership), median_ridership = median(daily_ridership),
              .groups = "drop") %>%
    mutate(feature = variable)
}
report_indicators <- c("any_report", "primary_report", "planned_report", "recovery_report", "secondary_report")
report_group_relationships <- bind_rows(lapply(report_indicators, function(v)
  compare_exposure(rapidrail_disruption, v)))
save_table(report_group_relationships, "report_group_relationships.csv")

mechanism_relationships <- bind_rows(lapply(exposure_mechanisms, function(v)
  compare_exposure(rapidrail_disruption, v)))
save_table(mechanism_relationships, "mechanism_relationships.csv")

# Within-station version for every report group (median % difference)
group_within <- bind_rows(lapply(report_indicators, function(v)
  within_station_compare(rapidrail_disruption, v))) %>%
  group_by(indicator) %>%
  summarise(stations = n(), median_pct_difference = median(percentage_difference, na.rm = TRUE),
            q1 = quantile(percentage_difference, 0.25, na.rm = TRUE),
            q3 = quantile(percentage_difference, 0.75, na.rm = TRUE), .groups = "drop")
save_table(group_within, "report_group_within_station.csv")

# ---- 19.4 Rail vs bus exposure -------------------------------------
rail_mechanisms <- exposure_mechanisms[1:3]
bus_mechanisms  <- exposure_mechanisms[4:7]
rapidrail_disruption <- rapidrail_disruption %>%
  mutate(
    rail_exposure = if_any(all_of(rail_mechanisms), ~ .x > 0),
    bus_exposure  = if_any(all_of(bus_mechanisms), ~ .x > 0),
    exposure_group = case_when(
      rail_exposure & bus_exposure   ~ "Rail and bus",
      rail_exposure & !bus_exposure  ~ "Rail only",
      !rail_exposure & bus_exposure  ~ "Bus only",
      !rail_exposure & !bus_exposure ~ "Neither collected exposure",
      TRUE ~ "Unknown"),
    exposure_group = factor(exposure_group, levels = c("Neither collected exposure", "Rail only",
                                                       "Bus only", "Rail and bus", "Unknown"))
  )

multimodal_comparison <- rapidrail_disruption %>%
  group_by(exposure_group) %>%
  summarise(observations = n(), stations = n_distinct(origin), dates = n_distinct(date),
            mean_ridership = mean(daily_ridership), median_ridership = median(daily_ridership),
            .groups = "drop")
save_table(multimodal_comparison, "multimodal_comparison.csv")

multimodal_plot <- ggplot(rapidrail_disruption %>% filter(daily_ridership > 0),
                          aes(exposure_group, daily_ridership, fill = exposure_group)) +
  geom_boxplot(outlier.alpha = 0.03, outlier.size = 0.3, varwidth = TRUE) +
  scale_y_log10(labels = comma) +
  scale_fill_manual(values = c("#9BB7D4", "#2878B5", "#C76B40", "#7B3294", "grey70"), drop = TRUE) +
  scale_x_discrete(labels = function(x) paste0(x, "\n(n = ",
                     comma(multimodal_comparison$observations[match(x, multimodal_comparison$exposure_group)]), ")")) +
  labs(title = "Ridership by Rail vs Bus Exposure Group (Unadjusted)",
       subtitle = "Box width proportional to sample size; log scale",
       x = NULL, y = "Daily station ridership (log scale)") +
  theme(legend.position = "none")
save_plot(multimodal_plot, "15c_rail_bus_exposure_comparison.png")

# ---- 19.5 Report count vs demand -----------------------------------
report_count_relationship <- rapidrail_disruption %>%
  mutate(report_count_group = case_when(
    retro_station_primary_other_report_count == 0 ~ "0",
    retro_station_primary_other_report_count == 1 ~ "1",
    retro_station_primary_other_report_count == 2 ~ "2",
    retro_station_primary_other_report_count >= 3 ~ "3+")) %>%
  filter(!is.na(report_count_group)) %>%
  group_by(report_count_group) %>%
  summarise(observations = n(), stations = n_distinct(origin),
            mean_ridership = mean(daily_ridership), median_ridership = median(daily_ridership),
            .groups = "drop")
save_table(report_count_relationship, "report_count_relationship.csv")

report_count_plot <- ggplot(report_count_relationship, aes(report_count_group, median_ridership)) +
  geom_col(fill = "#2878B5") +
  geom_text(aes(label = paste0("n = ", comma(observations))), vjust = -0.4, size = 3.4) +
  scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Median Ridership by Number of Linked Primary Reports",
       subtitle = "More reports may reflect reporting intensity rather than severity",
       x = "Primary/other reports linked to the station-day", y = "Median daily ridership")
save_plot(report_count_plot, "15d_report_count_comparison.png", height = 5)

# ---- 19.6 Report-date window analysis (optional) -------------------
if (isTRUE(analysis_config$run_report_window_analysis)) {
  # Station-mention evidence is used because local-issue candidates are too rare
  window_variable <- "retro_rail_station_mention_primary_other_report_count"

  event_candidates <- rapidrail_disruption %>%
    filter(.data[[window_variable]] > 0) %>%
    distinct(origin, date) %>%
    rename(event_date = date)

  isolated_candidates <- event_candidates %>%
    group_by(origin) %>%
    arrange(event_date, .by_group = TRUE) %>%
    mutate(previous_gap = as.numeric(event_date - lag(event_date)),
           next_gap     = as.numeric(lead(event_date) - event_date)) %>%
    filter(is.na(previous_gap) | previous_gap > 6, is.na(next_gap) | next_gap > 6) %>%
    ungroup()

  event_windows <- crossing(isolated_candidates %>% select(origin, event_date), relative_day = -3:3) %>%
    mutate(date = event_date + relative_day) %>%
    left_join(rapidrail_disruption %>%
                select(origin, date, daily_ridership, ridership_lag_7d, holiday_any_region),
              by = c("origin", "date")) %>%
    mutate(demand_deviation_pct = if_else(ridership_lag_7d > 0,
                                          (daily_ridership - ridership_lag_7d) / ridership_lag_7d * 100,
                                          NA_real_))

  # Keep complete windows, and drop windows touching a public holiday
  complete_event_windows <- event_windows %>%
    group_by(origin, event_date) %>%
    filter(n() == 7, all(!is.na(demand_deviation_pct)), all(holiday_any_region == 0)) %>%
    ungroup()

  event_window_summary <- complete_event_windows %>%
    group_by(relative_day) %>%
    summarise(windows = n(), mean_deviation = mean(demand_deviation_pct),
              median_deviation = median(demand_deviation_pct),
              q1 = quantile(demand_deviation_pct, 0.25), q3 = quantile(demand_deviation_pct, 0.75),
              .groups = "drop")
  save_table(event_window_summary, "report_window_summary.csv")

  if (nrow(event_window_summary) > 0) {
    window_plot <- ggplot(event_window_summary, aes(relative_day, median_deviation)) +
      geom_ribbon(aes(ymin = q1, ymax = q3), fill = "#86B4DD", alpha = 0.5) +
      geom_line(colour = "#2878B5", linewidth = 1) + geom_point(colour = "#2878B5", size = 2.5) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      geom_vline(xintercept = 0, colour = "#C76B40") +
      scale_x_continuous(breaks = -3:3) +
      labs(title = "Exploratory Report-Date Window: Demand vs Same Weekday a Week Earlier",
           subtitle = sprintf("%d isolated station-mention report windows, non-holiday; band = IQR",
                              max(event_window_summary$windows)),
           x = "Days relative to report-linked date", y = "Median deviation from 7-day lag (%)",
           caption = "Exploratory only - not a causal event study.")
    save_plot(window_plot, "15e_report_date_window.png", height = 5)
  }
  log_note("Script 42: report-window analysis used ", nrow(isolated_candidates),
           " isolated candidates, ", n_distinct(paste(complete_event_windows$origin,
                                                      complete_event_windows$event_date)),
           " complete non-holiday windows.")
}
