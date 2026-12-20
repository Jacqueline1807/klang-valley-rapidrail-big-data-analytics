# =============================================================
# 33_spatial_spatiotemporal.R
# Phase 4 - Spatial, spatiotemporal and spatial statistical analysis
# Merged from original scripts: 38_spatial_analysis.R 39_spatiotemporal_analysis.R 44_spatial_statistical_analysis.R
# =============================================================
# AI assistance: this script was written with the help of Claude (Anthropic) and reviewed by Member 2.


# #############################################################
# PART: 38_spatial_analysis
# #############################################################
# =============================================================
# Script 38 - Spatial analysis
# RQ4: Which stations and railway lines experience greater demand?
# Population: rapidrail_eda
# =============================================================

# ---- 15.1 Station demand profiles ----------------------------------
station_summary <- rapidrail_eda %>%
  group_by(origin, station_name, rail_line, latitude, longitude) %>%
  summarise(
    total_ridership   = sum(daily_ridership),
    average_ridership = mean(daily_ridership),
    median_ridership  = median(daily_ridership),
    sd_ridership      = sd(daily_ridership),
    IQR_ridership     = IQR(daily_ridership),
    observed_days     = n_distinct(date),
    first_date        = min(date),
    .groups = "drop"
  ) %>%
  mutate(cv_pct = if_else(average_ridership > 0, sd_ridership / average_ridership * 100, NA_real_)) %>%
  arrange(desc(average_ridership))
stopifnot(!anyDuplicated(station_summary$origin))   # one profile per station
save_table(station_summary, "station_demand_profiles.csv")

# ---- 15.2 Top / bottom stations ------------------------------------
# Sensitivity rule: rank only stations with >= 365 eligible days
min_days_rank <- 365
ranked_stations <- station_summary %>% filter(observed_days >= min_days_rank)

top10_stations <- ranked_stations %>%
  slice_max(average_ridership, n = analysis_config$top_n_stations, with_ties = FALSE)
bottom10_stations <- ranked_stations %>%
  slice_min(average_ridership, n = analysis_config$top_n_stations, with_ties = FALSE)
save_table(top10_stations, "top10_stations.csv")
save_table(bottom10_stations, "bottom10_stations.csv")

station_rank_plot <- function(data, title) {
  ggplot(data, aes(reorder(origin, average_ridership), average_ridership, fill = rail_line)) +
    geom_col() +
    geom_text(aes(label = comma(round(average_ridership))), hjust = -0.1, size = 3.3) +
    coord_flip() +
    scale_fill_manual(values = line_colours) +
    scale_y_continuous(labels = comma, expand = expansion(mult = c(0, 0.15))) +
    labs(title = title,
         subtitle = paste0("Mean eligible station-day ridership; stations with >= ",
                           min_days_rank, " eligible days"),
         x = NULL, y = "Average daily trips", fill = "Railway line")
}
save_plot(station_rank_plot(top10_stations, "Top 10 Stations by Average Daily Demand"),
          "10_top_10_stations.png")
save_plot(station_rank_plot(bottom10_stations, "Bottom 10 Stations by Average Daily Demand"),
          "10b_bottom_10_stations.png")

# ---- 15.3 Railway line comparison ----------------------------------
line_summary <- rapidrail_eda %>%
  group_by(rail_line) %>%
  summarise(
    total_ridership    = sum(daily_ridership),
    mean_station_day   = mean(daily_ridership),
    median_station_day = median(daily_ridership),
    stations           = n_distinct(origin),
    observations       = n(),
    .groups = "drop"
  ) %>%
  mutate(share_of_trips_pct = total_ridership / sum(total_ridership) * 100) %>%
  arrange(desc(total_ridership))
save_table(line_summary, "railway_line_summary.csv")

line_plot <- line_summary %>%
  select(rail_line, `Share of all recorded trips (%)` = share_of_trips_pct,
         `Mean trips per station-day` = mean_station_day) %>%
  pivot_longer(-rail_line) %>%
  ggplot(aes(reorder(rail_line, value), value, fill = rail_line)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ name, scales = "free_x") +
  scale_fill_manual(values = line_colours) +
  scale_y_continuous(labels = comma) +
  labs(title = "Railway Line Demand: Aggregate vs Typical Station",
       subtitle = "Primary rail_line assignment (shared stations are not double counted)",
       x = NULL, y = NULL) +
  theme(legend.position = "none")
save_plot(line_plot, "10c_railway_line_comparison.png", height = 5)

# ---- 15.4 Geographical demand map ----------------------------------
station_sf <- st_as_sf(station_summary %>% filter(!is.na(latitude), !is.na(longitude)),
                       coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

map_label_ids <- top10_stations$origin
station_map <- ggplot(station_sf) +
  geom_sf(aes(size = average_ridership, colour = rail_line), alpha = 0.75) +
  geom_sf_text(data = station_sf %>% filter(origin %in% map_label_ids),
               aes(label = station_name), size = 2.6, nudge_y = 0.012, check_overlap = TRUE) +
  scale_size_continuous(range = c(0.8, 10), labels = comma) +
  scale_colour_manual(values = line_colours) +
  labs(title = "Geographical Distribution of Rail Demand",
       subtitle = "Point size = mean daily ridership per station (labels: top 10 stations)",
       size = "Average daily trips", colour = "Railway line", x = NULL, y = NULL) +
  guides(colour = guide_legend(override.aes = list(size = 4), ncol = 2))
ggsave("outputs/maps/station_demand_map.png", station_map, width = 12, height = 10,
       dpi = analysis_config$figure_dpi, bg = "white")

# ---- 15.5 Demand vs relative variability ---------------------------
cv_median <- median(station_summary$cv_pct, na.rm = TRUE)
demand_median <- median(station_summary$average_ridership)
station_summary <- station_summary %>%
  mutate(demand_variability_group = case_when(
    average_ridership >= demand_median & cv_pct >= cv_median ~ "High demand, high variability",
    average_ridership >= demand_median & cv_pct <  cv_median ~ "High demand, stable",
    average_ridership <  demand_median & cv_pct >= cv_median ~ "Low demand, high variability",
    TRUE ~ "Low demand, stable"))
save_table(count(station_summary, demand_variability_group), "station_variability_groups.csv")

station_variability_plot <- ggplot(station_summary, aes(average_ridership, cv_pct, colour = rail_line)) +
  geom_vline(xintercept = demand_median, linetype = "dashed", colour = "grey50") +
  geom_hline(yintercept = cv_median, linetype = "dashed", colour = "grey50") +
  geom_point(size = 2.2, alpha = 0.8) +
  scale_x_log10(labels = comma) +
  scale_colour_manual(values = line_colours) +
  labs(title = "Station Demand and Relative Variability",
       subtitle = "Dashed lines = medians (quadrant thresholds); log x-axis",
       x = "Average daily trips (log scale)", y = "Coefficient of variation (%)", colour = "Railway line")
save_plot(station_variability_plot, "11_station_demand_variability.png")

# ---- 15.6 Weekday / weekend profile by station ---------------------
station_weekly_profile <- rapidrail_eda %>%
  group_by(origin, rail_line, day_type) %>%
  summarise(mean_ridership = mean(daily_ridership), observations = n(), .groups = "drop") %>%
  pivot_wider(names_from = day_type, values_from = c(mean_ridership, observations)) %>%
  mutate(weekend_weekday_ratio = if_else(mean_ridership_Weekday > 0,
                                         mean_ridership_Weekend / mean_ridership_Weekday, NA_real_)) %>%
  arrange(desc(weekend_weekday_ratio))
save_table(station_weekly_profile, "station_weekly_profiles.csv")

weekend_ratio_plot <- ggplot(station_weekly_profile,
                             aes(reorder(rail_line, weekend_weekday_ratio, median),
                                 weekend_weekday_ratio, colour = rail_line)) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  geom_jitter(width = 0.15, size = 2, alpha = 0.8) +
  coord_flip() +
  scale_colour_manual(values = line_colours) +
  labs(title = "Weekend-to-Weekday Demand Ratio by Station",
       subtitle = "Ratio < 1 means lower average weekend demand; each point is a station",
       x = NULL, y = "Weekend mean / weekday mean") +
  theme(legend.position = "none")
save_plot(weekend_ratio_plot, "11b_station_weekend_ratio.png", height = 6)


# #############################################################
# PART: 39_spatiotemporal_analysis
# #############################################################
# =============================================================
# Script 39 - Spatiotemporal analysis
# RQ5: How do demand patterns vary across locations AND time?
# =============================================================

# ---- 16.1 Line trends over time ------------------------------------
line_monthly_trend <- rapidrail_eda %>%
  group_by(rail_line, month_date) %>%
  summarise(
    total_ridership     = sum(daily_ridership),
    average_station_day = mean(daily_ridership),
    observed_days       = n_distinct(date),
    stations_covered    = n_distinct(origin),
    average_daily_line_trips = total_ridership / observed_days,
    .groups = "drop"
  ) %>%
  # make gaps visible: complete the month grid so missing months break the line
  complete(rail_line, month_date = seq(min(month_date), max(month_date), by = "month"))
save_table(line_monthly_trend, "monthly_line_trends.csv")

line_temporal_plot <- ggplot(line_monthly_trend,
                             aes(month_date, average_station_day, colour = rail_line)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = line_colours) +
  scale_y_continuous(labels = comma) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y") +
  labs(title = "Monthly Demand Trends by Railway Line",
       subtitle = "Mean ridership per station-day; gaps = months with no eligible records",
       x = "Month", y = "Average station-day ridership", colour = "Railway line") +
  guides(colour = guide_legend(nrow = 2))
save_plot(line_temporal_plot, "12_monthly_line_demand.png")

# ---- 16.2 Station-month heatmaps (top stations) --------------------
selected_stations <- top10_stations$origin
station_monthly <- rapidrail_eda %>%
  filter(origin %in% selected_stations) %>%
  group_by(origin, month_date) %>%
  summarise(mean_ridership = mean(daily_ridership), observed_days = n_distinct(date), .groups = "drop") %>%
  group_by(origin) %>%
  mutate(z_score = (mean_ridership - mean(mean_ridership)) / sd(mean_ridership)) %>%
  ungroup() %>%
  mutate(origin = factor(origin, levels = rev(top10_stations$origin)))
save_table(station_monthly, "station_month_top10.csv")

station_month_heatmap <- ggplot(station_monthly, aes(month_date, origin, fill = mean_ridership)) +
  geom_tile() +
  scale_fill_viridis_c(labels = comma) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y", expand = c(0, 0)) +
  labs(title = "Monthly Demand Across the 10 Busiest Stations",
       subtitle = "Absolute mean daily ridership", x = "Month", y = NULL, fill = "Average daily trips")
save_plot(station_month_heatmap, "13_station_month_heatmap.png")

station_month_z <- ggplot(station_monthly, aes(month_date, origin, fill = z_score)) +
  geom_tile() +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B", midpoint = 0) +
  scale_x_date(date_breaks = "6 months", date_labels = "%b %Y", expand = c(0, 0)) +
  labs(title = "Standardised Monthly Demand (Within-Station z-score)",
       subtitle = "Each row compared with its own average month; red = busier than usual",
       x = "Month", y = NULL, fill = "z-score")
save_plot(station_month_z, "13b_station_month_standardised.png")

# ---- 16.3 Annual spatial change (balanced panel) -------------------
annual_station_change <- rapidrail_balanced %>%
  group_by(origin, station_name, rail_line, latitude, longitude, year) %>%
  summarise(average_ridership = mean(daily_ridership), .groups = "drop")

annual_sf <- st_as_sf(annual_station_change, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
annual_map <- ggplot(annual_sf) +
  geom_sf(aes(size = average_ridership, colour = rail_line), alpha = 0.7) +
  facet_wrap(~ year, nrow = 2) +
  scale_size_continuous(range = c(0.5, 8), labels = comma,
                        limits = range(annual_station_change$average_ridership)) +
  scale_colour_manual(values = line_colours) +
  labs(title = "Station Demand by Year (Comparable Period, Balanced Panel)",
       subtitle = paste0("Same ", length(balanced_station_ids),
                         " stations and 280 matched days per year; identical size scale"),
       size = "Average daily trips", colour = "Railway line") +
  theme(axis.text = element_text(size = 6)) +
  guides(colour = guide_legend(override.aes = list(size = 3), nrow = 2))
ggsave("outputs/maps/annual_station_demand_maps.png", annual_map, width = 12, height = 11,
       dpi = analysis_config$figure_dpi, bg = "white")

# ---- 16.4 Station-level growth -------------------------------------
station_growth <- annual_station_change %>%
  arrange(origin, year) %>%
  group_by(origin) %>%
  mutate(previous_demand = lag(average_ridership),
         absolute_change = average_ridership - previous_demand,
         growth_pct = if_else(previous_demand > 0,
                              (average_ridership - previous_demand) / previous_demand * 100, NA_real_)) %>%
  ungroup()
save_table(station_growth, "station_growth.csv")

# Overall 2023 -> 2026 growth per station
station_growth_total <- annual_station_change %>%
  filter(year %in% c(2023, 2026)) %>%
  select(origin, station_name, rail_line, latitude, longitude, year, average_ridership) %>%
  pivot_wider(names_from = year, values_from = average_ridership, names_prefix = "y") %>%
  mutate(absolute_change = y2026 - y2023,
         growth_pct = (y2026 / y2023 - 1) * 100) %>%
  arrange(desc(growth_pct))
save_table(station_growth_total, "station_growth_2023_2026.csv")

growth_sf <- st_as_sf(station_growth_total, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
growth_limit <- max(abs(quantile(station_growth_total$growth_pct, c(0.02, 0.98))))
growth_map <- ggplot(growth_sf) +
  geom_sf(aes(colour = pmax(pmin(growth_pct, growth_limit), -growth_limit),
              size = abs(absolute_change)), alpha = 0.85) +
  scale_colour_gradient2(low = "#B2182B", mid = "grey85", high = "#2166AC", midpoint = 0,
                         name = "Growth 2023-2026 (%)") +
  scale_size_continuous(range = c(1, 8), labels = comma, name = "Absolute change\n(trips/day)") +
  labs(title = "Station-Level Demand Growth, 2023 to 2026",
       subtitle = "Comparable period (1 Jan - 7 Oct), balanced panel; colour capped at 2nd/98th percentile")
ggsave("outputs/maps/station_growth_map.png", growth_map, width = 12, height = 10,
       dpi = analysis_config$figure_dpi, bg = "white")

# ---- 16.5 Line weekly profiles -------------------------------------
line_weekly_profile <- rapidrail_eda %>%
  group_by(rail_line, weekday_label) %>%
  summarise(average_ridership = mean(daily_ridership), observations = n(), .groups = "drop") %>%
  group_by(rail_line) %>%
  mutate(index_vs_line_mean = average_ridership / mean(average_ridership) * 100) %>%
  ungroup()
save_table(line_weekly_profile, "line_weekly_profiles.csv")

line_weekly_plot <- ggplot(line_weekly_profile,
                           aes(weekday_label, index_vs_line_mean, colour = rail_line, group = rail_line)) +
  geom_line(linewidth = 0.9) + geom_point() +
  scale_colour_manual(values = line_colours) +
  labs(title = "Weekly Demand Profile by Railway Line",
       subtitle = "Index: 100 = line's own average day (removes line size differences)",
       x = NULL, y = "Demand index", colour = "Railway line") +
  guides(colour = guide_legend(nrow = 2))
save_plot(line_weekly_plot, "12b_line_weekly_profile.png")

# ---- 16.6 Station holiday profiles (weekdays only) -----------------
station_holiday_profile <- rapidrail_eda %>%
  filter(is_weekend == 0) %>%
  group_by(origin, rail_line, holiday_status) %>%
  summarise(mean_ridership = mean(daily_ridership), observations = n(), .groups = "drop") %>%
  pivot_wider(names_from = holiday_status, values_from = c(mean_ridership, observations)) %>%
  mutate(holiday_vs_normal_pct = (`mean_ridership_Public holiday` /
                                    `mean_ridership_Non-holiday` - 1) * 100) %>%
  arrange(desc(holiday_vs_normal_pct))
save_table(station_holiday_profile, "station_holiday_profiles.csv")

holiday_station_plot <- ggplot(station_holiday_profile %>% filter(!is.na(holiday_vs_normal_pct)),
                               aes(reorder(rail_line, holiday_vs_normal_pct, median),
                                   holiday_vs_normal_pct, colour = rail_line)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_jitter(width = 0.15, size = 2, alpha = 0.8) +
  coord_flip() +
  scale_colour_manual(values = line_colours) +
  labs(title = "Holiday-Weekday vs Ordinary-Weekday Demand by Station",
       subtitle = "Weekdays only (weekend effect separated); each point is a station",
       x = NULL, y = "Holiday weekday vs ordinary weekday (%)") +
  theme(legend.position = "none")
save_plot(holiday_station_plot, "12c_station_holiday_profile.png", height = 6)


# #############################################################
# PART: 44_spatial_statistical_analysis
# #############################################################
if (isTRUE(analysis_config$run_spatial_statistics)) {
# =============================================================
# Script 44 - Spatial statistical analysis (advanced)
# Are stations with similar demand geographically clustered?
# Global Moran's I (permutation test) + Local Moran's I (LISA)
# =============================================================

# ---- 21.1 Unique spatial units -------------------------------------
spatial_station_data <- rapidrail_balanced %>%
  filter(!is.na(latitude), !is.na(longitude)) %>%
  group_by(origin, station_name, latitude, longitude) %>%
  summarise(mean_ridership = mean(daily_ridership), .groups = "drop")

duplicate_locations <- spatial_station_data %>% count(latitude, longitude) %>% filter(n > 1)

# Colocated identifiers (interchanges sharing a coordinate) are merged
# into one location: the spatial unit becomes "unique coordinate".
spatial_locations <- spatial_station_data %>%
  group_by(latitude, longitude) %>%
  summarise(location_ridership = sum(mean_ridership),
            station_identifiers = n_distinct(origin),
            location_name = paste(unique(station_name), collapse = " / "),
            .groups = "drop")
log_note("Script 44: ", nrow(spatial_station_data), " balanced stations -> ",
         nrow(spatial_locations), " unique locations (", nrow(duplicate_locations), " shared coordinates).")

# ---- 21.2 Projected coordinates + neighbours -----------------------
spatial_projected <- st_as_sf(spatial_locations, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) %>%
  st_transform(crs = 32647)   # UTM zone 47N (metres)
spatial_coords <- st_coordinates(spatial_projected)

make_knn_weights <- function(k) {
  nb <- knn2nb(knearneigh(spatial_coords, k = k), sym = TRUE)
  nb2listw(nb, style = "W")
}

# ---- 21.3 Global Moran's I under several neighbourhoods ------------
set.seed(analysis_config$random_seed)
x_log <- log(spatial_projected$location_ridership)   # log reduces dominance of a few hubs
moran_specs <- list(
  "4 nearest neighbours"  = make_knn_weights(4),
  "6 nearest neighbours"  = make_knn_weights(6),
  "8 nearest neighbours"  = make_knn_weights(8),
  "Distance band 2 km"    = nb2listw(dnearneigh(spatial_coords, 0, 2000), style = "W", zero.policy = TRUE)
)
moran_results <- bind_rows(lapply(names(moran_specs), function(nm) {
  bind_rows(lapply(c("raw", "log"), function(scale_type) {
    v <- if (scale_type == "log") x_log else spatial_projected$location_ridership
    mc <- moran.mc(v, moran_specs[[nm]], nsim = 999, zero.policy = TRUE)
    data.frame(neighbourhood = nm, value_scale = scale_type, moran_I = unname(mc$statistic),
               expected_I = -1 / (length(v) - 1), p_value = mc$p.value)
  }))
}))
save_table(moran_results, "global_moran_results.csv")

# ---- 21.4 Local Moran's I (LISA), 4-NN, log demand -----------------
w4 <- moran_specs[["4 nearest neighbours"]]
local_moran <- localmoran_perm(x_log, w4, nsim = 999, iseed = analysis_config$random_seed)
p_col <- grep("Pr\\(z != E\\(Ii\\)\\) Sim|Pr\\(folded\\) Sim", colnames(local_moran), value = TRUE)[1]
z  <- as.numeric(scale(x_log))
lag_z <- lag.listw(w4, z)
lisa <- spatial_projected %>%
  mutate(local_I = local_moran[, "Ii"],
         p_value = local_moran[, p_col],
         p_adjusted = p.adjust(p_value, method = "BH"),
         quadrant = case_when(
           p_adjusted >= analysis_config$significance_level ~ "Not significant",
           z > 0 & lag_z > 0 ~ "High-High",
           z < 0 & lag_z < 0 ~ "Low-Low",
           z > 0 & lag_z < 0 ~ "High-Low",
           TRUE ~ "Low-High"))
save_table(st_drop_geometry(lisa), "local_moran_lisa.csv")

lisa_map <- ggplot(st_transform(lisa, 4326)) +
  geom_sf(aes(colour = quadrant), size = 3, alpha = 0.85) +
  scale_colour_manual(values = c("High-High" = "#B2182B", "Low-Low" = "#2166AC", "High-Low" = "#F4A582",
                                 "Low-High" = "#92C5DE", "Not significant" = "grey75")) +
  labs(title = "Local Spatial Clustering of Station Demand (LISA)",
       subtitle = paste0("4 nearest neighbours, log mean ridership, BH-adjusted p < 0.05; Global Moran's I = ",
                         round(moran_results$moran_I[moran_results$neighbourhood == "4 nearest neighbours" &
                                                       moran_results$value_scale == "log"], 3)),
       colour = "Cluster type")
ggsave("outputs/maps/lisa_cluster_map.png", lisa_map, width = 12, height = 10,
       dpi = analysis_config$figure_dpi, bg = "white")
} else {
  log_note("Spatial statistics skipped (run_spatial_statistics = FALSE).")
}
