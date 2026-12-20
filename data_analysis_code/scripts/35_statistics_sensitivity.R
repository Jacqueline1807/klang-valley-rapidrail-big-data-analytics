# =============================================================
# 35_statistics_sensitivity.R
# Phase 6 - Statistical associations and sensitivity analysis
# Merged from original scripts: 43_statistical_association_analysis.R 46_sensitivity_analysis.R
# =============================================================
# AI assistance: this script was written with the help of Claude (Anthropic) and reviewed by Member 2.


# #############################################################
# PART: 43_statistical_association_analysis
# #############################################################
# =============================================================
# Script 43 - Statistical association analysis
# Which calendar, historical and disruption factors are associated
# with demand after accounting for station and time differences?
# Method: correlations + two-way fixed-effects panel models (fixest)
# Outcome: log(1 + daily_ridership); SEs clustered by station & date
# =============================================================

# ---- 20.1 Pearson / Spearman correlations --------------------------
selected_correlations <- c(
  "daily_ridership", "ridership_lag_1d", "ridership_lag_7d", "ridership_lag_14d",
  "ridership_lag_28d", "is_weekend", "holiday_any_region", "holiday_all_regions",
  "retro_station_primary_other_report_count", "retro_station_planned_report_count",
  "retro_station_recovery_report_count", "retro_regional_primary_other_report_count"
)
correlation_data <- rapidrail_disruption %>% select(all_of(selected_correlations))
valid_correlation_variables <- names(correlation_data)[
  vapply(correlation_data, function(x) n_distinct(x, na.rm = TRUE) > 1, logical(1))]
correlation_data <- correlation_data %>% select(all_of(valid_correlation_variables))

pearson_matrix  <- cor(correlation_data, use = "pairwise.complete.obs", method = "pearson")
spearman_matrix <- cor(correlation_data, use = "pairwise.complete.obs", method = "spearman")
correlation_pair_counts <- crossprod(as.matrix(!is.na(correlation_data)))

short_names <- function(m) {
  n <- gsub("retro_station_|retro_regional_|_report_count|_other", "", colnames(m))
  n <- gsub("ridership_", "", n)
  dimnames(m) <- list(n, n); m
}
for (cm in list(list(pearson_matrix, "16a_pearson_correlation.png", "Pearson"),
                list(spearman_matrix, "16_spearman_correlation.png", "Spearman"))) {
  png(file.path("outputs/figures", cm[[2]]), width = 2200, height = 2000, res = 220)
  corrplot(short_names(cm[[1]]), method = "color", type = "upper", addCoef.col = "black",
           tl.cex = 0.8, tl.col = "black", number.cex = 0.65, na.label = "?",
           title = paste(cm[[3]], "correlations (eligible station-days)"), mar = c(0, 0, 2, 0))
  dev.off()
}

# ---- Helper: tidy a model and add % interpretation -----------------
tidy_fe <- function(model, model_name) {
  model_n <- nobs(model)
  broom::tidy(model, conf.int = TRUE, conf.level = analysis_config$confidence_level) %>%
    mutate(model = model_name,
           percentage_difference = 100 * (exp(estimate) - 1),
           percentage_lower      = 100 * (exp(conf.low) - 1),
           percentage_upper      = 100 * (exp(conf.high) - 1),
           significant           = p.value < analysis_config$significance_level,
           n_obs                 = model_n)
}
fe_vcov <- ~ origin + date   # two-way clustered standard errors

# ---- 20.4 Model A: calendar ----------------------------------------
calendar_model <- feols(log1p(daily_ridership) ~ is_weekend + holiday_any_region | origin + year_month,
                        data = rapidrail_eda, vcov = fe_vcov)
calendar_weekday_model <- feols(log1p(daily_ridership) ~ i(weekday_label, ref = "Monday") +
                                  holiday_any_region | origin + year_month,
                                data = rapidrail_eda, vcov = fe_vcov)

# ---- 20.5 Model B: primary report (monthly FE + calendar controls) --
primary_report_model <- feols(log1p(daily_ridership) ~ primary_report + holiday_any_region +
                                factor(day_of_week) | origin + year_month,
                              data = rapidrail_disruption, vcov = fe_vcov)

# ---- 20.6 Model C: local / station-specific exposure, exact-date FE -
rapidrail_disruption <- rapidrail_disruption %>%
  mutate(local_issue_exposure      = retro_rail_local_issue_candidate_primary_other_report_count > 0,
         station_mention_exposure  = retro_rail_station_mention_primary_other_report_count > 0,
         line_report_exposure      = retro_rail_line_report_primary_other_report_count > 0)

local_exposure_model <- feols(log1p(daily_ridership) ~ local_issue_exposure | origin + date,
                              data = rapidrail_disruption, vcov = fe_vcov)
station_mention_model <- feols(log1p(daily_ridership) ~ station_mention_exposure | origin + date,
                               data = rapidrail_disruption, vcov = fe_vcov)
line_report_model <- feols(log1p(daily_ridership) ~ line_report_exposure | origin + date,
                           data = rapidrail_disruption, vcov = fe_vcov)

# ---- 20.7 Model D: rail and bus exposure ---------------------------
# Interaction is attempted; if too sparse it is dropped and documented
multimodal_model <- tryCatch(
  feols(log1p(daily_ridership) ~ rail_exposure * bus_exposure | origin + date,
        data = rapidrail_disruption, vcov = fe_vcov),
  error = function(e) {
    log_note("Model D interaction failed (", conditionMessage(e), "); using additive model.")
    feols(log1p(daily_ridership) ~ rail_exposure + bus_exposure | origin + date,
          data = rapidrail_disruption, vcov = fe_vcov)
  })

# ---- 20.8 Model E: regional reports (monthly FE so it is identified)
rapidrail_disruption <- rapidrail_disruption %>%
  mutate(regional_primary_report = retro_regional_primary_other_report_count > 0)
regional_model <- feols(log1p(daily_ridership) ~ regional_primary_report + holiday_any_region +
                          factor(day_of_week) | origin + year_month,
                        data = rapidrail_disruption, vcov = fe_vcov)

# ---- 20.9 Category models with feasibility screening ---------------
local_category_variables <- grep("^retro_cat_rail_local_.*_report_count$",
                                 names(rapidrail_disruption), value = TRUE)
category_screening <- bind_rows(lapply(local_category_variables, function(v) {
  ex <- rapidrail_disruption[[v]] > 0
  data.frame(variable = v,
             exposed_obs = sum(ex, na.rm = TRUE),
             exposed_stations = n_distinct(rapidrail_disruption$origin[which(ex)]),
             exposed_dates = n_distinct(rapidrail_disruption$date[which(ex)]))
})) %>%
  mutate(eligible_for_model = exposed_obs >= analysis_config$min_category_exposed &
           exposed_stations >= analysis_config$min_category_stations &
           exposed_dates >= analysis_config$min_category_dates,
         status = if_else(eligible_for_model, "Modelled", "Skipped: insufficient exposure support"))

category_models <- list()
for (v in category_screening$variable[category_screening$eligible_for_model]) {
  md <- rapidrail_disruption %>% mutate(category_exposed = .data[[v]] > 0)
  category_models[[v]] <- tryCatch(
    feols(log1p(daily_ridership) ~ category_exposed | origin + date, data = md, vcov = fe_vcov),
    error = function(e) { log_note(v, ": ", conditionMessage(e)); NULL })
}
category_screening$status[category_screening$eligible_for_model &
                            !category_screening$variable %in% names(category_models)] <- "Failed to estimate"
save_table(category_screening, "category_model_screening.csv")

# ---- 20.10/20.11 Collect results, BH correction --------------------
primary_results <- tidy_fe(primary_report_model, "B: Primary report (station + month FE)")
save_table(primary_results, "primary_report_association_results.csv")

category_results <- bind_rows(lapply(names(category_models), function(v)
  tidy_fe(category_models[[v]], v) %>% filter(grepl("category_exposed", term)) %>% mutate(category = v)))
if (nrow(category_results) > 0) {
  category_results <- category_results %>% mutate(adjusted_p_value = p.adjust(p.value, method = "BH"))
}
save_table(category_results, "category_association_results.csv")

association_results <- bind_rows(
  tidy_fe(calendar_model, "A: Calendar (station + month FE)"),
  tidy_fe(calendar_weekday_model, "A2: Weekday detail (station + month FE)"),
  primary_results,
  tidy_fe(local_exposure_model, "C1: Local issue candidate (station + date FE)"),
  tidy_fe(station_mention_model, "C2: Station mention (station + date FE)"),
  tidy_fe(line_report_model, "C3: Line report (station + date FE)"),
  tidy_fe(multimodal_model, "D: Rail x bus exposure (station + date FE)"),
  tidy_fe(regional_model, "E: Regional report (station + month FE)")
)
# Exposure support for each disruption term (how many exposed station-days)
exposure_support <- c(
  primary_reportTRUE = sum(rapidrail_disruption$primary_report),
  local_issue_exposureTRUE = sum(rapidrail_disruption$local_issue_exposure),
  station_mention_exposureTRUE = sum(rapidrail_disruption$station_mention_exposure),
  line_report_exposureTRUE = sum(rapidrail_disruption$line_report_exposure),
  rail_exposureTRUE = sum(rapidrail_disruption$rail_exposure),
  bus_exposureTRUE = sum(rapidrail_disruption$bus_exposure),
  `rail_exposureTRUE:bus_exposureTRUE` = sum(rapidrail_disruption$rail_exposure & rapidrail_disruption$bus_exposure),
  regional_primary_reportTRUE = sum(rapidrail_disruption$regional_primary_report)
)
association_results$exposed_station_days <- unname(exposure_support[association_results$term])
save_table(association_results, "association_model_results.csv")

# ---- 20.12 Coefficient plot ----------------------------------------
coef_plot_data <- association_results %>%
  filter(!grepl("day_of_week|weekday_label", term)) %>%
  mutate(label = paste0(sub(":.*", "", model), " - ", term,
                        ifelse(is.na(exposed_station_days), "",
                               paste0(" [n=", comma(exposed_station_days), "]"))))
coef_plot <- ggplot(coef_plot_data, aes(reorder(label, percentage_difference), percentage_difference,
                                        colour = significant)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(ymin = percentage_lower, ymax = percentage_upper), width = 0.25) +
  geom_point(size = 2.5) +
  coord_flip() +
  scale_colour_manual(values = c(`TRUE` = "#C76B40", `FALSE` = "grey50"),
                      labels = c(`TRUE` = "p < 0.05", `FALSE` = "Not significant")) +
  labs(title = "Adjusted Associations with Daily Ridership (Fixed-Effects Models)",
       subtitle = "Percentage difference on the (1 + ridership) scale with 95% CI; SEs clustered by station and date",
       x = NULL, y = "Adjusted difference (%)", colour = NULL) +
  theme(axis.text.y = element_text(size = 8))
save_plot(coef_plot, "16b_adjusted_coefficients.png", height = 8)

# ---- 20.13 Diagnostics ---------------------------------------------
model_list <- list(A_calendar = calendar_model, B_primary = primary_report_model,
                   C1_local = local_exposure_model, C2_mention = station_mention_model,
                   C3_line = line_report_model, D_multimodal = multimodal_model,
                   E_regional = regional_model)
model_diagnostics <- bind_rows(lapply(names(model_list), function(nm) {
  m <- model_list[[nm]]
  data.frame(model = nm, observations = nobs(m),
             removed_obs = if (is.null(m$obs_selection$obsRemoved)) 0 else length(m$obs_selection$obsRemoved),
             collinear_vars = paste(m$collin.var, collapse = ";"),
             r2_within = unname(r2(m, "wr2")), r2 = unname(r2(m, "r2")),
             residual_sd = sd(residuals(m)))
}))
save_table(model_diagnostics, "association_model_diagnostics.csv")

diag_data <- data.frame(fitted = fitted(primary_report_model), residual = residuals(primary_report_model))
diag_sample <- diag_data[sample(nrow(diag_data), min(40000, nrow(diag_data))), ]
diagnostic_plot <- (ggplot(diag_sample, aes(fitted, residual)) +
                      geom_point(alpha = 0.05, size = 0.4) +
                      geom_hline(yintercept = 0, colour = "#C76B40") +
                      labs(title = "Residuals vs fitted", x = "Fitted log(1 + ridership)", y = "Residual")) +
  (ggplot(diag_data, aes(residual)) +
     geom_histogram(bins = 80, fill = "#2878B5") +
     coord_cartesian(xlim = quantile(diag_data$residual, c(0.001, 0.999))) +
     labs(title = "Residual distribution", x = "Residual", y = "Count")) +
  plot_annotation(title = "Model B (Primary Report) Diagnostics",
                  subtitle = "Random sample of 40,000 points shown in the scatter")
save_plot(diagnostic_plot, "17_association_model_diagnostics.png")

# Residual serial dependence within stations (lag-1 correlation)
resid_df <- rapidrail_disruption %>%
  select(origin, date) %>%
  mutate(residual = residuals(primary_report_model)) %>%
  arrange(origin, date) %>%
  group_by(origin) %>%
  mutate(prev = if_else(as.numeric(date - lag(date)) == 1, lag(residual), NA_real_)) %>%
  ungroup()
residual_autocorrelation <- data.frame(
  lag1_residual_correlation = cor(resid_df$residual, resid_df$prev, use = "complete.obs"))
save_table(residual_autocorrelation, "residual_autocorrelation.csv")

saveRDS(list(calendar_model = calendar_model, calendar_weekday_model = calendar_weekday_model,
             primary_report_model = primary_report_model, local_exposure_model = local_exposure_model,
             station_mention_model = station_mention_model, line_report_model = line_report_model,
             multimodal_model = multimodal_model, regional_model = regional_model,
             category_models = category_models),
        "outputs/statistics/association_models.rds")


# #############################################################
# PART: 46_sensitivity_analysis
# #############################################################
# =============================================================
# Script 46 - Sensitivity and robustness analysis
# RQ10: Do the main findings hold under alternative definitions?
# =============================================================

pct_from_model <- function(model, term) {
  ct <- broom::tidy(model, conf.int = TRUE) %>% filter(.data$term == !!term)
  if (nrow(ct) == 0) return(data.frame(estimate_pct = NA, lower_pct = NA, upper_pct = NA, p_value = NA))
  data.frame(estimate_pct = 100 * (exp(ct$estimate) - 1), lower_pct = 100 * (exp(ct$conf.low) - 1),
             upper_pct = 100 * (exp(ct$conf.high) - 1), p_value = ct$p.value)
}

# ---- 23.1 Operational vs eligible population -----------------------
population_sensitivity <- bind_rows(
  rapidrail_eda %>% summarise(population = "Modelling eligible", observations = n(),
                              mean_ridership = mean(daily_ridership), median_ridership = median(daily_ridership)),
  rapidrail_operational %>% summarise(population = "All operational", observations = n(),
                                      mean_ridership = mean(daily_ridership), median_ridership = median(daily_ridership))
)
save_table(population_sensitivity, "population_sensitivity.csv")

calendar_model_operational <- feols(log1p(daily_ridership) ~ is_weekend + holiday_any_region | origin + year_month,
                                    data = rapidrail_operational, vcov = ~ origin + date)

# ---- 23.3 Holiday definition ---------------------------------------
holiday_sensitivity_model <- feols(log1p(daily_ridership) ~ is_weekend + holiday_all_regions | origin + year_month,
                                   data = rapidrail_eda, vcov = ~ origin + date)
holiday_region_model <- feols(log1p(daily_ridership) ~ is_weekend + holiday_kl + holiday_selangor + holiday_putrajaya |
                                origin + year_month, data = rapidrail_eda, vcov = ~ origin + date)

# ---- 23.4 Disruption definition ------------------------------------
any_report_model <- feols(log1p(daily_ridership) ~ any_report + holiday_any_region + factor(day_of_week) |
                            origin + year_month, data = rapidrail_disruption, vcov = ~ origin + date)
primary_date_fe_model <- feols(log1p(daily_ridership) ~ primary_report | origin + date,
                               data = rapidrail_disruption, vcov = ~ origin + date)

bus_mechanism_models <- lapply(bus_mechanisms, function(v) {
  md <- rapidrail_disruption %>% mutate(exposed = .data[[v]] > 0)
  if (sum(md$exposed) < 5) return(NULL)
  feols(log1p(daily_ridership) ~ exposed | origin + date, data = md, vcov = ~ origin + date)
})
names(bus_mechanism_models) <- bus_mechanisms

# ---- 23.5 Poisson PML alternative outcome --------------------------
poisson_sensitivity_model <- fepois(daily_ridership ~ primary_report + holiday_any_region + factor(day_of_week) |
                                      origin + year_month, data = rapidrail_disruption, vcov = ~ origin + date)
poisson_calendar_model <- fepois(daily_ridership ~ is_weekend + holiday_any_region | origin + year_month,
                                 data = rapidrail_eda, vcov = ~ origin + date)

# ---- 23.6 Exposure support: drop the most exposed stations ---------
top_exposed_stations <- station_exposure %>% slice_max(primary_exposed_days, n = 10) %>% pull(origin)
primary_model_drop_top <- feols(log1p(daily_ridership) ~ primary_report + holiday_any_region + factor(day_of_week) |
                                  origin + year_month,
                                data = rapidrail_disruption %>% filter(!origin %in% top_exposed_stations),
                                vcov = ~ origin + date)
within_min20 <- within_station_disruption %>% filter(observations_TRUE >= 20, observations_FALSE >= 20)
within_min50 <- within_station_disruption %>% filter(observations_TRUE >= 50, observations_FALSE >= 50)
within_support_sensitivity <- data.frame(
  rule = c("All stations with both states", ">= 20 exposed and unexposed days", ">= 50 exposed and unexposed days"),
  stations = c(nrow(within_station_disruption), nrow(within_min20), nrow(within_min50)),
  median_pct_difference = c(median(within_station_disruption$percentage_difference, na.rm = TRUE),
                            median(within_min20$percentage_difference, na.rm = TRUE),
                            median(within_min50$percentage_difference, na.rm = TRUE)))
save_table(within_support_sensitivity, "within_station_support_sensitivity.csv")

# ---- Combine model-based sensitivity rows --------------------------
sensitivity_rows <- list(
  c("Weekend", "Main: eligible, log FE", "calendar_model", "is_weekend"),
  c("Weekend", "All operational rows", "calendar_model_operational", "is_weekend"),
  c("Weekend", "Poisson PML", "poisson_calendar_model", "is_weekend"),
  c("Holiday", "Main: any-region holiday", "calendar_model", "holiday_any_region"),
  c("Holiday", "All-region holiday", "holiday_sensitivity_model", "holiday_all_regions"),
  c("Holiday", "All operational rows", "calendar_model_operational", "holiday_any_region"),
  c("Holiday", "Poisson PML", "poisson_calendar_model", "holiday_any_region"),
  c("Primary report", "Main: station + month FE", "primary_report_model", "primary_reportTRUE"),
  c("Primary report", "Station + exact-date FE", "primary_date_fe_model", "primary_reportTRUE"),
  c("Primary report", "Any report (broader definition)", "any_report_model", "any_reportTRUE"),
  c("Primary report", "Poisson PML", "poisson_sensitivity_model", "primary_reportTRUE"),
  c("Primary report", "Drop 10 most-exposed stations", "primary_model_drop_top", "primary_reportTRUE"),
  c("Rail exposure", "Local issue candidate", "local_exposure_model", "local_issue_exposureTRUE"),
  c("Rail exposure", "Station mention", "station_mention_model", "station_mention_exposureTRUE"),
  c("Rail exposure", "Line report", "line_report_model", "line_report_exposureTRUE"),
  c("Bus exposure", "Combined indicator (model D)", "multimodal_model", "bus_exposureTRUE")
)
sensitivity_results <- bind_rows(lapply(sensitivity_rows, function(r) {
  m <- get(r[3])
  # Poisson coefficients are also log-scale, so exp(b)-1 is a % difference in expected ridership
  cbind(data.frame(finding = r[1], specification = r[2], model = r[3], term = r[4]), pct_from_model(m, r[4]))
}))
for (v in names(bus_mechanism_models)) {
  if (!is.null(bus_mechanism_models[[v]])) {
    sensitivity_results <- bind_rows(sensitivity_results, cbind(
      data.frame(finding = "Bus exposure", specification = paste("Individual:", sub("retro_(.*)_primary.*", "\\1", v)),
                 model = v, term = "exposedTRUE"),
      pct_from_model(bus_mechanism_models[[v]], "exposedTRUE")))
  }
}
save_table(sensitivity_results, "sensitivity_model_results.csv")

sensitivity_plot <- ggplot(sensitivity_results %>% filter(!is.na(estimate_pct)),
                           aes(specification, estimate_pct, colour = p_value < 0.05)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_errorbar(aes(ymin = lower_pct, ymax = upper_pct), width = 0.2) +
  geom_point(size = 2.5) +
  coord_flip() +
  facet_grid(finding ~ ., scales = "free_y", space = "free_y") +
  scale_colour_manual(values = c(`TRUE` = "#C76B40", `FALSE` = "grey50"),
                      labels = c(`TRUE` = "p < 0.05", `FALSE` = "Not significant"), name = NULL) +
  labs(title = "Sensitivity of Main Associations to Alternative Specifications",
       subtitle = "Percentage difference with 95% CI", x = NULL, y = "Adjusted difference (%)") +
  theme(strip.text.y = element_text(angle = 0), axis.text.y = element_text(size = 8))
save_plot(sensitivity_plot, "19_sensitivity_comparison.png", height = 10)

# ---- 23.9 Robustness summary ---------------------------------------
same_sign <- function(f) {
  x <- sensitivity_results %>% filter(finding == f, !is.na(estimate_pct))
  sig <- x %>% filter(p_value < 0.05)
  if (nrow(sig) == nrow(x) && length(unique(sign(x$estimate_pct))) == 1) "Robust: same direction, all significant"
  else if (length(unique(sign(x$estimate_pct))) == 1) "Same direction; significance varies by specification"
  else "Not robust: direction changes"
}
annual_growth_dir <- function(df) paste(sprintf("%+.1f%%", df$yoy_growth_station_day_pct[-1]), collapse = ", ")
moran_range <- if (exists("moran_results")) {
  m <- moran_results %>% filter(value_scale == "log")
  sprintf("I = %.2f to %.2f, all p <= %.3f", min(m$moran_I), max(m$moran_I), max(m$p_value))
} else "Not run"

robustness_summary <- data.frame(
  finding = c("Annual demand changes", "Weekend association", "Holiday association",
              "Primary disruption association", "Rail exposure", "Bus exposure", "Spatial clustering"),
  primary_method = c(paste("Comparable period YoY:", annual_growth_dir(annual_comparable)),
                     "Eligible population, log FE", "Any-region holiday", "Shifted-log FE (station + month)",
                     "Local issue candidate", "Combined indicator", "Log demand, 4 nearest neighbours"),
  alternative_method = c(paste("Balanced panel YoY:", annual_growth_dir(annual_balanced)),
                         "All operational rows; Poisson", "All-region holiday; Poisson",
                         "Exact-date FE; any report; Poisson; drop top stations",
                         "Station mention; line report", "Individual mechanisms",
                         "6/8 nearest neighbours; 2 km band"),
  conclusion = c(if (all(c(annual_comparable$yoy_growth_station_day_pct[-1],
                           annual_balanced$yoy_growth_station_day_pct[-1]) > 0))
                   "Robust: growth every year under both definitions (rate slows over time)"
                 else "Direction differs between definitions",
                 same_sign("Weekend"), same_sign("Holiday"), same_sign("Primary report"),
                 same_sign("Rail exposure"), same_sign("Bus exposure"), moran_range)
)
save_table(robustness_summary, "robustness_summary.csv")
