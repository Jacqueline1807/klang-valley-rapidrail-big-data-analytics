# AI-assisted (ChatGPT), 2026-12-07
# KD44103 Big Data Analytics | Group 7 | Individual prediction analysis
# STEP 2: Data inspection, modelling eligibility and predictor screening
# Intended downstream comparison: Multiple Linear Regression vs XGBoost.
# Run with source("02_code/machine_learning/02_data_inspection.R") or RStudio Source.
# No models are fitted here. No input files are modified.

# ---- 0. Setup -------------------------------------------------------
options(width = 120)
if (!requireNamespace("arrow", quietly = TRUE)) {
  stop('Package arrow is required. Run install.packages("arrow") and source this script again.')
}

# Locate this script even when source() is called using an absolute path.
source_files <- lapply(sys.frames(), function(x) x$ofile)
source_files <- Filter(function(x) is.character(x) && length(x) == 1L && file.exists(x), source_files)
script_dir <- if (length(source_files)) {
  dirname(normalizePath(tail(source_files, 1)[[1]], winslash = "/"))
} else normalizePath(getwd(), winslash = "/")
if (basename(script_dir) == "machine_learning" && basename(dirname(script_dir)) == "02_code") {
  script_dir <- dirname(dirname(script_dir))
}

find_input <- function(filename) {
  paths <- unique(c(file.path(script_dir, "01_data", "processed", filename),
                    file.path(script_dir, "01_data", filename),
                        file.path(script_dir, "04_documentation", "data_dictionary", filename),
                        file.path(script_dir, filename),
                    file.path(script_dir, "data", filename),
                    file.path(getwd(), filename),
                    file.path(getwd(), "data", filename)))
  found <- paths[file.exists(paths)]
  if (length(found)) return(normalizePath(found[1], winslash = "/"))
  if (!interactive()) stop("Input not found: ", filename, ". Place it in 01_data/.")
  message("Please select: ", filename)
  path <- file.choose()
  if (tolower(basename(path)) != tolower(filename)) {
    stop("Wrong file selected. Expected ", filename, "; selected ", basename(path))
  }
  normalizePath(path, winslash = "/")
}

parquet_path <- find_input("rapidrail_integrated_station_daily_2023_2026.parquet")
dictionary_path <- find_input("rapidrail_integrated_feature_dictionary.csv")
output_dir <- file.path(script_dir, "03_outputs/machine_learning/02_data_inspection")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(output_dir)) stop("Unable to create output directory: ", output_dir)
write_table <- function(x, filename) {
  write.csv(x, file.path(output_dir, filename), row.names = FALSE, na = "")
}
section <- function(s) cat("\n========== ", s, " ==========\n", sep = "")
show_table <- function(x) print(as.data.frame(x), row.names = FALSE)

# ---- 1. Load and validate the inputs --------------------------------
section("1. LOAD AND VALIDATE INPUTS")
rapidrail <- as.data.frame(arrow::read_parquet(parquet_path))
feature_dictionary <- read.csv(dictionary_path, stringsAsFactors = FALSE, check.names = FALSE)
rapidrail$date <- as.Date(rapidrail$date)

required_columns <- c("date", "origin", "daily_ridership", "is_operational",
                      "eligible_for_modelling", "eligible_for_paired_model_comparison",
                      "rail_line", "year", "month", "day_of_week",
                      "holiday_any_region", "is_replacement")
required_dictionary <- c("variable", "description", "feature_family", "availability_note",
                         "baseline_candidate", "disruption_aware_candidate", "retrospective_candidate")
stopifnot(all(required_columns %in% names(rapidrail)),
          all(required_dictionary %in% names(feature_dictionary)),
          !anyDuplicated(names(rapidrail)), !anyDuplicated(feature_dictionary$variable),
          setequal(names(rapidrail), feature_dictionary$variable))

# Ensure dictionary candidate flags are logical even if read as strings.
for (v in c("baseline_candidate", "disruption_aware_candidate", "retrospective_candidate")) {
  feature_dictionary[[v]] <- as.logical(feature_dictionary[[v]])
  if (anyNA(feature_dictionary[[v]])) stop("Invalid feature dictionary flag: ", v)
}

cat("Rows:", nrow(rapidrail), " | Columns:", ncol(rapidrail), "\n")
cat("Parquet:", parquet_path, "\nDictionary:", dictionary_path, "\n")

# ---- 2. Modelling population and quality checks ---------------------
section("2. MODELLING POPULATION AND QUALITY")
stopifnot(is.numeric(rapidrail$daily_ridership),
          is.logical(rapidrail$eligible_for_modelling),
          is.logical(rapidrail$is_operational),
          is.logical(rapidrail$eligible_for_paired_model_comparison))
checks <- data.frame(
  check = c("No missing or blank station IDs", "No missing dates",
            "Unique station-date keys", "No missing/non-finite ridership",
            "Nonnegative ridership", "Whole-number ridership counts",
            "No missing eligibility flags", "Eligible rows are operational",
            "Paired-comparison rows are modelling eligible"),
  passed = c(!anyNA(rapidrail$origin) && all(nzchar(trimws(rapidrail$origin))),
             !anyNA(rapidrail$date),
             !anyDuplicated(rapidrail[c("origin", "date")]),
             all(is.finite(rapidrail$daily_ridership)),
             all(rapidrail$daily_ridership >= 0, na.rm = TRUE),
             all(abs(rapidrail$daily_ridership - round(rapidrail$daily_ridership)) < 1e-8, na.rm = TRUE),
             !anyNA(rapidrail[c("eligible_for_modelling", "is_operational", "eligible_for_paired_model_comparison")]),
             !any(rapidrail$eligible_for_modelling & !rapidrail$is_operational, na.rm = TRUE),
             !any(rapidrail$eligible_for_paired_model_comparison & !rapidrail$eligible_for_modelling, na.rm = TRUE)))
write_table(checks, "01_data_quality_checks.csv")
show_table(checks)
if (!all(checks$passed)) stop("Data quality check failed. See 01_data_quality_checks.csv.")

eligible_data <- rapidrail[rapidrail$eligible_for_modelling, , drop = FALSE]
if (!nrow(eligible_data)) stop("No eligible rows found.")
initial_cut <- as.Date("2025-01-01")
test_cut <- as.Date("2026-01-01")
train_all <- eligible_data[eligible_data$date < test_cut, , drop = FALSE]
test_all <- eligible_data[eligible_data$date >= test_cut, , drop = FALSE]
if (!nrow(train_all) || !nrow(test_all)) stop("Expected historical and 2026 periods not found.")
known_stations <- sort(unique(train_all$origin))
new_stations <- sort(setdiff(unique(test_all$origin), known_stations))
# Main scope: stations with pre-2026 training history. Test targets are not used to choose predictors.
new_station_data <- test_all[!test_all$origin %in% known_stations, , drop = FALSE]
train_known <- train_all
test_known <- test_all[test_all$origin %in% known_stations, , drop = FALSE]
initial_all <- train_known[train_known$date < initial_cut, , drop = FALSE]
validation_all <- train_known[train_known$date >= initial_cut, , drop = FALSE]
if (!nrow(initial_all) || !nrow(validation_all)) stop("Expected 2023-2024 and 2025 periods not found.")
initial_stations <- sort(unique(initial_all$origin))
# Development screening is restricted to initial training, not validation/test outcomes.
development <- initial_all
validation_unseen <- setdiff(unique(validation_all$origin), initial_stations)

population_row <- function(d, label) {
  data.frame(population = label, rows = nrow(d), stations = length(unique(d$origin)),
             start_date = if (nrow(d)) min(d$date) else as.Date(NA_character_),
             end_date = if (nrow(d)) max(d$date) else as.Date(NA_character_))
}
population_summary <- do.call(rbind, list(
  population_row(rapidrail, "Integrated dataset"),
  population_row(rapidrail[rapidrail$is_operational, , drop = FALSE], "Operational"),
  population_row(eligible_data, "Modelling eligible"),
  population_row(eligible_data[eligible_data$eligible_for_paired_model_comparison, , drop = FALSE], "Paired eligible (report-window flag)"),
  population_row(initial_all, "Initial training 2023-2024"),
  population_row(validation_all, "Validation 2025"),
  population_row(train_known, "Final training 2023-2025"),
  population_row(test_all, "All eligible 2026"),
  population_row(test_known, "Known-station test 2026"),
  population_row(new_station_data, "New-station test excluded from main comparison")))
write_table(population_summary, "02_population_and_split_summary.csv")
show_table(population_summary)
cat("Validation stations absent in initial training:", length(validation_unseen), "\n")
write_table(data.frame(origin = validation_unseen), "03_unseen_validation_stations.csv")
new_station_summary <- if (nrow(new_station_data)) {
  do.call(rbind, lapply(split(new_station_data, new_station_data$origin), function(x) {
    data.frame(origin = x$origin[1], rail_line = x$rail_line[1], rows = nrow(x),
               first_eligible_date = min(x$date), last_eligible_date = max(x$date))
  }))
} else data.frame(origin=character(), rail_line=character(), rows=integer(), first_eligible_date=as.Date(character()), last_eligible_date=as.Date(character()))
write_table(new_station_summary, "04_new_stations_2026.csv")

# ---- 3. Feature dictionary and availability review ------------------
section("3. FEATURE DICTIONARY AND AVAILABILITY")
flag_names <- c("baseline_candidate", "disruption_aware_candidate", "retrospective_candidate")
flag_summary <- data.frame(category = flag_names,
                           candidates = sapply(feature_dictionary[flag_names], sum))
family_counts <- as.data.frame(table(feature_dictionary$feature_family), stringsAsFactors = FALSE)
names(family_counts) <- c("feature_family", "number_of_variables")
family_counts <- family_counts[order(-family_counts$number_of_variables), ]
write_table(flag_summary, "05_feature_candidate_counts.csv")
write_table(family_counts, "06_feature_family_counts.csv")
show_table(flag_summary)
show_table(family_counts)

baseline_candidates <- feature_dictionary[feature_dictionary$baseline_candidate, , drop = FALSE]
write_table(baseline_candidates, "07_baseline_candidate_dictionary.csv")

# This is a proposed, not yet final, common predictor set for both models.
proposed_predictors <- c("origin", "year", "month", "day_of_week", "holiday_any_region", "is_replacement")
feature_screen <- feature_dictionary
v <- feature_screen$variable
feature_screen$initial_decision <- "Not selected for initial comparison"
feature_screen$reason <- "Not needed in the initial station/calendar specification; review only if justified."
metadata <- feature_screen$feature_family %in% c("Descriptive or quality metadata", "Temporal key", "Prediction target")
feature_screen$initial_decision[metadata] <- "Exclude as predictor"
feature_screen$reason[metadata] <- "Target, key or descriptive/quality metadata, not a model input."
retro <- grepl("^retro_", v)
feature_screen$initial_decision[retro] <- "Exclude from future prediction"
feature_screen$reason[retro] <- "Event-day information; retrospective analysis only."
prior <- grepl("^(prior1d_|prior7d_|scheduled_)", v)
feature_screen$initial_decision[prior] <- "Conditional later experiment"
feature_screen$reason[prior] <- "Earlier publication date, but historical availability is not fully verified."
lags <- grepl("^ridership_lag_", v)
feature_screen$initial_decision[lags] <- "Conditional later experiment"
feature_screen$reason[lags] <- "Earlier ridership, but actual release latency is unverified; requires defined rolling forecast."
redundant <- v %in% c("station_code", "rail_line", "latitude", "longitude", "is_weekend", "is_weekday", "weekday_sin", "weekday_cos", "month_sin", "month_cos", "quarter", "study_day_index", "holiday_kl", "holiday_putrajaya", "holiday_selangor", "holiday_all_regions", "holiday_on_weekend")
feature_screen$reason[redundant] <- "Potentially overlapping with station/calendar inputs; consider only in an explicitly revised specification."
feature_screen$initial_decision[v %in% proposed_predictors] <- "Proposed initial predictor"
reasons <- c(origin="Station-specific demand; known stations only.", year="Numeric trend; tree models cannot naturally extrapolate beyond training years.",
             month="Monthly seasonality; encode as categorical.", day_of_week="Weekly seasonality; encode as categorical (Monday-Sunday).",
             holiday_any_region="Any listed holiday in KL, Putrajaya or Selangor; announcement timing not audited.",
             is_replacement="Listed replacement holiday; announcement timing not audited.")
feature_screen$reason[v %in% proposed_predictors] <- unname(reasons[v[v %in% proposed_predictors]])
write_table(feature_screen, "08_all_feature_screening.csv")
proposed_features <- feature_screen[v %in% proposed_predictors, c("variable", "feature_family", "availability_note", "initial_decision", "reason")]
write_table(proposed_features, "09_proposed_predictors.csv")
show_table(proposed_features[c("variable", "initial_decision")])

# ---- 4. Missing values and variability -------------------------------
section("4. MISSING VALUES AND TRAINING VARIABILITY")
missing_report <- function(x, label) {
  n_missing <- colSums(is.na(x))
  data.frame(population = label, variable = names(x), missing_count = as.integer(n_missing),
             missing_pct = round(100 * n_missing / nrow(x), 4), row.names = NULL)
}
missing_summary <- rbind(missing_report(rapidrail, "Raw"),
                         missing_report(eligible_data, "Eligible"),
                         missing_report(development, "Initial training"))
missing_summary <- missing_summary[order(missing_summary$population, -missing_summary$missing_count), ]
write_table(missing_summary, "10_missing_values_all_variables.csv")
missing_variables <- subset(missing_summary, population == "Eligible" & missing_count > 0)
show_table(missing_variables)

screen_names <- unique(c("daily_ridership", baseline_candidates$variable))
variable_checks <- do.call(rbind, lapply(screen_names, function(nm) {
  x <- development[[nm]]
  data.frame(variable = nm, missing = sum(is.na(x)),
             nonfinite_numeric = if (is.numeric(x)) sum(!is.na(x) & !is.finite(x)) else 0L,
             distinct_nonmissing = length(unique(x[!is.na(x)])),
             constant = length(unique(x[!is.na(x)])) <= 1L)
}))
write_table(variable_checks, "11_baseline_variable_checks_training.csv")
proposed_checks <- variable_checks[variable_checks$variable %in% c("daily_ridership", proposed_predictors), ]
write_table(proposed_checks, "12_proposed_predictor_checks.csv")
show_table(proposed_checks)

# ---- 5. Target statistics and distribution -------------------------
section("5. TARGET DISTRIBUTION")
target_summary <- function(d, label) {
  y <- d$daily_ridership
  data.frame(population = label, observations = length(y), missing = sum(is.na(y)),
             zeros = sum(y == 0), minimum = min(y), mean = mean(y), median = median(y),
             maximum = max(y), sd = sd(y), p95 = unname(quantile(y, .95)),
             p99 = unname(quantile(y, .99)))
}
# Full eligible summary is descriptive only, already examined in Step 2.
# Training-only distribution is used for model screening.
summary_target <- rbind(target_summary(eligible_data, "All eligible (descriptive)"),
                        target_summary(development, "Initial training 2023-2024"))
write_table(summary_target, "13_target_summary.csv")
show_table(summary_target)

save_png <- function(filename, plot_fun, width = 2000, height = 1200) {
  png(file.path(output_dir, filename), width = width, height = height, res = 200)
  on.exit(dev.off(), add = TRUE)
  plot_fun()
}
save_png("14_ridership_histogram_training.png", function() {
  par(mar = c(5,5,4,1))
  hist(development$daily_ridership, breaks = 60, col = "#2878B5", border = "white",
       main = "Daily ridership distribution | 2023-2024 training",
       xlab = "Recorded trips per station-day", ylab = "Station-day observations")
  abline(v = median(development$daily_ridership), col = "#D97706", lwd = 2, lty = 2)
  legend("topright", "Median", lty = 2, lwd = 2, col = "#D97706", bty = "n")
})
save_png("15_log1p_ridership_histogram_training.png", function() {
  par(mar = c(5,5,4,1))
  hist(log1p(development$daily_ridership), breaks = 60, col = "#2878B5", border = "white",
       main = "Log-transformed ridership | 2023-2024 training",
       xlab = "log(1 + daily ridership)", ylab = "Station-day observations")
})

# ---- 6. Numerical correlation screening (training only) -------------
section("6. TRAINING-ONLY CORRELATION SCREENING")
# Month and weekday are categorical for modelling, so numeric codes are
# deliberately excluded from correlation screening. Correlations are
# descriptive, not a model-selection rule. Lags are included for screening
# only, NOT approved for prediction. Spatial variables use current GTFS.
cor_candidates <- setdiff(screen_names, c("origin", "station_code", "rail_line", "month", "day_of_week", "quarter", "iso_week"))
cor_candidates <- cor_candidates[vapply(development[cor_candidates], is.numeric, logical(1))]
cor_candidates <- cor_candidates[vapply(development[cor_candidates], function(x) length(unique(x[is.finite(x)])) > 1L, logical(1))]
cor_data <- development[cor_candidates]
cor_data[] <- lapply(cor_data, function(x) {x[!is.finite(x)] <- NA_real_; x})
if (length(cor_candidates) >= 2L) {
  pearson <- cor(cor_data, use = "pairwise.complete.obs", method = "pearson")
  spearman <- cor(cor_data, use = "pairwise.complete.obs", method = "spearman")
  pair_n <- crossprod(1L * !is.na(as.matrix(cor_data)))
  matrix_table <- function(m) data.frame(variable = rownames(m), m, check.names = FALSE, row.names = NULL)
  write_table(matrix_table(pearson), "16_pearson_training.csv")
  write_table(matrix_table(spearman), "17_spearman_training.csv")
  write_table(matrix_table(pair_n), "18_correlation_pair_counts.csv")
  idx <- which(upper.tri(pearson) & (abs(pearson) >= .90 | abs(spearman) >= .90), arr.ind = TRUE)
  high_pairs <- data.frame(variable_1 = rownames(pearson)[idx[,1]], variable_2 = colnames(pearson)[idx[,2]],
                           pearson = pearson[idx], spearman = spearman[idx], complete_pairs = pair_n[idx])
  high_pairs <- high_pairs[order(-abs(high_pairs$pearson)), , drop = FALSE]
  write_table(high_pairs, "19_high_correlation_pairs.csv")
  target_cor <- data.frame(variable = colnames(pearson), pearson = pearson["daily_ridership", ],
                           spearman = spearman["daily_ridership", ], complete_pairs = pair_n["daily_ridership", ], row.names = NULL)
  target_cor <- target_cor[target_cor$variable != "daily_ridership", ]
  target_cor <- target_cor[order(-abs(target_cor$spearman)), ]
  write_table(target_cor, "20_target_correlations_training.csv")
  show_table(head(target_cor, 12))
  cat("Highly correlated pairs (absolute r >= 0.90):", nrow(high_pairs), "\n")
  # A compact heatmap of selected continuous/binary inputs and conditional lags.
  heat_names <- intersect(c("daily_ridership", "year", "holiday_any_region", "is_replacement",
                            "is_weekend", "ridership_lag_1d", "ridership_lag_7d", "ridership_lag_14d", "ridership_lag_28d"), colnames(spearman))
  heat <- spearman[heat_names, heat_names, drop = FALSE]
  if (length(heat_names) >= 2L) save_png("21_spearman_heatmap_training.png", function() {
    n <- nrow(heat)
    par(mar = c(10,10,4,2))
    image(seq_len(n), seq_len(n), t(heat[n:1, n:1, drop = FALSE]), axes = FALSE,
          col = colorRampPalette(c("#B45309", "#FFFFFF", "#1D4ED8"))(101), zlim = c(-1,1),
          xlab = "", ylab = "", main = "Spearman correlations | 2023-2024 training")
    axis(1, at = seq_len(n), labels = rev(heat_names), las = 2, cex.axis = .75)
    axis(2, at = seq_len(n), labels = rev(heat_names), las = 2, cex.axis = .75)
    # x corresponds to original columns, y to original rows (both reversed).
    hm <- heat[n:1, n:1, drop = FALSE]
    for (i in seq_len(n)) for (j in seq_len(n)) if (is.finite(hm[j,i]))
      text(i,j,sprintf("%.2f",hm[j,i]),cex=.65,col=if(abs(hm[j,i])>.7) "white" else "black")
    box()
  }, width = 2200, height = 2000)
}

# ---- 7. Proposed MLR design multicollinearity -----------------------
section("7. MULTICOLLINEARITY CHECK: PROPOSED MODEL")
# Station identity uses fixed categorical indicators. To avoid allocating a
# huge dummy matrix, remove station means from the small calendar design.
# Its remaining rank determines rank of the full station + calendar model.
# VIFs below refer to individual calendar dummy/numeric columns after
# adjustment for station, not generalized factor-level VIFs.
mlr_check_data <- development[c("daily_ridership", proposed_predictors)]
mlr_check_data <- mlr_check_data[complete.cases(mlr_check_data), , drop = FALSE]
mlr_check_data <- mlr_check_data[is.finite(mlr_check_data$daily_ridership) & is.finite(mlr_check_data$year) & is.finite(mlr_check_data$holiday_any_region) & is.finite(mlr_check_data$is_replacement), , drop = FALSE]
rank_ok <- FALSE
if (nrow(mlr_check_data) > 0L) {
  mlr_check_data$origin <- factor(mlr_check_data$origin)
  mlr_check_data$month <- factor(mlr_check_data$month)
  mlr_check_data$day_of_week <- factor(mlr_check_data$day_of_week)
  if (nlevels(mlr_check_data$month) >= 2L && nlevels(mlr_check_data$day_of_week) >= 2L) {
    calendar_matrix <- model.matrix(~ year + month + day_of_week + holiday_any_region + is_replacement,
                                   data = mlr_check_data)[, -1, drop = FALSE]
    groups <- as.integer(mlr_check_data$origin)
    sums <- rowsum(calendar_matrix, groups, reorder = TRUE)
    means <- sweep(sums, 1, tabulate(groups, nbins = nlevels(mlr_check_data$origin)), "/")
    within <- calendar_matrix - means[groups, , drop = FALSE]
    scales <- sqrt(colSums(within^2))
    valid <- is.finite(scales) & scales > 1e-8
    within_scaled <- sweep(within[, valid, drop = FALSE], 2, scales[valid], "/")
    calendar_rank <- if (ncol(within_scaled)) qr(within_scaled, tol = 1e-8)$rank else 0L
    expected_rank <- nlevels(mlr_check_data$origin) + ncol(calendar_matrix)
    observed_rank <- nlevels(mlr_check_data$origin) + calendar_rank
    rank_ok <- observed_rank == expected_rank
    rank_report <- data.frame(rows_checked = nrow(mlr_check_data), stations = nlevels(mlr_check_data$origin),
                              design_columns = expected_rank, estimated_rank = observed_rank,
                              full_rank = rank_ok, excluded_incomplete_rows = nrow(development) - nrow(mlr_check_data))
    vif <- rep(NA_real_, ncol(calendar_matrix))
    if (rank_ok) vif <- tryCatch(diag(solve(crossprod(within_scaled))), error = function(e) rep(NA_real_, ncol(calendar_matrix)))
    vif_report <- data.frame(calendar_term = colnames(calendar_matrix), station_adjusted_vif = vif,
                             no_within_station_variation = !valid)
    write_table(rank_report, "22_mlr_design_rank.csv")
    write_table(vif_report, "23_calendar_vif_station_adjusted.csv")
    show_table(rank_report)
    show_table(vif_report)
  } else message("Cannot assess model rank: insufficient observed calendar factor levels.")
} else message("Cannot assess model rank: no complete development rows.")

# ---- 8. Summary and reproducibility ---------------------------------
section("8. STEP 2 SUMMARY")
proposed_ok <- all(proposed_checks$missing == 0 & proposed_checks$nonfinite_numeric == 0 & !proposed_checks$constant)
ready_for_review <- proposed_ok && rank_ok && length(validation_unseen) == 0L
status_summary <- data.frame(check = c("Data quality checks passed", "Proposed training inputs complete and nonconstant",
                                       "Proposed MLR design full rank", "No unseen validation stations"),
                             passed = c(all(checks$passed), proposed_ok, rank_ok, length(validation_unseen) == 0L))
write_table(status_summary, "24_step02_status.csv")
show_table(status_summary)

notes <- c(
  "STEP 2: DATA INSPECTION AND PREDICTOR SCREENING",
  paste("Data:", parquet_path), paste("Dictionary:", dictionary_path),
  paste("Integrated dimensions:", nrow(rapidrail), "rows x", ncol(rapidrail), "columns"),
  paste("Eligible observations:", nrow(eligible_data)),
  paste("Initial training rows:", nrow(development)), paste("2025 validation rows:", nrow(validation_all)),
  paste("Final training rows:", nrow(train_known)), paste("Known-station test rows:", nrow(test_known)),
  paste("New stations excluded from main test:", length(new_stations), "| rows:", nrow(new_station_data)),
  paste("Proposed predictors:", paste(proposed_predictors, collapse = ", ")),
  paste("Ready for predictor review:", ready_for_review),
  "No models fitted. The 2026 outcomes are not used for correlation, VIF or predictor selection.",
  "All eligible target summaries are descriptive only. Retain eligible zeros; investigate rather than automatically delete extremes.",
  "The paired eligibility flag concerns report-window coverage, not the known-station split.",
  "Candidate flags overlap; they are not an automatic approval for modelling.",
  "Holiday flags assume the listed calendar was known before prediction; announcement timing was not audited.",
  "Ridership lags and prior/scheduled reports are conditional later experiments; availability was not fully verified.",
  "Retrospective event-day variables are excluded from future prediction.",
  "Numeric correlations are screening only, with pairwise-complete observations; categorical predictors require appropriate encoding.",
  "Calendar VIFs are conditional on station indicators; they are individual-column diagnostics, not generalized factor VIFs.",
  "XGBoost cannot naturally extrapolate numeric year trends; assess chronological validation fairly.",
  "Earlier 2026 model results have already been inspected: this is a follow-up retrospective evaluation.",
  "Next: review outputs, finalize predictor set, then prepare consistent model matrices and fit MLR and XGBoost."
)
writeLines(notes, file.path(output_dir, "step02_summary.txt"))
capture.output(sessionInfo(), file = file.path(output_dir, "session_info.txt"))
cat(paste(notes, collapse = "\n"), "\n")
cat("\nSTEP 2 SCRIPT FINISHED. Outputs saved to:\n", normalizePath(output_dir, winslash = "/"), "\n", sep = "")
if (!ready_for_review) warning("One or more readiness checks need review before fitting models; see 24_step02_status.csv.")
