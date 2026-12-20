# AI-assisted (ChatGPT), 2026-12-07
# KD44103 Big Data Analytics | Group 7
# STEPS 3 AND 4: Final predictor selection and chronological data preparation
# Comparison: Multiple Linear Regression vs XGBoost Regression.
# Source this script in RStudio. No model fitting or tuning is performed.
# The original dataset and Step 2 outputs are not modified.

rapidrail_prepared <- local({
  if (!requireNamespace("arrow", quietly = TRUE)) {
    stop('Install the arrow package using install.packages("arrow"), then source again.')
  }

  # Find the script directory, including when source() uses an absolute path.
  source_files <- lapply(sys.frames(), function(x) x$ofile)
  source_files <- Filter(function(x) is.character(x) && length(x) == 1L &&
                           file.exists(x), source_files)
  script_dir <- if (length(source_files)) {
    dirname(normalizePath(tail(source_files, 1)[[1]], winslash = "/"))
  } else normalizePath(getwd(), winslash = "/")
  if (basename(script_dir) == "machine_learning" && basename(dirname(script_dir)) == "02_code") {
    script_dir <- dirname(dirname(script_dir))
  }

  filename <- "rapidrail_integrated_station_daily_2023_2026.parquet"
  candidates <- unique(c(file.path(script_dir, "01_data", "processed", filename),
                         file.path(script_dir, "01_data", filename),
                        file.path(script_dir, "04_documentation", "data_dictionary", filename),
                        file.path(script_dir, filename),
                         file.path(script_dir, "data", filename),
                         file.path(getwd(), filename),
                         file.path(getwd(), "data", filename)))
  found <- candidates[file.exists(candidates)]
  if (length(found)) {
    input_path <- normalizePath(found[1], winslash = "/")
  } else {
    if (!interactive()) stop("Input file not found: ", filename)
    message("Select ", filename)
    input_path <- file.choose()
    if (tolower(basename(input_path)) != tolower(filename)) {
      stop("Incorrect file selected: ", basename(input_path))
    }
    input_path <- normalizePath(input_path, winslash = "/")
  }

  output_dir <- file.path(script_dir, "03_outputs/machine_learning/03_04_model_preparation")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(output_dir)) stop("Cannot create output directory.")
  write_table <- function(x, file) {
    write.csv(x, file.path(output_dir, file), row.names = FALSE, na = "")
  }

  # Fixed, literature- and Step-2-supported feature set.
  target <- "daily_ridership"
  predictors <- c("origin", "year", "month", "day_of_week",
                  "holiday_any_region", "is_replacement")
  required <- c("date", target, predictors,
                "eligible_for_modelling", "is_operational")
  raw <- as.data.frame(arrow::read_parquet(input_path, col_select = required))
  if (!all(required %in% names(raw))) stop("Required data columns are absent.")
  raw$date <- as.Date(raw$date)
  stopifnot(!anyNA(raw$eligible_for_modelling), !anyNA(raw$is_operational),
            is.logical(raw$eligible_for_modelling), is.logical(raw$is_operational))
  if (any(raw$eligible_for_modelling & !raw$is_operational)) {
    stop("Eligible rows must be operational.")
  }
  eligible <- raw[raw$eligible_for_modelling, c("date", target, predictors)]
  rm(raw)
  eligible$origin <- as.character(eligible$origin)

  # Quality checks only: no model choice based on test-period outcomes.
  stopifnot(!anyNA(eligible),
            all(nzchar(trimws(eligible$origin))),
            !anyDuplicated(eligible[c("origin", "date")]),
            is.numeric(eligible[[target]]),
            all(is.finite(eligible[[target]])),
            all(eligible[[target]] >= 0),
            all(eligible[[target]] == round(eligible[[target]])),
            all(eligible$year == as.integer(format(eligible$date, "%Y"))),
            all(eligible$month == as.integer(format(eligible$date, "%m"))),
            all(eligible$day_of_week == as.integer(format(eligible$date, "%u"))),
            all(eligible$holiday_any_region %in% 0:1),
            all(eligible$is_replacement %in% 0:1))
  if (any(eligible$date < as.Date("2023-01-01") |
          eligible$date > as.Date("2026-10-07"))) {
    stop("Unexpected date range; review the input dataset.")
  }

  # Initial training: 2023-2024. Validation: 2025. Test: 2026.
  initial_end <- as.Date("2025-01-01")
  test_start <- as.Date("2026-01-01")
  initial_raw <- eligible[eligible$date < initial_end, ]
  validation_raw <- eligible[eligible$date >= initial_end &
                               eligible$date < test_start, ]
  final_raw <- eligible[eligible$date < test_start, ]
  test_all <- eligible[eligible$date >= test_start, ]
  if (any(c(nrow(initial_raw), nrow(validation_raw), nrow(test_all)) == 0)) {
    stop("One or more time partitions are empty.")
  }

  # Learn station levels from initial training ONLY.
  station_levels <- sort(unique(initial_raw$origin))
  unseen_val <- setdiff(unique(validation_raw$origin), station_levels)
  if (length(unseen_val)) {
    stop("Validation has stations absent from initial training: ",
         paste(unseen_val, collapse = "; "))
  }
  if (!setequal(unique(final_raw$origin), station_levels)) {
    stop("Final training has different station levels; review the split.")
  }
  new_station_data <- test_all[!test_all$origin %in% station_levels, ]
  test_raw <- test_all[test_all$origin %in% station_levels, ]
  if (!setequal(unique(test_raw$origin), station_levels)) {
    stop("Not all training stations occur in the test period.")
  }

  encode <- function(x) {
    x <- x[order(x$date, x$origin), , drop = FALSE]
    x$origin <- factor(x$origin, levels = station_levels)
    x$year <- as.numeric(x$year)
    x$month <- factor(x$month, levels = 1:12)
    x$day_of_week <- factor(x$day_of_week, levels = 1:7)
    x$holiday_any_region <- as.numeric(x$holiday_any_region)
    x$is_replacement <- as.numeric(x$is_replacement)
    rownames(x) <- NULL
    stopifnot(!anyNA(x))
    x
  }
  train_initial <- encode(initial_raw)
  validation <- encode(validation_raw)
  train_final <- encode(final_raw)
  test <- encode(test_raw)
  stopifnot(max(train_initial$date) < min(validation$date),
            max(validation$date) < min(test$date),
            nrow(train_final) == nrow(train_initial) + nrow(validation),
            nrow(eligible) == nrow(train_final) + nrow(test) +
              nrow(new_station_data))
  stopifnot(all(vapply(train_initial[predictors],
                       function(x) length(unique(x)) > 1L, logical(1))))

  # Freeze the formula and encoding for use by both model-training scripts.
  model_formula <- reformulate(predictors, response = target)
  environment(model_formula) <- baseenv()
  treatment_contrasts <- list(
    origin = contr.treatment(station_levels, base = 1),
    month = contr.treatment(as.character(1:12), base = 1),
    day_of_week = contr.treatment(as.character(1:7), base = 1)
  )
  # Derive matrix columns using representative training rows; full matrices
  # are constructed in the training script, avoiding large redundant RDS files.
  representative <- unique(c(
    match(station_levels, as.character(train_initial$origin)),
    match(as.character(1:12), as.character(train_initial$month)),
    match(as.character(1:7), as.character(train_initial$day_of_week))
  ))
  stopifnot(!anyNA(representative))
  sample_matrix <- model.matrix(model_formula,
      data = train_initial[representative, , drop = FALSE],
      contrasts.arg = treatment_contrasts)
  matrix_columns <- colnames(sample_matrix)
  # For XGBoost use the same columns excluding the intercept.
  # Use dense numeric matrix with missing = NA to preserve real zeros.
  xgb_columns <- setdiff(matrix_columns, "(Intercept)")

  summarize_split <- function(x, name) {
    data.frame(split = name, rows = nrow(x),
               stations = length(unique(x$origin)),
               start_date = if (nrow(x)) min(x$date) else as.Date(NA),
               end_date = if (nrow(x)) max(x$date) else as.Date(NA))
  }
  splits <- rbind(
    summarize_split(train_initial, "Initial training 2023-2024"),
    summarize_split(validation, "Validation 2025"),
    summarize_split(train_final, "Final training 2023-2025"),
    summarize_split(test, "Known-station test 2026"),
    summarize_split(new_station_data, "New-station excluded 2026")
  )
  expected_rows <- c(105024L, 53290L, 158314L, 40880L, 1360L)
  expected_stations <- c(146L, 146L, 146L, 146L, 20L)
  splits$matches_step02 <- splits$rows == expected_rows &
    splits$stations == expected_stations
  if (!all(splits$matches_step02)) {
    print(splits, row.names = FALSE)
    stop("Counts differ from Step 2. Review the selected input file.")
  }

  predictor_spec <- data.frame(
    variable = predictors,
    encoding = c("Treatment-coded station factor", "Numeric year",
                 "Treatment-coded month factor", "Treatment-coded weekday factor",
                 "Binary 0/1", "Binary 0/1"),
    rationale = c("Known station demand differences",
                  "Long-term demand trend",
                  "Monthly seasonality",
                  "Weekly demand pattern",
                  "Listed holiday in any study region",
                  "Listed replacement holiday"),
    stringsAsFactors = FALSE
  )
  split_list <- list(train_initial = train_initial, validation = validation,
                     train_final = train_final, test = test)
  checks <- do.call(rbind, lapply(names(split_list), function(nm) {
    x <- split_list[[nm]]
    data.frame(split = nm, variable = c(target, predictors),
               missing = vapply(x[c(target, predictors)], function(v)
                 sum(is.na(v)), integer(1)),
               nonfinite = vapply(x[c(target, predictors)], function(v)
                 if (is.numeric(v)) sum(!is.finite(v)) else 0L, integer(1)),
               row.names = NULL)
  }))
  stopifnot(all(checks$missing == 0), all(checks$nonfinite == 0))

  new_stations <- if (nrow(new_station_data)) {
    aggregate(date ~ origin, new_station_data, length)
  } else data.frame(origin = character(), date = integer())
  names(new_stations)[2] <- "excluded_rows"
  write_table(splits, "01_split_summary.csv")
  write_table(predictor_spec, "02_final_predictor_specification.csv")
  write_table(checks, "03_missing_and_nonfinite_checks.csv")
  write_table(new_stations, "04_excluded_new_stations.csv")
  write_table(data.frame(column = matrix_columns,
                         use_in_xgboost = matrix_columns != "(Intercept)"),
              "05_design_matrix_columns.csv")

  prepared <- c(split_list, list(
    model_formula = model_formula,
    target = target,
    predictors = predictors,
    contrasts = treatment_contrasts,
    matrix_columns = matrix_columns,
    xgb_columns = xgb_columns,
    station_levels = station_levels,
    new_station_data = new_station_data,
    split_summary = splits,
    input_path = input_path,
    input_md5 = unname(tools::md5sum(input_path)),
    forecast_scope = "Calendar-based retrospective prediction of known stations",
    holiday_limitation = "Advance announcement timing has not been audited."
  ))
  saveRDS(prepared, file.path(output_dir, "rapidrail_prepared_model_data.rds"))
  writeLines(c(
    "STEPS 3 AND 4 COMPLETED: DATA PREPARATION ONLY",
    paste("Input:", input_path),
    paste("MD5:", prepared$input_md5),
    paste("Formula:", paste(deparse(model_formula), collapse = " ")),
    paste("MLR design columns including intercept:", length(matrix_columns)),
    paste("XGBoost design columns excluding intercept:", length(xgb_columns)),
    "Both algorithms use identical eligible station-days and predictor information.",
    "Use 2025 to select XGBoost hyperparameters; refit on 2023-2025.",
    "Evaluate on the same 2026 test rows without further tuning.",
    "Retain original count scale; no scaling, imputation or target transformation.",
    "Holiday advance announcement timing has not been audited.",
    "Lag and disruption inputs excluded because historical availability is unverified.",
    "New stations excluded from main experiment because no station history exists.",
    "Tree-based XGBoost cannot naturally extrapolate the numeric year trend.",
    "2026 previously examined; report as follow-up retrospective evaluation.",
    "No regression models fitted in this script."
  ), file.path(output_dir, "preparation_summary.txt"))
  capture.output(sessionInfo(), file = file.path(output_dir, "session_info.txt"))

  print(splits, row.names = FALSE)
  cat("\nModel formula: ", paste(deparse(model_formula), collapse = " "), "\n", sep = "")
  cat("MLR design columns:", length(matrix_columns), "\n")
  cat("XGBoost design columns:", length(xgb_columns), "\n")
  cat("All required checks passed.\n")
  cat("Saved prepared data and reports in:\n", output_dir, "\n", sep = "")
  cat("STEPS 3 AND 4 COMPLETED SUCCESSFULLY\n")
  prepared
})
