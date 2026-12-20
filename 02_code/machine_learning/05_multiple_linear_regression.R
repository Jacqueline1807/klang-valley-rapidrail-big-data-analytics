# AI-assisted (ChatGPT), 2026-12-07
# KD44103 Big Data Analytics | Group 7 | Step 05
# Multiple Linear Regression: fit, validate on 2025, refit on 2023-2025.
# Source in RStudio. No 2026 test predictions or scores are generated here.
# The prepared RDS and the earlier outputs are not modified.

rapidrail_mlr <- local({
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop('Install ggplot2 with install.packages("ggplot2"), then source again.')
  }

  source_files <- lapply(sys.frames(), function(x) x$ofile)
  source_files <- Filter(function(x) is.character(x) && length(x) == 1L &&
                           file.exists(x), source_files)
  script_dir <- if (length(source_files)) {
    dirname(normalizePath(tail(source_files, 1)[[1]], winslash = "/"))
  } else normalizePath(getwd(), winslash = "/")
  if (basename(script_dir) == "machine_learning" && basename(dirname(script_dir)) == "02_code") {
    script_dir <- dirname(dirname(script_dir))
  }

  filename <- "rapidrail_prepared_model_data.rds"
  candidates <- unique(c(
    file.path(script_dir, "03_outputs/machine_learning/03_04_model_preparation", filename),
    file.path(script_dir, filename),
    file.path(getwd(), "03_outputs/machine_learning/03_04_model_preparation", filename),
    file.path(getwd(), filename)))
  found <- candidates[file.exists(candidates)]
  if (length(found)) {
    input_path <- found[1]
  } else {
    if (!interactive()) stop("Prepared RDS not found: ", filename)
    message("Select ", filename, " from 03_outputs/machine_learning/03_04_model_preparation.")
    input_path <- file.choose()
  }
  if (tolower(basename(input_path)) != tolower(filename)) {
    stop("Incorrect input selected. Select ", filename, " not the Parquet file.")
  }
  input_path <- normalizePath(input_path, winslash = "/", mustWork = TRUE)
  data_md5 <- unname(tools::md5sum(input_path))
  p <- readRDS(input_path)
  output_dir <- file.path(script_dir, "03_outputs/machine_learning/05_multiple_linear_regression")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(output_dir)) stop("Could not create output directory.")
  write_table <- function(x, filename) {
    write.csv(x, file.path(output_dir, filename), row.names = FALSE, na = "")
  }

  # 1. Validate the frozen data and model specification.
  required <- c("train_initial", "validation", "train_final", "test",
                "model_formula", "target", "predictors", "contrasts",
                "matrix_columns", "xgb_columns", "station_levels", "input_md5")
  stopifnot(is.list(p), all(required %in% names(p)))
  expected_predictors <- c("origin", "year", "month", "day_of_week",
                           "holiday_any_region", "is_replacement")
  stopifnot(identical(p$target, "daily_ridership"),
            identical(p$predictors, expected_predictors),
            identical(all.vars(p$model_formula), c(p$target, p$predictors)),
            length(p$station_levels) == 146L,
            length(p$matrix_columns) == 166L,
            length(p$xgb_columns) == 165L)
  tr <- p$train_initial
  va <- p$validation
  full <- p$train_final
  stopifnot(nrow(tr) == 105024L, nrow(va) == 53290L,
            nrow(full) == 158314L, nrow(p$test) == 40880L,
            max(tr$date) < min(va$date), max(va$date) < min(p$test$date),
            max(full$date) < min(p$test$date))
  # No examination of the test targets or generation of test predictions.
  for (d in list(tr, va, full)) {
    stopifnot(!anyNA(d[c(p$target, p$predictors)]),
              all(is.finite(d[[p$target]])),
              all(d[[p$target]] >= 0),
              identical(levels(d$origin), p$station_levels),
              !anyDuplicated(d[c("date", "origin")]))
  }

  # Both algorithms will use the same nonnegative prediction rule.
  # Keep raw predictions too so the effect of clipping can be audited.
  predict_nonnegative <- function(x) pmax(as.numeric(x), 0)
  score <- function(actual, predicted, model, partition, rule) {
    stopifnot(length(actual) == length(predicted), length(actual) > 0L,
              all(is.finite(actual)), all(is.finite(predicted)))
    error <- actual - predicted
    sst <- sum((actual - mean(actual))^2)
    data.frame(model = model, partition = partition, prediction_rule = rule,
               observations = length(actual), MAE = mean(abs(error)),
               RMSE = sqrt(mean(error^2)),
               R_squared = if (sst > 0) 1 - sum(error^2) / sst else NA_real_,
               mean_residual = mean(error))
  }
  fit_mlr <- function(d) {
    m <- stats::lm(p$model_formula, data = d, contrasts = p$contrasts,
                   na.action = stats::na.fail, model = FALSE)
    stopifnot(m$rank == length(p$matrix_columns),
              identical(names(stats::coef(m)), p$matrix_columns),
              all(is.finite(stats::coef(m))), stats::nobs(m) == nrow(d))
    m
  }
  coefficient_table <- function(m) {
    s <- summary(m)$coefficients
    data.frame(term = rownames(s), estimate = s[, 1],
               nominal_std_error = s[, 2], t_statistic = s[, 3],
               nominal_p_value = s[, 4], row.names = NULL)
  }
  fit_summary <- function(m, partition, seconds) {
    s <- summary(m)
    data.frame(partition = partition, observations = stats::nobs(m),
               design_rank = m$rank, coefficients = length(stats::coef(m)),
               training_R_squared = s$r.squared,
               training_adjusted_R_squared = s$adj.r.squared,
               residual_standard_error = s$sigma, fit_seconds = seconds)
  }

  # 2. Initial fit using 2023-2024; evaluate on 2025 only.
  message("Training MLR on 2023-2024...")
  t0 <- proc.time()[["elapsed"]]
  initial_model <- fit_mlr(tr)
  initial_seconds <- proc.time()[["elapsed"]] - t0
  pred_raw <- as.numeric(stats::predict(initial_model, newdata = va))
  stopifnot(length(pred_raw) == nrow(va), all(is.finite(pred_raw)))
  pred <- predict_nonnegative(pred_raw)
  actual <- va[[p$target]]

  metrics <- rbind(
    score(actual, pred, "Multiple Linear Regression", "Validation 2025", "pmax(raw, 0)"),
    score(actual, pred_raw, "Multiple Linear Regression", "Validation 2025", "Raw diagnostic"))
  write_table(metrics, "01_validation_metrics.csv")
  write_table(data.frame(partition = "Validation 2025",
                         rows = length(pred_raw),
                         negative_raw_predictions = sum(pred_raw < 0),
                         negative_raw_percent = 100 * mean(pred_raw < 0),
                         min_raw_prediction = min(pred_raw),
                         max_raw_prediction = max(pred_raw)),
              "02_prediction_range_checks.csv")
  predictions <- data.frame(date = va$date, origin = as.character(va$origin),
                           actual = actual, predicted_raw = pred_raw,
                           predicted = pred,
                           residual = actual - pred,
                           absolute_error = abs(actual - pred),
                           day_of_week = as.character(va$day_of_week),
                           holiday_any_region = va$holiday_any_region)
  write_table(predictions, "03_validation_predictions.csv")
  write_table(coefficient_table(initial_model), "04_initial_mlr_coefficients.csv")
  capture.output(summary(initial_model),
                 file = file.path(output_dir, "05_initial_mlr_summary.txt"))
  initial_fit_stats <- fit_summary(initial_model, "Initial training 2023-2024", initial_seconds)

  # 3. Validation diagnostic plots, not final-test figures.
  theme_report <- ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"),
                   panel.grid.minor = ggplot2::element_blank())
  actual_plot <- ggplot2::ggplot(predictions, ggplot2::aes(x = actual, y = predicted)) +
    ggplot2::geom_point(alpha = 0.10, size = 0.65, colour = "#2878B5") +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "#B45309") +
    ggplot2::coord_equal() +
    ggplot2::labs(title = "MLR: Actual vs predicted daily ridership",
                  subtitle = "2025 validation | 146 known stations | nonnegative predictions",
                  x = "Actual trips per station-day", y = "Predicted trips per station-day") + theme_report
  residual_plot <- ggplot2::ggplot(predictions, ggplot2::aes(x = predicted, y = residual)) +
    ggplot2::geom_point(alpha = 0.10, size = 0.65, colour = "#2878B5") +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "#B45309") +
    ggplot2::labs(title = "MLR: Validation residuals",
                  subtitle = "2025 validation | residual = actual minus predicted",
                  x = "Predicted trips per station-day", y = "Residual (trips)") + theme_report
  ggplot2::ggsave(file.path(output_dir, "06_validation_actual_vs_predicted.png"),
                  actual_plot, width = 7, height = 6, dpi = 300, bg = "white")
  ggplot2::ggsave(file.path(output_dir, "07_validation_residuals.png"),
                  residual_plot, width = 8, height = 5, dpi = 300, bg = "white")

  # Release the initial model's large QR matrix before fitting the final model.
  rm(initial_model)
  invisible(gc())

  # 4. Refit the fixed MLR specification on 2023-2025.
  # No test data are used in model fitting or selection.
  message("Refitting MLR on 2023-2025...")
  t0 <- proc.time()[["elapsed"]]
  final_model <- fit_mlr(full)
  final_seconds <- proc.time()[["elapsed"]] - t0
  final_fit_stats <- fit_summary(final_model, "Final training 2023-2025", final_seconds)
  write_table(rbind(initial_fit_stats, final_fit_stats), "08_training_fit_summary.csv")
  write_table(coefficient_table(final_model), "09_final_mlr_coefficients.csv")
  capture.output(summary(final_model),
                 file = file.path(output_dir, "10_final_mlr_summary.txt"))

  # Store the standard lm object and data fingerprint for final comparison.
  # Prediction rule is frozen before evaluating either model on 2026.
  artifact <- list(model = final_model, model_formula = p$model_formula,
                   predictors = p$predictors, matrix_columns = p$matrix_columns,
                   prepared_data_md5 = data_md5, original_data_md5 = p$input_md5,
                   prediction_rule = "pmax(raw, 0)",
                   validation_metrics = metrics, training_rows = nrow(full),
                   test_evaluated = FALSE)
  saveRDS(artifact, file.path(output_dir, "rapidrail_mlr_model.rds"))
  writeLines(c(
    "STEP 5 COMPLETED: MULTIPLE LINEAR REGRESSION",
    paste("Prepared input:", input_path),
    paste("Prepared RDS MD5:", data_md5),
    paste("Original dataset MD5:", p$input_md5),
    paste("Model:", paste(deparse(p$model_formula), collapse = " ")),
    "Initial fit: 2023-2024; validation: 2025; refit: 2023-2025.",
    "MLR serves as the regression benchmark for XGBoost.",
    "Main validation metrics use predictions clipped at zero; raw metrics retained as diagnostics.",
    "Use the same clipping rule for XGBoost and the same evaluation observations.",
    "MAE and RMSE are in trips per station-day. R-squared = 1 - SSE/SST on the evaluation partition.",
    "Coefficient p-values and standard errors are conventional OLS outputs, not cluster-robust.",
    "Repeated station-day data may exhibit heteroskedasticity and serial dependence.",
    "The 2026 test has not been scored here; evaluate both models together after XGBoost tuning.",
    "2026 was examined in an earlier experiment: final results are follow-up retrospective evaluation.",
    "Historical lags and disruption inputs excluded; advance holiday announcement timing not audited.",
    "Known stations only; no inference of causal effects from coefficients."
  ), file.path(output_dir, "step05_summary.txt"))
  capture.output(sessionInfo(), file = file.path(output_dir, "session_info.txt"))
  print(metrics, row.names = FALSE)
  cat("\n2026 test evaluation: deferred until XGBoost is locked.\n")
  cat("STEP 5 COMPLETED SUCCESSFULLY\nOutputs: ", output_dir, "\n", sep = "")
  invisible(list(output_dir = output_dir, validation_metrics = metrics,
                 training_fit_summary = rbind(initial_fit_stats, final_fit_stats)))
})
