# AI-assisted (ChatGPT), 2026-12-07
# KD44103 Big Data Analytics | Group 7 | Step 06
# XGBoost regression: chronological validation, parameter selection, final refit.
# Source this script in RStudio. No 2026 test predictions or scores are generated.
# Original data and Step 05 files are not modified.

rapidrail_xgb <- local({
  if (!requireNamespace("xgboost", quietly = TRUE)) {
    message("Installing the required xgboost package from CRAN...")
    install.packages("xgboost", repos = "https://cloud.r-project.org")
  }
  if (!requireNamespace("xgboost", quietly = TRUE)) {
    stop("XGBoost installation failed. Resolve the package installation error before sourcing again.")
  }
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop('Install ggplot2 using install.packages("ggplot2"), then source again.')
  }
  source_files <- Filter(function(x) is.character(x) && length(x) == 1L &&
    file.exists(x), lapply(sys.frames(), function(x) x$ofile))
  script_dir <- if (length(source_files)) {
    dirname(normalizePath(tail(source_files, 1)[[1]], winslash = "/"))
  } else normalizePath(getwd(), winslash = "/")
  if (basename(script_dir) == "machine_learning" && basename(dirname(script_dir)) == "02_code") {
    script_dir <- dirname(dirname(script_dir))
  }
  filename <- "rapidrail_prepared_model_data.rds"
  candidates <- unique(c(file.path(script_dir, "03_outputs/machine_learning/03_04_model_preparation", filename),
    file.path(script_dir, filename), file.path(getwd(), "03_outputs/machine_learning/03_04_model_preparation", filename),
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
    stop("Incorrect input. Select ", filename, ", not the Parquet file or MLR model.")
  }
  input_path <- normalizePath(input_path, winslash = "/", mustWork = TRUE)
  data_md5 <- unname(tools::md5sum(input_path))
  # Match the exact prepared RDS used for the submitted Step 05 MLR run.
  mlr_path <- file.path(script_dir, "03_outputs/machine_learning/05_multiple_linear_regression/rapidrail_mlr_model.rds")
  if (!file.exists(mlr_path)) stop("Run Step 05 before Step 06.")
  expected_md5 <- readRDS(mlr_path)$prepared_data_md5
  if (!identical(data_md5, expected_md5)) {
    stop("Prepared RDS checksum differs from Step 05. Select the original prepared RDS used for MLR. Do not compare models fitted to different data.")
  }
  p <- readRDS(input_path)
  output_dir <- file.path(script_dir, "03_outputs/machine_learning/06_xgboost_regression")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(output_dir)) stop("Could not create output directory.")
  write_table <- function(x, filename) {
    write.csv(x, file.path(output_dir, filename), row.names = FALSE, na = "")
  }

  # 1. Validate the frozen Step 03/04 data and encoding.
  required <- c("train_initial", "validation", "train_final", "test",
    "model_formula", "target", "predictors", "contrasts", "matrix_columns",
    "xgb_columns", "station_levels", "input_md5")
  expected_predictors <- c("origin", "year", "month", "day_of_week",
    "holiday_any_region", "is_replacement")
  stopifnot(is.list(p), all(required %in% names(p)),
    identical(p$target, "daily_ridership"), identical(p$predictors, expected_predictors),
    identical(all.vars(p$model_formula), c(p$target, p$predictors)),
    length(p$station_levels) == 146L, length(p$xgb_columns) == 165L,
    identical(p$xgb_columns, setdiff(p$matrix_columns, "(Intercept)")))
  tr <- p$train_initial
  va <- p$validation
  full <- p$train_final
  stopifnot(nrow(tr) == 105024L, nrow(va) == 53290L,
    nrow(full) == 158314L, nrow(p$test) == 40880L,
    max(tr$date) < min(va$date), max(va$date) < min(p$test$date),
    max(full$date) < min(p$test$date))
  for (d in list(tr, va, full)) {
    stopifnot(!anyNA(d[c(p$target, p$predictors)]),
      all(is.finite(d[[p$target]])), all(d[[p$target]] >= 0),
      identical(levels(d$origin), p$station_levels),
      !anyDuplicated(d[c("date", "origin")]))
  }
  # Test data are not encoded, scored or used in fitting in this script.
  cores <- parallel::detectCores(logical = TRUE)
  nthread <- if (is.na(cores)) 2L else as.integer(max(1L, min(4L, cores)))
  seed <- 44103L

  # Use the same treatment-coded design as MLR, minus the intercept.
  # Dense input preserves actual zeros; sparse implicit zeros may be treated
  # as missing by XGBoost. Use safe internal feature IDs and export a mapping.
  safe_names <- sprintf("f%03d", seq_along(p$xgb_columns))
  groups <- vapply(p$xgb_columns, function(x) {
    if (startsWith(x, "origin")) "origin"
    else if (startsWith(x, "month")) "month"
    else if (startsWith(x, "day_of_week")) "day_of_week"
    else x
  }, character(1), USE.NAMES = FALSE)
  feature_map <- data.frame(internal_feature = safe_names,
    design_column = p$xgb_columns, predictor = groups)
  stopifnot(all(feature_map$predictor %in% expected_predictors))
  write_table(feature_map, "01_feature_encoding.csv")
  predictor_terms <- delete.response(terms(p$model_formula))
  make_dmatrix <- function(d) {
    mat <- model.matrix(predictor_terms, data = d,
      contrasts.arg = p$contrasts)
    stopifnot(identical(colnames(mat), p$matrix_columns),
      nrow(mat) == nrow(d), all(is.finite(mat)))
    mat <- mat[, p$xgb_columns, drop = FALSE]
    colnames(mat) <- safe_names
    xgboost::xgb.DMatrix(data = mat, label = d[[p$target]],
      missing = NA_real_, nthread = nthread)
  }
  score <- function(actual, raw) {
    raw <- as.numeric(raw)
    stopifnot(length(actual) == length(raw), all(is.finite(raw)),
      all(is.finite(actual)))
    predicted <- pmax(raw, 0)
    error <- actual - predicted
    data.frame(observations = length(error), MAE = mean(abs(error)),
      RMSE = sqrt(mean(error^2)),
      R_squared = 1 - sum(error^2) / sum((actual - mean(actual))^2),
      mean_residual = mean(error), negative_raw_predictions = sum(raw < 0))
  }
  message("Building initial training and validation matrices...")
  dtrain <- make_dmatrix(tr)
  dvalid <- make_dmatrix(va)
  invisible(gc())
  y_valid <- va[[p$target]]

  # 2. Predefined compact grid. Vary depth and number of boosting rounds;
  # other hyperparameters are fixed. Select on 2025 clipped RMSE only.
  # This is a finite search, not a claim of globally optimal hyperparameters.
  grid <- expand.grid(max_depth = c(3L, 6L, 9L),
    nrounds = c(200L, 500L), KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE)
  grid$eta <- 0.1
  grid$config_id <- seq_len(nrow(grid))
  make_params <- function(row) {
    list(objective = "reg:squarederror", booster = "gbtree",
      eval_metric = "rmse", tree_method = "hist",
      max_depth = as.integer(row$max_depth), eta = row$eta,
      min_child_weight = 5, subsample = 0.8, colsample_bytree = 1,
      lambda = 1, alpha = 0, gamma = 0, nthread = nthread,
      verbosity = 0)
  }
  fit_xgb <- function(dm, row) {
    set.seed(seed)
    xgboost::xgb.train(params = make_params(row), data = dm,
      nrounds = as.integer(row$nrounds), verbose = 0)
  }
  results <- vector("list", nrow(grid))
  best_rmse <- Inf
  best_raw <- NULL
  for (i in seq_len(nrow(grid))) {
    row <- grid[i, , drop = FALSE]
    message(sprintf("Grid %d/%d: max_depth=%d, nrounds=%d, eta=%.2f",
      i, nrow(grid), row$max_depth, row$nrounds, row$eta))
    t0 <- proc.time()[["elapsed"]]
    fit <- fit_xgb(dtrain, row)
    fit_seconds <- proc.time()[["elapsed"]] - t0
    raw <- as.numeric(predict(fit, dvalid))
    m <- score(y_valid, raw)
    results[[i]] <- cbind(row, m, fit_seconds = fit_seconds)
    # Deterministic tie rule: retain first configuration in the predefined grid.
    if (m$RMSE < best_rmse) {
      best_rmse <- m$RMSE
      best_raw <- raw
      best_id <- i
    }
    message(sprintf("Validation RMSE %.2f | MAE %.2f | R-squared %.4f",
      m$RMSE, m$MAE, m$R_squared))
    write_table(do.call(rbind, results[seq_len(i)]), "02_tuning_results.csv")
    rm(fit, raw)
    invisible(gc())
  }
  tuning <- do.call(rbind, results)
  tuning$selected <- tuning$config_id == best_id
  tuning <- tuning[order(tuning$RMSE, tuning$config_id), ]
  write_table(tuning, "02_tuning_results.csv")
  selected <- grid[best_id, , drop = FALSE]
  selected$min_child_weight <- 5
  selected$subsample <- 0.8
  selected$colsample_bytree <- 1
  selected$lambda <- 1
  selected$alpha <- 0
  selected$gamma <- 0
  selected$objective <- "reg:squarederror"
  selected$tree_method <- "hist"
  selected$seed <- seed
  selected$nthread <- nthread
  write_table(selected, "03_selected_hyperparameters.csv")
  best_pred <- pmax(best_raw, 0)
  metrics <- cbind(data.frame(model = "XGBoost Regression", partition = "Validation 2025",
      prediction_rule = "pmax(raw, 0)"), score(y_valid, best_raw))
  # Preserve raw scores for comparison with Step 05 diagnostics.
  raw_error <- y_valid - best_raw
  metrics <- rbind(metrics, data.frame(model = "XGBoost Regression",
    partition = "Validation 2025", prediction_rule = "Raw diagnostic",
    observations = length(y_valid), MAE = mean(abs(raw_error)),
    RMSE = sqrt(mean(raw_error^2)),
    R_squared = 1 - sum(raw_error^2)/sum((y_valid - mean(y_valid))^2),
    mean_residual = mean(raw_error), negative_raw_predictions = sum(best_raw < 0)))
  write_table(metrics, "04_validation_metrics.csv")
  write_table(data.frame(partition = "Validation 2025", rows = length(y_valid),
    negative_raw_predictions = sum(best_raw < 0),
    negative_raw_percent = 100 * mean(best_raw < 0),
    min_raw_prediction = min(best_raw), max_raw_prediction = max(best_raw)),
    "05_prediction_range_checks.csv")
  predictions <- data.frame(date = va$date, origin = as.character(va$origin),
    actual = y_valid, predicted_raw = best_raw, predicted = best_pred,
    residual = y_valid - best_pred, absolute_error = abs(y_valid - best_pred),
    day_of_week = as.character(va$day_of_week), holiday_any_region = va$holiday_any_region)
  write_table(predictions, "06_validation_predictions.csv")

  # 3. Validation plots. All observations are included.
  theme_report <- ggplot2::theme_minimal(base_size = 12)
  actual_plot <- ggplot2::ggplot(predictions, ggplot2::aes(x = actual, y = predicted)) +
    ggplot2::geom_point(alpha = 0.08, size = 0.5, colour = "#2878B5") +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "#C76B40") +
    ggplot2::coord_equal() + ggplot2::labs(title = "XGBoost: Actual vs predicted ridership",
      subtitle = "2025 validation | Selected configuration", x = "Actual trips per station-day",
      y = "Predicted trips per station-day") + theme_report
  residual_plot <- ggplot2::ggplot(predictions, ggplot2::aes(x = predicted, y = residual)) +
    ggplot2::geom_point(alpha = 0.08, size = 0.5, colour = "#2878B5") +
    ggplot2::geom_hline(yintercept = 0, linetype = 2, colour = "#C76B40") +
    ggplot2::labs(title = "XGBoost: Validation residuals",
      subtitle = "2025 validation | Residual = actual minus predicted",
      x = "Predicted trips per station-day", y = "Residual (trips)") + theme_report
  ggplot2::ggsave(file.path(output_dir, "07_validation_actual_vs_predicted.png"),
    actual_plot, width = 7, height = 6, dpi = 300, bg = "white")
  ggplot2::ggsave(file.path(output_dir, "08_validation_residuals.png"),
    residual_plot, width = 8, height = 5, dpi = 300, bg = "white")
  tuning_plot <- ggplot2::ggplot(tuning, ggplot2::aes(x = factor(max_depth), y = RMSE,
      colour = factor(nrounds), group = factor(nrounds))) +
    ggplot2::geom_line() + ggplot2::geom_point(size = 3) +
    ggplot2::labs(title = "XGBoost: Chronological validation tuning",
      x = "Maximum tree depth", y = "Validation RMSE (trips)", colour = "Boosting rounds") + theme_report
  ggplot2::ggsave(file.path(output_dir, "09_tuning_comparison.png"),
    tuning_plot, width = 7, height = 5, dpi = 300, bg = "white")

  # 4. Final refit on 2023-2025 using the validation-selected configuration.
  rm(dtrain, dvalid, actual_plot, residual_plot, tuning_plot)
  invisible(gc())
  message("Refitting selected XGBoost configuration on 2023-2025...")
  dfinal <- make_dmatrix(full)
  t0 <- proc.time()[["elapsed"]]
  final_model <- fit_xgb(dfinal, selected)
  final_seconds <- proc.time()[["elapsed"]] - t0
  train_raw <- as.numeric(predict(final_model, dfinal))
  write_table(cbind(data.frame(partition = "Final training 2023-2025", fit_seconds = final_seconds),
    score(full[[p$target]], train_raw)), "10_final_training_metrics.csv")

  # Gain measures relative contributions to fitted splits, not causality.
  # Aggregate all dummy-column gains back to their original predictors.
  imp <- as.data.frame(xgboost::xgb.importance(feature_names = safe_names, model = final_model))
  # Handle both documented versions of the importance feature-name column.
  feature_col <- intersect(c("Feature", "Features"), names(imp))
  stopifnot(length(feature_col) == 1L, nrow(imp) > 0L)
  imp_names <- as.character(imp[[feature_col]])
  stopifnot(all(imp_names %in% feature_map$internal_feature))
  importance <- feature_map
  for (metric in c("Gain", "Cover", "Frequency")) {
    stopifnot(metric %in% names(imp))
    importance[[metric]] <- imp[[metric]][match(importance$internal_feature, imp_names)]
    importance[[metric]][is.na(importance[[metric]])] <- 0
  }
  importance <- importance[order(-importance$Gain), ]
  grouped <- aggregate(cbind(Gain, Cover, Frequency) ~ predictor, data = importance, FUN = sum)
  grouped <- grouped[order(-grouped$Gain), ]
  write_table(importance, "11_encoded_feature_importance.csv")
  write_table(grouped, "12_grouped_feature_importance.csv")
  importance_plot <- ggplot2::ggplot(grouped,
    ggplot2::aes(x = reorder(predictor, Gain), y = Gain)) +
    ggplot2::geom_col(fill = "#2878B5") + ggplot2::coord_flip() +
    ggplot2::labs(title = "XGBoost: Predictor importance",
      subtitle = "Final model | Gain summed over encoded columns",
      x = NULL, y = "Relative gain") + theme_report
  ggplot2::ggsave(file.path(output_dir, "13_grouped_feature_importance.png"),
    importance_plot, width = 7, height = 5, dpi = 300, bg = "white")

  # Native model serialization is preferred over saving DMatrix or pointer objects.
  model_file <- file.path(output_dir, "rapidrail_xgboost_model.ubj")
  xgboost::xgb.save(final_model, model_file)
  reloaded <- xgboost::xgb.load(model_file)
  reload_raw <- as.numeric(predict(reloaded, dfinal))
  stopifnot(isTRUE(all.equal(train_raw, reload_raw, tolerance = 1e-7)))
  artifact <- list(model_filename = basename(model_file),
    model_md5 = unname(tools::md5sum(model_file)),
    prepared_data_md5 = data_md5, original_data_md5 = p$input_md5,
    model_formula = p$model_formula, predictors = p$predictors,
    matrix_columns = p$matrix_columns, xgb_columns = p$xgb_columns,
    safe_names = safe_names, feature_map = feature_map,
    contrasts = p$contrasts, selected_hyperparameters = selected,
    params = make_params(selected), seed = seed, nthread = nthread,
    validation_metrics = metrics, training_rows = nrow(full),
    prediction_rule = "pmax(raw, 0)", test_evaluated = FALSE,
    xgboost_version = as.character(utils::packageVersion("xgboost")))
  saveRDS(artifact, file.path(output_dir, "rapidrail_xgboost_metadata.rds"))
  writeLines(c("STEP 6 COMPLETED: XGBOOST REGRESSION",
    paste("Prepared RDS:", input_path), paste("Prepared RDS MD5:", data_md5),
    paste("Original dataset MD5:", p$input_md5),
    paste("XGBoost version:", artifact$xgboost_version),
    paste("Selected max_depth:", selected$max_depth),
    paste("Selected nrounds:", selected$nrounds), paste("Learning rate:", selected$eta),
    "Initial fit: 2023-2024; validation: 2025; refit: 2023-2025.",
    "Six predetermined grid settings ranked by clipped validation RMSE; eta fixed at 0.1.",
    "Same six predictors, observations, encoding information and clipping rule as MLR.",
    "XGBoost uses 165 dense treatment-coded columns; no intercept input column.",
    "Validation scores select XGBoost settings and are not independent final test scores.",
    "Final training scores are in-sample, not a measure of generalisation.",
    "2026 test predictions deferred until joint evaluation; no tuning on test outcomes.",
    "2026 was inspected earlier: describe the final comparison as retrospective follow-up.",
    "Tree-based year effects cannot naturally extrapolate beyond the training range.",
    "Known stations only; lag/disruption features excluded; holiday availability not audited.",
    "Gain is split-based predictive importance, not a coefficient or causal effect.",
    "Native model saved and reload prediction consistency verified."),
    file.path(output_dir, "step06_summary.txt"))
  capture.output(sessionInfo(), file = file.path(output_dir, "session_info.txt"))
  print(tuning, row.names = FALSE)
  print(metrics, row.names = FALSE)
  cat("\nSTEP 6 COMPLETED SUCCESSFULLY\nOutputs: ", output_dir, "\n", sep = "")
  invisible(list(output_dir = output_dir, validation_metrics = metrics,
    selected_hyperparameters = selected, tuning = tuning))
})
