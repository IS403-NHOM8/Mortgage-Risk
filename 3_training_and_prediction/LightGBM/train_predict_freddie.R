library(lightgbm)
library(data.table)
threads <- as.integer(Sys.getenv("LGB_THREADS", "4"))
stopifnot(!is.na(threads), threads >= 1L)

data_dir <- "1_data_set/data/processed/freddie_mac"
best_params_list <- readRDS("2_hyperparameter_tuning/LightGBM/all_best_params_paper.rds")
pred_dir <- "3_training_and_prediction/LightGBM/data"
dir.create(pred_dir, recursive = TRUE, showWarnings = FALSE)

test_years <- 2017:2022
stopifnot(all(as.character(2016:2021) %in% names(best_params_list)))
stopifnot(identical(attr(best_params_list, "encoding"), "train_median_mode_v2"))
costs <- list()
all_predictions <- list()

for (y_test in test_years) {
  file_path <- file.path(data_dir, sprintf("data_window_%d.rds", y_test))
  val_key   <- as.character(y_test - 1)
  
  cat(sprintf("=== Final Train (2011-%d) -> Dự báo Test (%d) | Tham số Val %s ===\n", y_test - 1, y_test, val_key))
  dat <- readRDS(file_path)
  
  X_all  <- as.data.frame(dat$X)
  Y_all  <- dat$Y
  ID_all <- dat$ID
  dates  <- X_all$date_versioning
  years  <- as.integer(format(dates, "%Y"))
  
  train_idx <- which(years >= 2011 & years <= (y_test - 1))
  test_idx <- which(years == y_test)
  stopifnot(length(train_idx) > 0L, length(test_idx) > 0L)
  X_all$date_versioning <- NULL
  cat_cols <- names(X_all)[vapply(X_all, function(x) is.factor(x) || is.character(x), logical(1))]
  expected_cat <- c("occupancy", "nr_units", "loan_purpose", "first_time_homebuyer", "MSA", "number_of_borrowers")
  stopifnot(setequal(cat_cols, expected_cat))
  imputation_stats <- list(numeric_median = list(), categorical_mode = list(), categorical_levels = list())
  for (col in names(X_all)) {
    if (col %in% cat_cols) {
      x <- trimws(as.character(X_all[[col]]))
      x[!is.na(x) & !nzchar(x)] <- NA_character_
      observed <- x[train_idx]
      observed <- observed[!is.na(observed)]
      if (!length(observed)) stop("All training values missing: ", col)
      lev <- sort(unique(observed))
      fill <- lev[which.max(tabulate(match(observed, lev), nbins = length(lev)))]
      imputation_stats$categorical_mode[[col]] <- fill
      imputation_stats$categorical_levels[[col]] <- lev
      x[is.na(x) | !(x %in% lev)] <- fill
      X_all[[col]] <- match(x, lev) - 1L
    } else {
      x <- X_all[[col]]
      if (!is.numeric(x)) stop("Unexpected non-numeric predictor: ", col)
      x[!is.finite(x)] <- NA_real_
      fill <- stats::median(x[train_idx], na.rm = TRUE)
      if (!is.finite(fill)) stop("Cannot compute training median: ", col)
      imputation_stats$numeric_median[[col]] <- fill
      x[is.na(x)] <- fill
      X_all[[col]] <- x
    }
  }
  X_mat <- as.matrix(X_all)
  stopifnot(is.numeric(X_mat), all(is.finite(X_mat)), length(Y_all) == nrow(X_mat), !anyNA(Y_all))
  imputation_stats$train_years <- sort(unique(years[train_idx]))
  imputation_stats$holdout_year <- y_test
  saveRDS(imputation_stats, file.path(pred_dir, sprintf("imputation_stats_%d.rds", y_test)))
  cat("Median/mode fitted on train only; no missing predictor remains.\n")
  cat(sprintf("Numeric matrix: %d x %d; categorical: %d\n", nrow(X_mat), ncol(X_mat), length(cat_cols)))

  dtrain <- lgb.Dataset(data = X_mat[train_idx, ], label = Y_all[train_idx], categorical_feature = cat_cols)
  
  params <- best_params_list[[val_key]]
  nrounds_opt <- params$nrounds
  params$nrounds <- NULL
  params$val_year <- NULL
  params$val_auc <- NULL
  
  params$num_threads <- threads
  set.seed(42)
  train_seconds <- system.time({
    model <- lgb.train(params = params, data = dtrain, nrounds = nrounds_opt, verbose = -1)
  })[["elapsed"]]
  predict_seconds <- system.time({
    preds <- predict(model, X_mat[test_idx, , drop = FALSE])
  })[["elapsed"]]
  stopifnot(length(preds) == length(test_idx), all(is.finite(preds)), all(preds >= 0 & preds <= 1))
  costs[[as.character(y_test)]] <- data.table(model = "LightGBM", pred_year = y_test, train_seconds = train_seconds, predict_seconds = predict_seconds, n_train = length(train_idx), n_train_observed = length(train_idx), n_features = ncol(X_mat), n_test = length(test_idx), hardware = "Intel Core i5-13420H", ram_gb = 16, threads = threads, time_definition = "elapsed lgb.train including lazy dataset construction", source = "revised final training")
  fwrite(rbindlist(costs), file.path(pred_dir, "computational_cost.csv"))
  cat(sprintf("Test %d | fit %.2f s | predict %.2f s\n", y_test, train_seconds, predict_seconds))
  
  year_pred_dt <- data.table(
    ID              = ID_all[test_idx],
    date_versioning = dates[test_idx],
    test_year       = y_test,
    Y_true          = Y_all[test_idx],
    pred_prob       = preds
  )
  
  saveRDS(year_pred_dt, file.path(pred_dir, sprintf("pred_%d.rds", y_test)))
  all_predictions[[as.character(y_test)]] <- year_pred_dt
  rm(dat, X_all, X_mat, dtrain, model); gc()
}

combined_preds <- rbindlist(all_predictions)
saveRDS(combined_preds, file.path(pred_dir, "combined_predictions_paper.rds"))
cat(sprintf("\nHoàn tất! Đã dự báo %d khoản vay giai đoạn 2017-2022.\n", nrow(combined_preds)))

writeLines(capture.output(sessionInfo()), file.path(pred_dir, "sessionInfo.txt"))
