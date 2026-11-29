library(lightgbm)
library(data.table)
threads <- as.integer(Sys.getenv("LGB_THREADS", "4"))
stopifnot(!is.na(threads), threads >= 1L)
library(pROC)

data_dir <- "1_data_set/data/processed/freddie_mac"
out_dir <- "2_hyperparameter_tuning/LightGBM"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

param_grid <- expand.grid(
  learning_rate    = c(0.1, 0.05, 0.01),
  max_depth        = c(2, 3, 5, 10),
  min_data_in_leaf = c(10, 100, 1000),
  lambda_l2        = c(0, 1, 10),
  stringsAsFactors = FALSE
)

val_years <- 2016:2021
all_best_params <- list()
# Resume only outputs produced by this revised script.
resume <- Sys.getenv("LGB_RESUME", "0") == "1"
if (resume && file.exists(file.path(out_dir, "all_best_params_paper.rds"))) {
  all_best_params <- readRDS(file.path(out_dir, "all_best_params_paper.rds"))
  stopifnot(identical(attr(all_best_params, "encoding"), "train_median_mode_v2"))
}
attr(all_best_params, "encoding") <- "train_median_mode_v2"

for (y_val in val_years) {
  if (resume && !is.null(all_best_params[[as.character(y_val)]]) && file.exists(file.path(out_dir, sprintf("tuning_val_%d.csv", y_val))) && file.exists(file.path(out_dir, sprintf("imputation_stats_%d.rds", y_val)))) next
  file_path <- file.path(data_dir, sprintf("data_window_%d.rds", y_val))
  if (!file.exists(file_path)) stop(paste("Không tìm thấy file:", file_path))
  
  cat(sprintf("\n=== Tuning theo Paper: Inner Train (2011-%d) | Validation (%d) ===\n", y_val - 1, y_val))
  dat <- readRDS(file_path)
  
  X_all <- as.data.frame(dat$X)
  Y_all <- dat$Y
  years <- as.integer(format(X_all$date_versioning, "%Y"))
  
  train_idx <- which(years >= 2011 & years <= (y_val - 1))
  val_idx <- which(years == y_val)
  stopifnot(length(train_idx) > 0L, length(val_idx) > 0L)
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
  imputation_stats$holdout_year <- y_val
  saveRDS(imputation_stats, file.path(out_dir, sprintf("imputation_stats_%d.rds", y_val)))
  cat("Median/mode fitted on train only; no missing predictor remains.\n")
  cat(sprintf("Numeric matrix: %d x %d; categorical: %d\n", nrow(X_mat), ncol(X_mat), length(cat_cols)))

  dtrain <- lgb.Dataset(params = list(feature_pre_filter = FALSE, num_threads = threads), data = X_mat[train_idx, ], label = Y_all[train_idx], categorical_feature = cat_cols)
  dval   <- lgb.Dataset.create.valid(dataset = dtrain, data = X_mat[val_idx, ], label = Y_all[val_idx])
  X_val_mat <- X_mat[val_idx, ]
  Y_val_vec <- Y_all[val_idx]
  
  best_auc <- -Inf
  best_row <- NULL
  year_results <- list()
  
  for (i in seq_len(nrow(param_grid))) {
    cat(sprintf("Val %d | %d/%d\n", y_val, i, nrow(param_grid))); flush.console()
    set.seed(42)
    params <- list(
      objective          = "binary",
      metric             = "auc",
      boosting           = "gbdt",
      learning_rate      = param_grid$learning_rate[i],
      max_depth          = param_grid$max_depth[i],
      num_leaves         = 1024,
      min_data_in_leaf   = param_grid$min_data_in_leaf[i],
      lambda_l2          = param_grid$lambda_l2[i],
      feature_pre_filter = FALSE,
      num_threads        = threads,
      verbose            = -1
    )

    model <- lgb.train(
      params = params, data = dtrain, nrounds = 1000,
      valids = list(valid = dval), early_stopping_rounds = 50, verbose = -1
    )
    
    val_auc   <- model$best_score
    best_iter <- model$best_iter
    stopifnot(length(val_auc) == 1L, is.finite(val_auc), length(best_iter) == 1L, best_iter > 0L)
    year_results[[i]] <- cbind(val_year = y_val, param_grid[i, ], best_iter = best_iter, val_auc = val_auc)
    
    if (val_auc > best_auc) {
      best_auc <- val_auc
      best_row <- c(params, list(nrounds = best_iter, val_year = y_val, val_auc = val_auc))
    }
    rm(model); gc()
  }
  
  res_dt <- rbindlist(year_results)[order(-val_auc)] 
  fwrite(res_dt, file.path(out_dir, sprintf("tuning_val_%d.csv", y_val)))
  all_best_params[[as.character(y_val)]] <- best_row
  saveRDS(all_best_params, file.path(out_dir, "all_best_params_paper.rds"))
  
  cat(sprintf("-> Xong Val %d | Max Val AUC: %.6f | Iter: %d\n", y_val, best_auc, best_row$nrounds))
  rm(dat, X_all, X_mat, X_val_mat, dtrain, dval); gc()
}

saveRDS(all_best_params, file.path(out_dir, "all_best_params_paper.rds"))
cat("\nHoàn tất Tuning!\n")

writeLines(capture.output(sessionInfo()), file.path(out_dir, "sessionInfo.txt"))
