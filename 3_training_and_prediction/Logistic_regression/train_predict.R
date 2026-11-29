options(stringsAsFactors = FALSE)
set.seed(1)
args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(key, default = NULL) {
  prefix <- paste0("--", key, "=")
  hits <- args[startsWith(args, prefix)]
  if (length(hits) > 1L) stop("Duplicate argument: ", key)
  if (length(hits)) substring(hits, nchar(prefix) + 1L) else default
}
unknown <- args[!startsWith(args, "--data-dir=") &
                  !startsWith(args, "--out-dir=") & args != "--no-dti-indicator"]
if (length(unknown)) stop("Unknown argument(s): ", paste(unknown, collapse = ", "))
use_dti_indicator <- !"--no-dti-indicator" %in% args
pred_years <- 2017:2022
model_name <- "Logistic_regression"

file_arg <- grep("^--file=", commandArgs(FALSE), value = TRUE)
script_dir <- if (length(file_arg)) dirname(normalizePath(sub("^--file=", "", file_arg[1]),
                                                          winslash = "/", mustWork = TRUE)) else getwd()
local_repo <- "C:/Users/24521/Downloads/Mortgage-Risk"
roots <- unique(c(getwd(), file.path(script_dir, "../.."), script_dir, local_repo))
relative_data <- file.path("1_data_set", "data", "processed")
candidates <- unique(c(unlist(lapply(roots, function(r) c(file.path(r, relative_data),
                                                          file.path(r, relative_data, "freddie_mac")))),
                       script_dir))
complete_dir <- function(p) all(file.exists(file.path(p, sprintf("data_window_%d.rds", pred_years))))
data_dir <- get_arg("data-dir")
if (is.null(data_dir)) {
  found <- candidates[vapply(candidates, complete_dir, logical(1))]
  if (!length(found)) stop("Cannot find all six input windows. Use --data-dir=PATH.")
  data_dir <- found[1L]
}
if (!complete_dir(data_dir)) stop("Missing required data_window_2017.rds ... data_window_2022.rds in ", data_dir)
data_dir <- normalizePath(data_dir, winslash = "/", mustWork = TRUE)
processed_dir <- if (basename(data_dir) == "freddie_mac") dirname(data_dir) else data_dir
repo_dir <- if (basename(processed_dir) == "processed" && basename(dirname(processed_dir)) == "data" &&
                basename(dirname(dirname(processed_dir))) == "1_data_set") {
  dirname(dirname(dirname(processed_dir)))
} else if (basename(script_dir) == model_name) dirname(dirname(script_dir)) else getwd()
out_dir <- get_arg("out-dir", file.path(repo_dir, "3_training_and_prediction", model_name, "data"))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out_dir <- normalizePath(out_dir, winslash = "/", mustWork = TRUE)
cat("Input :", data_dir, "\nOutput:", out_dir, "\nDTI_missing:", use_dti_indicator, "\n")

cat_cols <- c("occupancy", "nr_units", "loan_purpose", "first_time_homebuyer", "MSA", "number_of_borrowers")
num_cols <- c("X_centroid", "Y_centroid", "credit_score", "insurance_percent",
              "original_dept_to_income", "original_combined_loan_to_value", "original_upb",
              "current_loan_to_value", "ir_spread", "n_months", "gdp_growth",
              "ln_income_per_capita", "ln_expenditures_per_capita", "unemployment_rate",
              "hpi_growth", "gdp_construction_growth", "gross_operating_surplus_growth",
              "inflation_rate", "DJIA_growth")
feature_cols <- c(num_cols, cat_cols)
required_cols <- c(feature_cols, "date_versioning", "current_upb")
mode_train <- function(x) {
  vals <- sort(unique(x[!is.na(x)]))
  if (!length(vals)) stop("All training values are missing")
  vals[which.max(tabulate(match(x, vals), nbins = length(vals)))]
}
num_clean <- function(x, name) {
  if (is.factor(x)) x <- as.character(x)
  if (is.character(x)) {
    x <- trimws(x); x[x == ""] <- NA_character_
    z <- suppressWarnings(as.numeric(x))
    if (any(!is.na(x) & is.na(z))) stop("Non-numeric value in ", name)
    x <- z
  }
  if (!is.numeric(x) && !is.logical(x)) stop("Unexpected type in ", name)
  x <- as.numeric(x)
  x[!is.finite(x)] <- NA_real_
  x
}
cat_clean <- function(x) {
  x <- trimws(as.character(x)); x[x == ""] <- NA_character_; x
}

prepare <- function(train, test, yr) {
  if (!identical(names(train), names(test))) stop("Train/test column mismatch")
  if (use_dti_indicator) {
    train$DTI_missing <- as.integer(is.na(num_clean(train$original_dept_to_income, "DTI")))
    test$DTI_missing <- as.integer(is.na(num_clean(test$original_dept_to_income, "DTI")))
  }
  records <- vector("list", ncol(train)); names(records) <- names(train)
  dropped <- character()
  for (k in names(train)) {
    categorical <- k %in% cat_cols
    a <- if (categorical) cat_clean(train[[k]]) else num_clean(train[[k]], k)
    b <- if (categorical) cat_clean(test[[k]]) else num_clean(test[[k]], k)
    nmiss_a <- sum(is.na(a)); nmiss_b <- sum(is.na(b))
    if (nmiss_a == length(a)) stop("All final-train values missing for ", k, " in ", yr)
    fill <- if (categorical) mode_train(a) else stats::median(a, na.rm = TRUE)
    a[is.na(a)] <- fill; b[is.na(b)] <- fill
    unseen <- 0L; levels_a <- character()
    if (categorical) {
      levels_a <- sort(unique(a))
      new <- !b %in% levels_a
      unseen <- sum(new); b[new] <- fill
      a <- factor(a, levels = levels_a); b <- factor(b, levels = levels_a)
    }
    constant <- length(unique(a)) < 2L
    if (constant) dropped <- c(dropped, k)
    train[[k]] <- a; test[[k]] <- b
    records[[k]] <- data.frame(pred_year = yr, feature = k,
                               method = if (k == "DTI_missing") "derived_before_imputation" else if (categorical) "mode" else "median",
                               fill_value = as.character(fill), train_missing = nmiss_a, test_missing = nmiss_b,
                               unseen_test = unseen, dropped_constant = constant,
                               reference_level = if (length(levels_a)) levels_a[1L] else NA_character_,
                               train_levels = paste(levels_a, collapse = "|"))
  }
  if (length(dropped)) {
    train <- train[, !names(train) %in% dropped, drop = FALSE]
    test <- test[, !names(test) %in% dropped, drop = FALSE]
  }
  if (!ncol(train)) stop("No nonconstant predictors")
  list(train = train, test = test, audit = do.call(rbind, records))
}

run_year <- function(yr) {
  cat("\n========== Test year", yr, "==========\n")
  dat <- readRDS(file.path(data_dir, sprintf("data_window_%d.rds", yr)))
  if (!all(c("X", "Y", "ID") %in% names(dat))) stop("RDS needs X, Y, ID")
  if (!is.null(dat$AUX$cumulative) && !isTRUE(dat$AUX$cumulative)) stop("Expected cumulative RDS")
  if (!is.null(dat$AUX$snapshot_year) && dat$AUX$snapshot_year != yr) stop("Wrong AUX snapshot year")
  X <- as.data.frame(dat$X); y <- dat$Y; ids <- as.character(dat$ID)
  if (is.factor(y)) y <- as.character(y)
  if (anyNA(y) || !all(y %in% c(0, 1))) stop("Y must be binary 0/1 with no NA")
  y <- as.integer(y)
  if (nrow(X) != length(y) || nrow(X) != length(ids) || anyNA(ids) || any(!nzchar(ids))) stop("X/Y/ID mismatch")
  if (anyDuplicated(names(X))) stop("Duplicate feature names")
  missing <- setdiff(required_cols, names(X))
  if (length(missing)) stop("Missing columns: ", paste(missing, collapse = ", "))
  extra <- setdiff(names(X), c(required_cols, "DTI_missing"))
  if (length(extra)) stop("Unexpected columns (review shared feature schema): ", paste(extra, collapse = ", "))
  date <- if (inherits(X$date_versioning, "Date")) X$date_versioning else as.Date(as.character(X$date_versioning))
  years <- as.integer(format(date, "%Y"))
  if (anyNA(years) || !identical(sort(unique(years)), as.integer(2011:yr))) stop("Unexpected years in cumulative RDS")
  if (anyDuplicated(data.frame(ID = ids, year = years))) stop("Duplicate loan-year keys")
  itrain <- years < yr; itest <- years == yr
  ytrain <- y[itrain]; ytest <- y[itest]
  if (length(unique(ytrain)) != 2L || !length(ytest)) stop("Invalid train/test labels")
  if (length(unique(ytest)) != 2L) warning("Test has one class; AUC is undefined")
  cols <- names(X)[names(X) %in% feature_cols]
  train <- X[itrain, cols, drop = FALSE]; test <- X[itest, cols, drop = FALSE]
  meta <- list(loan_id = ids[itest], real_defaults = ytest,
               current_upb = X$current_upb[itest], coords_test = X[itest, c("X_centroid", "Y_centroid"), drop = FALSE])
  if (anyNA(meta$current_upb)) warning("Missing test UPB; portfolio loss evaluation needs review")
  rm(dat, X, y, ids, date, years, itrain, itest); invisible(gc())
  cat("Train:", length(ytrain), "defaults:", sum(ytrain), " | Test:", length(ytest), "defaults:", sum(ytest), "\n")
  pp <- prepare(train, test, yr)
  rm(train, test); invisible(gc())
  old <- options(contrasts = c("contr.treatment", "contr.poly")); on.exit(options(old), add = TRUE)
  mm_train <- model.matrix(~ ., data = pp$train, na.action = na.fail)
  mm_test <- model.matrix(~ ., data = pp$test, na.action = na.fail)
  if (nrow(mm_train) != length(ytrain) || nrow(mm_test) != length(ytest) ||
      !identical(colnames(mm_train), colnames(mm_test)) || any(!is.finite(mm_train)) || any(!is.finite(mm_test))) stop("Invalid design matrices")
  audit <- pp$audit; rm(pp); invisible(gc())
  warnings_seen <- character()
  elapsed <- system.time({
    fit <- withCallingHandlers(glm.fit(x = mm_train, y = ytrain,
                                       family = binomial(link = "logit"),
                                       control = glm.control(epsilon = 1e-8, maxit = 100L)),
                               warning = function(w) {
                                 warnings_seen <<- c(warnings_seen, conditionMessage(w))
                               })
  })[["elapsed"]]
  if (!isTRUE(fit$converged)) stop("Logistic fit did not converge for ", yr)
  beta <- setNames(as.numeric(fit$coefficients), colnames(mm_train))
  aliased <- is.na(beta)
  if (any(!is.finite(beta[!aliased]))) stop("Non-finite estimated coefficients")
  if (any(aliased)) warning("Rank deficient design; aliased coefficients set to zero for prediction: ", paste(names(beta)[aliased], collapse = ", "))
  eta <- as.numeric(mm_test[, !aliased, drop = FALSE] %*% beta[!aliased])
  p <- plogis(eta)
  if (length(p) != length(ytest) || anyNA(p) || any(!is.finite(p)) || any(p < 0 | p > 1)) stop("Invalid predicted probabilities")
  pred <- c(list(pred_response_mean = p, pred_latent_FE = eta), meta)
  params <- data.frame(year = yr - 1L, pred_year = yr, model = model_name,
                       time_training = as.numeric(elapsed), n_train = length(ytrain), n_test = length(ytest),
                       n_default_train = sum(ytrain), n_default_test = sum(ytest),
                       converged = fit$converged, iterations = fit$iter, rank = fit$rank,
                       n_design_cols = length(beta), dti_indicator = use_dti_indicator,
                       warnings = paste(unique(warnings_seen), collapse = " | "),
                       aliased = paste(names(beta)[aliased], collapse = " | "), check.names = FALSE)
  for (k in names(beta)) params[[paste0("beta_", k)]] <- unname(beta[k])
  cat("Done:", length(p), "probabilities; train seconds:", round(elapsed, 2), "\n")
  list(pred = pred, params = params, audit = audit)
}

predictions <- setNames(vector("list", length(pred_years)), paste0("pred_year_", pred_years))
parameter_rows <- vector("list", length(pred_years)); audits <- parameter_rows
for (i in seq_along(pred_years)) {
  yr <- pred_years[i]
  result <- run_year(yr)
  key <- paste0("pred_year_", yr)
  predictions[[key]] <- result$pred
  parameter_rows[[i]] <- result$params; audits[[i]] <- result$audit
  saveRDS(setNames(list(result$pred), key), file.path(out_dir, sprintf("prediction_%d.rds", yr)))
  saveRDS(result$params, file.path(out_dir, sprintf("parameters_%d.rds", yr - 1L)))
  rm(result); invisible(gc())
}
all_cols <- unique(unlist(lapply(parameter_rows, names), use.names = FALSE))
parameter_rows <- lapply(parameter_rows, function(d) {
  for (k in setdiff(all_cols, names(d))) d[[k]] <- NA_real_
  d[, all_cols, drop = FALSE]
})
parameters <- do.call(rbind, parameter_rows); rownames(parameters) <- NULL
imputation_audit <- do.call(rbind, audits); rownames(imputation_audit) <- NULL
saveRDS(predictions, file.path(out_dir, "prediction_Logistic_regression.rds"))
saveRDS(parameters, file.path(out_dir, "parameters_Logistic_regression.rds"))
write.csv(parameters, file.path(out_dir, "parameters_Logistic_regression.csv"), row.names = FALSE, na = "")
write.csv(imputation_audit, file.path(out_dir, "imputation_audit_Logistic_regression.csv"), row.names = FALSE, na = "")
writeLines(capture.output(sessionInfo()), file.path(out_dir, "sessionInfo_Logistic_regression.txt"))
cat("\nSUCCESS: all 6 years completed.\n", out_dir, "\n", sep = "")
