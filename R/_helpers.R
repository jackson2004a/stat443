# _helpers.R ----------------------------------------------------------------
# Shared utilities for fitting/evaluating models. Sourced by 04_ and 05_.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr); library(rpart); library(partykit); library(randomForest)
  library(ranger); library(xgboost); library(MASS); library(nnet)
  library(VIM)
})

# ---- Imputation methods ---------------------------------------------------
# Method 1: median for numeric, mode for factor (na.roughfix from randomForest)
impute_median_mode <- function(df) {
  randomForest::na.roughfix(as.data.frame(df))
}

# Method 2: median/mode imputation, plus a binary "_was_missing" flag for
# every numeric column that contained NAs.
impute_with_indicators <- function(df) {
  df <- as.data.frame(df)
  num_cols <- names(df)[sapply(df, is.numeric)]
  for (col in num_cols) {
    if (anyNA(df[[col]])) {
      ind <- as.integer(is.na(df[[col]]))
      df[[paste0(col, "_NA")]] <- ind
    }
  }
  randomForest::na.roughfix(df)
}

# Method 3: introduce an explicit "Missing" level for factor variables, then
# median-impute numeric.
impute_missing_level <- function(df) {
  df <- as.data.frame(df)
  for (j in seq_along(df)) {
    x <- df[[j]]
    if (is.factor(x)) {
      lv <- levels(x)
      if (!"Missing" %in% lv) lv <- c(lv, "Missing")
      x <- factor(x, levels = lv)
      x[is.na(x)] <- "Missing"
      df[[j]] <- x
    } else if (is.character(x)) {
      x[is.na(x)] <- "Missing"
      df[[j]] <- factor(x)
    }
  }
  randomForest::na.roughfix(df)
}

# Train/test-safe imputation. The simple helpers above are convenient for
# fitting on a single full data set, but split-sample evaluation must learn
# medians, modes, and factor levels on the training half only.
modal_value <- function(x) {
  x <- x[!is.na(x)]
  if (!length(x)) return(NA_character_)
  names(sort(table(x), decreasing = TRUE))[1]
}

fit_imputer <- function(train, target = "Diabetes",
                        method = c("median", "indicators", "miss_level")) {
  method <- match.arg(method)
  pred_cols <- setdiff(names(train), target)
  num_cols <- pred_cols[sapply(train[pred_cols], is.numeric)]
  cat_cols <- setdiff(pred_cols, num_cols)

  med <- vapply(train[num_cols], median, numeric(1), na.rm = TRUE)
  med[is.na(med)] <- 0

  cat_modes <- vapply(train[cat_cols], modal_value, character(1))
  cat_modes[is.na(cat_modes)] <- "Missing"

  cat_levels <- lapply(train[cat_cols], function(x) {
    lv <- if (is.factor(x)) levels(x) else sort(unique(as.character(x)))
    lv <- lv[!is.na(lv)]
    if (method == "miss_level" && anyNA(x) && !"Missing" %in% lv) {
      lv <- c(lv, "Missing")
    }
    if (!length(lv)) lv <- "Missing"
    lv
  })

  list(
    method = method,
    target = target,
    target_levels = if (is.factor(train[[target]])) levels(train[[target]]) else NULL,
    pred_cols = pred_cols,
    num_cols = num_cols,
    cat_cols = cat_cols,
    med = med,
    cat_modes = cat_modes,
    cat_levels = cat_levels,
    indicator_cols = num_cols[vapply(train[num_cols], anyNA, logical(1))]
  )
}

apply_imputer <- function(df, spec) {
  out <- as.data.frame(df[, c(spec$pred_cols, spec$target), drop = FALSE])

  for (col in spec$num_cols) {
    x <- out[[col]]
    if (spec$method == "indicators" && col %in% spec$indicator_cols) {
      out[[paste0(col, "_NA")]] <- as.integer(is.na(x))
    }
    x[is.na(x)] <- spec$med[[col]]
    out[[col]] <- x
  }

  for (col in spec$cat_cols) {
    x <- as.character(out[[col]])
    lv <- spec$cat_levels[[col]]
    bad <- is.na(x) | !(x %in% lv)
    if (spec$method == "miss_level" && "Missing" %in% lv) {
      x[bad] <- "Missing"
    } else {
      x[bad] <- spec$cat_modes[[col]]
    }
    out[[col]] <- factor(x, levels = lv)
  }

  if (!is.null(spec$target_levels)) {
    out[[spec$target]] <- factor(out[[spec$target]], levels = spec$target_levels)
  }

  out
}

one_se_cp <- function(tree) {
  cp_tab <- tree$cptable
  i_min <- which.min(cp_tab[, "xerror"])
  cutoff <- cp_tab[i_min, "xerror"] + cp_tab[i_min, "xstd"]
  eligible <- which(cp_tab[, "xerror"] <= cutoff)
  cp_tab[eligible[1], "CP"]
}

# ---- Modeling wrappers ----------------------------------------------------
# Each wrapper takes a training set and a test set (both data frames including
# the target column under name `target`) and returns a numeric vector of
# predicted P(target == positive_class) on the test set.
# ---------------------------------------------------------------------------

fit_predict_glm <- function(train, test, target = "Diabetes",
                            positive = "Yes") {
  fmla <- as.formula(paste(target, "~ ."))
  m <- suppressWarnings(glm(fmla, data = train, family = binomial))
  predict(m, newdata = test, type = "response")
}

fit_predict_lda <- function(train, test, target = "Diabetes",
                            positive = "Yes") {
  fmla <- as.formula(paste(target, "~ ."))
  m <- MASS::lda(fmla, data = train)
  predict(m, newdata = test)$posterior[, positive]
}

fit_predict_rpart <- function(train, test, target = "Diabetes",
                              positive = "Yes") {
  fmla <- as.formula(paste(target, "~ ."))
  m <- rpart(fmla, data = train, method = "class",
             control = rpart.control(cp = 0.001, xval = 10))
  m <- prune(m, cp = one_se_cp(m))
  predict(m, newdata = test, type = "prob")[, positive]
}

fit_predict_ctree <- function(train, test, target = "Diabetes",
                              positive = "Yes") {
  fmla <- as.formula(paste(target, "~ ."))
  m <- partykit::ctree(fmla, data = train)
  pp <- predict(m, newdata = test, type = "prob")
  pp[, positive]
}

fit_predict_rf <- function(train, test, target = "Diabetes",
                           positive = "Yes") {
  # randomForest cannot handle NA in predictors and does not handle
  # categorical variables with > 53 levels -- we have already imputed.
  fmla <- as.formula(paste(target, "~ ."))
  m <- randomForest::randomForest(fmla, data = train, ntree = 500)
  predict(m, newdata = test, type = "prob")[, positive]
}

fit_predict_ranger <- function(train, test, target = "Diabetes",
                               positive = "Yes") {
  fmla <- as.formula(paste(target, "~ ."))
  m <- ranger::ranger(fmla, data = train, num.trees = 500,
                      probability = TRUE)
  predict(m, data = test)$predictions[, positive]
}

# xgboost needs a numeric matrix. We one-hot-encode factors using model.matrix.
.make_xgb_matrix <- function(train, test, target) {
  fmla <- as.formula(paste(target, "~ . - 1"))
  Xtr <- model.matrix(fmla, data = train)
  Xte <- model.matrix(fmla, data = test)
  # Align columns: keep only those present in both
  common <- intersect(colnames(Xtr), colnames(Xte))
  list(Xtr = Xtr[, common, drop = FALSE],
       Xte = Xte[, common, drop = FALSE])
}

fit_predict_xgb <- function(train, test, target = "Diabetes",
                            positive = "Yes") {
  mats <- .make_xgb_matrix(train, test, target)
  ytr <- as.integer(train[[target]] == positive)
  dtr <- xgboost::xgb.DMatrix(data = mats$Xtr, label = ytr)
  dte <- xgboost::xgb.DMatrix(data = mats$Xte)
  m <- xgboost::xgb.train(
    params = list(objective = "binary:logistic", eval_metric = "logloss",
                  max_depth = 5, eta = 0.1),
    data = dtr, nrounds = 200, verbose = 0
  )
  predict(m, dte)
}

fit_predict_nn <- function(train, test, target = "Diabetes",
                           positive = "Yes") {
  # Single-hidden-layer neural net via nnet. Standardize first.
  num_cols <- names(train)[sapply(train, is.numeric)]
  mu <- sapply(train[num_cols], mean, na.rm = TRUE)
  sg <- sapply(train[num_cols], sd,   na.rm = TRUE)
  sg[sg == 0] <- 1
  for (col in num_cols) {
    train[[col]] <- (train[[col]] - mu[col]) / sg[col]
    test [[col]] <- (test [[col]] - mu[col]) / sg[col]
  }
  fmla <- as.formula(paste(target, "~ ."))
  m <- nnet::nnet(fmla, data = train, size = 8, decay = 1e-3,
                  maxit = 200, trace = FALSE, MaxNWts = 5000)
  as.numeric(predict(m, newdata = test, type = "raw"))
}

# ---- Evaluation -----------------------------------------------------------
classify_at <- function(prob, thresh = 0.5,
                        levels = c("No", "Yes")) {
  factor(ifelse(prob > thresh, levels[2], levels[1]), levels = levels)
}

err_rate <- function(prob, truth, thresh = 0.5,
                     levels = c("No", "Yes")) {
  yhat <- classify_at(prob, thresh, levels)
  mean(yhat != truth)
}

# Balanced error: average of class-conditional misclassification rates.
# More informative than overall error when classes are imbalanced.
bal_err <- function(prob, truth, thresh = 0.5,
                    levels = c("No", "Yes")) {
  yhat <- classify_at(prob, thresh, levels)
  mean(c(
    mean(yhat[truth == levels[1]] != levels[1]),
    mean(yhat[truth == levels[2]] != levels[2])
  ))
}

auc_safe <- function(prob, truth, positive = "Yes") {
  if (length(unique(truth)) < 2) return(NA_real_)
  as.numeric(pROC::auc(pROC::roc(
    response = truth, predictor = prob, levels = c("No", positive),
    direction = "<", quiet = TRUE
  )))
}
