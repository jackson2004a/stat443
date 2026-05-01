suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(tidyr); library(pROC)
})

source("R/_helpers.R")
set.seed(443)

dir.create("output", showWarnings = FALSE)
nh <- readRDS("data/nhanes_cls.rds")
target  <- "Diabetes"
positive <- "Yes"

NSIM <- 50
N    <- nrow(nh)

pb <- txtProgressBar(min = 0, max = NSIM, style = 3)

methods <- c("GLM", "LDA", "RPART", "CTREE", "RF", "RANGER", "XGB", "NN")
imp_methods <- c("median", "indicators", "miss_level")

results <- list()
imp_results <- list()

for (s in seq_len(NSIM)) {

  in_train <- sample.int(N, size = floor(N / 2))
  tr_raw <- nh[ in_train, ]
  te_raw <- nh[-in_train, ]

  main_imp <- fit_imputer(tr_raw, target = target, method = "indicators")
  tr <- apply_imputer(tr_raw, main_imp)
  te <- apply_imputer(te_raw, main_imp)
  truth <- te_raw[[target]]

  preds <- list(
    GLM    = tryCatch(fit_predict_glm(tr, te, target, positive), error = function(e) NA),
    LDA    = tryCatch(fit_predict_lda(tr, te, target, positive), error = function(e) NA),
    RPART  = tryCatch(fit_predict_rpart(tr_raw, te_raw, target, positive), error = function(e) NA),
    CTREE  = tryCatch(fit_predict_ctree(tr_raw, te_raw, target, positive), error = function(e) NA),
    RF     = tryCatch(fit_predict_rf (tr, te, target, positive), error = function(e) NA),
    RANGER = tryCatch(fit_predict_ranger(tr, te, target, positive), error = function(e) NA),
    XGB    = tryCatch(fit_predict_xgb(tr, te, target, positive), error = function(e) NA),
    NN     = tryCatch(fit_predict_nn (tr, te, target, positive), error = function(e) NA)
  )

  for (m in methods) {
    p <- preds[[m]]
    results[[length(results) + 1]] <- data.frame(
      sim = s, method = m,
      err  = if (length(p) > 1) err_rate(p, truth) else NA,
      bal  = if (length(p) > 1) bal_err (p, truth) else NA,
      auc  = if (length(p) > 1) auc_safe(p, truth, positive) else NA
    )
  }

  for (im in imp_methods) {
    spec <- fit_imputer(tr_raw, target = target, method = im)
    tr_im <- apply_imputer(tr_raw, spec)
    te_im <- apply_imputer(te_raw, spec)

    p_glm <- tryCatch(
      fit_predict_glm(tr_im, te_im, target, positive),
      error = function(e) NA
    )
    imp_results[[length(imp_results) + 1]] <- data.frame(
      sim = s, imputation = im,
      err  = if (length(p_glm) > 1) err_rate(p_glm, truth) else NA,
      bal  = if (length(p_glm) > 1) bal_err (p_glm, truth) else NA,
      auc  = if (length(p_glm) > 1) auc_safe(p_glm, truth, positive) else NA
    )
  }

  setTxtProgressBar(pb, s)
}
close(pb)

results     <- bind_rows(results)
imp_results <- bind_rows(imp_results)

write.csv(results,     "output/split_sample_results.csv",     row.names = FALSE)
write.csv(imp_results, "output/imputation_comparison.csv",    row.names = FALSE)

summ <- results |>
  group_by(method) |>
  summarise(
    err_mean  = mean(err,  na.rm = TRUE),
    err_se    = sd  (err,  na.rm = TRUE) / sqrt(sum(!is.na(err))),
    bal_mean  = mean(bal,  na.rm = TRUE),
    bal_se    = sd  (bal,  na.rm = TRUE) / sqrt(sum(!is.na(bal))),
    auc_mean  = mean(auc,  na.rm = TRUE),
    auc_se    = sd  (auc,  na.rm = TRUE) / sqrt(sum(!is.na(auc)))
  ) |>
  arrange(err_mean)

imp_summ <- imp_results |>
  group_by(imputation) |>
  summarise(
    err_mean  = mean(err,  na.rm = TRUE),
    err_se    = sd  (err,  na.rm = TRUE) / sqrt(sum(!is.na(err))),
    bal_mean  = mean(bal,  na.rm = TRUE),
    bal_se    = sd  (bal,  na.rm = TRUE) / sqrt(sum(!is.na(bal))),
    auc_mean  = mean(auc,  na.rm = TRUE),
    auc_se    = sd  (auc,  na.rm = TRUE) / sqrt(sum(!is.na(auc)))
  )

write.csv(summ,     "output/split_sample_summary.csv",     row.names = FALSE)
write.csv(imp_summ, "output/imputation_summary.csv",       row.names = FALSE)

cat("\n=== Split-sample summary (sorted by error rate) ===\n")
print(as.data.frame(summ), digits = 3)
cat("\n=== Imputation comparison (GLM) ===\n")
print(as.data.frame(imp_summ), digits = 3)
cat("\nResults written to output/split_sample_*.csv and imputation_*.csv\n")
