suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(rpart); library(rpart.plot)
  library(partykit); library(randomForest); library(ranger); library(xgboost)
  library(MASS); library(nnet); library(pROC)
})

source("R/_helpers.R")
set.seed(443)

dir.create("output", showWarnings = FALSE)

nh_cls <- readRDS("data/nhanes_cls.rds")

nh_imp <- impute_with_indicators(nh_cls)

rp <- rpart(Diabetes ~ ., data = nh_cls, method = "class",
            control = rpart.control(cp = 0.001))

rp_p <- prune(rp, cp = one_se_cp(rp))

png("output/rpart_tree.png", width = 1200, height = 800, res = 130)
rpart.plot(rp_p, type = 2, extra = 104, fallen.leaves = TRUE,
           main = "RPART classification tree (pruned by CV)")
dev.off()

ct <- partykit::ctree(Diabetes ~ ., data = nh_cls,
                      control = ctree_control(maxdepth = 3))
png("output/ctree.png", width = 1800, height = 1000, res = 120)
plot(ct, gp = grid::gpar(fontsize = 8),
     main = "CTREE classification tree (max depth 3)")
dev.off()

rf <- randomForest::randomForest(Diabetes ~ ., data = nh_imp,
                                 ntree = 500, importance = TRUE)

imp_rf <- randomForest::importance(rf, type = 1)
imp_rf_df <- data.frame(
  variable = rownames(imp_rf),
  score    = imp_rf[, "MeanDecreaseAccuracy"]
) |>
  arrange(desc(score)) |>
  head(20)

p_rf_imp <- ggplot(imp_rf_df,
                   aes(reorder(variable, score), score)) +
  geom_col(fill = "#3b6ea8") +
  coord_flip() +
  labs(x = NULL, y = "Mean decrease in accuracy",
       title = "randomForest importance (top 20)") +
  theme_minimal()
ggsave("output/rf_importance.png", p_rf_imp, width = 7, height = 6, dpi = 150)

rg <- ranger::ranger(Diabetes ~ ., data = nh_imp, num.trees = 500,
                     probability = TRUE, importance = "permutation")

ytr  <- as.integer(nh_imp$Diabetes == "Yes")
Xtr  <- model.matrix(Diabetes ~ . - 1, data = nh_imp)
dtr  <- xgb.DMatrix(data = Xtr, label = ytr)
xgb_m <- xgb.train(
  params = list(objective = "binary:logistic", eval_metric = "logloss",
                max_depth = 5, eta = 0.1),
  data = dtr, nrounds = 300, verbose = 0
)
xgb_imp <- xgb.importance(model = xgb_m)
write.csv(xgb_imp, "output/xgb_importance.csv", row.names = FALSE)

glm_m <- suppressWarnings(
  glm(Diabetes ~ ., data = nh_imp, family = binomial)
)

lda_df <- as.data.frame(Xtr)
lda_df$Diabetes <- nh_imp$Diabetes

keep <- sapply(lda_df, function(x) is.factor(x) || sd(x) > 0)
lda_df <- lda_df[, keep, drop = FALSE]
lda_m  <- MASS::lda(Diabetes ~ ., data = lda_df)

nn_df <- nh_imp
num_cols <- names(nn_df)[sapply(nn_df, is.numeric)]
mu <- sapply(nn_df[num_cols], mean); sg <- sapply(nn_df[num_cols], sd)
sg[sg == 0] <- 1
for (col in num_cols) nn_df[[col]] <- (nn_df[[col]] - mu[col]) / sg[col]
nn_m <- nnet::nnet(Diabetes ~ ., data = nn_df, size = 8, decay = 1e-3,
                   maxit = 200, trace = FALSE, MaxNWts = 5000)

prob_list <- list(
  GLM    = predict(glm_m, type = "response"),
  LDA    = predict(lda_m)$posterior[, "Yes"],
  RPART  = predict(rp_p, type = "prob")[, "Yes"],
  CTREE  = predict(ct,  type = "prob")[, "Yes"],
  RF     = predict(rf,  type = "prob")[, "Yes"],
  RANGER = rg$predictions[, "Yes"],
  XGB    = predict(xgb_m, dtr),
  NN     = as.numeric(predict(nn_m, type = "raw"))
)

png("output/roc_insample.png", width = 900, height = 800, res = 130)
plot.new()
plot.window(xlim = c(1, 0), ylim = c(0, 1))
axis(1); axis(2); box()
title(main = "In-sample ROC curves (illustrative only)",
      xlab = "Specificity", ylab = "Sensitivity")
cols <- rainbow(length(prob_list))
aucs <- numeric(length(prob_list))
for (i in seq_along(prob_list)) {
  r <- pROC::roc(nh_imp$Diabetes, prob_list[[i]],
                 levels = c("No", "Yes"), direction = "<", quiet = TRUE)
  lines(r$specificities, r$sensitivities, col = cols[i], lwd = 2)
  aucs[i] <- as.numeric(pROC::auc(r))
}
legend("bottomright",
       legend = sprintf("%-7s AUC = %.3f", names(prob_list), aucs),
       col = cols, lwd = 2, bty = "n", cex = 0.9)
dev.off()

saveRDS(
  list(rp = rp_p, ct = ct, rf = rf, rg = rg, xgb = xgb_m,
       glm = glm_m, lda = lda_m, nn = nn_m, mu = mu, sg = sg,
       imp_rf = imp_rf_df, imp_xgb = xgb_imp, aucs = setNames(aucs, names(prob_list))),
  "output/models.rds"
)

cat("All baseline models fit. See output/ for tree plots and importance figures.\n")
