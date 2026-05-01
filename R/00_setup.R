# 00_setup.R ----------------------------------------------------------------
# One-time install of required R packages. Skip if already installed.
# Sourcing this file also creates the project's standard subdirectories.
# ---------------------------------------------------------------------------

needed <- c(
  # Data
  "NHANES",        # CRAN educational subset of CDC/NCHS NHANES 2009-2012
  "tidyverse",     # data wrangling
  "data.table",    # fast IO
  # Missing-value handling
  "VIM",           # missing-value visualization + hot-deck imputation
  "mice",          # multiple imputation by chained equations
  "Amelia",        # multivariate-normal multiple imputation
  "naniar",        # missing-value EDA helpers
  # Trees / forests / boosting
  "rpart",         # CART
  "rpart.plot",    # CART tree plots
  "partykit",      # ctree, cforest
  "randomForest",  # classic random forest
  "ranger",        # fast random forest
  "xgboost",       # extreme gradient boosting
  # Classical baselines
  "MASS",          # LDA, QDA
  "nnet",          # multinomial logistic / single-hidden-layer NN
  "glmnet",        # regularized logistic
  # Evaluation / visualization
  "pROC",          # ROC, AUC
  "yardstick",     # tidy evaluation metrics
  "ggplot2",
  "patchwork",     # plot composition
  "knitr",         # report
  "kableExtra",    # nice tables
  "rmarkdown"
)

to_install <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(to_install)) {
  message("Installing: ", paste(to_install, collapse = ", "))
  install.packages(to_install, repos = "https://cloud.r-project.org")
}

invisible(lapply(needed, library, character.only = TRUE))

# Create project directories if missing
for (d in c("data", "output", "guide", "report")) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

cat("All packages loaded. Project directories ready.\n")
