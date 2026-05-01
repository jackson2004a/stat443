needed <- c(

  "NHANES",
  "tidyverse",
  "data.table",

  "VIM",
  "mice",
  "Amelia",
  "naniar",

  "rpart",
  "rpart.plot",
  "partykit",
  "randomForest",
  "ranger",
  "xgboost",

  "MASS",
  "nnet",
  "glmnet",

  "pROC",
  "yardstick",
  "ggplot2",
  "patchwork",
  "knitr",
  "kableExtra",
  "rmarkdown"
)

to_install <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(to_install)) {
  message("Installing: ", paste(to_install, collapse = ", "))
  install.packages(to_install, repos = "https://cloud.r-project.org")
}

invisible(lapply(needed, library, character.only = TRUE))

for (d in c("data", "output", "guide", "report")) {
  dir.create(d, showWarnings = FALSE, recursive = TRUE)
}

cat("All packages loaded. Project directories ready.\n")
