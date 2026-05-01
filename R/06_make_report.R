# 06_make_report.R ----------------------------------------------------------
# Build the figures and tables that the final report consumes. Reads CSVs
# produced by 04_ and 05_ from output/ and writes PNGs / formatted tables
# back into output/.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(tidyr)
  library(patchwork); library(knitr); library(kableExtra)
})

dir.create("output", showWarnings = FALSE)

# ---- Method comparison plots ---------------------------------------------
res_long <- read.csv("output/split_sample_results.csv")
summ     <- read.csv("output/split_sample_summary.csv")

# Order methods by mean balanced error so the boxplot is read top-to-bottom
ord <- summ |> arrange(bal_mean) |> pull(method)
res_long$method <- factor(res_long$method, levels = ord)

p_box_err <- ggplot(res_long, aes(method, err)) +
  geom_boxplot(fill = "#7faedc", outlier.size = 0.6) +
  labs(x = NULL, y = "Overall error rate",
       title = sprintf("Test-set error across %d random splits",
                       length(unique(res_long$sim)))) +
  theme_minimal()
ggsave("output/cmp_err_box.png", p_box_err, width = 7, height = 4.5, dpi = 150)

p_box_bal <- ggplot(res_long, aes(method, bal)) +
  geom_boxplot(fill = "#d96a6a", outlier.size = 0.6) +
  labs(x = NULL, y = "Balanced error",
       title = "Balanced error across random splits") +
  theme_minimal()
ggsave("output/cmp_bal_box.png", p_box_bal, width = 7, height = 4.5, dpi = 150)

p_box_auc <- ggplot(res_long, aes(method, auc)) +
  geom_boxplot(fill = "#5fa56b", outlier.size = 0.6) +
  labs(x = NULL, y = "AUC",
       title = "AUC across random splits") +
  theme_minimal()
ggsave("output/cmp_auc_box.png", p_box_auc, width = 7, height = 4.5, dpi = 150)

# Mean +/- SE bar chart for AUC.
# Start the AUC axis at 0.5 so the differences between RF, ranger, xgboost,
# logistic, etc. are visible. Without this the RPART bar (~0.51) compresses
# the rest of the methods into nearly identical-looking bars.
p_auc_bar <- ggplot(summ,
                    aes(reorder(method, auc_mean), auc_mean)) +
  geom_col(fill = "#5fa56b") +
  geom_errorbar(aes(ymin = auc_mean - auc_se, ymax = auc_mean + auc_se),
                width = 0.2) +
  coord_flip(ylim = c(0.5, 0.95)) +
  labs(x = NULL, y = "Mean AUC (+/- SE)",
       title = "Test AUC: mean and standard error (axis truncated at 0.5)") +
  theme_minimal()
ggsave("output/cmp_auc_bar.png", p_auc_bar, width = 7, height = 4.5, dpi = 150)

# ---- Imputation comparison plot ------------------------------------------
imp_long <- read.csv("output/imputation_comparison.csv")
imp_summ <- read.csv("output/imputation_summary.csv")

p_imp <- ggplot(imp_long, aes(imputation, auc, fill = imputation)) +
  geom_boxplot(outlier.size = 0.6, alpha = 0.8) +
  labs(x = NULL, y = "AUC",
       title = "Effect of imputation method on logistic regression AUC") +
  theme_minimal() + theme(legend.position = "none")
ggsave("output/cmp_imputation.png", p_imp, width = 6, height = 4.5, dpi = 150)

# ---- GUIDE importance bar chart, if available ----------------------------
# GUIDE writes its scaled importance scores to imp.scr. We parse the file if
# GUIDE has been run; otherwise we skip silently.
imp_scr <- "guide/imp.scr"
if (file.exists(imp_scr)) {
  scr <- tryCatch(
    read.table(imp_scr, header = TRUE, fill = TRUE, comment.char = ""),
    error = function(e) NULL
  )
  if (!is.null(scr) && all(c("Score", "Variable") %in% names(scr))) {
    p_guide_imp <- scr |>
      arrange(desc(Score)) |>
      head(20) |>
      ggplot(aes(reorder(Variable, Score), Score, fill = Group)) +
      geom_col() +
      coord_flip() +
      labs(x = NULL, y = "Scaled importance",
           title = "GUIDE importance scores (top 20)") +
      theme_minimal()
    ggsave("output/guide_importance.png", p_guide_imp,
           width = 7, height = 6, dpi = 150)
    cat("Wrote output/guide_importance.png from GUIDE imp.scr\n")
  }
}

# ---- Formatted summary tables (CSV + Markdown) ---------------------------
fmt <- function(x, d = 3) sprintf(paste0("%.", d, "f"), x)

methods_table <- summ |>
  transmute(
    Method = method,
    `Error rate` = sprintf("%s (%s)", fmt(err_mean), fmt(err_se)),
    `Balanced error` = sprintf("%s (%s)", fmt(bal_mean), fmt(bal_se)),
    AUC = sprintf("%s (%s)", fmt(auc_mean), fmt(auc_se))
  )

writeLines(
  knitr::kable(methods_table, format = "markdown",
               align = c("l", "r", "r", "r")),
  "output/methods_table.md"
)

imp_table <- imp_summ |>
  transmute(
    Imputation = imputation,
    `Error rate` = sprintf("%s (%s)", fmt(err_mean), fmt(err_se)),
    `Balanced error` = sprintf("%s (%s)", fmt(bal_mean), fmt(bal_se)),
    AUC = sprintf("%s (%s)", fmt(auc_mean), fmt(auc_se))
  )

writeLines(
  knitr::kable(imp_table, format = "markdown",
               align = c("l", "r", "r", "r")),
  "output/imputation_table.md"
)

# ---- Extract first few levels of the GUIDE single tree -------------------
# cls.out contains a human-readable tree dump starting at the line
# "Classification tree:". We grab the first ~25 lines after that header so
# the report can include the top of the tree without rendering 50 leaves.
cls_out <- "guide/cls.out"
if (file.exists(cls_out)) {
  txt <- readLines(cls_out)
  i0  <- grep("^\\s*Classification tree:\\s*$", txt)
  if (length(i0)) {
    body <- txt[(i0[1] + 1):min(length(txt), i0[1] + 30)]
    body <- body[body != ""]
    writeLines(body, "output/guide_tree_top.txt")
    cat("Wrote output/guide_tree_top.txt (top 30 lines of GUIDE tree).\n")
  }
}

# ---- Try to render cls.tex to PNG if a LaTeX engine is available ---------
cls_tex <- "guide/cls.tex"
if (file.exists(cls_tex)) {
  ok <- requireNamespace("tinytex", quietly = TRUE) && tinytex::is_tinytex()
  if (ok) {
    res <- tryCatch({
      old <- setwd("guide"); on.exit(setwd(old))
      tinytex::xelatex("cls.tex")
      setwd(old); on.exit()
      file.exists("guide/cls.pdf")
    }, error = function(e) FALSE)
    if (isTRUE(res)) {
      cat("Compiled guide/cls.pdf with xelatex.\n")
    } else {
      cat("Could not render cls.tex (xelatex error). Open it manually.\n")
    }
  } else {
    cat("tinytex not available - skipping cls.tex render.\n")
  }
}

cat("Wrote final figures and tables to output/.\n")
