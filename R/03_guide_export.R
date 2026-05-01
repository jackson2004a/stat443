# 03_guide_export.R ---------------------------------------------------------
# Build everything GUIDE needs to fit a classification tree, an importance
# scoring run, and an ensemble (forest) on the NHANES classification data.
#
# Output files (in guide/):
#   nhanes.txt   -- training data, tab separated, NA for missing
#   nhanes.dsc   -- data specification / control file
#   cls.in       -- batch input for a single classification tree
#   imp.in       -- batch input for variable importance scoring
#   forest.in    -- batch input for a GUIDE forest
#
# After running this script, in a terminal do:
#   cd guide
#   ./guide < cls.in    > cls.log
#   ./guide < imp.in    > imp.log
#   ./guide < forest.in > forest.log
# (download the GUIDE binary from
#  https://pages.stat.wisc.edu/~loh/guide.html and `chmod +x guide` first)
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(dplyr)
})

dir.create("guide", showWarnings = FALSE)

nh <- readRDS("data/nhanes_cls.rds")

# Move target (Diabetes) to the last column for clarity in the DSC file.
target <- "Diabetes"
nh <- nh[, c(setdiff(names(nh), target), target)]

# GUIDE is whitespace-delimited, so factor levels containing spaces
# (e.g. "High School") would be split into two fields and mis-read. Replace
# every non-alphanumeric character in factor values with an underscore.
sanitize <- function(x) gsub("[^A-Za-z0-9]+", "_", as.character(x))
for (j in seq_along(nh)) {
  if (is.factor(nh[[j]]) || is.character(nh[[j]])) {
    nh[[j]] <- sanitize(nh[[j]])
  }
}

# ---- Write the data file --------------------------------------------------
# GUIDE is happy with tab-separated values, NA for missing, header on line 1.
data_file <- "nhanes.txt"
write.table(
  nh,
  file = file.path("guide", data_file),
  sep = "\t", quote = FALSE, na = "NA",
  row.names = FALSE, col.names = TRUE
)

# ---- Build the DSC file ---------------------------------------------------
# Role codes used:
#   d = dependent (target) variable
#   n = numeric predictor (split + fit)
#   c = categorical predictor (split only)
roles <- sapply(nh, function(x) {
  if (is.numeric(x)) "n" else "c"
})
roles[target] <- "d"

dsc_lines <- c(
  data_file,                       # data file name (relative to guide/)
  "NA",                            # missing-value code
  "2",                             # data starts on line 2 (line 1 is header)
  paste(seq_along(nh), names(nh), roles)
)
writeLines(dsc_lines, "guide/nhanes.dsc")

# ---- Helper: write a GUIDE batch-input file -------------------------------
# These follow the layout of GUIDE's interactive batch input files. We only set
# non-default answers; everything else takes the default. The exact format below
# has been validated against the local GUIDE 46.1 binary in guide/guide.
make_input <- function(path, mode, out_file, tex_file, fit_file, r_file,
                       extra_lines = NULL) {
  # mode: "tree" = single classification tree, "imp" = importance scoring,
  #       "forest" = ensemble (random forest)
  con <- file(path, "w")
  on.exit(close(con))

  wl <- function(...) writeLines(c(...), con)

  wl("GUIDE")
  wl(" 46.1")

  if (mode == "tree") {
    wl(" 1")                       # 1 = model fitting
    wl(paste0("\"", out_file, "\""))
    wl(" 1")                       # 1 = single tree
    wl(" 1")                       # 1 = classification
    wl(" 1")                       # 1 = simple node model
    wl(" 1")                       # 1 = univariate splits first
    wl(" 1")                       # 1 = prune by CV
    wl("\"nhanes.dsc\"")
    wl("       10")                # number of CV folds
    wl(" 1")                       # 1 = mean-based CV tree
    wl(" 0.250")                   # SE multiplier for pruning
    wl(" 1")                       # 1 = estimated priors
    wl(" 1")                       # 1 = unit misclassification costs
    wl(" 2")                       # 2 = exhaustive search for splits
    wl(" 1")                       # default max split levels
    wl(" 1")                       # default min node size
    wl(" 2")                       # 2 = LaTeX tree with node numbers
    wl(paste0("\"", tex_file, "\""))
    wl(" 1")                       # 1 = color terminal nodes
    wl(" 3")                       # node label = posterior probabilities
    wl(" 1")                       # do not store split variables
    wl(" 2")                       # save fitted values
    wl(paste0("\"", fit_file, "\""))
    wl(" 2")                       # 2 = R code that applies to training
    wl(paste0("\"", r_file, "\""))
    wl(" 1")                       # rank of top split variable
  } else if (mode == "imp") {
    wl(" 2")                       # 2 = importance / DIF scoring
    wl(paste0("\"", out_file, "\""))
    wl(" 1")                       # 1 = classification
    wl(" 1")                       # 1 = default options
    wl("\"nhanes.dsc\"")
    wl(" 1")                       # 1 = estimated priors
    wl(" 1")                       # 1 = unit misclassification costs
    wl(" 1")                       # 1 = quantile-based split-point search
    wl(" 1")                       # 1 = accept default max splits per node
    wl(" 1")                       # 1 = accept default max split levels
    wl(" 1")                       # 1 = accept default min node size
    wl(" 0")                       # 0 = skip LaTeX tree
    wl(" 1")                       # 1 = no storage of splits
    wl(" 1")                       # 1 = do not create derivative DSC
    wl(" 1")                       # 1 = output importance scores to file
    wl(paste0("\"", fit_file, "\""))
  } else if (mode == "forest") {
    wl(" 1")                       # 1 = model fitting
    wl(paste0("\"", out_file, "\""))
    wl(" 2")                       # 2 = ensemble
    wl(" 2")                       # 2 = random forest (rforest)
    wl(" 1")                       # 1 = classification
    wl(" 2")                       # 2 = skip interaction tests
    wl("\"nhanes.dsc\"")
    wl(" 1")                       # 1 = default number of trees (1000)
    wl(" 1")                       # 1 = default mtry
    wl(" 1")                       # 1 = estimated priors
    wl(" 1")                       # 1 = unit misclassification costs
    wl(" 1")                       # 1 = quantile-based split search
    wl(" 1")                       # 1 = accept default max splits per node
    wl(" 1")                       # 1 = accept default max split levels
    wl(" 1")                       # 1 = accept default min node size
    wl(paste0("\"", fit_file, "\""))
    wl(" 1")                       # rank of top split variable
  }

  if (length(extra_lines)) wl(extra_lines)
  invisible(path)
}

make_input(
  path    = "guide/cls.in",
  mode    = "tree",
  out_file = "cls.out",
  tex_file = "cls.tex",
  fit_file = "cls.fit",
  r_file   = "cls.r"
)

make_input(
  path    = "guide/imp.in",
  mode    = "imp",
  out_file = "imp.out",
  fit_file = "imp.scr"
)

make_input(
  path    = "guide/forest.in",
  mode    = "forest",
  out_file = "forest.out",
  fit_file = "forest.fit"
)

cat("GUIDE input files written to guide/\n")
cat("Run from the guide/ folder:\n")
cat("  ./guide < cls.in    > cls.log\n")
cat("  ./guide < imp.in    > imp.log\n")
cat("  ./guide < forest.in > forest.log\n")
