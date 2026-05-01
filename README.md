# STAT 443 Final Project

Predicting prevalent diabetes in the CRAN `NHANES` teaching data
(2009-2010 and 2011-2012 survey cycles), comparing GUIDE
against classical (logistic regression, LDA, RPART, CTREE) and modern
(randomForest, ranger, xgboost, neural network) classifiers.

The data are a real, public NHANES-derived data set, not synthetic data:
the CRAN package contains a resampled educational version of CDC/NCHS
NHANES data. For official public-health estimates, use the original
NHANES files and survey weights from CDC.

## Folder layout

| Path        | Contents                                                    |
|-------------|-------------------------------------------------------------|
| `R/`        | Numbered analysis scripts, run in order 00 -> 06            |
| `data/`     | Cleaned `.rds` datasets produced by `01_load_data.R`        |
| `guide/`    | GUIDE binary (download separately) + GUIDE input/output     |
| `output/`   | Figures, tables, and saved model objects used by the report |
| `report/`   | `report.Rmd` -> compiles to `report.pdf`                    |

## How to run

From an R session at the project root:

```r
source("R/00_setup.R")          # install + load all packages (one-time)
source("R/01_load_data.R")      # build NHANES classification + regression sets
source("R/02_eda.R")            # missing-value plots, distributions, summary
source("R/03_guide_export.R")   # write GUIDE data + DSC + batch-input files
```

Now switch to a terminal at the project root and run GUIDE:

```bash
cd guide
./guide < cls.in    > cls.log     # single classification tree
./guide < imp.in    > imp.log     # variable importance scoring
./guide < forest.in > forest.log  # GUIDE forest (slow, ~10 min)
cd ..
```

Back in R:

```r
source("R/04_models.R")         # fit RPART, CTREE, RF, ranger, xgboost, GLM, LDA, NN
source("R/05_split_sample.R")   # 50-replicate split-sample evaluation (~15-30 min)
source("R/06_make_report.R")    # final figures + summary tables
rmarkdown::render("report/report.Rmd")  # build report.pdf
```

## Downloading GUIDE

1. Go to <https://pages.stat.wisc.edu/~loh/guide.html>
2. Download the macOS / Windows / Linux build that matches your machine.
3. Place the executable at `guide/guide` (no extension on macOS / Linux).
4. `chmod +x guide/guide` on macOS / Linux.

The R pipeline runs to completion **without** GUIDE -- the report just
omits the GUIDE-specific figures (single tree image, importance bar
chart). Every other comparison still works.

## Reproducibility

* Random seed is fixed to `443` in every script.
* `output/models.rds` caches the trained models from `04_models.R` so
  the report can be recompiled without re-fitting.
* `output/split_sample_*.csv` cache the 50-replicate evaluation, which
  is the slow step (~30 min on a laptop).

## Submission deadline

2026-04-30 (Thursday) 23:00 -- upload `report.pdf` plus the project
folder to Canvas.
