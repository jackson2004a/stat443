# 01_load_data.R ------------------------------------------------------------
# Load the CRAN NHANES teaching data, choose target variable + predictors,
# do light cleaning. Outputs:
#   data/nhanes_cls.rds  -- binary classification problem (Diabetes)
#   data/nhanes_reg.rds  -- regression problem (BMI)
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(NHANES)
  library(dplyr)
})

set.seed(443)

data("NHANES", package = "NHANES")
nh <- as_tibble(NHANES)

# ---- Candidate predictor variables ----------------------------------------
# About 25 variables, mixing numeric and categorical, with naturally occurring
# missing values. This is the kind of setting GUIDE was designed for.
keep_vars <- c(
  # Demographics
  "Gender", "Age", "Race1", "Education", "MaritalStatus", "HHIncomeMid",
  "Poverty", "HomeRooms", "HomeOwn", "Work",
  # Body measurements
  "Weight", "Height", "BMI", "Pulse", "BPSysAve", "BPDiaAve",
  # Lab / health
  "DirectChol", "TotChol", "UrineVol1",
  # Lifestyle
  "PhysActive", "PhysActiveDays", "AlcoholDay", "AlcoholYear",
  "SmokeNow", "Smoke100",
  "SleepHrsNight", "SleepTrouble",
  # Mental health
  "Depressed",
  # Targets
  "Diabetes"
)
keep_vars <- unique(keep_vars)
nh <- nh[, intersect(keep_vars, names(nh))]

# Keep adults only (>=18). Diabetes is virtually all "No" in children, so
# including them would just add noise.
nh <- nh |> filter(!is.na(Age), Age >= 18)

# Quick missingness summary
miss_pct <- sort(round(colMeans(is.na(nh)) * 100, 1), decreasing = TRUE)
cat("Missing % per variable:\n"); print(miss_pct)

# ---- Classification dataset (target = Diabetes) ---------------------------
nh_cls <- nh |>
  filter(!is.na(Diabetes)) |>                                # target must be present
  mutate(Diabetes = factor(Diabetes, levels = c("No", "Yes")))

cat(sprintf("\nClassification dataset: %d rows, %d cols\n",
            nrow(nh_cls), ncol(nh_cls)))
cat("Class balance:\n"); print(table(nh_cls$Diabetes))

# ---- Regression dataset (target = BMI) ------------------------------------
nh_reg <- nh |>
  select(-Diabetes) |>
  filter(!is.na(BMI))

cat(sprintf("\nRegression dataset: %d rows, %d cols\n",
            nrow(nh_reg), ncol(nh_reg)))

# ---- Save -----------------------------------------------------------------
dir.create("data", showWarnings = FALSE)
saveRDS(nh_cls, "data/nhanes_cls.rds")
saveRDS(nh_reg, "data/nhanes_reg.rds")

cat("\nSaved data/nhanes_cls.rds and data/nhanes_reg.rds\n")
