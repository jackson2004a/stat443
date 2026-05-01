suppressPackageStartupMessages({
  library(NHANES)
  library(dplyr)
})

set.seed(443)

data("NHANES", package = "NHANES")
nh <- as_tibble(NHANES)

keep_vars <- c(

  "Gender", "Age", "Race1", "Education", "MaritalStatus", "HHIncomeMid",
  "Poverty", "HomeRooms", "HomeOwn", "Work",

  "Weight", "Height", "BMI", "Pulse", "BPSysAve", "BPDiaAve",

  "DirectChol", "TotChol", "UrineVol1",

  "PhysActive", "PhysActiveDays", "AlcoholDay", "AlcoholYear",
  "SmokeNow", "Smoke100",
  "SleepHrsNight", "SleepTrouble",

  "Depressed",

  "Diabetes"
)
keep_vars <- unique(keep_vars)
nh <- nh[, intersect(keep_vars, names(nh))]

nh <- nh |> filter(!is.na(Age), Age >= 18)

miss_pct <- sort(round(colMeans(is.na(nh)) * 100, 1), decreasing = TRUE)
cat("Missing % per variable:\n"); print(miss_pct)

nh_cls <- nh |>
  filter(!is.na(Diabetes)) |>
  mutate(Diabetes = factor(Diabetes, levels = c("No", "Yes")))

cat(sprintf("\nClassification dataset: %d rows, %d cols\n",
            nrow(nh_cls), ncol(nh_cls)))
cat("Class balance:\n"); print(table(nh_cls$Diabetes))

nh_reg <- nh |>
  select(-Diabetes) |>
  filter(!is.na(BMI))

cat(sprintf("\nRegression dataset: %d rows, %d cols\n",
            nrow(nh_reg), ncol(nh_reg)))

dir.create("data", showWarnings = FALSE)
saveRDS(nh_cls, "data/nhanes_cls.rds")
saveRDS(nh_reg, "data/nhanes_reg.rds")

cat("\nSaved data/nhanes_cls.rds and data/nhanes_reg.rds\n")
