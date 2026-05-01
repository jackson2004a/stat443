# 02_eda.R ------------------------------------------------------------------
# Descriptive stats + missing-value patterns + univariate distributions.
# Used in the "Data" section of the report.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(ggplot2); library(dplyr); library(tidyr)
  library(VIM); library(naniar); library(patchwork)
})

dir.create("output", showWarnings = FALSE)
nh_cls <- readRDS("data/nhanes_cls.rds")

# ---- 1. Missing-value pattern matrix --------------------------------------
png("output/missing_pattern.png", width = 1100, height = 700, res = 110)
VIM::aggr(
  nh_cls,
  numbers = TRUE, prop = TRUE, sortVars = TRUE,
  cex.axis = 0.7, gap = 2,
  ylab = c("Histogram of missing data", "Pattern")
)
dev.off()

# ---- 2. Bar chart of missing percentage per variable ----------------------
miss_df <- naniar::miss_var_summary(nh_cls) |>
  filter(pct_miss > 0)

p_miss <- ggplot(miss_df, aes(reorder(variable, pct_miss), pct_miss)) +
  geom_col(fill = "#3b6ea8") +
  coord_flip() +
  labs(x = NULL, y = "% missing", title = "Missing percentage per variable") +
  theme_minimal()
ggsave("output/missing_pct.png", p_miss, width = 7, height = 5, dpi = 150)

# ---- 3. Numeric-variable distributions, split by Diabetes -----------------
num_vars <- nh_cls |> select(where(is.numeric)) |> names()
long <- nh_cls |>
  select(Diabetes, all_of(num_vars)) |>
  pivot_longer(-Diabetes, names_to = "var", values_to = "val")

p_num <- ggplot(long, aes(x = val, fill = Diabetes)) +
  geom_density(alpha = 0.5) +
  facet_wrap(~ var, scales = "free", ncol = 4) +
  scale_fill_manual(values = c("No" = "#7faedc", "Yes" = "#d96a6a")) +
  theme_minimal(base_size = 9) +
  labs(title = "Numeric predictors by Diabetes status")
ggsave("output/num_dist.png", p_num, width = 11, height = 8, dpi = 150)

# ---- 4. Categorical-variable proportions ----------------------------------
cat_vars <- nh_cls |> select(where(~ is.factor(.) || is.character(.))) |>
  select(-Diabetes) |> names()

if (length(cat_vars)) {
  long_cat <- nh_cls |>
    select(Diabetes, all_of(cat_vars)) |>
    pivot_longer(-Diabetes, names_to = "var", values_to = "level")

  p_cat <- ggplot(long_cat, aes(level, fill = Diabetes)) +
    geom_bar(position = "fill") +
    facet_wrap(~ var, scales = "free_x", ncol = 3) +
    scale_fill_manual(values = c("No" = "#7faedc", "Yes" = "#d96a6a")) +
    theme_minimal(base_size = 9) +
    theme(axis.text.x = element_text(angle = 30, hjust = 1)) +
    labs(y = "Proportion", title = "Categorical predictors by Diabetes status")
  ggsave("output/cat_dist.png", p_cat, width = 11, height = 9, dpi = 150)
}

# ---- 5. Variable summary table --------------------------------------------
sum_tab <- tibble(
  variable = names(nh_cls),
  type     = sapply(nh_cls, function(x) class(x)[1]),
  n_miss   = colSums(is.na(nh_cls)),
  pct_miss = round(colMeans(is.na(nh_cls)) * 100, 1)
)
write.csv(sum_tab, "output/var_summary.csv", row.names = FALSE)

# ---- 6. Class balance plot (used in report) -------------------------------
p_balance <- nh_cls |>
  count(Diabetes) |>
  mutate(pct = n / sum(n)) |>
  ggplot(aes(Diabetes, n, fill = Diabetes)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%d (%.1f%%)", n, pct * 100)), vjust = -0.3) +
  scale_fill_manual(values = c("No" = "#7faedc", "Yes" = "#d96a6a")) +
  theme_minimal() +
  labs(title = "Class balance of Diabetes", y = "Count") +
  theme(legend.position = "none")
ggsave("output/class_balance.png", p_balance, width = 5, height = 4, dpi = 150)

cat("EDA done. See output/ for figures and var_summary.csv\n")
