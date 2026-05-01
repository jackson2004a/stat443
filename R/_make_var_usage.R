suppressPackageStartupMessages({
  library(stringr); library(dplyr); library(ggplot2)
})

txt <- readLines("guide/cls.out")

# Locate the structured tree-node table block
hdr <- grep("^\\s*Node\\s+Total\\s+Train\\s+Predicted", txt)
if (!length(hdr)) stop("could not locate tree-node table in cls.out")
end <- grep("Number of terminal nodes of final tree", txt)
end <- end[end > hdr[1]][1]
body <- txt[(hdr[1] + 2):(end - 1)]
body <- body[nzchar(trimws(body))]

# Each row: <label>  <total>  <train>  <pred>  <cost>  <splitvar> [interact]
parsed <- str_match(
  body,
  "^\\s*([0-9]+)(T)?\\s+\\d+\\s+\\d+\\s+\\S+\\s+[0-9eE+\\-.]+\\s+(\\S+)\\s*(\\S*)?\\s*$"
)
df <- tibble(
  node = parsed[, 2],
  is_terminal = !is.na(parsed[, 3]),
  split_var = parsed[, 4],
  interact_var = parsed[, 5]
) |>
  filter(!is.na(node))

splits <- df |>
  filter(!is_terminal, split_var != "-") |>
  count(variable = split_var, name = "Splits")

if (!nrow(splits)) {
  message("Could not parse split variables; skipping figure.")
} else {
  p <- ggplot(splits, aes(reorder(variable, Splits), Splits)) +
    geom_col(fill = "#3b6ea8") + coord_flip() +
    labs(x = NULL,
         y = "Number of internal nodes used as split variable",
         title = "GUIDE tree: variable usage in splits",
         subtitle = sprintf("Across %d internal nodes of the pruned tree",
                            sum(splits$Splits))) +
    theme_minimal()
  ggsave("output/guide_var_usage.png", p, width = 7, height = 5, dpi = 150)
  cat("guide_var_usage.png written\n")
  print(splits[order(-splits$Splits), ])
}
