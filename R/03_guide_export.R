suppressPackageStartupMessages({
  library(dplyr)
})

dir.create("guide", showWarnings = FALSE)

nh <- readRDS("data/nhanes_cls.rds")

target <- "Diabetes"
nh <- nh[, c(setdiff(names(nh), target), target)]

sanitize <- function(x) gsub("[^A-Za-z0-9]+", "_", as.character(x))
for (j in seq_along(nh)) {
  if (is.factor(nh[[j]]) || is.character(nh[[j]])) {
    nh[[j]] <- sanitize(nh[[j]])
  }
}

data_file <- "nhanes.txt"
write.table(
  nh,
  file = file.path("guide", data_file),
  sep = "\t", quote = FALSE, na = "NA",
  row.names = FALSE, col.names = TRUE
)

roles <- sapply(nh, function(x) {
  if (is.numeric(x)) "n" else "c"
})
roles[target] <- "d"

dsc_lines <- c(
  data_file,
  "NA",
  "2",
  paste(seq_along(nh), names(nh), roles)
)
writeLines(dsc_lines, "guide/nhanes.dsc")

make_input <- function(path, mode, out_file, tex_file, fit_file, r_file,
                       extra_lines = NULL) {

  con <- file(path, "w")
  on.exit(close(con))

  wl <- function(...) writeLines(c(...), con)

  wl("GUIDE")
  wl(" 46.1")

  if (mode == "tree") {
    wl(" 1")
    wl(paste0("\"", out_file, "\""))
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl("\"nhanes.dsc\"")
    wl("       10")
    wl(" 1")
    wl(" 0.250")
    wl(" 1")
    wl(" 1")
    wl(" 2")
    wl(" 1")
    wl(" 1")
    wl(" 2")
    wl(paste0("\"", tex_file, "\""))
    wl(" 1")
    wl(" 3")
    wl(" 1")
    wl(" 2")
    wl(paste0("\"", fit_file, "\""))
    wl(" 2")
    wl(paste0("\"", r_file, "\""))
    wl(" 1")
  } else if (mode == "imp") {
    wl(" 2")
    wl(paste0("\"", out_file, "\""))
    wl(" 1")
    wl(" 1")
    wl("\"nhanes.dsc\"")
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl(" 0")
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl(paste0("\"", fit_file, "\""))
  } else if (mode == "forest") {
    wl(" 1")
    wl(paste0("\"", out_file, "\""))
    wl(" 2")
    wl(" 2")
    wl(" 1")
    wl(" 2")
    wl("\"nhanes.dsc\"")
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl(" 1")
    wl(paste0("\"", fit_file, "\""))
    wl(" 1")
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
