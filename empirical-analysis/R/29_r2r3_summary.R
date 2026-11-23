# 29_r2r3_summary.R — collects every R2/R3 table into one Markdown file
# (output/r2r3/R2R3_RESULTS_SUMMARY.md) used to fill the [PENDING ...] slots in
# the latest manuscript in the manuscript revision folder. Aggregate results only.
# Status: current (added 2026-11-20).

files <- sort(list.files(r2r3_table_dir, pattern = "\\.csv$", full.names = TRUE))
out <- c(
  "# R2/R3 revision analyses — results summary",
  "",
  paste0("Generated: ", format(Sys.time()), "  "),
  paste0("R: ", R.version.string, "  "),
  "Source tables: output/r2r3/tables/",
  ""
)
for (f in files) {
  x <- read.csv(f, check.names = FALSE)
  num <- vapply(x, is.numeric, logical(1))
  x[num] <- lapply(x[num], function(v) signif(v, 4))
  out <- c(out, paste0("## ", basename(f)), "")
  if (requireNamespace("knitr", quietly = TRUE)) {
    out <- c(out, knitr::kable(x, format = "pipe"), "")
  } else {
    out <- c(out, "```", capture.output(print(x, row.names = FALSE)), "```", "")
  }
}
writeLines(out, file.path(r2r3_dir, "R2R3_RESULTS_SUMMARY.md"))
message("Wrote ", file.path(r2r3_dir, "R2R3_RESULTS_SUMMARY.md"))
