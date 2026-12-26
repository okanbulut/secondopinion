# Tests the newest package versions. If a version is new or a test fails, it
# writes the text of a GitHub issue to issue.md and its title to title.txt.
library(secondopinion)
info <- engine_info()
now <- unique(info[c("engine", "version", "tested_version")])
now$version[is.na(now$version)] <- "not available"
new <- now[now$version != now$tested_version, ]

results <- as.data.frame(testthat::test_dir(
  "tests/testthat", package = "secondopinion", load_package = "installed",
  reporter = "check", stop_on_failure = FALSE
))
failed <- results[results$failed > 0 | results$error, ]
skipped <- results[results$skipped, ]
cat("New versions:", nrow(new), " Failed tests:", nrow(failed), " Skipped tests:", nrow(skipped), "\n")

if (nrow(new) || nrow(failed) || nrow(skipped)) {
  bullets <- function(x) if (length(x)) paste0("- ", x) else "- None"
  changes <- paste(new$engine, new$version)
  title <- if (nrow(new)) paste("New package versions:", paste(changes, collapse = ", ")) else
    "Weekly check: tests failed or were skipped"
  writeLines(title, "title.txt")
  writeLines(c(
    if (nrow(failed)) "Some tests fail with the newest packages." else "No test fails with the newest packages.",
    "", "New versions:", bullets(paste0(changes, " (we tested ", new$tested_version, ")", recycle0 = TRUE)),
    "", "Failed tests:", bullets(paste0(failed$file, ": ", failed$test, recycle0 = TRUE)),
    "", "Skipped tests:", bullets(paste0(skipped$file, ": ", skipped$test, recycle0 = TRUE)),
    "", "After checking, update `tested_version` in `inst/settings/settings.csv`."
  ), "issue.md")
}
