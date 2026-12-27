# Makes the files and the expected numbers for test.mjs with ordinary R.
library(secondopinion)
out <- "site/test-files"
dir.create(out, showWarnings = FALSE)
d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
d$item2 <- 6 - d$item2
names(d) <- paste0("privateword", 1:6)
write.csv(d, file.path(out, "small.csv"), row.names = FALSE)
haven::write_sav(d, file.path(out, "small.sav"))
big <- d[rep(seq_len(nrow(d)), length.out = 44000), rep(1:6, 10)]
names(big) <- paste0("privateword", 1:60)
write.csv(big, file.path(out, "big.csv"), row.names = FALSE)
file.create(file.path(out, "empty.csv"))
writeLines("some words", file.path(out, "notes.docx"))

have <- unique(subset(engine_info(), installed)$engine)
scenario <- function(file, coefficient, packages, subscales = NULL) {
  packages <- intersect(packages, have)
  if (length(packages) < 2) return(NULL)
  x <- second_opinion(d, 1:6, coefficient, packages, reverse = 2, subscales = subscales)
  numbers <- function(x) unlist(lapply(unlist(unname(x$results), recursive = FALSE), function(e) {
    if (e$status == "ok") sprintf("%.3f", e$estimate)
  }))
  values <- c(numbers(x), unlist(lapply(unname(x$subscales), numbers)))
  intervals <- unlist(lapply(c(list(x), unname(x$subscales)), function(x) lapply(unname(x$intervals), function(k) {
    vapply(unname(k$intervals), function(i) sprintf("%.3f to %.3f", i$lower, i$upper), "")
  })))
  as_json <- function(v) paste0("[", paste0('"', v, '"', collapse = ", "), "]")
  sprintf('{"file": "%s", "coefficient": %s, "packages": %s, "values": %s, "intervals": %s, "subscales": %s}',
          file, as_json(coefficient), as_json(packages), as_json(values),
          if (length(intervals)) as_json(intervals) else "[]", if (is.null(subscales)) "false" else "true")
}
s <- list(scenario("small.csv", c("alpha", "omega"), c("psych", "semTools", "coefficientalpha")),
          scenario("small.sav", c("alpha"), c("psych", "MBESS", "ltm")),
          scenario("small.csv", c("omega", "categorical_omega"), c("semTools", "MBESS")),
          scenario("small.csv", c("alpha", "omega_hierarchical"), c("psych", "semTools"), list(a = 1:3, b = 4:6)))
writeLines(c("[", paste(unlist(s), collapse = ",\n"), "]"), file.path(out, "expected.json"))

# Every cell of the tables, in the order they appear on the page.
x <- second_opinion_cfa(d, list(`Factor 1` = 1:3, `Factor 2` = 4:6), c("lavaan", "sem"), reverse = 2)
page <- paste(asNamespace("secondopinion")$html_results(x), collapse = "")
table_cells <- function(page) {
  cells <- gsub("</?td>", "", regmatches(page, gregexpr("<td>.*?</td>", page, perl = TRUE))[[1]])
  sprintf("[%s]", paste0('"', cells, '"', collapse = ", "))
}
writeLines(sprintf('{"cells": %s}', table_cells(page)), file.path(out, "expected-cfa.json"))

# Ordered categories need OpenMx, which only a server has.
if (requireNamespace("OpenMx", quietly = TRUE)) {
  x <- second_opinion_cfa(d, list(`Factor 1` = 1:3, `Factor 2` = 4:6), c("lavaan", "OpenMx"), "ordered", reverse = 2)
  page <- paste(asNamespace("secondopinion")$html_results(x), collapse = "")
  writeLines(sprintf('{"cells": %s}', table_cells(page)), file.path(out, "expected-ordered.json"))
}

so <- asNamespace("secondopinion")
runs <- lapply(list(c("psych", "factanal", "lavaan"), c("psych", "lavaan", "EFAtools")), function(p) {
  p <- Filter(so$efa_installed, p)
  x <- second_opinion_efa(d, 1:6, 2, p, reverse = 2)
  sprintf('{"names": [%s], "cells": %s}', paste0('"', p, '"', collapse = ", "),
          table_cells(paste(so$html_results(x), collapse = "")))
})
counts <- paste(so$html_count(suggest_factors(d, 1:6, reverse = 2)), collapse = "")
writeLines(sprintf('{"counts": %s, "runs": [%s]}', table_cells(counts), paste(runs, collapse = ", ")),
           file.path(out, "expected-efa.json"))

# Item response models: letters with a key, then ordered answers.
raw <- utils::read.csv(system.file("extdata", "example-test.csv", package = "secondopinion"))
key <- strsplit("BADCABDC", "")[[1]]
wrong <- c(A = "C", B = "D", C = "A", D = "B")
letters_given <- as.data.frame(Map(function(v, right) ifelse(v == 1, right, wrong[[right]]), raw, key))
names(letters_given) <- paste0("privateword", 1:8)
write.csv(letters_given, file.path(out, "test.csv"), row.names = FALSE)
irt <- function(file, data, items, model, packages, key = NULL, reverse = NULL) {
  packages <- Filter(so$irt_installed, packages)
  x <- second_opinion_irt(data, items, model, packages, key = key, reverse = reverse)
  sprintf('{"file": "%s", "model": "%s", "names": [%s], "cells": %s}', file, model,
          paste0('"', packages, '"', collapse = ", "), table_cells(paste(so$html_results(x), collapse = "")))
}
writeLines(paste0("[", paste(c(
  irt("test.csv", letters_given, 1:8, "2PL", c("mirt", "TAM", "ltm"), key),
  irt("test.csv", letters_given, 1:8, "Rasch", c("mirt", "eRm"), key),
  irt("small.csv", d, 1:6, "GRM", c("mirt", "ltm"), reverse = 2)
), collapse = ",\n"), "]"), file.path(out, "expected-irt.json"))
