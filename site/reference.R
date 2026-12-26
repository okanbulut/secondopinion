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
scenario <- function(file, coefficient, packages) {
  packages <- intersect(packages, have)
  if (length(packages) < 2) return(NULL)
  x <- second_opinion(d, 1:6, coefficient, packages, reverse = 2)
  values <- unlist(lapply(x$results, function(r) vapply(r, function(e) sprintf("%.3f", e$estimate), "")))
  as_json <- function(v) paste0("[", paste0('"', v, '"', collapse = ", "), "]")
  sprintf('{"file": "%s", "coefficient": %s, "packages": %s, "values": %s}',
          file, as_json(coefficient), as_json(packages), as_json(values))
}
s <- list(scenario("small.csv", c("alpha", "omega"), c("psych", "semTools", "coefficientalpha")),
          scenario("small.sav", c("alpha"), c("psych", "MBESS", "ltm")),
          scenario("small.csv", c("omega", "categorical_omega"), c("semTools", "MBESS")))
writeLines(c("[", paste(unlist(s), collapse = ",\n"), "]"), file.path(out, "expected.json"))
