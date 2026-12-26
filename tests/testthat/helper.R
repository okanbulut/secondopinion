example_items <- function() {
  utils::read.csv(system.file("extdata", "example.csv", package = "secondopinion"))
}

# Alpha worked out by hand. Every item has variance 4/15 and every pair of items
# has covariance 2/15, so alpha = (3/2) * (1 - (12/15) / (24/15)) = .75.
hand_items <- function() {
  all_patterns <- expand.grid(a = 1:2, b = 1:2, c = 1:2)
  rbind(all_patterns, data.frame(a = rep(1:2, each = 4), b = rep(1:2, each = 4), c = rep(1:2, each = 4)))
}

four_option_items <- function() {
  as.data.frame(lapply(example_items(), function(x) pmin(x, 4L)))
}

result <- function(engine, estimate, coefficient = "alpha", status = "ok", message = "",
                   definition = coefficient) {
  new_result(engine, coefficient, definition, estimate, list(), "1.0", 100L, status, message, "")
}

skip_without <- function(engine) {
  for (pkg in engine_packages(engine)) testthat::skip_if_not_installed(pkg)
}

temp_file <- function(ext) tempfile(fileext = ext)
