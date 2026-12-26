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

# Data whose correlations are exactly those of the given one-factor loadings.
exact_items <- function(loadings, n = 500, seed = 1) {
  k <- length(loadings)
  r <- tcrossprod(loadings)
  diag(r) <- 1
  exact_correlations(r, n, seed)
}

exact_correlations <- function(r, n = 500, seed = 1) {
  set.seed(seed)
  z <- scale(matrix(stats::rnorm(n * ncol(r)), n), scale = FALSE)
  z <- z %*% solve(chol(stats::cov(z))) %*% chol(r)
  stats::setNames(as.data.frame(z), paste0("item", seq_len(ncol(r))))
}

two_factor_items <- function(n = 500, between = 0) {
  r <- matrix(between, 8, 8)
  r[1:4, 1:4] <- r[5:8, 5:8] <- .49
  diag(r) <- 1
  exact_correlations(r, n)
}

as_options <- function(d, breaks) {
  as.data.frame(lapply(d, function(v) as.integer(cut(v, c(-Inf, breaks, Inf)))))
}

print_text <- function(x) paste(utils::capture.output(print(x)), collapse = "\n")
