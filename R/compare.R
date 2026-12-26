#' Compare results from several packages
#'
#' @param results A list of results from [run_engine()], all for the same
#'   coefficient.
#' @param tolerance The largest gap that still counts as agreement. The default
#'   is .01, and you can only make it stricter.
#' @return A list of class `so_comparison`. `agree` is `NA` when fewer than two
#'   packages gave a result.
#' @examples
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' if (all(engine_info()$installed)) {
#'   compare_results(list(
#'     run_engine("psych", "alpha", d),
#'     run_engine("coefficientalpha", "alpha", d)
#'   ))$largest_gap
#' }
#' @export
compare_results <- function(results, tolerance = 0.01) {
  check_tolerance(tolerance)
  if (length(unique(vapply(results, `[[`, "", "coefficient"))) > 1) {
    stop("All results must be for the same coefficient.", call. = FALSE)
  }
  results <- unname(results)
  engine <- vapply(results, `[[`, "", "engine")
  ok <- vapply(results, function(r) r$status == "ok", NA)
  values <- vapply(results, `[[`, 1, "estimate")[ok]
  names(values) <- engine[ok]
  n <- length(values)
  index <- if (n > 1) utils::combn(n, 2) else matrix(integer(), 2, 0)
  gap <- abs(values[index[1, ]] - values[index[2, ]])
  pairs <- data.frame(engine_a = names(values)[index[1, ]], engine_b = names(values)[index[2, ]],
                      gap = unname(gap), agree = unname(within_tolerance(gap, tolerance)))
  structure(list(
    agree = if (n > 1) all(pairs$agree) else NA,
    largest_gap = if (n > 1) max(pairs$gap) else NA_real_,
    pairs = pairs, no_result = engine[!ok], tolerance = tolerance, results = results
  ), class = "so_comparison")
}

# Allows for computer rounding, so .780 and .790 agree at .01.
within_tolerance <- function(gap, tolerance) gap <= tolerance + 1e-8

check_tolerance <- function(tolerance) {
  if (!is.numeric(tolerance) || length(tolerance) != 1 || is.na(tolerance) ||
      tolerance <= 0 || tolerance > 0.01) {
    stop("`tolerance` must be above 0 and no more than .01. You can make it stricter, not looser.",
         call. = FALSE)
  }
}
