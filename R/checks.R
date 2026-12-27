#' Check whether items look like one factor
#'
#' Looks at two signs in the data: parallel analysis, and how well a one-factor
#' model fits. Which fit measures are used depends on the number of items,
#' because some are unreliable for short scales.
#'
#' @param data The items, such as `prepare_data(...)$items`.
#' @param ordered `TRUE` to treat items as ordered categories.
#' @param cutoffs Fit cutoffs to change: `cfi` (at least), `rmsea` and `srmr`
#'   (at most). These defaults are common but debated.
#' @param seed Random seed for parallel analysis. Your own random state is left
#'   as it was.
#' @return A list with `parallel` (the number of factors suggested), `fit`,
#'   `result` ("yes", "no" or "unclear"), `testable` and `reasons`.
#' @examplesIf requireNamespace("lavaan", quietly = TRUE)
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' check_one_factor(d, ordered = FALSE)$result
#' @export
check_one_factor <- function(data, ordered, cutoffs = list(), seed = 2026) {
  cutoffs <- merge_cutoffs(cutoffs)
  data <- as.data.frame(data)
  if (length(data) == 3) {
    return(list(parallel = NA_integer_, fit = NULL, result = "unclear", testable = FALSE,
                reasons = "With three items, the data can't show whether the scale measures one thing."))
  }
  parallel <- parallel_analysis(data, ordered, seed)
  fit <- one_factor_fit(data, ordered, cutoffs)
  one <- parallel$factors == 1
  result <- if (is.na(fit$pass)) "unclear"
    else if (one && fit$pass) "yes"
    else if (!one && !fit$pass) "no"
    else "unclear"
  list(parallel = parallel$factors, fit = fit, result = result, testable = TRUE,
       reasons = c(parallel$reason, fit$reason))
}

merge_cutoffs <- function(cutoffs) {
  all <- list(cfi = 0.95, rmsea = 0.06, srmr = 0.08)
  bad <- setdiff(names(cutoffs), names(all))
  if (length(bad) || (length(cutoffs) && is.null(names(cutoffs)))) {
    stop("`cutoffs` can only hold cfi, rmsea and srmr.", call. = FALSE)
  }
  all[names(cutoffs)] <- cutoffs
  all
}

# Runs code with a fixed seed, then puts the user's random state back. psych
# starts extra copies of R when it can, and the seed does not reach those.
with_fixed_seed <- function(seed, code) {
  restore <- keep_random_state()
  before <- options(mc.cores = 1)
  on.exit({
    restore()
    options(before)
  })
  set.seed(seed)
  force(code)
}

# Parallel analysis on the full correlation matrix. Each item is shuffled, which
# keeps its answers but breaks its links to the others. A factor counts while its
# eigenvalue is above the 95th percentile from shuffled data.
parallel_analysis <- function(data, ordered, seed) {
  kind <- "ordinary"
  real <- if (ordered && requireNamespace("psych", quietly = TRUE)) {
    tryCatch(eigen_values(polychoric(data)), error = function(e) NULL)
  }
  strength <- rep(1, length(data))
  if (is.null(real)) {
    real <- eigen_values(stats::cor(data))
  } else {
    kind <- "polychoric"
    strength <- vapply(data, category_strength, 1)
  }
  shuffled <- with_fixed_seed(seed, replicate(200, {
    r <- stats::cor(as.data.frame(lapply(data, sample))) / tcrossprod(strength)
    diag(r) <- 1
    eigen_values(r)
  }))
  above <- real > apply(shuffled, 1, stats::quantile, probs = 0.95)
  factors <- sum(cumprod(above))
  list(factors = as.integer(factors), reason = paste0(
    "Parallel analysis with ", kind, " correlations suggests ", factors,
    if (factors == 1) " factor." else " factors."
  ))
}

# Correlation between an item's scores and the normal variable assumed to lie
# behind them. For unrelated items, an ordinary correlation divided by the two
# items' values is very close to their polychoric correlation, and working it out
# this way is much faster.
category_strength <- function(v) {
  scores <- sort(unique(v))
  below <- cumsum(table(factor(v, scores))) / length(v)
  heights <- stats::dnorm(stats::qnorm(below[-length(below)]))
  sum(diff(scores) * heights) / sqrt(mean((v - mean(v))^2))
}

eigen_values <- function(r) {
  if (anyNA(r)) stop("The correlations could not be worked out.")
  eigen(r, symmetric = TRUE, only.values = TRUE)$values
}

polychoric <- function(d) {
  utils::capture.output(r <- suppressMessages(suppressWarnings(psych::polychoric(d)$rho)))
  r
}

one_factor_fit <- function(data, ordered, cutoffs) {
  unclear <- function(why) list(measures = NULL, pass = NA, reason = why)
  if (!requireNamespace("lavaan", quietly = TRUE)) {
    return(unclear("Install lavaan to check how well one factor fits."))
  }
  names(data) <- paste0("item", seq_along(data))
  model <- paste("f =~", paste(names(data), collapse = " + "))
  # Robust versions, because the usual ones miss poor fit with ordered items.
  suffix <- if (ordered) ".robust" else ""
  short <- length(data) <= 5
  wanted <- c(cfi = paste0("cfi", suffix),
              if (short) c(srmr = "srmr") else c(rmsea = paste0("rmsea", suffix)))
  measures <- tryCatch(suppressWarnings({
    fit <- if (ordered) lavaan::cfa(model, data, std.lv = TRUE, ordered = TRUE)
      else lavaan::cfa(model, data, std.lv = TRUE)
    if (!lavaan::lavInspect(fit, "converged")) stop("not converged")
    stats::setNames(as.numeric(lavaan::fitMeasures(fit, wanted)), names(wanted))
  }), error = function(e) NULL)
  if (is.null(measures) || anyNA(measures)) {
    return(unclear("How well one factor fits could not be worked out."))
  }
  ok <- c(measures[["cfi"]] >= cutoffs$cfi, measures[[2]] <= cutoffs[[names(wanted)[2]]])
  list(measures = measures, pass = all(ok), reason = paste0(
    "A one-factor model ", if (all(ok)) "fits" else "does not fit", " well enough (CFI ",
    formatC(measures[["cfi"]], format = "f", digits = 3), ", needs ", cutoffs$cfi, " or higher; ",
    toupper(names(wanted)[2]), " ", formatC(measures[[2]], format = "f", digits = 3), ", needs ",
    cutoffs[[names(wanted)[2]]], " or lower)."
  ))
}

#' Check whether unequal loadings matter
#'
#' Loadings count as similar when alpha and omega are close. Both come from
#' semTools and the same rows. Longer scales pass more easily, so passing means
#' that unequal loadings don't matter here, not that the loadings are equal.
#'
#' @inheritParams check_one_factor
#' @param cutoff The largest gap between alpha and omega that counts as similar.
#'   This is separate from the tolerance for comparing packages.
#' @return A list with `alpha`, `omega`, `gap` and `similar`. `similar` is `NA`
#'   if semTools gives no result.
#' @examplesIf requireNamespace("semTools", quietly = TRUE)
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' check_similar_loadings(d)$similar
#' @export
check_similar_loadings <- function(data, cutoff = 0.01) {
  alpha <- run_engine("semTools", "alpha", data)$estimate
  omega <- run_engine("semTools", "omega", data)$estimate
  gap <- abs(omega - alpha)
  list(alpha = alpha, omega = omega, gap = gap, similar = within_tolerance(gap, cutoff))
}

# Remembers the user's own random state and returns a function that puts it back.
keep_random_state <- function() {
  had <- exists(".Random.seed", globalenv(), inherits = FALSE)
  if (had) old <- get(".Random.seed", globalenv())
  function() {
    if (had) assign(".Random.seed", old, globalenv())
    else if (exists(".Random.seed", globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
  }
}
