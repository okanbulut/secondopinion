#' Ask packages how many factors to use
#'
#' Runs parallel analysis in psych and EFAtools. It compares the eigenvalues of
#' your items with those of random data, and keeps factors that do better than
#' chance. Both packages do this for factors and for components.
#'
#' No method always finds the right number. Use the answer as a starting point,
#' and prefer a number whose factors make sense to you.
#'
#' @inheritParams prepare_data
#' @param seed Random seed. Your own random state is left as it was.
#' @return A list of class `so_factor_count`. `factors` is the suggested number,
#'   or `NA` when the packages disagree. `counts` has the number from each
#'   package, and `sentence` says why they differ.
#' @seealso [second_opinion_efa()]
#' @examplesIf requireNamespace("psych", quietly = TRUE)
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' suggest_factors(d, 1:6)
#' @export
suggest_factors <- function(data, items, reverse = NULL, range = NULL, seed = 2026) {
  prepared <- prepare_data(data, items, reverse, range)
  runs <- lapply(count_engines, run_count, data = prepared$items, seed = seed)
  names(runs) <- names(count_engines)
  ok <- Filter(function(r) r$status == "ok", runs)
  counts <- do.call(rbind, c(list(matrix(integer(), 0, 2, dimnames = list(NULL, names(count_words)))),
                             lapply(ok, `[[`, "counts")))
  all <- unique(as.vector(counts))
  most <- most_factors(length(prepared$items))
  structure(list(
    data = prepared, results = runs, counts = counts, most = most,
    agree = if (length(ok) > 1) length(all) == 1 else NA,
    factors = if (length(all) == 1) all else NA_integer_,
    sentence = if (length(ok) > 1) explain_counts(ok, prepared$items, seed)
  ), class = "so_factor_count")
}

count_words <- c(factors = "Based on factors", components = "Based on components")

# Each function gives the lines for one run. The last line gives both counts.
# rule and datasets are what the packages do differently.
count_engines <- list(
  psych = list(
    needs = "psych", rule = "percentile", datasets = 20,
    code = function(rule, datasets) {
      list(bquote(fit <- psych::fa.parallel(items, plot = FALSE, n.iter = .(datasets))),
           quote(c(fit$nfact, fit$ncomp)))
    }
  ),
  EFAtools = list(
    needs = "EFAtools", rule = "means", datasets = 1000,
    code = function(rule, datasets) {
      list(bquote(fit <- EFAtools::PARALLEL(items, eigen_type = c("EFA", "PCA"), n_datasets = .(datasets),
                                            decision_rule = .(rule))),
           quote(fit$n_factors[c("EFA", "PCA")]))
    }
  )
)

run_count <- function(engine, data, seed, rule = engine$rule, datasets = engine$datasets) {
  name <- engine$needs
  lines <- engine$code(rule, datasets)
  names(data) <- paste0("item", seq_along(data))
  done <- if (requireNamespace(name, quietly = TRUE)) with_fixed_seed(seed, evaluate_lines(lines, data, size = 2))
    else list(value = c(NA, NA), message = paste0("Install ", name, " to use this package."))
  ok <- all(is.finite(done$value))
  list(engine = name, status = if (ok) "ok" else "no_result", message = done$message, version = engine_version(name),
       counts = if (ok) stats::setNames(as.integer(done$value), names(count_words)), call = lines_text(lines))
}

# Reruns EFAtools the way psych does it, to see whether that settles it.
explain_counts <- function(ok, data, seed) {
  a <- ok$psych$counts
  b <- ok$EFAtools$counts
  if (identical(a, b)) return(NULL)
  strict <- run_count(count_engines$EFAtools, data, seed, rule = "percentile")
  opening <- paste("EFAtools keeps a factor when it beats the average of random data,",
                   "while psych asks it to beat 95% of random data.")
  if (strict$status == "ok" && identical(strict$counts, a)) return(paste(opening, "With that matched, they agree."))
  more <- run_count(count_engines$psych, data, seed, datasets = 1000)
  if (strict$status == "ok" && more$status == "ok" && identical(strict$counts, more$counts)) {
    return(paste(opening, "psych also uses 20 random datasets, while EFAtools uses 1000. With both matched, they agree."))
  }
  "We did not find the reason. Matching the rule and the number of random datasets did not bring them together."
}

describe_count <- function(x) {
  all <- sort(unique(as.vector(x$counts)))
  failed <- Filter(function(r) r$status != "ok", x$results)
  list(
    title = if (!length(all)) "No package could suggest a number of factors."
      else if (length(all) == 1) paste0("Suggested number of factors: ", all, ".")
      else paste0("The suggestions differ: ", paste(all, collapse = " or "), " factors."),
    lines = c(
      if (length(all) > 1) "Try each number, and prefer the one whose factors make sense to you.",
      if (0 %in% all) "Zero means that the items have no more in common than random data.",
      x$sentence,
      if (is.null(x$sentence) && length(all) > 1 && nrow(x$counts) > 1) {
        "The packages agree with each other. The number depends on whether you count factors or components."
      },
      if (any(all > x$most)) paste0("Your ", length(x$data$items), " items can support at most ", x$most, " here."),
      vapply(failed, function(r) paste0("No result from ", r$engine, ": ", r$message), "", USE.NAMES = FALSE),
      "This is parallel analysis. No method always finds the right number."
    ),
    table = if (nrow(x$counts)) data.frame(Method = unname(count_words), t(x$counts), check.names = FALSE, row.names = NULL)
  )
}

#' @export
print.so_factor_count <- function(x, ...) {
  d <- describe_count(x)
  say(d$title)
  if (!is.null(d$table)) print(d$table, row.names = FALSE)
  for (line in d$lines) say(line)
  invisible(x)
}
