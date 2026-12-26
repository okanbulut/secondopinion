#' Run one confirmatory factor analysis through several packages
#'
#' You say which items belong to each factor. Each package fits that model to
#' the same complete rows with its own defaults. The factors are allowed to
#' correlate, and each item belongs to one factor.
#'
#' Standardized loadings, correlations between factors, CFI, RMSEA and SRMR
#' agree when the largest gap is within `tolerance`. Chi-square has no fixed
#' scale, so its gap is compared with the larger value: a tolerance of .01 means
#' 1%. Degrees of freedom must be the same.
#'
#' @inheritParams prepare_data
#' @inheritParams compare_results
#' @param factors A named list with the items of each factor, such as
#'   `list(verbal = 1:4, speed = 5:8)`.
#' @param packages Two or three of `"lavaan"`, `"sem"` and `"OpenMx"`.
#' @param items_as `"numbers"`, or `"ordered"` for ordered categories. sem has
#'   no method of its own for ordered categories.
#' @param answers Your answers to the checklist, if you have them. You can also
#'   add them later with [answer_checklist()].
#'   * `ordered`: Are the items ordered categories? `"yes"` or `"no"`.
#'   * `know_groups`: Did you know which items go together before you saw these
#'     data? `"yes"` or `"no"`.
#'   * `same_people`: Did you use the same people to build the scale? `"yes"` or
#'     `"no"`.
#' @param cutoffs Fit cutoffs to change: `cfi` (at least), `rmsea` and `srmr`
#'   (at most). The defaults, .95, .06 and .08, are common but debated.
#' @return An object of class `second_opinion_cfa`. Print it to see the
#'   comparison. `x$results` holds the fit, loadings and correlations from each
#'   package, and the R code that gave them.
#' @examplesIf all(c(requireNamespace("lavaan", quietly = TRUE), requireNamespace("sem", quietly = TRUE)))
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' second_opinion_cfa(d, factors = list(first = 1:3, second = 4:6))
#' @export
second_opinion_cfa <- function(data, factors, packages = c("lavaan", "sem"), items_as = c("numbers", "ordered"),
                               reverse = NULL, range = NULL, tolerance = 0.01, answers = list(),
                               cutoffs = list()) {
  answers <- check_answers(answers, cfa_checklist)
  check_tolerance(tolerance)
  items_as <- match.arg(items_as)
  cutoffs <- merge_cutoffs(cutoffs)
  factors <- check_factors(data, factors)
  reverse <- column_names(data, reverse)
  packages <- unique(packages)
  if (length(bad <- setdiff(packages, names(cfa_engines())))) {
    stop("Second Opinion does not compare confirmatory factor analysis in ", list_names(bad), ". Choose from ",
         list_names(names(cfa_engines())), ".", call. = FALSE)
  }
  if (!length(packages) %in% 2:3) stop("Choose two or three packages.", call. = FALSE)
  unable <- Filter(function(p) !items_as %in% cfa_allowed(p, "items_as"), packages)
  if (length(unable)) {
    stop(list_names(unable), " has no method of its own for ordered categories. Use lavaan and OpenMx.", call. = FALSE)
  }

  prepared <- prepare_data(data, unlist(factors, use.names = FALSE), reverse, range)
  if (items_as == "ordered" && max(prepared$n_options) > 10) {
    stop("These items have more than 10 different answers: ",
         list_names(names(prepared$items)[prepared$n_options > 10]), ". Treat them as numbers.", call. = FALSE)
  }
  prepared$groups <- lapply(factors, match, names(prepared$items))
  results <- lapply(stats::setNames(packages, packages), run_cfa, data = prepared$items,
                    groups = prepared$groups, settings = list(items_as = items_as))
  comparison <- compare_cfa(results, tolerance)
  x <- structure(list(
    inputs = list(factors = factors, packages = packages, items_as = items_as, reverse = reverse,
                  range = range, cutoffs = cutoffs),
    data = prepared, tolerance = tolerance, results = results, comparison = comparison,
    explanations = explain_cfa(comparison, results, prepared, tolerance)
  ), class = "second_opinion_cfa")
  update_advice(x, answers)
}

check_factors <- function(data, factors) {
  if (!is.list(factors) || !length(factors) || is.null(names(factors)) || any(!nzchar(names(factors))) ||
      anyDuplicated(names(factors))) {
    stop("`factors` must be a list with a different name for each factor, such as list(verbal = 1:4, speed = 5:8).",
         call. = FALSE)
  }
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  if (length(factors) > 8) stop("Give no more than 8 factors.", call. = FALSE)
  factors <- lapply(factors, column_names, data = data)
  # With one factor, two items can't settle the loadings.
  fewest <- if (length(factors) == 1) 3 else 2
  if (length(small <- names(factors)[lengths(factors) < fewest])) {
    stop("Each factor needs at least ", fewest, " items. Too few in: ", list_names(small), ".", call. = FALSE)
  }
  used <- unlist(factors)
  if (anyDuplicated(used)) {
    stop("These items are in more than one factor: ", list_names(unique(used[duplicated(used)])), ".", call. = FALSE)
  }
  factors
}

cfa_words <- c(loadings = "Loadings", correlations = "Correlations between factors", chisq = "Chi-square",
               df = "Degrees of freedom", cfi = "CFI", rmsea = "RMSEA", srmr = "SRMR")

# The numbers behind one line of the comparison. Loadings fixed at zero are left out.
cfa_values <- function(result, measure) {
  switch(measure,
    loadings = result$loadings[result$loadings != 0],
    correlations = result$correlations[lower.tri(result$correlations)],
    result$fit[[measure]]
  )
}

cfa_gap <- function(a, b, measure) {
  a <- cfa_values(a, measure)
  b <- cfa_values(b, measure)
  if (!length(a) || length(a) != length(b)) return(NA_real_)
  gap <- max(abs(a - b))
  # Chi-square has no fixed scale, so its gap is a share of the larger value.
  # Values below 1 are too small for a share to mean anything.
  if (measure == "chisq") gap / max(a, b, 1) else gap
}

cfa_agrees <- function(gap, measure, tolerance) within_tolerance(gap, if (measure == "df") 0 else tolerance)

compare_cfa <- function(results, tolerance) {
  ok <- names(Filter(function(r) r$status == "ok", results))
  index <- if (length(ok) > 1) utils::combn(ok, 2) else matrix(character(), 2, 0)
  pairs <- expand.grid(pair = seq_len(ncol(index)), measure = names(cfa_words), stringsAsFactors = FALSE)
  pairs <- data.frame(measure = pairs$measure, engine_a = index[1, pairs$pair], engine_b = index[2, pairs$pair])
  pairs$gap <- vapply(seq_len(nrow(pairs)), function(i) {
    cfa_gap(results[[pairs$engine_a[i]]], results[[pairs$engine_b[i]]], pairs$measure[i])
  }, 1)
  pairs$agree <- cfa_agrees(pairs$gap, "", tolerance)
  exact <- pairs$measure == "df"
  pairs$agree[exact] <- cfa_agrees(pairs$gap[exact], "df", tolerance)
  # A result that only one package gives can't be compared.
  pairs <- pairs[!is.na(pairs$gap), ]
  rownames(pairs) <- NULL
  list(agree = if (nrow(pairs)) all(pairs$agree) else NA, pairs = pairs)
}

# Reruns each pair that differs with one setting matched at a time.
explain_cfa <- function(comparison, results, data, tolerance) {
  differ <- comparison$pairs[!comparison$pairs$agree, ]
  rows <- lapply(unique(paste(differ$engine_a, differ$engine_b)), function(p) {
    these <- differ[paste(differ$engine_a, differ$engine_b) == p, ]
    explain_cfa_pair(results[[these$engine_a[1]]], results[[these$engine_b[1]]], these$measure, data, tolerance)
  })
  do.call(rbind, rows)
}

explain_cfa_pair <- function(a, b, measures, data, tolerance) {
  left <- measures
  sentences <- character()
  causes <- character()
  for (setting in differing_settings(a, b)) {
    for (value in intersect(cfa_allowed(a$engine, setting), cfa_allowed(b$engine, setting))) {
      if (!length(left)) break
      changes <- stats::setNames(list(value), setting)
      rerun <- function(r) run_cfa(r$engine, data$items, data$groups, utils::modifyList(r$settings, changes))
      new_a <- rerun(a)
      new_b <- rerun(b)
      if (new_a$status != "ok" || new_b$status != "ok") next
      closed <- Filter(function(m) isTRUE(cfa_agrees(cfa_gap(new_a, new_b, m), m, tolerance)), left)
      if (!length(closed)) next
      left <- setdiff(left, closed)
      causes <- c(causes, setting)
      show <- function(r) paste(r$engine, "gives", format_measure(cfa_values(r, closed[1]), closed[1], tolerance))
      sentences <- c(sentences, contrast(a, b, setting), if (closed[1] %in% cfa_measures) {
        paste0("With that matched, ", show(new_a), " and ", show(new_b), " for ", in_sentence(closed[1]), ".")
      } else {
        paste0("With that matched, the ", in_sentence(closed[1]), " agree.")
      })
    }
  }
  if (length(left)) {
    sentences <- c(sentences, paste0("We did not find the reason for the gap in ", list_names(in_sentence(left)), "."))
  }
  data.frame(engine_a = a$engine, engine_b = b$engine, measures = list_names(measures),
             label = if (length(causes)) "Different setting" else "Unexplained",
             cause = if (length(causes)) paste(unique(causes), collapse = " and ") else NA_character_,
             sentence = paste(sentences, collapse = " "))
}

in_sentence <- function(measure) {
  words <- cfa_words[measure]
  unname(ifelse(measure %in% c("cfi", "rmsea", "srmr"), words, tolower(words)))
}

format_measure <- function(v, measure, tolerance) {
  if (is.na(v)) return("not given")
  if (measure == "df") return(format(v))
  if (measure == "chisq") return(formatC(v, format = "f", digits = digits_for(tolerance) - 1))
  format_value(v, tolerance)
}
