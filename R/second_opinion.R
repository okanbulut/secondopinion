# What each choice of coefficient asks the packages to do.
coefficient_choices <- list(
  alpha = list(label = "Alpha", coefficient = "alpha", settings = list()),
  omega = list(label = "Omega", coefficient = "omega", settings = list()),
  ordinal_alpha = list(label = "Ordinal alpha", coefficient = "alpha", settings = list(items_as = "ordered")),
  categorical_omega = list(label = "Categorical omega", coefficient = "omega", settings = list(items_as = "ordered")),
  # semTools needs to know the subscales for this one. psych can find groups itself.
  omega_hierarchical = list(label = "Omega hierarchical", coefficient = "omega_hierarchical", settings = list())
)

#' Run one reliability analysis through several packages
#'
#' Runs each package with its own defaults on the same complete rows, says
#' whether the results agree, explains any difference and suggests a coefficient
#' for your data. In the comparison, items are treated as numbers unless you ask for
#' ordinal alpha or categorical omega.
#'
#' @inheritParams prepare_data
#' @inheritParams compare_results
#' @param coefficient One or more of `"alpha"`, `"omega"`, `"ordinal_alpha"` and
#'   `"categorical_omega"`.
#'   `"omega_hierarchical"` also works when you give `subscales`.
#' @param packages Two or three of `"psych"`, `"semTools"`, `"MBESS"`, `"ltm"`
#'   and `"coefficientalpha"`.
#' @param answers Your answers to the checklist, if you have them. See
#'   [advise()]. You can also add them later with [answer_checklist()].
#' @param subscales A named list with the items of each subscale, such as
#'   `list(worry = 1:4, tension = 5:8)`. Each subscale also gets its own
#'   comparison, in `x$subscales`. Each needs at least 3 items.
#' @param intervals Whether to compare 95% confidence intervals too. They exist
#'   for alpha and omega.
#' @param cutoffs,seed Passed to [check_one_factor()].
#' @return An object of class `second_opinion`. Print it to see the comparison.
#' @seealso [debated_points] for the choices experts disagree on, and
#'   [report_html()] to save the result.
#' @examples
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' if (all(engine_info()$installed)) {
#'   second_opinion(d, items = 1:6, coefficient = "alpha",
#'                  packages = c("psych", "ltm", "coefficientalpha"))
#' }
#' @export
second_opinion <- function(data, items, coefficient = c("alpha", "omega"),
                           packages = c("psych", "semTools", "MBESS"),
                           reverse = NULL, range = NULL, tolerance = 0.01, answers = list(),
                           cutoffs = list(), seed = 2026, subscales = NULL, intervals = TRUE) {
  answers <- check_answers(answers)
  check_tolerance(tolerance)
  coefficient <- match.arg(coefficient, names(coefficient_choices), several.ok = TRUE)
  items <- column_names(data, items)
  reverse <- column_names(data, reverse)
  subscales <- check_subscales(data, subscales, items)
  if ("omega_hierarchical" %in% coefficient && is.null(subscales)) {
    stop("Omega hierarchical needs your subscales. Give at least two.", call. = FALSE)
  }
  packages <- unique(packages)
  for (p in packages) check_engine(p)
  if (!length(packages) %in% 2:3) stop("Choose two or three packages.", call. = FALSE)

  able <- outer(packages, coefficient, Vectorize(can_run))
  dimnames(able) <- list(packages, coefficient)
  none <- function(p, k) paste0(p, " has no ", tolower(coefficient_choices[[k]]$label), ".")
  for (p in packages[!rowSums(able)]) stop(none(p, coefficient[1]), call. = FALSE)
  skipped <- unlist(lapply(coefficient, function(k) {
    vapply(packages[!able[, k]], none, "", k = k, USE.NAMES = FALSE)
  }))

  prepared <- prepare_data(data, items, reverse, range)
  if (!is.null(subscales)) prepared$groups <- lapply(subscales, match, items)
  results <- lapply(stats::setNames(coefficient, coefficient), function(k) {
    choice <- coefficient_choices[[k]]
    lapply(packages[able[, k]], run_engine, coefficient = choice$coefficient,
           data = prepared$items, settings = group_settings(k, choice$settings, prepared$groups),
           groups = prepared$groups)
  })
  comparisons <- lapply(results, compare_results, tolerance = tolerance)
  checks <- list(
    one_factor = check_one_factor(prepared$items, has_few_options(prepared), cutoffs, seed),
    similar_loadings = check_similar_loadings(prepared$items)
  )
  structure(list(
    inputs = list(items = items, coefficient = coefficient, packages = packages,
                  reverse = reverse, range = range, cutoffs = cutoffs, seed = seed,
                  subscales = subscales, intervals = intervals),
    checks = checks, advice = advise(prepared, checks, answers, tolerance),
    data = prepared, tolerance = tolerance, results = results, comparisons = comparisons,
    explanations = lapply(comparisons, explain_differences, data = prepared$items, groups = prepared$groups),
    intervals = if (intervals) lapply(results, find_intervals, data = prepared$items, tolerance = tolerance),
    subscales = compare_subscales(subscales, data, coefficient, packages, reverse, range, tolerance, answers,
                                  cutoffs, seed, intervals),
    skipped = as.character(skipped)
  ), class = "second_opinion")
}

# One group factor for each subscale.
group_settings <- function(choice, settings, groups) {
  if (choice == "omega_hierarchical" && length(groups)) settings$group_factors <- as.character(length(groups))
  settings
}

check_subscales <- function(data, subscales, items) {
  if (!length(subscales)) return(NULL)
  if (!is.list(subscales) || is.null(names(subscales)) || any(!nzchar(names(subscales))) ||
      anyDuplicated(names(subscales))) {
    stop("`subscales` must be a list with a different name for each subscale.", call. = FALSE)
  }
  if (!length(subscales) %in% 2:8) stop("Give between 2 and 8 subscales.", call. = FALSE)
  subscales <- lapply(subscales, column_names, data = data)
  small <- names(subscales)[lengths(subscales) < 3]
  if (length(small)) stop("Each subscale needs at least 3 items. Too few in: ", list_names(small), ".", call. = FALSE)
  used <- unlist(subscales)
  if (length(extra <- setdiff(used, items))) {
    stop("Subscale items must be among the chosen items: ", list_names(extra), ".", call. = FALSE)
  }
  if (anyDuplicated(used)) {
    stop("These items are in more than one subscale: ", list_names(unique(used[duplicated(used)])), ".", call. = FALSE)
  }
  subscales
}

# Runs the same comparison for each subscale, on its own complete rows.
compare_subscales <- function(subscales, data, coefficient, packages, reverse, range, tolerance, answers,
                              cutoffs, seed, intervals) {
  coefficient <- setdiff(coefficient, "omega_hierarchical")
  # The answers about the whole scale don't apply to a part of it.
  answers <- answers[intersect(names(answers), c("ordered", "reversed_ok"))]
  usable <- Filter(function(p) any(vapply(coefficient, can_run, NA, engine = p)), packages)
  if (is.null(subscales) || length(usable) < 2) return(NULL)
  lapply(stats::setNames(names(subscales), names(subscales)), function(n) {
    tryCatch(
      second_opinion(data, subscales[[n]], coefficient, usable, intersect(subscales[[n]], reverse), range,
                     tolerance, answers, cutoffs, seed, intervals = intervals),
      error = function(e) stop("Subscale ", n, ": ", conditionMessage(e), call. = FALSE)
    )
  })
}

can_run <- function(engine, choice) {
  choice <- coefficient_choices[[choice]]
  s <- engine_settings(engine, choice$coefficient)
  if (!nrow(s)) return(FALSE)
  all(vapply(names(choice$settings), function(n) {
    choice$settings[[n]] %in% strsplit(s$allowed[s$setting == n], "|", fixed = TRUE)[[1]]
  }, NA))
}

