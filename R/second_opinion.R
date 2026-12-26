# What each choice of coefficient asks the packages to do.
coefficient_choices <- list(
  alpha = list(label = "Alpha", coefficient = "alpha", settings = list()),
  omega = list(label = "Omega", coefficient = "omega", settings = list()),
  ordinal_alpha = list(label = "Ordinal alpha", coefficient = "alpha", settings = list(items_as = "ordered")),
  categorical_omega = list(label = "Categorical omega", coefficient = "omega", settings = list(items_as = "ordered")),
  # Only psych has this one, so it is suggested but can't be compared.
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
#' @param packages Two or three of `"psych"`, `"semTools"`, `"MBESS"`, `"ltm"`
#'   and `"coefficientalpha"`.
#' @param answers Your answers to the checklist, if you have them. See
#'   [advise()]. You can also add them later with [answer_checklist()].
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
                           cutoffs = list(), seed = 2026) {
  answers <- check_answers(answers)
  check_tolerance(tolerance)
  coefficient <- match.arg(coefficient, setdiff(names(coefficient_choices), "omega_hierarchical"),
                           several.ok = TRUE)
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
  results <- lapply(stats::setNames(coefficient, coefficient), function(k) {
    choice <- coefficient_choices[[k]]
    lapply(packages[able[, k]], run_engine, coefficient = choice$coefficient,
           data = prepared$items, settings = choice$settings)
  })
  comparisons <- lapply(results, compare_results, tolerance = tolerance)
  checks <- list(
    one_factor = check_one_factor(prepared$items, has_few_options(prepared), cutoffs, seed),
    similar_loadings = check_similar_loadings(prepared$items)
  )
  structure(list(
    inputs = list(items = column_names(data, items), coefficient = coefficient, packages = packages,
                  reverse = column_names(data, reverse), range = range, cutoffs = cutoffs, seed = seed),
    checks = checks, advice = advise(prepared, checks, answers, tolerance),
    data = prepared, tolerance = tolerance, results = results, comparisons = comparisons,
    explanations = lapply(comparisons, explain_differences, data = prepared$items),
    skipped = as.character(skipped)
  ), class = "second_opinion")
}

can_run <- function(engine, choice) {
  choice <- coefficient_choices[[choice]]
  s <- engine_settings(engine, choice$coefficient)
  if (!nrow(s)) return(FALSE)
  all(vapply(names(choice$settings), function(n) {
    choice$settings[[n]] %in% strsplit(s$allowed[s$setting == n], "|", fixed = TRUE)[[1]]
  }, NA))
}

