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

#' @export
print.second_opinion <- function(x, ...) {
  d <- x$data
  show <- function(v) format_value(v, x$tolerance)
  say <- function(...) cat(strwrap(paste0(...), width = 78, exdent = 2), sep = "\n")

  cat("Second opinion: ", length(d$items), " items, ", d$n_used, " people\n", sep = "")
  dropped <- d$n_total - d$n_used
  if (dropped) say(dropped, " of ", d$n_total, " rows dropped because an answer was missing.")
  if (d$n_used < 50) say("With so few people, these results are unstable.")
  if (length(d$negative_items)) {
    say("These items run against the rest and may need reversing: ", list_names(d$negative_items), ".")
  }
  for (note in d$notes) say(note)

  for (k in names(x$results)) {
    results <- x$results[[k]]
    comparison <- x$comparisons[[k]]
    cat("\n", coefficient_choices[[k]]$label, "\n", sep = "")
    for (r in results) {
      value <- if (r$status == "ok") show(r$estimate) else paste("No result:", r$message)
      cat("  ", formatC(r$engine, width = -18), value, "\n", sep = "")
    }
    if (is.na(comparison$agree)) {
      say("Fewer than two packages gave a result, so there is no second opinion here.")
    } else if (comparison$agree) {
      say("These agree. The largest gap is ", show(comparison$largest_gap), ".")
    } else {
      say("These differ by more than ", format(x$tolerance, scientific = FALSE),
          ". The largest gap is ", show(comparison$largest_gap), ".")
    }
    ok <- Filter(function(r) r$status == "ok", results)
    why <- x$explanations[[k]]
    for (i in seq_len(NROW(why))) {
      say("- ", why$engine_a[i], " and ", why$engine_b[i], ": ", why$label[i], ". ", why$sentence[i])
    }
    if (isTRUE(comparison$agree) && length(unique(vapply(ok, `[[`, "", "definition"))) > 1) {
      say("These packages don't define this coefficient the same way.")
    }
    shared <- intersect(vapply(ok, `[[`, "", "engine"), c("semTools", "MBESS", "coefficientalpha"))
    if (isTRUE(comparison$agree) && length(shared) > 1) {
      say(paste(shared, collapse = " and "),
          " share code (the lavaan package), so they are not fully independent.")
    }
    if (k == "ordinal_alpha") {
      say("Ordinal alpha describes hypothetical continuous answers, not the scores you have. ",
          "Chalmers (2018) argues against routine use. Zumbo and Kroc (2019) defend it.")
    }
  }
  if (length(x$skipped)) {
    cat("\n")
    for (s in x$skipped) say(s)
  }

  if (!is.null(x$advice)) {
    cat("\n")
    print(x$advice)
  }

  all <- unlist(unname(x$results), recursive = FALSE)
  all <- all[!duplicated(vapply(all, `[[`, "", "engine"))]
  all <- Filter(function(r) !is.na(r$version), all)
  cat("\n")
  say("Versions: ", list_names(vapply(all, function(r) paste(r$engine, r$version), "")), ".")
  tested <- settings_table()
  untested <- Filter(function(r) {
    r$version != tested$tested_version[match(r$engine, tested$engine)]
  }, all)
  if (length(untested)) {
    say("We have not tested these versions: ",
        list_names(vapply(untested, function(r) paste(r$engine, r$version), "")), ".")
  }
  cat("Agreement is not proof. Packages can share the same mistake.\n")
  invisible(x)
}
