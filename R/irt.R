#' Run one item response model through several packages
#'
#' Fits the same model in each package with that package's own defaults. The
#' packages report results on different scales, so everything is first put on
#' one: the trait has an average of 0 and a spread of 1. eRm does not estimate
#' the spread, so its difficulties are compared with their average set to 0.
#'
#' Results agree when the largest gap in slopes, difficulties, guessing values,
#' standard errors and people's scores is within `tolerance`. The gap in
#' log-likelihood may be 10 times as large, because it has no fixed scale.
#'
#' @inheritParams prepare_data
#' @inheritParams compare_results
#' @param model For right or wrong items: `"Rasch"`, `"2PL"` or `"3PL"` (with
#'   guessing). For ordered answers: `"GRM"` (graded response), `"PCM"` (partial
#'   credit) or `"GPCM"` (generalized partial credit). `NULL` picks a first
#'   guess from the data.
#' @param packages Two or three of `"mirt"`, `"TAM"`, `"ltm"` and `"eRm"`. TAM
#'   has no GRM and is not compared for the 3PL. eRm has only Rasch and PCM.
#' @param key The right answers for a multiple choice test, one for each item
#'   and in the same order, such as `c("B", "A", "D")`. Every other answer
#'   counts as wrong, and a missing answer stays missing.
#' @param answers Your answers to the checklist, if you have them. You can also
#'   add them later with [answer_checklist()].
#'   * `right_wrong`: Are these right or wrong items? `"yes"` or `"no"`.
#'   * `guessing`: Can people get an item right by guessing? `"yes"` or `"no"`.
#'   * `same_weight`: Should every item count the same in the score? `"yes"` or
#'     `"no"`.
#'   * `one_thing`: Do the items measure one thing? `"yes"`, `"no"` or
#'     `"not_sure"`.
#' @return An object of class `second_opinion_irt`. Print it to see the
#'   comparison.
#' @examplesIf all(c(requireNamespace("TAM", quietly = TRUE), requireNamespace("ltm", quietly = TRUE)))
#' d <- read_data(system.file("extdata", "example-test.csv", package = "secondopinion"))
#' second_opinion_irt(d, items = 1:8, model = "2PL", packages = c("TAM", "ltm"))
#' @export
second_opinion_irt <- function(data, items, model = NULL, packages = c("mirt", "TAM", "ltm"), key = NULL,
                               reverse = NULL, range = NULL, tolerance = 0.01, answers = list()) {
  answers <- check_answers(answers, irt_checklist)
  check_tolerance(tolerance)
  items <- column_names(data, items)
  if (!is.null(key)) data <- score_answers(data, items, key)
  prepared <- prepare_data(data, items, reverse, range)
  if (is.null(model)) {
    model <- guess_model(prepared)
    # TAM has no graded response model, so the usual packages need a change.
    if (missing(packages)) packages <- Filter(function(p) irt_can(p, model), packages)
  }
  model <- match.arg(model, irt_models)
  packages <- unique(packages)
  if (length(bad <- setdiff(packages, names(irt_engines())))) {
    stop("Second Opinion does not compare item response theory in ", list_names(bad), ". Choose from ",
         list_names(names(irt_engines())), ".", call. = FALSE)
  }
  if (length(unable <- Filter(function(p) !irt_can(p, model), packages))) {
    able <- Filter(function(p) irt_can(p, model), names(irt_engines()))
    stop(list_names(unable), " is not compared for the ", model, " model. Choose from ", list_names(able), ".", call. = FALSE)
  }
  if (!length(packages) %in% 2:3) stop("Choose two or three packages.", call. = FALSE)
  check_irt_items(prepared$items, model)

  results <- lapply(stats::setNames(packages, packages), run_irt, data = prepared$items, model = model)
  comparison <- compare_irt(results, model, tolerance)
  x <- structure(list(
    inputs = list(items = items, model = model, packages = packages, key = key,
                  reverse = column_names(data, reverse), range = range),
    data = prepared, tolerance = tolerance, results = results, comparison = comparison,
    explanations = explain_irt(comparison, results, prepared$items, model, tolerance)
  ), class = "second_opinion_irt")
  update_advice(x, answers)
}

score_answers <- function(data, items, key) {
  key <- trimws(as.character(key))
  if (length(key) != length(items) || anyNA(key) || !all(nzchar(key))) {
    stop("The answer key must have one right answer for each item. There are ", length(items), " items and ",
         sum(nzchar(key) & !is.na(key)), " answers.", call. = FALSE)
  }
  found <- Map(function(v, right) {
    v <- trimws(as.character(v))
    v[!nzchar(v)] <- NA
    as.numeric(toupper(v) == toupper(right))
  }, data[items], key)
  never <- !vapply(found, function(v) any(v == 1, na.rm = TRUE), NA)
  if (any(never)) {
    stop("Nobody gave the right answer in the key to: ", list_names(items[never]), ". Check the key and the order of the items.",
         call. = FALSE)
  }
  data[items] <- found
  data
}

check_irt_items <- function(items, model) {
  options <- vapply(items, function(v) length(unique(v)), 1L)
  if (model %in% binary_models && any(options != 2)) {
    stop("The ", model, " model needs items scored as right or wrong, with two different values. These have more: ",
         list_names(names(items)[options != 2]), ". Give the answer key, or choose a model for ordered answers.", call. = FALSE)
  }
  if (!model %in% binary_models && all(options == 2)) {
    stop("These items have only two different answers. Choose Rasch, 2PL or 3PL.", call. = FALSE)
  }
  if (any(options > 10)) {
    stop("These items have more than 10 different answers: ", list_names(names(items)[options > 10]),
         ". These models need items with fewer.", call. = FALSE)
  }
}

irt_words <- c(difficulty = "Difficulties", centred = "Difficulties, average set to 0", slope = "Slopes",
               guessing = "Guessing values", se_slope = "Standard errors of slopes",
               se_difficulty = "Standard errors of difficulties", scores = "People's scores",
               loglik = "Log-likelihood", n_parameters = "Number of estimated values")
irt_parts <- list(model = c("difficulty", "centred", "slope", "guessing", "loglik", "n_parameters"),
                  errors = c("se_slope", "se_difficulty"), scores = "scores")

# The gap in each result that both packages give, and whether it is small.
compare_irt_pair <- function(a, b, model, tolerance) {
  gap <- function(u, v) if (length(u) && length(v)) {
    d <- abs(u - v)
    if (all(is.na(d))) NA_real_ else max(d, na.rm = TRUE)
  }
  shared <- !is.null(a$steps) && !is.null(b$steps)
  gaps <- unlist(list(
    difficulty = if (shared) gap(a$steps, b$steps), centred = if (!shared) gap(a$centred, b$centred),
    slope = gap(a$slope, b$slope), guessing = gap(a$guessing, b$guessing),
    se_slope = gap(a$se$slope, b$se$slope), se_difficulty = gap(a$se$difficulty, b$se$difficulty),
    scores = gap(a$scores, b$scores), loglik = gap(a$loglik, b$loglik), n_parameters = gap(a$n_parameters, b$n_parameters)
  ))
  limit <- ifelse(names(gaps) == "loglik", 10 * tolerance, ifelse(names(gaps) == "n_parameters", 0, tolerance))
  close <- stats::setNames(within_tolerance(gaps, limit), names(gaps))
  curves <- if (shared) apply(abs(irt_curves(a, model) - irt_curves(b, model)), 2, max)
  list(gaps = gaps, close = close, agree = all(close, na.rm = TRUE), curves = curves)
}

compare_irt <- function(results, model, tolerance) {
  ok <- names(Filter(function(r) r$status == "ok", results))
  index <- if (length(ok) > 1) utils::combn(ok, 2, simplify = FALSE) else list()
  pairs <- lapply(index, function(p) {
    c(list(engine_a = p[1], engine_b = p[2]), compare_irt_pair(results[[p[1]]], results[[p[2]]], model, tolerance))
  })
  list(agree = if (length(pairs)) all(vapply(pairs, `[[`, NA, "agree")) else NA, pairs = pairs)
}

explain_irt <- function(comparison, results, data, model, tolerance) {
  seen <- list()
  rerun <- function(r, changes) {
    settings <- r$settings
    # A package without the setting, or without that value, stays as it is.
    for (n in names(changes)) if (changes[[n]] %in% irt_allowed(r$engine, n)) settings[[n]] <- changes[[n]]
    if (identical(settings, r$settings)) return(r)
    key <- paste(c(r$engine, unlist(settings)), collapse = "|")
    if (is.null(seen[[key]])) seen[[key]] <<- run_irt(r$engine, data, model, settings)
    seen[[key]]
  }
  rows <- lapply(Filter(function(p) !p$agree, comparison$pairs), function(p) {
    a <- results[[p$engine_a]]
    b <- results[[p$engine_b]]
    parts <- Filter(function(part) any(!p$close[intersect(irt_parts[[part]], names(p$close))], na.rm = TRUE), names(irt_parts))
    do.call(rbind, lapply(parts, function(part) explain_irt_part(part, a, b, p, model, data, tolerance, rerun)))
  })
  do.call(rbind, rows)
}

# Looks for the smallest set of settings that closes the gap in one part of the
# results: the model, the standard errors or the scores.
explain_irt_part <- function(part, a, b, pair, model, data, tolerance, rerun) {
  out <- function(label, cause, ...) {
    data.frame(engine_a = a$engine, engine_b = b$engine, part = part, label = label, cause = cause,
               sentence = paste0(...))
  }
  measures <- intersect(irt_parts[[part]], names(pair$gaps))
  open <- measures[!pair$close[measures] & !is.na(pair$close[measures])]
  main <- open[1]
  what <- irt_sentence(main, model)
  before <- format_value(pair$gaps[[main]], tolerance)
  opening <- paste0("The largest gap in ", what, " is ", before, ". ")

  follows <- function() {
    out("Follows from the model", "model", opening, "The packages already differ on the items, and ",
        if (part == "scores") "scores" else "standard errors", " are worked out from those.")
  }
  if (part == "errors") {
    found <- explain_known_trait(a, b, model, data, tolerance)
    if (!is.null(found)) return(out("Different calculation", "known trait", opening, found))
  }
  # Guessing values are often hard to pin down, and running that model again is
  # slow, so this comes first there.
  if (model == "3PL") {
    found <- explain_unsettled(a, b, pair, model, data, tolerance)
    if (!is.null(found)) {
      return(if (part == "model") out("The data can't settle it", "same fit", opening, found) else follows())
    }
  }
  targets <- irt_targets(a, b, part)
  sets <- unlist(lapply(seq_along(targets), function(k) utils::combn(names(targets), k, simplify = FALSE)), recursive = FALSE)
  left <- NULL
  for (set in sets) {
    new_a <- rerun(a, targets[set])
    new_b <- rerun(b, targets[set])
    if (new_a$status != "ok" || new_b$status != "ok") next
    new <- compare_irt_pair(new_a, new_b, model, tolerance)
    if (all(new$close[measures], na.rm = TRUE)) {
      return(out("Different setting", paste(set, collapse = " and "), opening, irt_contrast(a, b, set),
                 " With ", if (length(set) > 1) "these" else "that", " matched, the largest gap is ",
                 format_value(new$gaps[[main]], tolerance), "."))
    }
    left <- new
  }
  if (part == "model" && !is.null(a$steps) && !is.null(b$steps)) {
    found <- explain_unsettled(a, b, pair, model, data, tolerance)
    if (!is.null(found)) return(out("The data can't settle it", "same fit", opening, found))
  }
  if (part != "model" && any(!pair$close[intersect(irt_parts$model, names(pair$close))], na.rm = TRUE)) {
    return(follows())
  }
  if ("eRm" %in% c(a$engine, b$engine)) {
    return(out("Unexplained", NA_character_, opening, "eRm uses conditional maximum likelihood, and ",
               setdiff(c(a$engine, b$engine), "eRm"), " uses marginal maximum likelihood, which assumes the trait is normally distributed. ",
               "This may be the reason, but no setting makes them the same, so we can't test it."))
  }
  out("Unexplained", NA_character_, opening, "We did not find the reason. ",
      if (is.null(left)) "We know of no setting that both packages allow."
      else paste0("With the settings we know about matched, a gap of ", format_value(left$gaps[[main]], tolerance), " is left."))
}

irt_targets <- function(a, b, part) {
  can <- function(setting, value) value %in% irt_allowed(a$engine, setting) || value %in% irt_allowed(b$engine, setting)
  targets <- list(
    scoring = if (part == "scores" && !identical(a$settings$scoring, b$settings$scoring)) "EAP",
    stop = if (can("stop", "strict")) "strict", points = if (can("points", "many")) "many"
  )
  Filter(length, targets)
}

irt_contrast <- function(a, b, set) {
  able <- function(setting, value) {
    list_and(Filter(function(e) value %in% irt_allowed(e, setting), c(a$engine, b$engine)))
  }
  both <- function(setting, value) grepl(" and ", able(setting, value))
  paste(vapply(set, function(s) switch(s,
    scoring = contrast(a, b, "scoring"),
    stop = paste0("By default ", able("stop", "strict"), if (both("stop", "strict")) " stop" else " stops", " once the numbers change very little. We made it keep going for longer."),
    points = paste0("By default ", able("points", "many"), if (both("points", "many")) " use" else " uses", " fewer points to describe the trait. We gave it more.")
  ), ""), collapse = " ")
}

# TAM's standard errors treat each person's place on the trait as known. Working
# out the other package's in the same way should then give TAM's.
explain_known_trait <- function(a, b, model, data, tolerance) {
  if (!"TAM" %in% c(a$engine, b$engine)) return(NULL)
  tam <- if (a$engine == "TAM") a else b
  other <- if (a$engine == "TAM") b else a
  known <- errors_if_known(other, model, data)
  part <- names(known)
  if (!length(part) || is.null(tam$se[[part]]) || is.null(other$se[[part]])) return(NULL)
  # For a shared slope, difficulties are compared with a slope of 1 for all.
  gap <- max(abs(known[[part]] - tam$se[[part]]))
  if (!within_tolerance(gap, tolerance)) return(NULL)
  i <- which.max(abs(other$se[[part]] - tam$se[[part]]))
  show <- function(v) format_value(v[[i]], tolerance)
  paste0("TAM treats each person's place on the trait as known. ", other$engine,
         " allows for the fact that it is estimated too, which gives larger standard errors. For ",
         names(other$slope)[i], ", ", other$engine, " gives ", show(other$se[[part]]), " and TAM gives ", show(tam$se[[part]]),
         ". Worked out TAM's way from ", other$engine, "'s results, it is ", show(known[[part]]),
         ". Report the larger ones.")
}

# Two sets of results that fit the data about equally well. The limit is the
# usual one for a 95% interval around the best fit.
same_fit <- 1.92

explain_unsettled <- function(a, b, pair, model, data, tolerance) {
  if (all(pair$close[intersect(irt_parts$model, names(pair$close))], na.rm = TRUE)) return(NULL)
  # Nearly identical curves have other reasons.
  if (max(pair$curves) <= 0.01) return(NULL)
  fit_a <- irt_posterior(a, model, data)$loglik
  fit_b <- irt_posterior(b, model, data)$loglik
  if (!is.finite(fit_a) || !is.finite(fit_b) || abs(fit_a - fit_b) > same_fit) return(NULL)
  off <- names(pair$curves)[!within_tolerance(apply(cbind(abs(a$slope - b$slope), abs(a$steps - b$steps)), 1, max, na.rm = TRUE), tolerance)]
  worst <- names(which.max(pair$curves))
  paste0("Both sets of results fit your data almost equally well: their log-likelihoods, worked out in the same way, are only ",
         format_value(abs(fit_a - fit_b), tolerance), " apart. So these data can't tell which is right for: ", list_names(off),
         ". The curves differ most for ", worst, ", by up to ", format_value(max(pair$curves), tolerance), ".")
}

list_and <- function(v) if (length(v) < 3) paste(v, collapse = " and ") else and_list(v)
