#' Suggest a coefficient
#'
#' Combines what the data show with the user's answers to a short checklist. The
#' rules are in a table that ships with the package:
#' `system.file("settings", "advice_rules.csv", package = "secondopinion")`.
#'
#' @param data The output of [prepare_data()].
#' @param checks A list with `one_factor` from [check_one_factor()] and
#'   `similar_loadings` from [check_similar_loadings()].
#' @param answers A named list. Leave an answer out if you don't have it yet.
#'   * `ordered`: Are the items ordered categories? `"yes"` or `"no"`.
#'   * `one_thing`: Was the scale built to measure one thing? `"yes"`, `"no"` or
#'     `"not_sure"`.
#'   * `score`: Will you report one total score or subscales? `"total"` or
#'     `"subscales"`.
#'   * `reversed_ok`: Are all reversed items marked? `"yes"` or `"no"`.
#' @param tolerance The largest gap between robust and ordinary results before
#'   a note about unusual cases appears.
#' @return A list of class `so_advice`. `suggestion` is `NA` when the signs are
#'   mixed. `final` is `TRUE` only when every question is answered and nothing
#'   conflicts.
#' @examplesIf all(engine_info()$installed)
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' p <- prepare_data(d, 1:6)
#' checks <- list(one_factor = check_one_factor(p$items, ordered = FALSE),
#'                similar_loadings = check_similar_loadings(p$items))
#' advise(p, checks, list(ordered = "yes", one_thing = "yes", score = "total",
#'                        reversed_ok = "yes"))
#' @export
advise <- function(data, checks, answers = list(), tolerance = 0.01) {
  answers <- check_answers(answers)
  few <- has_few_options(data)
  data_one <- checks$one_factor$result
  score <- if (is.null(answers$score)) "total" else answers$score
  similar <- checks$similar_loadings$similar
  base <- list(
    score = score,
    # Lopsided answers matter for rating items, not for scores with many values.
    skewed = if (max(data$n_options) <= 10 && any(abs(data$skew) > 2)) "yes" else "no",
    loadings = if (is.na(similar)) "unknown" else if (similar) "similar" else "unequal"
  )

  # What follows from the data alone, and from the user's answers.
  from_data <- c(base, one_factor = data_one, options = if (few) "few" else "many")
  from_user <- from_data
  if (isTRUE(answers$one_thing %in% c("yes", "no"))) from_user$one_factor <- answers$one_thing
  if (identical(answers$ordered, "no")) from_user$options <- "many"

  conflicts <- find_conflicts(data, checks, answers, few)
  rule_data <- find_rule(from_data)
  rule_user <- find_rule(from_user)
  blocked <- identical(answers$reversed_ok, "no")
  same <- identical(rule_data$rule, rule_user$rule)
  rule <- if (blocked) NULL else if (!length(conflicts) || same) rule_user
  suggestion <- if (is.null(rule)) NA_character_ else split_list(rule$suggestion)
  answered <- all(c("ordered", "one_thing", "score", "reversed_ok") %in% names(answers)) &&
    answers$one_thing != "not_sure"

  notes <- if (blocked) "Mark the reversed items and run this again before choosing a coefficient."
    else advice_notes(data, suggestion, answers, few, tolerance)
  values <- if (is.null(rule)) no_values() else suggestion_values(data, suggestion)
  structure(list(
    suggestion = suggestion,
    headline = if (is.null(rule)) NA_character_ else rule$headline,
    because = if (is.null(rule)) NA_character_ else if (rule$suggestion == "per_subscale") {
      paste(rule$because, if (length(data$groups)) "See the results of each subscale." else "Give your subscales to get them.")
    } else rule$because,
    final = !is.null(rule) && answered && !length(conflicts),
    if_one_thing = !is.null(rule) && score == "total" && identical(answers$one_thing, "not_sure") &&
      rule$one_factor == "yes",
    packages = unique(values$engine), values = values,
    also_accepted = if (is.null(rule)) character() else split_list(rule$also_accepted),
    ruled_out = if (is.null(rule)) character() else split_list(rule$ruled_out),
    conflicts = conflicts,
    if_user_right = if (is.null(rule) && !blocked && length(conflicts)) headline_or_unclear(rule_user),
    if_data_right = if (is.null(rule) && !blocked && length(conflicts)) headline_or_unclear(rule_data),
    unclear = if (is.null(rule) && !blocked) checks$one_factor$reasons else character(),
    notes = notes, answers = answers
  ), class = "so_advice")
}

checklist <- list(
  ordered = list(question = "Are the items ordered categories?", choices = c("yes", "no")),
  one_thing = list(question = "Was the scale built to measure one thing?", choices = c("yes", "no", "not_sure")),
  score = list(question = "Will you report one total score or subscales?", choices = c("total", "subscales")),
  reversed_ok = list(question = "Are all reversed items marked?", choices = c("yes", "no"))
)

check_answers <- function(answers, questions = checklist) {
  answers <- as.list(answers)
  bad <- setdiff(names(answers), names(questions))
  if (length(bad) || (length(answers) && is.null(names(answers)))) {
    stop("`answers` can only hold ", list_names(names(questions)), ".", call. = FALSE)
  }
  for (n in names(answers)) {
    if (!isTRUE(answers[[n]] %in% questions[[n]]$choices)) {
      stop("The answer for `", n, "` must be one of: ", list_names(questions[[n]]$choices), ".", call. = FALSE)
    }
  }
  answers
}

# The item with the fewest options decides.
has_few_options <- function(data) min(data$n_options) <= 4

split_list <- function(x) strsplit(x, "|", fixed = TRUE)[[1]]
headline_or_unclear <- function(rule) if (is.null(rule)) "no clear suggestion" else rule$headline

# The first rule in the table that fits, or NULL.
find_rule <- function(facts) {
  rules <- utils::read.csv(system.file("settings", "advice_rules.csv", package = "secondopinion"),
                           colClasses = "character")
  for (i in seq_len(nrow(rules))) {
    fits <- vapply(names(facts), function(n) rules[[n]][i] %in% c("any", facts[[n]]), NA)
    if (all(fits)) return(as.list(rules[i, ]))
  }
  NULL
}

find_conflicts <- function(data, checks, answers, few) {
  one <- checks$one_factor
  c(
    if (identical(answers$one_thing, "yes") && one$testable && one$result != "yes") {
      paste0("You said the scale measures one thing, but the data ",
             if (one$result == "no") "do not look like one factor. " else "give mixed signs. ",
             paste(one$reasons, collapse = " "))
    },
    if (identical(answers$one_thing, "no") && one$result == "yes") {
      paste("You said the scale measures more than one thing, but the data look like one factor.",
            paste(one$reasons, collapse = " "))
    },
    if (identical(answers$ordered, "no") && few) {
      paste0("You said the items are not ordered categories, but we found only ",
             min(data$n_options), " response options.")
    },
    if (identical(answers$reversed_ok, "yes") && length(data$negative_items)) {
      paste0("You said all reversed items are marked, but these run against the rest: ",
             list_names(data$negative_items), ".")
    }
  )
}

no_values <- function() data.frame(coefficient = character(), engine = character(), estimate = numeric())

# Runs the suggested coefficients in every installed package that has them.
suggestion_values <- function(data, suggestion) {
  runs <- expand.grid(engine = engine_names(), coefficient = suggestion, stringsAsFactors = FALSE)
  rows <- Map(function(engine, coefficient) {
    if (!coefficient %in% names(coefficient_choices) || !can_run(engine, coefficient) ||
        !engine_installed(engine)) return(NULL)
    choice <- coefficient_choices[[coefficient]]
    settings <- group_settings(coefficient, choice$settings, data$groups)
    if (coefficient == "omega_hierarchical" && engine != "psych" && is.null(data$groups)) return(NULL)
    # Only one-factor omega fits a suggestion of omega.
    if (coefficient == "omega" && engine == "psych") settings$group_factors <- "1"
    r <- run_engine(engine, choice$coefficient, data$items, settings, data$groups)
    if (r$status == "ok") data.frame(coefficient = coefficient, engine = engine, estimate = r$estimate)
  }, runs$engine, runs$coefficient)
  out <- do.call(rbind, c(list(no_values()), unname(rows)))
  rownames(out) <- NULL
  out
}

advice_notes <- function(data, suggestion, answers, few, tolerance) {
  notes <- character()
  n <- data$n_options
  if (length(unique(n)) > 1 && min(n) <= 4 && max(n) > 4) {
    notes <- c(notes, paste0(
      "The items have different numbers of response options in the data (", min(n), " to ", max(n),
      "). We went by the smallest. If some options were just never chosen, give the full range, such as range = c(1, 5)."
    ))
  }
  if ("omega_hierarchical" %in% suggestion) {
    notes <- c(notes, paste0(if (is.null(data$groups)) {
      "Without subscales, omega hierarchical comes from one package, psych. Give your subscales to get a second opinion."
    }, if (few) " It treats the items as numbers here."), if (is.null(data$groups)) group_factor_note(data))
    notes <- trimws(notes[nzchar(notes)])
  }
  if (!few && identical(answers$ordered, "yes") && any(c("alpha", "omega") %in% suggestion)) {
    notes <- c(notes, "Items with 5 or more ordered options are treated as numbers here. That is common, but experts disagree.")
  }
  if (engine_installed("coefficientalpha") && !"per_subscale" %in% suggestion) {
    notes <- c(notes, missing_note(data, tolerance), outlier_note(data, tolerance))
  }
  notes
}

# Omega hierarchical can change a lot with the number of group factors.
group_factor_note <- function(data) {
  if (!engine_installed("psych")) return(NULL)
  value <- function(n) run_engine("psych", "omega_hierarchical", data$items, list(group_factors = n))$estimate
  values <- c(two = value("2"), three = value("3"), four = value("4"))
  others <- values[c("two", "four")]
  others <- others[is.finite(others)]
  if (is.na(values[["three"]]) || !length(others)) return(NULL)
  paste0("Omega hierarchical depends on the number of group factors. psych uses three by default, which gives ",
         format_value(values[["three"]], 0.01), ". With ",
         paste0(names(others), " it gives ", format_value(others, 0.01), collapse = ", and with "),
         ". Choose the number that matches how your scale was built.")
}

missing_note <- function(data, tolerance) {
  if (data$n_total - data$n_used <= 0.05 * data$n_total) return(NULL)
  rows <- rowSums(!is.na(data$all_items)) > 0
  r <- run_engine("coefficientalpha", "omega", data$all_items[rows, , drop = FALSE])
  if (r$status != "ok") return(NULL)
  paste0(round(100 * (1 - data$n_used / data$n_total)), "% of rows were dropped because of missing answers. ",
         "coefficientalpha can use those rows too, and gives an omega of ", format_value(r$estimate, tolerance),
         ". This is not part of the comparison.")
}

outlier_note <- function(data, tolerance) {
  robust <- run_engine("coefficientalpha", "omega", data$items)
  ordinary <- run_engine("coefficientalpha", "omega", data$items, list(outliers = "keep"))
  gap <- abs(robust$estimate - ordinary$estimate)
  if (is.na(gap) || within_tolerance(gap, tolerance)) return(NULL)
  paste0("Unusual cases may matter here. When they count less, omega from coefficientalpha changes from ",
         format_value(ordinary$estimate, tolerance), " to ", format_value(robust$estimate, tolerance),
         ". Look at those cases before choosing.")
}

#' Answer the checklist
#'
#' Updates the suggestion without running the comparison again. In an
#' interactive session, any question you leave out is asked.
#'
#' @param x The output of [second_opinion()], [second_opinion_efa()],
#'   [second_opinion_cfa()] or [second_opinion_irt()].
#' @param ... Answers, such as `one_thing = "yes"`. See [advise()],
#'   [second_opinion_efa()], [second_opinion_cfa()] and [second_opinion_irt()]
#'   for the questions and choices.
#' @return `x` with new advice.
#' @examplesIf all(engine_info()$installed)
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' x <- second_opinion(d, 1:6, "alpha", c("psych", "ltm"))
#' answer_checklist(x, ordered = "yes", one_thing = "yes", score = "total",
#'                  reversed_ok = "yes")
#' @export
answer_checklist <- function(x, ...) {
  answers <- x$advice$answers
  questions <- checklist_of(x)
  new <- check_answers(list(...), questions)
  answers[names(new)] <- new
  if (interactive()) {
    for (n in setdiff(names(questions), names(answers))) {
      pick <- utils::menu(gsub("_", " ", questions[[n]]$choices), title = questions[[n]]$question)
      if (pick) answers[[n]] <- questions[[n]]$choices[pick]
    }
  }
  update_advice(x, answers)
}

checklist_of <- function(x) {
  if (inherits(x, "second_opinion_cfa")) cfa_checklist
    else if (inherits(x, "second_opinion_efa")) efa_checklist
    else if (inherits(x, "second_opinion_irt")) irt_checklist
    else checklist
}

update_advice <- function(x, answers) {
  x$advice <- if (inherits(x, "second_opinion_cfa")) advise_cfa(x, answers)
    else if (inherits(x, "second_opinion_efa")) advise_efa(x, answers)
    else if (inherits(x, "second_opinion_irt")) advise_irt(x, answers)
    else advise(x$data, x$checks, answers, x$tolerance)
  x
}
