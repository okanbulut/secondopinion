# What to make of a confirmatory factor analysis. It never suggests a change to
# the model, because changes chosen from the same data rarely hold up.

cfa_checklist <- list(
  ordered = list(question = "Are the items ordered categories?", choices = c("yes", "no")),
  know_groups = list(question = "Did you know which items go together before you saw these data?",
                     choices = c("yes", "no")),
  same_people = list(question = "Did you use the same people to build the scale?", choices = c("yes", "no"))
)

advise_cfa <- function(x, answers = list()) {
  answers <- check_answers(answers, cfa_checklist)
  ordered <- x$inputs$items_as == "ordered"
  fit <- judge_fit(x)
  how <- ordered_signs(x, answers)
  conflict <- how$conflict
  explore <- identical(answers$know_groups, "no")
  headline <- if (explore) "exploratory factor analysis"
    else if (how$as_ordered) "run this again with the items as ordered categories"
    else if (how$as_numbers) "run this again with the items as numbers"
    else fit$headline
  because <- if (explore) {
    "Confirmatory factor analysis tests groups of items you expected. Exploratory factor analysis helps you find them."
  } else how$reason
  structure(list(
    headline = headline, to_do = explore || how$as_ordered || how$as_numbers, because = c(because, fit$reason), fit = fit$result,
    final = all(names(cfa_checklist) %in% names(answers)) && is.null(conflict) && !is.na(headline),
    conflicts = conflict,
    notes = c(
      if (how$as_ordered && !explore && !cfa_installed("OpenMx")) {
        paste("That comparison needs lavaan and OpenMx, and OpenMx is not available here.",
              "You can run it in R with items_as = \"ordered\".")
      },
      if (identical(answers$same_people, "yes")) {
        "The same people were used to build the scale, so this is not an independent test. Repeat it with new people."
      },
      if (identical(fit$result, "poor") && !explore) {
        paste("Exploratory factor analysis can show how the items group instead.",
              "We don't suggest changes to the model, because changes picked from the same data often don't hold up with new people.")
      },
      if (!is.na(fit$result)) {
        "These cutoffs are common but debated. They are a guide, not a test."
      },
      if (ordered && !is.na(fit$result)) {
        "The cutoffs were worked out for items treated as numbers. With ordered categories, fit often looks better than it should."
      }
    ),
    answers = answers
  ), class = "so_cfa_advice")
}

# Compares the fit with the cutoffs, using the first package that gives all of it.
judge_fit <- function(x) {
  nothing <- function(reason) list(result = NA_character_, headline = NA_character_, reason = reason)
  given <- Filter(function(r) r$status == "ok" && !anyNA(r$fit), x$results)
  if (!length(given)) return(nothing("No package gave all the fit measures."))
  from <- given[[1]]
  if (from$fit[["df"]] == 0) {
    return(nothing("This model has no degrees of freedom, so it always fits perfectly. The data can't test it."))
  }
  if (has_impossible_value(from)) {
    return(nothing("The model gives an impossible value, so its fit should not be used."))
  }
  # RMSEA is unreliable when a model has few degrees of freedom.
  wanted <- c("cfi", if (from$fit[["df"]] > 5) "rmsea", "srmr")
  cutoffs <- x$inputs$cutoffs
  pass <- vapply(wanted, function(m) {
    if (m == "cfi") from$fit[[m]] >= cutoffs$cfi else from$fit[[m]] <= cutoffs[[m]]
  }, NA)
  result <- if (all(pass)) "good" else if (any(pass)) "mixed" else "poor"
  list(result = result, headline = c(
    good = "your factors fit the data by the usual cutoffs",
    mixed = "the signs are mixed, so don't rely on this structure yet",
    poor = "your factors do not fit the data well"
  )[[result]], reason = paste0(
    "From ", from$engine, ": ", paste0(cfa_words[wanted], " ", vapply(wanted, function(m) {
      format_value(from$fit[[m]], 0.01)
    }, ""), " (needs ", unlist(cutoffs[wanted]), ifelse(wanted == "cfi", " or higher)", " or lower)"),
    collapse = ", "), "."
  ))
}

# A standardized loading or correlation beyond 1 means a negative variance.
has_impossible_value <- function(r) {
  any(abs(r$loadings) > 1 + 1e-6) || any(abs(r$correlations[lower.tri(r$correlations)]) > 1 + 1e-6)
}

# The words for each part, for printing, the report and the website.
describe_cfa <- function(x) {
  pairs <- x$comparison$pairs
  ok <- Filter(function(r) r$status == "ok", x$results)
  measures <- lapply(stats::setNames(names(cfa_words), names(cfa_words)), function(m) {
    these <- pairs[pairs$measure == m, ]
    if (m == "correlations" && length(x$inputs$factors) == 1) return(NULL)
    gap <- if (nrow(these)) max(these$gap) else NA
    data.frame(
      result = cfa_words[[m]],
      gap = if (is.na(gap)) "not compared" else if (m == "chisq") paste0(formatC(100 * gap, format = "f", digits = 2), "%")
        else if (m == "df") format(gap) else format_value(gap, x$tolerance),
      verdict = if (is.na(gap)) "" else if (all(these$agree)) "agree" else "differ"
    )
  })
  why <- x$explanations
  list(
    verdict = if (is.na(x$comparison$agree)) {
      "Fewer than two packages gave a result, so there is no second opinion here."
    } else if (x$comparison$agree) {
      "The packages agree on everything they both report."
    } else {
      paste0("The packages differ on: ", list_names(in_sentence(unique(pairs$measure[!pairs$agree]))), ".")
    },
    measures = do.call(rbind, measures),
    fit = vapply(ok, function(r) {
      vapply(cfa_measures, function(m) format_measure(r$fit[[m]], m, x$tolerance), "")
    }, character(length(cfa_measures))),
    reasons = if (NROW(why)) {
      data.frame(pair = paste(why$engine_a, "and", why$engine_b), label = why$label, sentence = why$sentence)
    },
    notes = c(
      unlist(lapply(x$results, function(r) {
        if (r$status != "ok") paste0("No result from ", r$engine, ": ", r$message)
        else if (has_impossible_value(r)) {
          paste0(r$engine, " gives an impossible value, such as a loading above 1. Don't use this model as it is.")
        }
      }), use.names = FALSE),
      if (x$inputs$items_as == "ordered" && "OpenMx" %in% names(ok)) {
        "For ordered categories, only the loadings and correlations from OpenMx are compared. Its fit measures are not the same kind as lavaan's."
      } else if ("OpenMx" %in% names(ok)) "OpenMx does not give SRMR."
    ),
    versions = version_lines(x$results, cfa_settings_table())
  )
}

# The standardized loadings side by side, with rows that differ marked.
cfa_loading_table <- function(x) {
  ok <- Filter(function(r) r$status == "ok", x$results)
  if (!length(ok)) return(NULL)
  in_factor <- rep(names(x$inputs$factors), lengths(x$inputs$factors))
  items <- unlist(x$inputs$factors, use.names = FALSE)
  values <- vapply(ok, function(r) r$loadings[cbind(items, in_factor)], numeric(length(items)))
  cbind(data.frame(factor = in_factor, item = items), mark_gaps(values, x$tolerance))
}

# The correlation between each pair of factors, or NULL with one factor.
cfa_correlation_table <- function(x) factor_correlations(x$results, length(x$inputs$factors), x$tolerance)

factor_correlations <- function(results, factors, tolerance) {
  ok <- Filter(function(r) r$status == "ok", results)
  if (!length(ok) || factors < 2) return(NULL)
  pairs <- utils::combn(factors, 2)
  names <- colnames(ok[[1]]$correlations)
  values <- vapply(ok, function(r) r$correlations[t(pairs)], numeric(ncol(pairs)))
  values <- matrix(values, ncol(pairs), dimnames = list(NULL, names(ok)))
  cbind(data.frame(factors = paste(names[pairs[1, ]], "and", names[pairs[2, ]])), mark_gaps(values, tolerance))
}

mark_gaps <- function(values, tolerance) {
  gap <- apply(values, 1, max) - apply(values, 1, min)
  shown <- as.data.frame(apply(values, 2, format_value, tolerance = tolerance, simplify = FALSE), optional = TRUE)
  # A package can fail to give one of its numbers.
  shown[!is.finite(values)] <- "none"
  shown$gap <- if (ncol(values) < 2) "" else ifelse(!is.finite(gap), "", ifelse(within_tolerance(gap, tolerance), "agree", "differ"))
  rownames(shown) <- NULL
  shown
}

#' @export
print.second_opinion_cfa <- function(x, ...) {
  d <- describe_cfa(x)
  n <- length(x$inputs$factors)
  cat("Second opinion, confirmatory factor analysis: ", n, if (n == 1) " factor, " else " factors, ",
      describe_size(x), "\n", sep = "")
  for (line in describe_data(x)) say(line)
  cat("\n")
  say(d$verdict)
  print_reasons(d$reasons)
  for (note in d$notes) say(note)
  if (length(d$fit)) {
    cat("\nFit\n")
    fit <- as.data.frame(t(d$fit), optional = TRUE)
    names(fit) <- replace(cfa_words[cfa_measures], "df", "df")
    print(fit, right = TRUE)
    cat("\nLargest gaps\n")
    cat(paste0("  ", formatC(d$measures$result, width = -30), formatC(d$measures$gap, width = 12), "  ",
               d$measures$verdict, "\n"), sep = "")
    cat("\nStandardized loadings\n")
    print(unnamed_gap(cfa_loading_table(x)), row.names = FALSE)
    if (!is.null(between <- cfa_correlation_table(x))) {
      cat("\nCorrelations between factors\n")
      print(unnamed_gap(between), row.names = FALSE)
    }
  }
  cat("\n")
  print(x$advice)
  cat("\n")
  for (line in d$versions) say(line)
  invisible(x)
}

describe_factor_advice <- function(a) {
  list(
    title = if (is.na(a$headline)) "No suggestion yet."
      else if (a$to_do) paste0(if (a$final) "Best option for your data: " else "First suggestion: ", a$headline, ".")
      else paste0(if (a$final) "What this means: " else "What this means so far: ", a$headline, "."),
    lines = c(a$because, if (length(a$conflicts)) paste("Conflict:", a$conflicts),
              if (length(a$notes)) paste("Note:", a$notes))
  )
}

#' @export
print.so_cfa_advice <- function(x, ...) {
  d <- describe_factor_advice(x)
  say(d$title)
  for (line in d$lines) say(line)
  print_open_questions(cfa_checklist, x$answers)
  invisible(x)
}
