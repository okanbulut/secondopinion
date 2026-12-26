# What to make of an exploratory factor analysis.

efa_checklist <- list(
  ordered = list(question = "Are the items ordered categories?", choices = c("yes", "no")),
  know_groups = list(question = "Do you already know which items should go together?", choices = c("yes", "no")),
  related = list(question = "Could the factors be related to each other?", choices = c("yes", "no", "not_sure"))
)

# Loadings below this are called weak. It is a common rule of thumb.
weak_loading <- 0.32

advise_efa <- function(x, answers = list()) {
  answers <- check_answers(answers, efa_checklist)
  how <- ordered_signs(x, answers)
  several <- x$inputs$factors > 1
  confirm <- identical(answers$know_groups, "yes")
  rotate <- several && !identical(x$inputs$rotation, "oblimin")
  p <- x$comparison$pairs
  moved <- unique(unlist(lapply(p, `[[`, "moved")))
  same <- length(p) && all(vapply(p, `[[`, NA, "same"))
  todo <- if (confirm) list("confirmatory factor analysis", "You already know which items should go together, so test those groups directly.")
    else if (how$as_ordered) list("run this again with the items as ordered categories", how$reason)
    else if (how$as_numbers) list("run this again with the items as numbers", how$reason)
    else if (rotate) list(
      "use a rotation that lets the factors correlate, such as oblimin, in every package",
      paste("Factors in the social sciences are often related.",
            "If yours are not, this kind of rotation gives nearly the same answer as one that keeps them unrelated.")
    )
  reading <- if (!length(p)) NULL
    else if (!same) list("the packages find different factors, so don't rely on this number of factors", NULL)
    else if (length(moved)) list(paste0("the packages disagree on where some items belong: ", list_names(moved)), NULL)
    else if (several) list("the packages put the same items together", NULL)
    else list("the packages find the same factor", NULL)
  first <- Filter(function(r) r$status == "ok", x$results)
  weak <- if (length(first)) {
    top <- apply(abs(first[[1]]$loadings), 1, max)
    names(top)[top < weak_loading]
  }
  use <- if (is.null(todo)) reading else todo
  structure(list(
    headline = if (is.null(use)) NA_character_ else use[[1]], to_do = !is.null(todo), because = if (length(use) > 1) use[[2]],
    final = !is.null(use) && all(names(efa_checklist) %in% names(answers)) && is.null(how$conflict),
    conflicts = how$conflict,
    notes = c(
      if (length(weak)) {
        paste0("These items have no loading of ", weak_loading, " or more, a common rule of thumb: ", list_names(weak), ".")
      },
      if (!confirm) "To test the groups you find, run a confirmatory factor analysis with new people."
    ),
    answers = answers
  ), class = "so_efa_advice")
}

# Whether the data and the answers call for ordered categories.
ordered_signs <- function(x, answers) {
  few <- has_few_options(x$data)
  skewed <- max(x$data$n_options) <= 10 && any(abs(x$data$skew) > 2)
  ordered <- x$inputs$items_as == "ordered"
  no <- identical(answers$ordered, "no")
  as_ordered <- !ordered && (few || skewed) && !no
  list(
    as_ordered = as_ordered, as_numbers = ordered && no,
    reason = if (as_ordered) {
      paste0("The items have ", if (few) "4 or fewer response options" else "very lopsided answers",
             ". Treating them as numbers can make loadings too small.",
             if (x$data$n_used < 200) " With so few people, results for ordered categories can be unstable too.")
    } else if (ordered && no) "You said the items are not ordered categories.",
    conflict = if (no && few) {
      paste0("You said the items are not ordered categories, but we found only ", min(x$data$n_options),
             " response options.")
    }
  )
}

describe_efa <- function(x) {
  p <- x$comparison$pairs
  ok <- Filter(function(r) r$status == "ok", x$results)
  moved <- unique(unlist(lapply(p, `[[`, "moved")))
  same <- vapply(p, `[[`, NA, "same")
  why <- x$explanations
  tested <- efa_settings_table()
  gap <- function(m) {
    v <- vapply(p, function(q) q$gaps[[m]], 1)
    if (!length(v) || anyNA(v)) NA else max(v)
  }
  measures <- setdiff(names(efa_words), if (x$inputs$factors == 1) "correlations")
  gaps <- vapply(measures, gap, 1)
  list(
    verdict = if (is.na(x$comparison$agree)) {
      "Fewer than two packages gave a result, so there is no second opinion here."
    } else if (!all(same)) {
      "The packages found different factors, so their loadings can't be compared one by one."
    } else if (length(moved)) {
      paste0("The packages disagree on which factor these items belong to: ", list_names(moved), ".")
    } else if (x$comparison$agree) {
      "The packages agree."
    } else {
      paste0("The packages put the same items together, but they differ on: ",
             list_names(tolower(efa_words[measures][!within_tolerance(gaps, x$tolerance)])), ".")
    },
    gaps = data.frame(
      result = unname(efa_words[measures]),
      gap = ifelse(is.na(gaps), "not compared", format_value(gaps, x$tolerance)),
      verdict = ifelse(is.na(gaps), "", ifelse(within_tolerance(gaps, x$tolerance), "agree", "differ"))
    ),
    reasons = if (NROW(why)) {
      data.frame(pair = paste(why$engine_a, "and", why$engine_b), label = why$label, sentence = why$sentence)
    },
    methods = vapply(ok, efa_method, ""),
    notes = c(
      unlist(lapply(x$results, function(r) {
        if (r$status != "ok") paste0("No result from ", r$engine, ": ", r$message)
        else if (any(r$unique < 0.01)) {
          paste0(r$engine, " leaves almost no unique variance in: ", list_names(names(r$unique)[r$unique < 0.01]),
                 ". This often means too many factors.")
        }
      }), use.names = FALSE),
      if (x$inputs$factors > 1 && all(c("psych", "factanal") %in% names(ok)) && identical(x$inputs$rotation, "oblimin")) {
        "psych and factanal both rotate with the GPArotation package here, so they are not fully independent."
      }
    ),
    versions = version_lines(x$results, tested)
  )
}

efa_method <- function(r) {
  words <- c(minres = "minimum residuals", likelihood = "maximum likelihood", principal_axis = "principal axis",
             weighted = "weighted least squares")
  paste0(words[[r$settings$extraction]], ", ",
         if (r$settings$rotation == "none") "no rotation" else r$settings$rotation)
}

version_lines <- function(results, tested) {
  versions <- Filter(Negate(is.na), vapply(results, `[[`, "", "version"))
  known <- strsplit(tested$tested_version[match(names(versions), tested$engine)], "|", fixed = TRUE)
  untested <- versions[!mapply(`%in%`, versions, known)]
  name <- function(v) list_names(paste(names(v), v))
  c(
    if (length(versions)) paste0("Versions: ", name(versions), "."),
    if (length(untested)) paste0("We have not tested these versions: ", name(untested), "."),
    "Agreement is not proof. Packages can share the same mistake."
  )
}

# One table for each factor, with the packages side by side. With different
# factors in each package, there is one table for each package instead.
efa_loading_tables <- function(x) {
  ok <- Filter(function(r) r$status == "ok", x$results)
  if (!length(ok)) return(list())
  items <- rownames(ok[[1]]$loadings)
  if (!all(vapply(x$comparison$pairs, `[[`, NA, "same"))) {
    return(lapply(ok, function(r) {
      data.frame(item = items, apply(r$loadings, 2, format_value, tolerance = x$tolerance), check.names = FALSE,
                 row.names = NULL)
    }))
  }
  factors <- colnames(ok[[1]]$loadings)
  lapply(stats::setNames(factors, factors), function(f) {
    values <- vapply(ok, function(r) r$loadings[, f], numeric(length(items)))
    cbind(data.frame(item = items), mark_gaps(values, x$tolerance))
  })
}

efa_correlation_table <- function(x) {
  if (!all(vapply(x$comparison$pairs, `[[`, NA, "same"))) return(NULL)
  factor_correlations(x$results, x$inputs$factors, x$tolerance)
}

#' @export
print.second_opinion_efa <- function(x, ...) {
  d <- describe_efa(x)
  n <- x$inputs$factors
  cat("Second opinion, exploratory factor analysis: ", n, if (n == 1) " factor, " else " factors, ",
      describe_size(x), "\n", sep = "")
  for (line in describe_data(x)) say(line)
  cat("\n")
  say(d$verdict)
  print_reasons(d$reasons)
  for (note in d$notes) say(note)
  if (length(d$methods)) {
    cat("\nMethods\n")
    cat(paste0("  ", formatC(names(d$methods), width = -12), d$methods, "\n"), sep = "")
    cat("\nLargest gaps\n")
    cat(paste0("  ", formatC(d$gaps$result, width = -30), formatC(d$gaps$gap, width = 12), "  ", d$gaps$verdict, "\n"),
        sep = "")
    tables <- efa_loading_tables(x)
    for (t in names(tables)) {
      cat("\nStandardized loadings, ", t, "\n", sep = "")
      print(unnamed_gap(tables[[t]]), row.names = FALSE)
    }
    if (!is.null(between <- efa_correlation_table(x))) {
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

#' @export
print.so_efa_advice <- function(x, ...) {
  d <- describe_factor_advice(x)
  say(d$title)
  for (line in d$lines) say(line)
  print_open_questions(efa_checklist, x$answers)
  invisible(x)
}
