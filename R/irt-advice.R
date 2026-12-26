# What to make of an item response model.

irt_checklist <- list(
  right_wrong = list(question = "Are these right or wrong items?", choices = c("yes", "no")),
  guessing = list(question = "Can people get an item right by guessing?", choices = c("yes", "no")),
  same_weight = list(question = "Should every item count the same in the score?", choices = c("yes", "no")),
  one_thing = list(question = "Do the items measure one thing?", choices = c("yes", "no", "not_sure"))
)

# Fewest people for separate slopes, and for guessing values. Studies disagree,
# so these are our choices from a range (see docs/design-irt.md).
people_for_slopes <- 250
people_for_guessing <- 1000

irt_names <- c(Rasch = "Rasch model", `2PL` = "two-parameter model (2PL)", `3PL` = "three-parameter model (3PL)",
               GRM = "graded response model (GRM)", PCM = "partial credit model (PCM)",
               GPCM = "generalized partial credit model (GPCM)")

is_binary <- function(prepared) all(vapply(prepared$items, function(v) length(unique(v)), 1L) == 2)

guess_model <- function(prepared, answers = list()) {
  simple <- prepared$n_used < people_for_slopes || identical(answers$same_weight, "yes")
  if (is_binary(prepared)) if (simple) "Rasch" else "2PL"
    else if (simple) "PCM" else "GRM"
}

advise_irt <- function(x, answers = list()) {
  answers <- check_answers(answers, irt_checklist)
  binary <- is_binary(x$data)
  n <- x$data$n_used
  model <- x$inputs$model
  best <- guess_model(x$data, answers)
  enough <- n >= people_for_guessing
  guess <- identical(answers$guessing, "yes") && binary
  several <- identical(answers$one_thing, "no")
  # The 3PL and the GPCM are sound choices too, when there is enough to go on.
  fine <- model == best || model == "GPCM" && best == "GRM" || model == "3PL" && best == "2PL" && guess && enough
  conflict <- c(
    if (identical(answers$right_wrong, "yes") && !binary) {
      "You said these are right or wrong items, but some have more than two different answers. Give the answer key."
    },
    if (identical(answers$same_weight, "no") && best %in% one_slope) {
      paste0("You said items may count differently, but there are only ", n, " people. We suggest at least ",
             people_for_slopes, " for that.")
    }
  )
  todo <- if (several) list("exploratory factor analysis", "These models expect the items to measure one thing.")
    else if (!fine) list(paste("run this again with the", irt_names[[best]]), why_model(x$data, answers, best, model))
    else if (guess && enough && model == "2PL") list(
      "run this again with the three-parameter model (3PL) and compare the two",
      paste0("People can guess, and ", n, " people are enough to try guessing values. Keep the 2PL if the packages disagree on them.")
    )
  reading <- read_irt(x)
  use <- if (is.null(todo)) reading else todo
  structure(list(
    headline = if (is.null(use)) NA_character_ else use[[1]], to_do = !is.null(todo),
    because = c(if (length(use) > 1) use[[2]]),
    final = !is.null(use) && all(names(irt_checklist) %in% names(answers)) && !length(conflict) &&
      !identical(answers$one_thing, "not_sure"),
    conflicts = conflict,
    notes = c(
      if (guess && !enough && model != "3PL") {
        paste0("Guessing is left out. Guessing values need many people, and we suggest at least ", people_for_guessing, ". You have ", n, ".")
      },
      if (!several && !identical(answers$one_thing, "yes")) {
        "These models expect the items to measure one thing. An exploratory factor analysis can show whether they do."
      },
      if (!several) "Published advice on the number of people differs a lot. Our limits are a guide, not a rule."
    ),
    answers = answers
  ), class = "so_irt_advice")
}

why_model <- function(data, answers, best, model) {
  n <- data$n_used
  if (model == "3PL" && best == "2PL") {
    if (identical(answers$guessing, "yes")) {
      paste0("Guessing values need many people. We suggest at least ", people_for_guessing, ", and you have ", n, ".")
    } else "Guessing values are hard to pin down. Use them only when people can really guess."
  } else if (identical(answers$same_weight, "yes")) {
    "In this model the total score holds everything the items say about a person, so every item counts the same."
  } else if (best %in% one_slope) {
    paste0("With ", n, " people, separate slopes for each item are unstable. We suggest at least ", people_for_slopes, ".")
  } else "It lets some items tell people apart better than others. The model you ran gives all items the same slope."
}

read_irt <- function(x) {
  p <- x$comparison$pairs
  if (!length(p)) return(NULL)
  why <- x$explanations[x$explanations$part == "model", ]
  unsettled <- "The data can't settle it" %in% x$explanations$label
  same <- all(vapply(p, function(q) all(q$close[intersect(irt_parts$model, names(q$close))], na.rm = TRUE), NA))
  if (unsettled) list("don't rely on single items in this model", "Packages reach different answers that fit your data almost equally well.")
    else if (same) list("the packages agree about the items", NULL)
    else if (all(why$label == "Different setting") && !anyNA(why$cause)) {
      list("the packages agree about the items once they all search long enough", NULL)
    }
    else list("the packages differ about the items, so look at why before you use the results", NULL)
}

describe_irt <- function(x) {
  p <- x$comparison$pairs
  ok <- Filter(function(r) r$status == "ok", x$results)
  model <- x$inputs$model
  why <- x$explanations
  # The same words cover one difficulty and several thresholds.
  measures <- names(irt_words)[vapply(names(irt_words), function(m) any(vapply(p, function(q) m %in% names(q$gaps), NA)), NA)]
  gaps <- vapply(measures, function(m) {
    v <- unlist(lapply(p, function(q) q$gaps[m]))
    if (all(is.na(v))) NA_real_ else max(v, na.rm = TRUE)
  }, 1)
  close <- vapply(measures, function(m) all(unlist(lapply(p, function(q) q$close[m])), na.rm = TRUE), NA)
  curves <- unlist(lapply(p, `[[`, "curves"))
  rare <- names(x$data$items)[vapply(x$data$items, function(v) min(table(v)) < 5, NA)]
  list(
    verdict = if (is.na(x$comparison$agree)) {
      "Fewer than two packages gave a result, so there is no second opinion here."
    } else if (x$comparison$agree) {
      "The packages agree on everything they both report."
    } else paste0("The packages differ on: ", list_names(irt_sentence(measures[!close], model)), "."),
    gaps = data.frame(
      result = irt_label(measures, model),
      gap = ifelse(is.na(gaps), "not compared", ifelse(measures == "n_parameters", formatC(gaps, format = "d"), format_value(gaps, x$tolerance))),
      verdict = ifelse(is.na(gaps), "", ifelse(close, "agree", "differ"))
    ),
    fit = if (length(ok)) irt_fit_table(ok),
    curves = if (length(curves)) {
      paste0("The largest gap between two packages' curves is ", format_value(max(curves), x$tolerance), " (",
             names(curves)[which.max(curves)], "). A curve shows the ",
             if (model %in% binary_models) "chance of a right answer" else "expected answer, from 0 for the lowest to 1 for the highest,",
             " for trait levels from -3 to 3.")
    },
    reasons = if (NROW(why)) {
      data.frame(pair = paste(why$engine_a, "and", why$engine_b), label = why$label, sentence = why$sentence)
    },
    notes = c(
      unlist(lapply(x$results, function(r) {
        if (r$status != "ok") paste0("No result from ", r$engine, ": ", r$message)
        else if (!r$settled) paste0(r$engine, " says its search had not settled when it stopped. Treat its results with care.")
      }), use.names = FALSE),
      if (length(rare)) paste0("Fewer than 5 people gave some answers to: ", list_names(rare), ". Results for these items are unstable."),
      if ("eRm" %in% names(ok)) {
        "eRm does not estimate how spread out the trait is. Its difficulties are compared with every slope at 1 and the average difficulty at 0."
      },
      if (any(names(ok) != "eRm")) paste0(if ("eRm" %in% names(ok)) "Every other result is" else "All results are", " shown with the trait at an average of 0 and a spread of 1, whatever scale the package uses itself.")
    ),
    versions = version_lines(x$results, irt_settings_table())
  )
}

irt_sentence <- function(measures, model) tolower(irt_label(measures, model))
irt_label <- function(measures, model) {
  words <- unname(irt_words[measures])
  if (!model %in% binary_models) words <- sub("^Difficulties", "Thresholds", words)
  words
}

irt_fit_table <- function(ok) {
  full <- Filter(function(r) !is.null(r$loglik), ok)
  if (!length(full)) return(NULL)
  data.frame(
    result = unname(irt_words[c("loglik", "n_parameters")]),
    vapply(full, function(r) c(formatC(r$loglik, format = "f", digits = 3), format(r$n_parameters)), character(2)),
    check.names = FALSE
  )
}

# A named list of tables with the packages side by side.
irt_tables <- function(x) {
  ok <- Filter(function(r) r$status == "ok", x$results)
  model <- x$inputs$model
  binary <- model %in% binary_models
  side_by_side <- function(get) {
    values <- Filter(length, lapply(ok, get))
    if (!length(values)) return(NULL)
    values <- lapply(values, function(v) if (is.matrix(v)) v else matrix(v, dimnames = list(names(v), NULL)))
    first <- values[[1]]
    item <- rep(rownames(first), each = ncol(first))
    flat <- vapply(values, function(m) as.vector(t(m)), numeric(length(first)))
    flat <- matrix(flat, length(item), dimnames = list(NULL, names(values)))
    keep <- rowSums(is.finite(flat)) > 0
    table <- if (ncol(first) > 1) data.frame(item = item, step = rep(seq_len(ncol(first)), nrow(first))) else data.frame(item = item)
    out <- cbind(table[keep, , drop = FALSE], mark_gaps(flat[keep, , drop = FALSE], x$tolerance))
    rownames(out) <- NULL
    out
  }
  with_erm <- "eRm" %in% names(ok)
  tables <- list(
    if (!with_erm || length(ok) > 2) side_by_side(function(r) r$steps),
    if (with_erm) side_by_side(function(r) r$centred),
    if (model %in% one_slope) shared_slope(ok, x$tolerance) else side_by_side(function(r) r$slope),
    side_by_side(function(r) r$guessing), side_by_side(function(r) r$se$slope), side_by_side(function(r) r$se$difficulty)
  )
  names(tables) <- irt_label(c("difficulty", "centred", "slope", "guessing", "se_slope", "se_difficulty"), model)
  Filter(NROW, tables)
}

shared_slope <- function(ok, tolerance) {
  slopes <- unlist(lapply(ok, function(r) unname(r$slope[1])))
  if (!length(slopes)) return(NULL)
  cbind(data.frame(item = "all items"), mark_gaps(t(slopes), tolerance))
}

# What each package prints by itself for right or wrong items, and what it is.
irt_own <- function(x) {
  ok <- Filter(function(r) r$status == "ok" && length(r$own), x$results)
  if (!length(ok)) return(NULL)
  values <- vapply(ok, function(r) r$own, numeric(length(x$inputs$items)))
  words <- c(mirt = "mirt prints an intercept. It is higher for easier items.",
             TAM = "TAM prints xsi. It is higher for harder items, and is the difficulty times the slope.",
             ltm = "ltm prints the difficulty with the trait at a spread of 1.",
             eRm = "eRm prints easiness, with an average of 0. It is higher for easier items.")
  list(table = data.frame(item = x$inputs$items, apply(values, 2, format_value, tolerance = x$tolerance, simplify = FALSE),
                          check.names = FALSE), words = unname(words[names(ok)]))
}

#' @export
print.second_opinion_irt <- function(x, ...) {
  d <- describe_irt(x)
  cat("Second opinion, item response theory: ", irt_names[[x$inputs$model]], ", ", describe_size(x), "\n", sep = "")
  for (line in describe_data(x)) say(line)
  cat("\n")
  say(d$verdict)
  print_reasons(d$reasons)
  for (note in d$notes) say(note)
  if (nrow(d$gaps)) {
    cat("\nLargest gaps\n")
    cat(paste0("  ", formatC(d$gaps$result, width = -34), formatC(d$gaps$gap, width = 12), "  ", d$gaps$verdict, "\n"), sep = "")
    if (length(d$curves)) say(d$curves)
  }
  tables <- irt_tables(x)
  for (t in names(tables)) {
    cat("\n", t, "\n", sep = "")
    print(unnamed_gap(tables[[t]]), row.names = FALSE)
  }
  if (!is.null(d$fit)) {
    cat("\nFit\n")
    print(unnamed_gap(d$fit), row.names = FALSE)
  }
  cat("\n")
  print(x$advice)
  cat("\n")
  for (line in d$versions) say(line)
  invisible(x)
}

#' @export
print.so_irt_advice <- function(x, ...) {
  d <- describe_factor_advice(x)
  say(d$title)
  for (line in d$lines) say(line)
  print_open_questions(irt_checklist, x$answers)
  invisible(x)
}
