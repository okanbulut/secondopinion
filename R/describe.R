# The words for each part of a result. Printing, the report and the website all
# use these, so they always say the same thing.

describe_data <- function(x) {
  d <- x$data
  dropped <- d$n_total - d$n_used
  c(
    if (dropped) paste0(dropped, " of ", d$n_total, " rows dropped because an answer was missing."),
    if (d$n_used < 50) "With so few people, these results are unstable.",
    if (length(d$negative_items)) {
      paste0("These items run against the rest and may need reversing: ", list_names(d$negative_items), ".")
    },
    d$notes
  )
}

describe_size <- function(x) paste0(length(x$data$items), " items, ", x$data$n_used, " people")

# One coefficient: its results, whether they agree, why not, and any notes.
describe_comparison <- function(x, k) {
  results <- x$results[[k]]
  comparison <- x$comparisons[[k]]
  why <- x$explanations[[k]]
  show <- function(v) format_value(v, x$tolerance)
  ok <- Filter(function(r) r$status == "ok", results)
  definitions <- unique(vapply(ok, `[[`, "", "definition"))
  shared <- intersect(vapply(ok, `[[`, "", "engine"), c("semTools", "MBESS", "coefficientalpha"))
  agree <- comparison$agree
  list(
    label = coefficient_choices[[k]]$label,
    engines = vapply(results, `[[`, "", "engine"),
    estimates = vapply(results, `[[`, 1, "estimate"),
    values = vapply(results, function(r) {
      if (r$status == "ok") show(r$estimate) else paste("No result:", r$message)
    }, ""),
    verdict = if (is.na(agree)) {
      "Fewer than two packages gave a result, so there is no second opinion here."
    } else if (agree) {
      paste0("These agree. The largest gap is ", show(comparison$largest_gap), ".")
    } else {
      paste0("These differ by more than ", format(x$tolerance, scientific = FALSE),
             ". The largest gap is ", show(comparison$largest_gap), ".")
    },
    reasons = if (NROW(why)) {
      data.frame(pair = paste(why$engine_a, "and", why$engine_b), label = why$label, sentence = why$sentence)
    },
    intervals = describe_intervals(x, k),
    notes = c(
      unlist(lapply(ok, function(r) if (grepl("negative|not positive definite", r$message)) {
        paste0(r$engine, " warns that its model gives an impossible value, such as a negative variance. Treat its result with care.")
      })),
      if (isTRUE(agree) && length(definitions) > 1) "These packages don't define this coefficient the same way.",
      if (isTRUE(agree) && length(shared) > 1) {
        paste0(paste(shared, collapse = " and "),
               " share code (the lavaan package), so they are not fully independent.")
      },
      if (k == "ordinal_alpha") {
        paste("Ordinal alpha describes hypothetical continuous answers, not the scores you have.",
              "Chalmers (2018) argues against routine use. Zumbo and Kroc (2019) defend it.")
      }
    )
  )
}

describe_intervals <- function(x, k) {
  i <- x$intervals[[k]]
  if (!length(i$intervals)) return(NULL)
  list(
    engines = names(i$intervals),
    values = vapply(i$intervals, function(v) {
      if (v$ok) format_interval(v, x$tolerance) else paste("No result:", v$message)
    }, "", USE.NAMES = FALSE),
    verdict = if (isTRUE(i$agree)) {
      paste0("These intervals agree. Their ends differ by ", format_value(i$largest_gap, x$tolerance), " at most.")
    } else if (isFALSE(i$agree)) {
      paste0("These intervals differ. Their ends are up to ", format_value(i$largest_gap, x$tolerance), " apart.")
    },
    reasons = if (NROW(i$reasons)) {
      data.frame(pair = paste(i$reasons$engine_a, "and", i$reasons$engine_b), label = i$reasons$label,
                 sentence = i$reasons$sentence)
    },
    notes = c(if (length(i$none)) paste0("No interval of its own from: ", list_names(i$none), "."))
  )
}

describe_versions <- function(x) {
  all <- unlist(unname(x$results), recursive = FALSE)
  all <- all[!duplicated(vapply(all, `[[`, "", "engine"))]
  all <- Filter(function(r) !is.na(r$version), all)
  name <- function(rs) list_names(vapply(rs, function(r) paste(r$engine, r$version), ""))
  tested <- settings_table()
  untested <- Filter(function(r) r$version != tested$tested_version[match(r$engine, tested$engine)], all)
  c(
    paste0("Versions: ", name(all), "."),
    if (length(untested)) paste0("We have not tested these versions: ", name(untested), "."),
    "Agreement is not proof. Packages can share the same mistake."
  )
}

describe_advice <- function(a) {
  label <- function(k) vapply(k, function(i) tolower(coefficient_choices[[i]]$label), "", USE.NAMES = FALSE)
  coefficients <- unique(a$values$coefficient)
  if (is.na(a$headline)) {
    title <- "No suggestion yet."
    lines <- NULL
  } else {
    title <- paste0(if (a$final) "Best option for your data: " else "First suggestion: ", a$headline,
                    if (a$if_one_thing) ", if the scale measures one thing", ".")
    lines <- c(
      a$because,
      vapply(coefficients, function(k) {
        v <- a$values[a$values$coefficient == k, ]
        paste0("Computed by: ", paste0(v$engine, " ", format_value(v$estimate, 0.01), collapse = ", "),
               if (length(coefficients) > 1) paste0(" (", label(k), ")"), ".")
      }, "", USE.NAMES = FALSE),
      if (length(a$also_accepted)) paste0("Also accepted by some experts: ", list_names(label(a$also_accepted)), "."),
      if (length(a$ruled_out)) paste0("Ruled out: ", list_names(label(a$ruled_out)), ".")
    )
  }
  lines <- c(
    lines,
    if (length(a$conflicts)) paste("Conflict:", a$conflicts),
    if (!is.null(a$if_user_right)) {
      c(paste0("If your answers are right: ", a$if_user_right, "."),
        paste0("If the data are right: ", a$if_data_right, ". Think about subscales."))
    } else if (length(a$unclear)) {
      paste("The data don't give a clear sign.", paste(a$unclear, collapse = " "))
    },
    if (length(a$notes)) paste("Note:", a$notes)
  )
  list(title = title, lines = lines)
}

say <- function(...) cat(strwrap(paste0(...), width = 78, exdent = 2), sep = "\n")

#' @export
print.second_opinion <- function(x, ...) {
  cat("Second opinion: ", describe_size(x), "\n", sep = "")
  for (line in describe_data(x)) say(line)
  print_comparisons(x)
  for (n in names(x$subscales)) {
    s <- x$subscales[[n]]
    cat("\n== ", n, ": ", describe_size(s), " ==\n", sep = "")
    for (line in describe_data(s)) say(line)
    print_comparisons(s)
    say(describe_advice(s$advice)$title)
  }
  if (!is.null(x$advice)) {
    cat("\n")
    print(x$advice)
  }
  cat("\n")
  for (line in describe_versions(x)) say(line)
  invisible(x)
}

print_comparisons <- function(x) {
  for (k in names(x$results)) {
    d <- describe_comparison(x, k)
    cat("\n", d$label, "\n", sep = "")
    cat(paste0("  ", formatC(d$engines, width = -18), d$values, "\n"), sep = "")
    say(d$verdict)
    print_reasons(d$reasons)
    for (note in d$notes) say(note)
    if (!is.null(d$intervals)) {
      cat("  95% confidence intervals\n")
      cat(paste0("  ", formatC(d$intervals$engines, width = -18), d$intervals$values, "\n"), sep = "")
      if (length(d$intervals$verdict)) say(d$intervals$verdict)
      print_reasons(d$intervals$reasons)
      for (note in d$intervals$notes) say(note)
    }
  }
  if (length(x$skipped)) {
    cat("\n")
    for (s in x$skipped) say(s)
  }
}

print_reasons <- function(reasons) {
  for (i in seq_len(NROW(reasons))) {
    say("- ", reasons$pair[i], ": ", reasons$label[i], ". ", reasons$sentence[i])
  }
}

#' @export
print.so_advice <- function(x, ...) {
  d <- describe_advice(x)
  say(d$title)
  for (line in d$lines) say(line)
  print_open_questions(checklist, x$answers)
  invisible(x)
}

print_open_questions <- function(questions, answers) {
  open <- setdiff(names(questions), names(answers))
  if (length(open)) {
    cat("\nConfirm a few things with answer_checklist() to get your final answer:\n")
    for (n in open) {
      say("- ", questions[[n]]$question, " ", n, " = ",
          paste0('"', questions[[n]]$choices, '"', collapse = " or "))
    }
  }
}
