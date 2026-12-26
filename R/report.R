#' A sentence for your paper
#'
#' Reports the suggested coefficient. If there is no suggestion yet, it reports
#' the coefficients you compared. For a factor analysis or an item response
#' model, it reports the method, the main results and whether the packages agreed.
#'
#' @param x The output of [second_opinion()], [second_opinion_efa()],
#'   [second_opinion_cfa()] or [second_opinion_irt()].
#' @return One or more sentences as text.
#' @examplesIf all(engine_info()$installed)
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' x <- second_opinion(d, 1:6, "alpha", c("psych", "ltm"))
#' report_sentence(x)
#' @export
report_sentence <- function(x) {
  if (inherits(x, "second_opinion_cfa")) return(cfa_sentence(x))
  if (inherits(x, "second_opinion_efa")) return(efa_sentence(x))
  if (inherits(x, "second_opinion_irt")) return(irt_sentence_for_paper(x))
  # With one coefficient for each subscale, the whole scale is left out.
  parts <- vapply(names(x$subscales), function(n) paste0(n, ": ", scale_sentence(x$subscales[[n]])), "")
  only_parts <- length(parts) && identical(x$advice$answers$score, "subscales")
  paste(c(if (!only_parts) scale_sentence(x), parts), collapse = " ")
}

scale_sentence <- function(x) {
  values <- x$advice$values
  if (!NROW(values)) values <- compared_values(x)
  if (!nrow(values)) return("No package gave a result to report.")
  paste(vapply(unique(values$coefficient), function(k) {
    v <- values[values$coefficient == k, ]
    label <- coefficient_choices[[k]]$label
    who <- paste(v$engine, vapply(v$engine, engine_version, ""))
    size <- paste0("for the ", length(x$data$items), " items (n = ", x$data$n_used, ")")
    shown <- drop_zero(format_value(v$estimate, 0.01))
    r <- paste0(" in R ", getRversion())
    first <- if (length(unique(shown)) == 1) {
      paste0(label, " was ", shown[1], " ", size, ", computed with ", and_list(who), r, ".")
    } else {
      paste0(label, " ", size, " was ", and_list(paste(shown, "with", who)), r, ".")
    }
    i <- Filter(function(i) i$ok && i$engine %in% v$engine, x$intervals[[k]]$intervals)
    if (length(i)) {
      i <- i[[1]]
      first <- paste0(first, " The 95% confidence interval from ", i$engine, " was [",
                      drop_zero(format_value(i$lower, 0.01)), ", ", drop_zero(format_value(i$upper, 0.01)), "].")
    }
    first
  }, "", USE.NAMES = FALSE), collapse = " ")
}

compared_values <- function(x) {
  rows <- lapply(names(x$results), function(k) {
    ok <- Filter(function(r) r$status == "ok", x$results[[k]])
    data.frame(coefficient = rep(k, length(ok)), engine = vapply(ok, `[[`, "", "engine"),
               estimate = vapply(ok, `[[`, 1, "estimate"))
  })
  do.call(rbind, rows)
}

cfa_sentence <- function(x) {
  ok <- Filter(function(r) r$status == "ok", x$results)
  if (!length(ok)) return("No package gave a result to report.")
  full <- Filter(function(r) !anyNA(r$fit), ok)
  r <- c(full, ok)[[1]]
  who <- function(r) paste(r$engine, r$version)
  n <- length(x$inputs$factors)
  short <- function(v) drop_zero(format_value(v, 0.01))
  given <- names(r$fit)[!is.na(r$fit) & names(r$fit) %in% c("cfi", "rmsea", "srmr")]
  others <- setdiff(names(ok), r$engine)
  paste0(
    "A confirmatory factor analysis with ", n, if (n == 1) " factor" else " correlated factors", " (",
    length(x$data$items), " items, n = ", x$data$n_used, ")",
    if (x$inputs$items_as == "ordered") ", with the items as ordered categories,",
    " was run with ", who(r), " in R ", getRversion(), ".",
    if (!is.na(r$fit[["chisq"]])) {
      paste0(" Fit: ", if (x$inputs$items_as == "ordered") "scaled ", "chi-square(", r$fit[["df"]], ") = ",
             formatC(r$fit[["chisq"]], format = "f", digits = 2), ", ",
             and_list(paste(cfa_words[given], "=", vapply(r$fit[given], short, ""))), ".")
    },
    " Standardized loadings ranged from ", short(min(cfa_values(r, "loadings"))), " to ",
    short(max(cfa_values(r, "loadings"))), ".",
    if (length(others)) {
      paste0(" ", and_list(vapply(ok[others], who, "")),
             if (isTRUE(x$comparison$agree)) " gave the same results within " else " gave results that differed by more than ",
             drop_zero(format(x$tolerance, scientific = FALSE)), ".")
    }
  )
}

efa_sentence <- function(x) {
  ok <- Filter(function(r) r$status == "ok", x$results)
  if (!length(ok)) return("No package gave a result to report.")
  n <- x$inputs$factors
  pairs <- x$comparison$pairs
  moved <- unique(unlist(lapply(pairs, `[[`, "moved")))
  method <- function(r) paste0(r$engine, if (r$engine != "factanal") paste0(" ", r$version), " (", efa_method(r), ")")
  paste0(
    "An exploratory factor analysis with ", n, if (n == 1) " factor" else " factors", " (", length(x$data$items),
    " items, n = ", x$data$n_used, ")", if (x$inputs$items_as == "ordered") ", with the items as ordered categories,",
    " was run in R ", getRversion(), " with ", and_list(vapply(ok, method, "")), ".",
    if (!length(pairs)) ""
    else if (isTRUE(x$comparison$agree)) {
      paste0(" The results agreed within ", drop_zero(format(x$tolerance, scientific = FALSE)), ".")
    } else if (!all(vapply(pairs, `[[`, NA, "same"))) " The packages found different factors."
    else paste0(
      if (length(moved)) paste0(" The packages disagreed on the factor of ", and_list(moved), ".")
      else if (n > 1) " Every item had its largest loading on the same factor in each package.",
      " Loadings differed by up to ",
      drop_zero(format_value(max(vapply(pairs, function(p) p$gaps[["loadings"]], 1)), 0.01)), "."
    )
  )
}

irt_sentence_for_paper <- function(x) {
  ok <- Filter(function(r) r$status == "ok", x$results)
  if (!length(ok)) return("No package gave a result to report.")
  fitted <- Filter(function(r) !is.null(r$steps), ok)
  r <- c(fitted, ok)[[1]]
  others <- setdiff(names(ok), r$engine)
  who <- function(r) paste(r$engine, r$version)
  short <- function(v) format_value(v, 0.01)
  p <- x$comparison$pairs
  differ <- unique(unlist(lapply(p, function(q) names(q$close)[!q$close & !is.na(q$close)])))
  steps <- if (x$inputs$model %in% binary_models) "Difficulties" else "Thresholds"
  range_of <- function(v) paste("ranged from", short(min(v, na.rm = TRUE)), "to", short(max(v, na.rm = TRUE)))
  own <- !x$inputs$model %in% one_slope
  paste0(
    "The ", irt_names[[x$inputs$model]], " was fitted to ", length(x$data$items), " items (n = ", x$data$n_used, ") with ",
    who(r), " in R ", getRversion(), ".",
    if (!is.null(r$steps)) paste0(
      " With the trait at a mean of 0 and a standard deviation of 1, ",
      if (own) paste("slopes", range_of(r$slope)) else paste("the shared slope was", short(r$slope[1])),
      " and ", tolower(steps), " ", range_of(r$steps), "."
    ),
    if (length(others)) paste0(
      " The same model was run with ", and_list(vapply(ok[others], who, "")), ".",
      if (isTRUE(x$comparison$agree)) paste0(" The results agreed within ", drop_zero(format(x$tolerance, scientific = FALSE)), ".")
      else paste0(" The packages differed on ", and_list(irt_sentence(differ, x$inputs$model)), ".")
    )
  )
}

drop_zero <- function(v) sub("^(-?)0\\.", "\\1.", v)

and_list <- function(v) {
  n <- length(v)
  if (n < 3) return(paste(v, collapse = " and "))
  paste0(paste(v[-n], collapse = ", "), " and ", v[n])
}

#' R code that repeats the analysis
#'
#' @inheritParams report_sentence
#' @param file The name of your data file.
#' @return R code as text. The first part repeats the whole comparison. The
#'   second part shows the call to each package.
#' @examplesIf all(engine_info()$installed)
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' cat(report_code(second_opinion(d, 1:6, "alpha", c("psych", "ltm"))))
#' @export
report_code <- function(x, file = "mydata.csv") {
  i <- x$inputs
  cfa <- inherits(x, "second_opinion_cfa")
  efa <- inherits(x, "second_opinion_efa")
  irt <- inherits(x, "second_opinion_irt")
  prepare <- list(items = if (cfa) names(x$data$items) else i$items)
  if (length(i$reverse)) prepare$reverse <- i$reverse
  if (length(i$range)) prepare$range <- i$range
  main <- c(if (cfa) i[c("factors", "packages", "items_as")]
            else if (efa) Filter(length, i[c("items", "factors", "packages", "rotation", "items_as")])
            else if (irt) Filter(length, i[c("items", "model", "packages", "key")])
            else c(prepare["items"], i[c("coefficient", "packages")]),
            prepare[-1], list(tolerance = x$tolerance))
  if (length(x$advice$answers)) main$answers <- x$advice$answers
  if (length(i$cutoffs)) main$cutoffs <- i$cutoffs
  if (length(i$subscales)) main$subscales <- i$subscales
  if (isFALSE(i$intervals)) main$intervals <- FALSE
  main$seed <- i$seed
  code <- function(f, args) {
    lines <- vapply(names(args), function(n) {
      paste0("  ", n, " = ", paste(trimws(deparse(args[[n]], width.cutoff = 70)), collapse = "\n    "))
    }, "")
    paste0(f, "(\n  mydata,\n", paste(lines, collapse = ",\n"), "\n)")
  }
  runs <- if (cfa || efa || irt) unname(x$results) else unlist(unname(x$results), recursive = FALSE)
  runs <- Filter(function(r) r$status == "ok", runs)
  calls <- vapply(runs, function(r) {
    paste0("# ", r$engine, ", ", if (cfa) "confirmatory factor analysis" else if (efa) "exploratory factor analysis"
           else if (irt) irt_names[[i$model]] else gsub("_", " ", r$definition), "\n", r$call)
  }, "")
  ranges <- Filter(function(i) i$ok, unlist(lapply(unname(x$intervals), `[[`, "intervals"), recursive = FALSE))
  calls <- c(calls, vapply(unname(ranges), function(i) {
    paste0("# ", i$engine, ", 95% confidence interval for ", i$coefficient, "\n", i$call)
  }, ""))
  paste0(c(
    "# Install once: remotes::install_github(\"okanbulut/secondopinion\")",
    "library(secondopinion)",
    paste0("mydata <- read_data(", deparse(file), ")"),
    paste0("result <- ", code(if (cfa) "second_opinion_cfa" else if (efa) "second_opinion_efa"
                              else if (irt) "second_opinion_irt" else "second_opinion", main)),
    "result",
    "",
    "# The call to each package, without Second Opinion doing the comparing",
    if (length(i$key)) c(
      paste0("key <- ", paste(deparse(unname(i$key)), collapse = "")),
      paste0("mydata[", paste(deparse(i$items), collapse = ""), "] <- Map(function(v, right) as.numeric(toupper(trimws(v)) == toupper(right)),"),
      paste0("  mydata[", paste(deparse(i$items), collapse = ""), "], key)")
    ),
    paste0("items <- ", code("prepare_data", prepare), "$items"),
    "names(items) <- paste0(\"item\", seq_along(items))",
    calls, ""
  ), collapse = "\n")
}

#' Save a report
#'
#' Writes one HTML file that opens without an internet connection.
#'
#' @inheritParams report_code
#' @param path Where to save the report.
#' @return `path`, invisibly.
#' @examplesIf all(engine_info()$installed)
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' x <- second_opinion(d, 1:6, "alpha", c("psych", "ltm"))
#' report_html(x, tempfile(fileext = ".html"))
#' @export
report_html <- function(x, path, file = "mydata.csv") {
  css <- readLines(system.file("app", "www", "style.css", package = "secondopinion"), encoding = "UTF-8")
  answers <- x$advice$answers
  cfa <- inherits(x, "second_opinion_cfa")
  questions <- checklist_of(x)
  body <- c(
    "<header><h1>Second Opinion</h1>",
    html_p(paste0(if (cfa) "Confirmatory factor analysis of "
                  else if (inherits(x, "second_opinion_efa")) "Exploratory factor analysis of "
                  else if (inherits(x, "second_opinion_irt")) "Item response theory for " else "Reliability of ", describe_size(x), ". Made on ", format(Sys.Date(), "%Y-%m-%d"), ".")),
    "</header><main>",
    html_p(if (cfa) paste0(names(x$inputs$factors), ": ", vapply(x$inputs$factors, list_names, ""), ".")
      else paste0("Items: ", list_names(x$inputs$items), ".")),
    if (length(x$inputs$reverse)) html_p(paste0("Reversed: ", list_names(x$inputs$reverse), ".")),
    html_results(x),
    html_advice(x$advice),
    if (length(answers)) c("<h3>Your answers</h3><ul>", paste0("<li>", vapply(names(answers), function(n) {
      esc(paste(questions[[n]]$question, gsub("_", " ", answers[[n]])))
    }, ""), "</li>"), "</ul>"),
    "<h2>Sentence for your paper</h2>", html_p(report_sentence(x)),
    "<h2>R code</h2>", paste0("<pre>", esc(report_code(x, file)), "</pre>"),
    html_versions(x), "</main>"
  )
  writeLines(enc2utf8(c(
    "<!DOCTYPE html>", '<html lang="en"><head><meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    "<title>Second Opinion report</title><style>", css, "</style></head><body>", body, "</body></html>"
  )), path, useBytes = TRUE)
  invisible(path)
}
