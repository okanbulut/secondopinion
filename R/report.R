#' A sentence for your paper
#'
#' Reports the suggested coefficient. If there is no suggestion yet, it reports
#' the coefficients you compared.
#'
#' @param x The output of [second_opinion()].
#' @return One or more sentences as text.
#' @examplesIf all(engine_info()$installed)
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' x <- second_opinion(d, 1:6, "alpha", c("psych", "ltm"))
#' report_sentence(x)
#' @export
report_sentence <- function(x) {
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
    if (length(unique(shown)) == 1) {
      paste0(label, " was ", shown[1], " ", size, ", computed with ", and_list(who), r, ".")
    } else {
      paste0(label, " ", size, " was ", and_list(paste(shown, "with", who)), r, ".")
    }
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
  prepare <- list(items = i$items)
  if (length(i$reverse)) prepare$reverse <- i$reverse
  if (length(i$range)) prepare$range <- i$range
  main <- c(prepare["items"], list(coefficient = i$coefficient, packages = i$packages), prepare[-1],
            list(tolerance = x$tolerance))
  if (length(x$advice$answers)) main$answers <- x$advice$answers
  if (length(i$cutoffs)) main$cutoffs <- i$cutoffs
  main$seed <- i$seed
  code <- function(f, args) {
    lines <- vapply(names(args), function(n) {
      paste0("  ", n, " = ", paste(trimws(deparse(args[[n]], width.cutoff = 70)), collapse = "\n    "))
    }, "")
    paste0(f, "(\n  mydata,\n", paste(lines, collapse = ",\n"), "\n)")
  }
  runs <- unlist(unname(x$results), recursive = FALSE)
  runs <- Filter(function(r) r$status == "ok", runs)
  calls <- vapply(runs, function(r) {
    paste0("# ", r$engine, ", ", gsub("_", " ", r$definition), "\n", r$call)
  }, "")
  paste0(c(
    "# Install once: remotes::install_github(\"okanbulut/secondopinion\")",
    "library(secondopinion)",
    paste0("mydata <- read_data(", deparse(file), ")"),
    paste0("result <- ", code("second_opinion", main)),
    "result",
    "",
    "# The call to each package, without Second Opinion doing the comparing",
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
  body <- c(
    "<header><h1>Second Opinion</h1>",
    html_p(paste0("Reliability of ", describe_size(x), ". Made on ", format(Sys.Date(), "%Y-%m-%d"), ".")),
    "</header><main>",
    html_p(paste0("Items: ", list_names(x$inputs$items), ".")),
    if (length(x$inputs$reverse)) html_p(paste0("Reversed: ", list_names(x$inputs$reverse), ".")),
    html_results(x),
    html_advice(x$advice),
    if (length(answers)) c("<h3>Your answers</h3><ul>", paste0("<li>", vapply(names(answers), function(n) {
      esc(paste(checklist[[n]]$question, gsub("_", " ", answers[[n]])))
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
