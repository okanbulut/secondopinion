# HTML for the report and the website. All text goes through esc().

esc <- function(x) {
  for (r in list(c("&", "&amp;"), c("<", "&lt;"), c(">", "&gt;"), c('"', "&quot;"))) {
    x <- gsub(r[1], r[2], x, fixed = TRUE)
  }
  x
}

html_p <- function(x, class = NULL) {
  if (!length(x)) return(NULL)
  paste0("<p", if (!is.null(class)) paste0(' class="', class, '"'), ">", esc(x), "</p>")
}

html_results <- function(x) {
  c(html_p(describe_data(x), "note"),
    unlist(lapply(names(x$results), function(k) html_comparison(x, k))),
    html_p(x$skipped, "note"))
}

html_comparison <- function(x, k) {
  d <- describe_comparison(x, k)
  agree <- x$comparisons[[k]]$agree
  c('<section class="comparison">', paste0("<h2>", esc(d$label), "</h2>"),
    html_line(d, x$tolerance, agree),
    html_p(d$verdict, if (isFALSE(agree)) "verdict differ" else "verdict"),
    if (NROW(d$reasons)) c("<h3>Why they differ</h3><dl>", paste0(
      "<dt>", esc(d$reasons$pair), "</dt><dd><strong>", esc(d$reasons$label), ".</strong> ",
      esc(d$reasons$sentence), "</dd>"
    ), "</dl>"),
    html_p(d$notes, "note"), "</section>")
}

# Each package gets a row with its value as a mark on a shared line. The shaded
# band is as wide as the tolerance, so marks that fit inside it agree.
html_line <- function(d, tolerance, agree) {
  ok <- is.finite(d$estimates)
  if (any(ok)) {
    middle <- mean(range(d$estimates[ok]))
    span <- max(diff(range(d$estimates[ok])) * 1.3, tolerance * 4)
    place <- function(v) round(50 + 100 * (v - middle) / span, 2)
    band <- paste0("left:", place(middle - tolerance / 2), "%;width:", round(100 * tolerance / span, 2), "%")
  }
  rows <- vapply(seq_along(d$engines), function(i) {
    paste0('<li><span class="who">', esc(d$engines[i]), "</span>",
           if (ok[i]) {
             paste0('<span class="track" aria-hidden="true"><span class="band" style="', band,
                    '"></span><span class="mark" style="left:', place(d$estimates[i]), '%"></span></span>',
                    '<span class="value">', esc(d$values[i]), "</span>")
           } else {
             paste0('<span class="failed">', esc(d$values[i]), "</span>")
           }, "</li>")
  }, "")
  c('<ul class="line">', rows, "</ul>",
    if (sum(ok) > 1) html_p(paste0("The shaded band is ", format(tolerance, scientific = FALSE),
                                   " wide. Marks that fit inside it agree."), "key"))
}

html_advice <- function(a) {
  d <- describe_advice(a)
  c('<section class="advice" aria-live="polite">', paste0("<h2>", esc(d$title), "</h2>"), html_p(d$lines), "</section>")
}

html_versions <- function(x) c("<footer>", html_p(describe_versions(x)), "</footer>")
