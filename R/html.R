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

# The first column names the row. Wide tables scroll inside their own box.
html_table <- function(table, title) {
  row <- function(cells, tag) {
    scope <- if (tag == "th") ' scope="col"'
    paste0("<tr>", if (tag == "th") '<th scope="col">' else '<th scope="row">', esc(cells[1]), "</th>",
           paste0("<", tag, scope, ">", esc(cells[-1]), "</", tag, ">", collapse = ""), "</tr>")
  }
  rows <- vapply(seq_len(nrow(table)), function(i) row(unlist(table[i, ]), "td"), "")
  c(paste0('<div class="scroll" tabindex="0" role="region" aria-label="', esc(title), '"><table><thead>'),
    row(names(table), "th"), "</thead><tbody>", rows, "</tbody></table></div>")
}

html_cfa <- function(x) {
  d <- describe_cfa(x)
  between <- cfa_correlation_table(x)
  c(html_p(describe_data(x), "note"),
    '<section class="comparison cfa"><h2>Confirmatory factor analysis</h2>',
    html_p(d$verdict, if (isFALSE(x$comparison$agree)) "verdict differ" else "verdict"),
    if (NROW(d$reasons)) c("<h3>Why they differ</h3>", html_reasons(d$reasons)),
    html_p(d$notes, "note"),
    if (length(d$fit)) {
      fit <- cbind(Result = unname(cfa_words[cfa_measures]), as.data.frame(d$fit, optional = TRUE))
      at <- match(fit$Result, d$measures$result)
      fit$`Largest gap` <- d$measures$gap[at]
      fit$` ` <- d$measures$verdict[at]
      loadings <- cfa_loading_table(x)
      loadings <- cbind(Item = loadings$item, Factor = loadings$factor, loadings[-(1:2)])
      c("<h3>Fit</h3>", html_table(fit, "Fit"),
        "<h3>Standardized loadings</h3>", html_table(unnamed_gap(loadings), "Standardized loadings"),
        if (!is.null(between)) {
          names(between)[1] <- "Factors"
          c("<h3>Correlations between factors</h3>", html_table(unnamed_gap(between), "Correlations between factors"))
        })
    }, "</section>")
}

html_efa <- function(x) {
  d <- describe_efa(x)
  tables <- efa_loading_tables(x)
  between <- efa_correlation_table(x)
  gaps <- d$gaps
  names(gaps) <- c("Result", "Largest gap", " ")
  c(html_p(describe_data(x), "note"),
    '<section class="comparison efa"><h2>Exploratory factor analysis</h2>',
    html_p(d$verdict, if (isFALSE(x$comparison$agree)) "verdict differ" else "verdict"),
    if (NROW(d$reasons)) c("<h3>Why they differ</h3>", html_reasons(d$reasons)),
    html_p(d$notes, "note"),
    if (length(d$methods)) c(
      "<h3>Methods</h3>", html_table(data.frame(Package = names(d$methods), Method = unname(d$methods)), "Methods"),
      "<h3>Largest gaps</h3>", html_table(gaps, "Largest gaps")
    ),
    unlist(lapply(names(tables), function(t) {
      table <- unnamed_gap(tables[[t]])
      names(table)[1] <- "Item"
      c(paste0("<h3>Standardized loadings, ", esc(t), "</h3>"), html_table(table, paste("Standardized loadings,", t)))
    })),
    if (!is.null(between)) {
      names(between)[1] <- "Factors"
      c("<h3>Correlations between factors</h3>", html_table(unnamed_gap(between), "Correlations between factors"))
    }, "</section>")
}

html_count <- function(x) {
  d <- describe_count(x)
  c(html_p(d$title, "verdict"), if (!is.null(d$table)) html_table(d$table, "Suggested number of factors"),
    html_p(d$lines, "note"))
}

unnamed_gap <- function(table) {
  names(table)[names(table) == "gap"] <- " "
  table
}

html_results <- function(x) {
  if (inherits(x, "second_opinion_cfa")) return(html_cfa(x))
  if (inherits(x, "second_opinion_efa")) return(html_efa(x))
  if (inherits(x, "second_opinion_irt")) return(html_irt(x))
  c(html_p(describe_data(x), "note"),
    unlist(lapply(names(x$results), function(k) html_comparison(x, k))),
    html_p(x$skipped, "note"), html_subscales(x))
}

html_comparison <- function(x, k) {
  d <- describe_comparison(x, k)
  agree <- x$comparisons[[k]]$agree
  c('<section class="comparison">', paste0("<h2>", esc(d$label), "</h2>"),
    html_line(d, x$tolerance, agree),
    html_p(d$verdict, if (isFALSE(agree)) "verdict differ" else "verdict"),
    if (NROW(d$reasons)) c("<h3>Why they differ</h3>", html_reasons(d$reasons)),
    html_p(d$notes, "note"), html_intervals(d$intervals), "</section>")
}

html_reasons <- function(reasons) {
  if (!NROW(reasons)) return(NULL)
  c("<dl>", paste0("<dt>", esc(reasons$pair), "</dt><dd><strong>", esc(reasons$label), ".</strong> ",
                   esc(reasons$sentence), "</dd>"), "</dl>")
}

html_intervals <- function(i) {
  if (is.null(i)) return(NULL)
  c("<h3>95% confidence intervals</h3><ul class=\"intervals\">",
    paste0("<li><span class=\"who\">", esc(i$engines), "</span><span class=\"range\">", esc(i$values), "</span></li>"),
    "</ul>", html_p(i$verdict), html_reasons(i$reasons), html_p(i$notes, "note"))
}

html_subscales <- function(x) {
  unlist(lapply(names(x$subscales), function(n) {
    s <- x$subscales[[n]]
    c('<section class="subscale">', paste0("<h2>", esc(n), "</h2>"),
      html_p(paste0(describe_size(s), ": ", list_names(s$inputs$items), ".")),
      gsub("(</?)h3>", "\\1h4>", gsub("(</?)h2>", "\\1h3>", html_results(s))),
      html_p(describe_advice(s$advice)$title, "verdict"), "</section>")
  }))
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
  d <- if (inherits(a, "so_advice")) describe_advice(a) else describe_factor_advice(a)
  c('<section class="advice" aria-live="polite">', paste0("<h2>", esc(d$title), "</h2>"), html_p(d$lines), "</section>")
}

html_versions <- function(x) c("<footer>", html_p(if (inherits(x, "second_opinion_cfa")) describe_cfa(x)$versions
  else if (inherits(x, "second_opinion_efa")) describe_efa(x)$versions
  else if (inherits(x, "second_opinion_irt")) describe_irt(x)$versions
  else describe_versions(x)), "</footer>")

html_irt <- function(x) {
  d <- describe_irt(x)
  tables <- irt_tables(x)
  own <- irt_own(x)
  gaps <- d$gaps
  names(gaps) <- c("Result", "Largest gap", " ")
  heads <- c(item = "Item", step = "Threshold", result = "Result")
  named <- function(table) {
    table <- unnamed_gap(table)
    at <- names(table) %in% names(heads)
    names(table)[at] <- heads[names(table)[at]]
    table
  }
  c(html_p(describe_data(x), "note"),
    '<section class="comparison irt"><h2>', paste0("Item response theory, ", esc(irt_names[[x$inputs$model]])), "</h2>",
    html_p(d$verdict, if (isFALSE(x$comparison$agree)) "verdict differ" else "verdict"),
    if (NROW(d$reasons)) c("<h3>Why they differ</h3>", html_reasons(d$reasons)),
    html_p(d$notes, "note"),
    if (nrow(gaps)) c("<h3>Largest gaps</h3>", html_table(gaps, "Largest gaps")),
    html_curves(x), html_p(d$curves, "note"),
    unlist(lapply(names(tables), function(t) c(paste0("<h3>", esc(t), "</h3>"), html_table(named(tables[[t]]), t)))),
    if (!is.null(d$fit)) c("<h3>Fit</h3>", html_table(named(d$fit), "Fit")),
    if (!is.null(own)) c("<details><summary>What each package prints itself</summary>", html_p(own$words),
                         html_table(named(own$table), "What each package prints itself"), "</details>"),
    "</section>")
}

# One small picture for each item, with a line for each package. Lines on top of
# each other mean the packages predict the same answers.
html_curves <- function(x) {
  ok <- Filter(function(r) r$status == "ok" && !is.null(r$steps), x$results)
  if (!length(ok)) return(NULL)
  trait <- seq(-3, 3, by = 0.1)
  curves <- lapply(ok, irt_curves, model = x$inputs$model, trait = trait)
  items <- names(ok[[1]]$slope)
  left <- 24; width <- 130; top <- 6; height <- 80
  line <- function(v) paste0(round(left + (trait + 3) / 6 * width, 1), ",", round(top + (1 - v) * height, 1), collapse = " ")
  pictures <- vapply(seq_along(items), function(i) {
    paste0(
      '<figure><svg viewBox="0 0 160 104" role="img" aria-label="', esc(paste("Curves for", items[i])), '">',
      '<path class="axis" d="M', left, " ", top, "V", top + height, "H", left + width, '"/>',
      '<text x="20" y="11" text-anchor="end">1</text><text x="20" y="', top + height, '" text-anchor="end">0</text>',
      '<text x="', left, '" y="99" text-anchor="middle">-3</text><text x="', left + width / 2, '" y="99" text-anchor="middle">0</text>',
      '<text x="', left + width, '" y="99" text-anchor="middle">3</text>',
      paste0('<polyline class="curve c', seq_along(ok), '" points="', vapply(curves, function(m) line(m[, i]), ""), '"/>', collapse = ""),
      "</svg><figcaption>", esc(items[i]), "</figcaption></figure>"
    )
  }, "")
  c("<h3>Item curves</h3>", '<ul class="legend">',
    paste0('<li><svg viewBox="0 0 28 8" aria-hidden="true"><path class="curve c', seq_along(ok), '" d="M1 4H27"/></svg>', esc(names(ok)), "</li>"),
    "</ul>", '<div class="curves">', pictures, "</div>")
}
