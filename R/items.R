#' Compare what each item adds
#'
#' Shows the mean, spread and item-rest correlation of each item, and what each
#' package gives when the item is left out. An item-rest correlation is the
#' correlation between an item and the sum of the other items.
#'
#' Every package is run again without the item, on the same rows. This takes a
#' while with many items.
#'
#' @param x The output of [second_opinion()].
#' @return An object of class `so_items`. `items` is a data frame with one row
#'   per item, and `dropped` has one row per item, coefficient and package.
#' @examplesIf requireNamespace("psych", quietly = TRUE) && requireNamespace("ltm", quietly = TRUE)
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' item_statistics(second_opinion(d, 1:6, "alpha", c("psych", "ltm")))
#' @export
item_statistics <- function(x) {
  items <- x$data$items
  total <- rowSums(items)
  table <- data.frame(
    item = names(items), mean = vapply(items, mean, 1), sd = vapply(items, stats::sd, 1),
    item_rest = vapply(items, function(v) stats::cor(v, total - v), 1), row.names = NULL
  )
  # Leaving out an item changes which items belong to each subscale.
  results <- x$results[setdiff(names(x$results), "omega_hierarchical")]
  dropped <- do.call(rbind, unlist(unlist(lapply(names(results), function(k) {
    lapply(results[[k]], function(r) {
      if (r$status == "ok") lapply(seq_along(items), function(i) {
        new <- run_engine(r$engine, r$coefficient, items[-i], r$settings)
        data.frame(item = names(items)[i], coefficient = k, engine = r$engine,
                   all_items = r$estimate, without = new$estimate)
      })
    })
  }), recursive = FALSE), recursive = FALSE))
  structure(list(items = table, dropped = dropped, tolerance = x$tolerance), class = "so_items")
}

# One table for each coefficient, plus sentences about it.
describe_items <- function(s) {
  show <- function(v) ifelse(is.finite(v), format_value(v, s$tolerance), "none")
  main <- data.frame(Item = s$items$item, Mean = format_value(s$items$mean, .1), SD = format_value(s$items$sd, .1),
                     `Item-rest correlation` = show(s$items$item_rest), check.names = FALSE)
  low <- s$items$item[s$items$item_rest < .3]
  coefficients <- lapply(unique(s$dropped$coefficient), function(k) {
    d <- s$dropped[s$dropped$coefficient == k, ]
    engines <- unique(d$engine)
    value <- matrix(d$without, ncol = length(engines), dimnames = list(NULL, engines))
    rise <- matrix(d$without - d$all_items, ncol = length(engines))
    up <- apply(rise, 1, function(v) any(is.finite(v)) && all(v[is.finite(v)] > s$tolerance))
    gap <- apply(value, 1, function(v) if (sum(is.finite(v)) > 1) diff(range(v, na.rm = TRUE)) else NA)
    # The packages can differ by a constant amount, so compare the change instead.
    moves <- apply(rise, 1, function(v) if (sum(is.finite(v)) > 1) diff(range(v, na.rm = TRUE)) else NA)
    label <- coefficient_choices[[k]]$label
    list(
      title = paste(label, "without each item"),
      table = cbind(data.frame(Item = unique(d$item)), as.data.frame(apply(value, 2, show))),
      lines = c(
        if (any(is.finite(gap))) paste0("The largest gap between packages is ", format_value(max(gap, na.rm = TRUE), s$tolerance), "."),
        if (any(is.finite(moves))) {
          far <- unique(d$item)[which(!within_tolerance(moves, s$tolerance))]
          if (length(far)) paste0("The packages disagree on how much leaving out these items matters: ", list_names(far), ".")
          else "The packages agree on how much each item matters."
        },
        if (any(up)) paste0(label, " goes up by more than ", format(s$tolerance, scientific = FALSE),
                            " in every package without: ", list_names(unique(d$item)[up]),
                            ". Look at what the item asks before you drop it.")
      )
    )
  })
  c(list(list(title = "Items", table = main, lines = if (length(low)) {
    paste0("These items have an item-rest correlation below .30, a common rule of thumb: ", list_names(low), ".")
  })), coefficients)
}

#' @export
print.so_items <- function(x, ...) {
  for (part in describe_items(x)) {
    cat(part$title, "\n", sep = "")
    print(part$table, row.names = FALSE, right = FALSE)
    for (line in part$lines) say(line)
    cat("\n")
  }
  invisible(x)
}

html_items <- function(s) {
  unlist(lapply(describe_items(s), function(part) {
    row <- function(cells, tag) {
      first <- if (tag == "td") paste0('<th scope="row">', esc(cells[1]), "</th>") else paste0('<th scope="col">', esc(cells[1]), "</th>")
      paste0("<tr>", first, paste0("<", tag, if (tag == "th") ' scope="col"', ">", esc(cells[-1]), "</", tag, ">", collapse = ""), "</tr>")
    }
    rows <- vapply(seq_len(nrow(part$table)), function(i) row(unlist(part$table[i, ]), "td"), "")
    c(paste0("<h3>", esc(part$title), "</h3>"),
      paste0('<div class="scroll" tabindex="0" role="region" aria-label="', esc(part$title), '"><table><thead>'),
      row(names(part$table), "th"), "</thead><tbody>", rows, "</tbody></table></div>", html_p(part$lines))
  }))
}
