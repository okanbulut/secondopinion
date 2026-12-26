#' Run one exploratory factor analysis through several packages
#'
#' Each package uses its own defaults unless you choose one `rotation` for all.
#' The same factors can come out in a different order or pointing the other way,
#' so they are lined up first with Tucker's congruence coefficient. If the best
#' match for any factor is below .85, the packages found different factors and
#' their loadings are not compared one by one.
#'
#' Results agree when the largest gap in standardized loadings, correlations
#' between factors and unique variances is within `tolerance`. Fit measures are
#' not compared, because the packages define them differently here.
#'
#' @inheritParams prepare_data
#' @inheritParams compare_results
#' @param factors The number of factors.
#' @param packages Two or three of `"psych"`, `"factanal"` (part of R),
#'   `"lavaan"` and `"EFAtools"`.
#' @param rotation `NULL` for each package's own default, or `"oblimin"` (lets
#'   factors correlate) or `"varimax"` (keeps them unrelated) for all.
#' @param items_as `"numbers"`, or `"ordered"` for ordered categories. factanal
#'   has no method of its own for ordered categories.
#' @param answers Your answers to the checklist, if you have them. You can also
#'   add them later with [answer_checklist()].
#'   * `ordered`: Are the items ordered categories? `"yes"` or `"no"`.
#'   * `know_groups`: Do you already know which items should go together?
#'     `"yes"` or `"no"`.
#'   * `related`: Could the factors be related to each other? `"yes"`, `"no"` or
#'     `"not_sure"`.
#' @return An object of class `second_opinion_efa`. Print it to see the
#'   comparison. The factors in `x$results` are lined up with those of the first
#'   package.
#' @examplesIf all(c(requireNamespace("psych", quietly = TRUE), requireNamespace("GPArotation", quietly = TRUE)))
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' second_opinion_efa(d, items = 1:6, factors = 2, packages = c("psych", "factanal"))
#' @export
second_opinion_efa <- function(data, items, factors, packages = c("psych", "factanal", "lavaan"), rotation = NULL,
                               items_as = c("numbers", "ordered"), reverse = NULL, range = NULL,
                               tolerance = 0.01, answers = list()) {
  answers <- check_answers(answers, efa_checklist)
  check_tolerance(tolerance)
  items_as <- match.arg(items_as)
  if (!is.null(rotation)) rotation <- match.arg(rotation, c("oblimin", "varimax"))
  packages <- unique(packages)
  if (length(bad <- setdiff(packages, names(efa_engines())))) {
    stop("Second Opinion does not compare exploratory factor analysis in ", list_names(bad), ". Choose from ",
         list_names(names(efa_engines())), ".", call. = FALSE)
  }
  if (!length(packages) %in% 2:3) stop("Choose two or three packages.", call. = FALSE)
  if (length(unable <- Filter(function(p) !efa_can(p, items_as), packages))) {
    stop(list_names(unable), " has no method of its own for ordered categories.", call. = FALSE)
  }
  prepared <- prepare_data(data, items, reverse, range)
  check_ordered(prepared, items_as)
  check_factor_count(factors, length(prepared$items))

  results <- lapply(stats::setNames(packages, packages), run_efa, data = prepared$items, factors = factors,
                    settings = if (is.null(rotation)) list() else list(rotation = rotation), items_as = items_as)
  comparison <- compare_efa(results, tolerance)
  x <- structure(list(
    inputs = list(items = names(prepared$items), factors = as.integer(factors), packages = packages,
                  rotation = rotation, items_as = items_as, reverse = column_names(data, reverse), range = range),
    data = prepared, tolerance = tolerance, results = line_up_all(results), comparison = comparison,
    explanations = explain_efa(comparison, results, prepared$items, factors, tolerance)
  ), class = "second_opinion_efa")
  update_advice(x, answers)
}

check_ordered <- function(prepared, items_as) {
  if (items_as == "ordered" && max(prepared$n_options) > 10) {
    stop("These items have more than 10 different answers: ",
         list_names(names(prepared$items)[prepared$n_options > 10]), ". Treat them as numbers.", call. = FALSE)
  }
}

# The most factors that this many items can support, as in stats::factanal.
most_factors <- function(items) {
  m <- seq_len(items)
  min(8L, max(c(0L, m[(items - m)^2 >= items + m])))
}

check_factor_count <- function(factors, items) {
  if (!is.numeric(factors) || length(factors) != 1 || is.na(factors) || factors < 1 || factors != round(factors)) {
    stop("`factors` must be one whole number, such as 2.", call. = FALSE)
  }
  most <- most_factors(items)
  if (factors > most) {
    stop(items, " items can support ", if (most) paste("at most", most) else "no", if (most == 1) " factor" else " factors",
         " here. Choose fewer factors or more items.", call. = FALSE)
  }
}

# Tucker's congruence between each factor of a and each factor of b.
congruence <- function(a, b) crossprod(a, b) / sqrt(outer(colSums(a^2), colSums(b^2)))

# The order and direction of b's factors that fit those of a best.
match_factors <- function(a, b) {
  r <- congruence(a$loadings, b$loadings)
  n <- ncol(r)
  orders <- permutations(n)
  total <- rowSums(matrix(abs(r)[cbind(rep(seq_len(n), each = nrow(orders)), as.vector(orders))], nrow(orders)))
  order <- orders[which.max(total), ]
  best <- r[cbind(seq_len(n), order)]
  sign <- ifelse(best < 0, -1, 1)
  names <- colnames(a$loadings)
  b$loadings <- sweep(b$loadings[, order, drop = FALSE], 2, sign, "*")
  b$correlations <- b$correlations[order, order, drop = FALSE] * tcrossprod(sign)
  colnames(b$loadings) <- names
  dimnames(b$correlations) <- list(names, names)
  b$congruence <- abs(best)
  b
}

permutations <- function(n) {
  if (n == 1) return(matrix(1L))
  smaller <- permutations(n - 1)
  do.call(rbind, lapply(seq_len(n), function(first) cbind(first, smaller + (smaller >= first), deparse.level = 0)))
}

line_up_all <- function(results) {
  ok <- which(vapply(results, function(r) r$status == "ok", NA))
  for (i in ok[-1]) results[[i]] <- match_factors(results[[ok[1]]], results[[i]])
  results
}

efa_words <- c(loadings = "Loadings", correlations = "Correlations between factors", unique = "Unique variances")
same_factor <- 0.85

# The factor with the largest loading for each item.
home_factor <- function(r) max.col(abs(r$loadings), ties.method = "first")

compare_efa_pair <- function(a, b, tolerance) {
  b <- match_factors(a, b)
  same <- min(b$congruence) >= same_factor
  gaps <- c(
    loadings = if (same) max(abs(a$loadings - b$loadings)) else NA,
    correlations = if (same && ncol(a$loadings) > 1) max(abs(a$correlations - b$correlations)) else NA,
    unique = max(abs(a$unique - b$unique))
  )
  close <- within_tolerance(gaps, tolerance)
  list(gaps = gaps, congruence = min(b$congruence), same = same, close = close,
       agree = same && all(close, na.rm = TRUE),
       moved = if (same) rownames(a$loadings)[home_factor(a) != home_factor(b)] else character())
}

compare_efa <- function(results, tolerance) {
  ok <- names(Filter(function(r) r$status == "ok", results))
  index <- if (length(ok) > 1) utils::combn(ok, 2, simplify = FALSE) else list()
  pairs <- lapply(index, function(p) {
    c(list(engine_a = p[1], engine_b = p[2]), compare_efa_pair(results[[p[1]]], results[[p[2]]], tolerance))
  })
  list(agree = if (length(pairs)) all(vapply(pairs, `[[`, NA, "agree")) else NA, pairs = pairs)
}

explain_efa <- function(comparison, results, data, factors, tolerance) {
  seen <- list()
  rerun <- function(r, changes) {
    # A new rotation brings its own way of scaling rows.
    drop <- c("items_as", if (!is.null(changes$rotation)) "row_scaling")
    settings <- r$settings[setdiff(names(r$settings), drop)]
    settings[names(changes)] <- changes
    key <- paste(c(r$engine, names(settings), unlist(settings)), collapse = "|")
    if (is.null(seen[[key]])) seen[[key]] <<- run_efa(r$engine, data, factors, settings, r$settings$items_as)
    seen[[key]]
  }
  rows <- lapply(Filter(function(p) !p$agree, comparison$pairs), function(p) {
    explain_efa_pair(results[[p$engine_a]], results[[p$engine_b]], tolerance, rerun)
  })
  do.call(rbind, rows)
}

# Looks for the smallest set of settings that brings a pair together.
explain_efa_pair <- function(a, b, tolerance, rerun) {
  out <- function(label, cause, sentence) {
    data.frame(engine_a = a$engine, engine_b = b$engine, label = label, cause = cause, sentence = sentence)
  }
  targets <- efa_targets(a, b)
  sets <- unlist(lapply(seq_along(targets), function(k) utils::combn(names(targets), k, simplify = FALSE)),
                 recursive = FALSE)
  left <- NULL
  for (parts in sets) {
    new_a <- rerun(a, targets[parts])
    new_b <- rerun(b, targets[parts])
    if (new_a$status != "ok" || new_b$status != "ok") next
    gap <- compare_efa_pair(new_a, new_b, tolerance)
    if (gap$agree) {
      return(out("Different setting", paste(parts, collapse = " and "), paste(
        efa_contrast(a, b, parts), paste0(
          "With ", if (length(parts) > 1) "these" else "that", " matched, the largest gap in loadings is ",
          format_value(gap$gaps[["loadings"]], tolerance), "."
        ))))
    }
    left <- gap
  }
  # left now holds the gap with every setting matched.
  out("Unexplained", NA_character_, paste0(
    "We did not find the reason. ", if (is.null(left)) "We know of no setting that both packages allow."
    else if (left$same) paste0("With the settings we know about matched, a gap of ",
                               format_value(max(left$gaps, na.rm = TRUE), tolerance), " is left.")
    else "Even with the settings we know about matched, the packages find different factors."
  ))
}

# One value for each setting that differs and that both packages can use.
efa_targets <- function(a, b) {
  items_as <- a$settings$items_as
  both <- function(setting, rotation = NULL) {
    r <- function(x) if (is.null(rotation)) x$settings$rotation else rotation
    intersect(efa_allowed(a$engine, setting, items_as, r(a)), efa_allowed(b$engine, setting, items_as, r(b)))
  }
  pick <- function(setting, choices, wanted) {
    found <- intersect(c(a$settings[[setting]], b$settings[[setting]], wanted), choices)
    if (length(found)) found[1]
  }
  targets <- list()
  rotation <- a$settings$rotation
  if (a$settings$rotation != b$settings$rotation) {
    # A rotated solution is what people report, so unrotated comes last.
    rotation <- pick("rotation", setdiff(both("rotation"), "none"), "oblimin")
    targets$rotation <- rotation
  }
  if (a$settings$extraction != b$settings$extraction) {
    targets$extraction <- pick("extraction", both("extraction"), c("minres", "likelihood"))
  }
  # What each package does by itself with the rotation they now share.
  own <- function(x) {
    if (identical(x$settings$rotation, rotation)) return(x$settings$row_scaling)
    s <- efa_rows(x$engine, items_as, rotation)
    s$default[s$setting == "row_scaling"]
  }
  if (length(rotation) && !identical(own(a), own(b))) {
    shared <- both("row_scaling", rotation)
    targets$row_scaling <- intersect(c(own(a), own(b)), shared)[1]
  }
  if (a$settings$starts != b$settings$starts) targets$starts <- pick("starts", both("starts"), "many")
  Filter(function(v) length(v) && !is.na(v), targets)
}

efa_contrast <- function(a, b, parts) {
  # Row scaling may only matter for the rotation used to match them.
  known <- Filter(function(p) !is.null(a$settings[[p]]) && !is.null(b$settings[[p]]) &&
                    a$settings[[p]] != b$settings[[p]], parts)
  paste(c(if (length(known)) contrast(a, b, known), if (length(setdiff(parts, known))) {
    "They also differ in whether every item gets the same weight before the rotation."
  }), collapse = " ")
}
