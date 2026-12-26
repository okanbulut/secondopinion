#' Explain why packages differ
#'
#' For each pair of packages that differ, reruns them with one setting matched
#' at a time and checks whether the gap closes. Causes are found by rerunning,
#' never by guessing.
#'
#' @param comparison The output of [compare_results()].
#' @param data The items the results came from, such as
#'   `prepare_data(...)$items`.
#' @param groups The item numbers of each subscale, for omega hierarchical.
#' @return A data frame with one row per pair that differs. `label` is
#'   "Different definition", "Different setting", "Different calculation" or
#'   "Unexplained". `matched_a` and `matched_b` are the results once the cause
#'   is matched.
#' @examples
#' d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
#' if (all(engine_info()$installed)) {
#'   x <- compare_results(list(
#'     run_engine("psych", "alpha", d),
#'     run_engine("coefficientalpha", "alpha", d)
#'   ))
#'   explain_differences(x, d)$sentence
#' }
#' @export
explain_differences <- function(comparison, data, groups = NULL) {
  results <- comparison$results
  names(results) <- vapply(results, `[[`, "", "engine")
  differ <- comparison$pairs[!comparison$pairs$agree, ]
  rerun <- make_rerun(data, groups)
  rows <- lapply(seq_len(nrow(differ)), function(i) {
    explain_pair(results[[differ$engine_a[i]]], results[[differ$engine_b[i]]],
                 comparison$tolerance, rerun)
  })
  empty <- explanation(list(engine = ""), list(engine = ""), "", "", NULL, "")[0, ]
  out <- do.call(rbind, c(list(empty), rows))
  rownames(out) <- NULL
  out
}

explanation <- function(a, b, label, cause, matched, sentence) {
  data.frame(
    engine_a = a$engine, engine_b = b$engine, label = label, cause = cause,
    matched_a = if (is.null(matched)) NA_real_ else matched$a$estimate,
    matched_b = if (is.null(matched)) NA_real_ else matched$b$estimate,
    sentence = sentence
  )
}

# Remembers runs, so the same package and settings never run twice.
make_rerun <- function(data, groups = NULL) {
  seen <- list()
  function(result, changes) {
    settings <- result$settings
    settings[names(changes)] <- changes
    key <- paste(c(result$engine, result$coefficient, names(settings), unlist(settings)), collapse = "|")
    if (is.null(seen[[key]])) {
      seen[[key]] <<- run_engine(result$engine, result$coefficient, data, settings, groups)
    }
    seen[[key]]
  }
}

explain_pair <- function(a, b, tolerance, rerun) {
  if (a$definition != b$definition) return(explain_definition(a, b, tolerance, rerun))
  found <- search_settings(a, b, tolerance, rerun)
  if (is.null(found)) {
    return(explanation(a, b, "Unexplained", NA_character_, NULL, paste0(
      "We did not find the reason. Matching the settings we know about did not bring ",
      a$engine, " and ", b$engine, " together."
    )))
  }
  explanation(a, b, found$label, found$cause, found$matched, found$sentence)
}

# Definitions differ, so match those first. If a gap is left, look for a second
# reason with the definitions matched.
explain_definition <- function(a, b, tolerance, rerun) {
  parts <- intersect(c("items_as", "group_factors"), differing_settings(a, b))
  opening <- contrast(a, b, parts)
  matched <- best_match(a, b, parts, tolerance, rerun)
  if (is.null(matched)) {
    return(explanation(a, b, "Different definition", "definition", NULL,
                       paste(opening, "These are different coefficients, and we can't match them.")))
  }
  cause <- "definition"
  closing <- matched_sentence(matched, tolerance)
  if (!matched$closes) {
    more <- search_settings(matched$a, matched$b, tolerance, rerun)
    closing <- paste0("With that matched, a gap of ", format_gap(matched$gap, tolerance), " is left.")
    if (is.null(more)) {
      closing <- paste(closing, "We did not find the reason for the rest.")
    } else {
      cause <- paste0(cause, ", then ", more$cause)
      closing <- paste(closing, more$sentence)
      matched <- more$matched
    }
  }
  explanation(a, b, "Different definition", cause, matched, paste(opening, closing))
}

search_settings <- function(a, b, tolerance, rerun) {
  differ <- differing_settings(a, b)
  known <- read_rules("known_calculations.csv", a$coefficient)
  calculations <- intersect(differ, known$setting)
  settings <- setdiff(differ, calculations)

  # One setting at a time. Every setting that closes the gap is named.
  single <- closing_matches(as.list(settings), a, b, tolerance, rerun)
  if (length(single)) return(describe_settings(a, b, single, tolerance))

  pairs <- read_rules("known_pairs.csv", a$coefficient)
  pairs <- Filter(function(p) all(p %in% settings), Map(c, pairs$setting_1, pairs$setting_2))
  double <- closing_matches(unname(pairs), a, b, tolerance, rerun)
  if (length(double)) return(describe_settings(a, b, double, tolerance))

  # A known difference in calculation, alone first and then with settings matched.
  for (with in list(list(character()), as.list(settings), unname(pairs))) {
    candidates <- unlist(lapply(with, function(w) lapply(calculations, function(k) c(w, k))),
                         recursive = FALSE)
    found <- closing_matches(candidates, a, b, tolerance, rerun)
    if (length(found)) {
      out <- describe_settings(a, b, found[1], tolerance)
      out$label <- "Different calculation"
      return(out)
    }
  }
  NULL
}

differing_settings <- function(a, b) {
  shared <- intersect(names(a$settings), names(b$settings))
  shared[vapply(shared, function(n) a$settings[[n]] != b$settings[[n]], NA)]
}

closing_matches <- function(candidates, a, b, tolerance, rerun) {
  tried <- lapply(candidates, function(parts) best_match(a, b, parts, tolerance, rerun))
  Filter(function(m) !is.null(m) && m$closes, tried)
}

# Gives both packages the same value for each of the given settings. Tries every
# value that both allow, and keeps the one that leaves the smallest gap.
best_match <- function(a, b, parts, tolerance, rerun) {
  if (!length(parts)) return(NULL)
  shared <- lapply(stats::setNames(parts, parts), function(n) {
    intersect(allowed_values(a, n), allowed_values(b, n))
  })
  if (any(lengths(shared) == 0)) return(NULL)
  choices <- expand.grid(shared, stringsAsFactors = FALSE)
  best <- NULL
  for (i in seq_len(nrow(choices))) {
    target <- as.list(choices[i, , drop = FALSE])
    new_a <- rerun(a, target)
    new_b <- rerun(b, target)
    if (new_a$status != "ok" || new_b$status != "ok") next
    gap <- abs(new_a$estimate - new_b$estimate)
    if (is.null(best) || gap < best$gap) {
      best <- list(a = new_a, b = new_b, gap = gap, parts = parts,
                   closes = within_tolerance(gap, tolerance))
    }
  }
  best
}

allowed_values <- function(result, setting) {
  table <- engine_settings(result$engine, result$coefficient)
  strsplit(table$allowed[table$setting == setting], "|", fixed = TRUE)[[1]]
}

describe_settings <- function(a, b, matches, tolerance) {
  opening <- vapply(matches, function(m) contrast(a, b, m$parts), "")
  best <- matches[[which.min(vapply(matches, `[[`, 1, "gap"))]]
  sentence <- if (length(matches) == 1) {
    paste(opening, matched_sentence(best, tolerance))
  } else {
    paste("Either of these could be the reason, because matching any one of them closes the gap.",
          paste(opening, collapse = " "))
  }
  list(
    label = "Different setting",
    cause = paste(vapply(matches, function(m) paste(m$parts, collapse = " and "), ""), collapse = " or "),
    matched = best, sentence = sentence
  )
}

matched_sentence <- function(m, tolerance) {
  show <- function(r) paste(r$engine, "gives", format_value(r$estimate, tolerance))
  paste0("With ", if (length(m$parts) > 1) "these" else "that", " matched, ",
         show(m$a), " and ", show(m$b), ".")
}

digits_for <- function(tolerance) max(3, ceiling(-log10(tolerance)) + 1)
format_value <- function(v, tolerance) formatC(v, format = "f", digits = digits_for(tolerance))
format_gap <- format_value

# What each setting means, in words that follow a package's name.
setting_words <- list(
  items_as = c(numbers = "treated the items as numbers", ordered = "treated the items as ordered categories"),
  outliers = c(keep = "counted every case equally", downweight = "gave less weight to unusual cases"),
  scores = c(raw = "used the original scores", standardized = "put all items on the same scale first"),
  variance = c(observed = "used the loadings and the variance found in the data",
               model = "used the loadings and the variance its model expects",
               leftover = "used what is left after taking out each item's unique part"),
  group_factors = c(`1` = "used one factor", `3` = "used a general factor plus three group factors"),
  group_items = c(found = "worked out from the data which items go together",
                  given = "used the subscales you gave"),
  auto_reverse = c(yes = "reversed items that ran against the rest", no = "left every item as it was"),
  sample = c(n = "used the number of people for chi-square",
             n_minus_1 = "used the number of people minus one for chi-square"),
  extraction = c(minres = "used minimum residuals", likelihood = "used maximum likelihood",
                 principal_axis = "used principal axis factoring", weighted = "used weighted least squares"),
  rotation = c(oblimin = "rotated with oblimin", geomin = "rotated with geomin",
               varimax = "rotated with varimax, which keeps factors unrelated", none = "did not rotate the factors"),
  row_scaling = c(yes = "gave every item the same weight before rotating", no = "rotated the loadings as they were"),
  starts = c(one = "tried one starting point for the rotation", many = "tried many starting points for the rotation"),
  scoring = c(EAP = "scored people by the average of their likely trait levels (EAP)",
              MAP = "scored people by their single most likely trait level (MAP)",
              WLE = "scored people by weighted likelihood (WLE)"),
  cfi = c(open = "lets CFI go above 1", capped = "never reports a CFI above 1"),
  estimator = c(minres = "used minimum residuals", likelihood = "used maximum likelihood")
)

# One sentence for each setting, such as "ltm counted every case equally, while
# coefficientalpha gave less weight to unusual cases."
contrast <- function(a, b, parts) {
  paste(vapply(parts, function(p) {
    paste0(a$engine, " ", setting_words[[p]][[a$settings[[p]]]], ", while ",
           b$engine, " ", setting_words[[p]][[b$settings[[p]]]], ".")
  }, ""), collapse = " ")
}

read_rules <- function(file, coefficient) {
  rules <- utils::read.csv(system.file("settings", file, package = "secondopinion"), colClasses = "character")
  rules[rules$coefficient == coefficient, ]
}
