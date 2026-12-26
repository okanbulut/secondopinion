# 95% confidence intervals. Each package uses its own method, so an interval has
# a method and, like an estimate, the R lines that produced it.

interval_methods <- function() {
  utils::read.csv(system.file("settings", "intervals.csv", package = "secondopinion"), colClasses = "character")
}

# Words that follow a package's name.
interval_words <- c(
  feldt = "used Feldt's formula",
  robust = "used a robust standard error",
  bootstrap = "drew 1,000 new samples from your data"
)

code_interval <- function(engine, coefficient, method, outliers) {
  switch(engine,
    psych = list(
      quote(interval <- psych::alpha(items)$feldt),
      quote(c(interval$lower.ci[[1]], interval$upper.ci[[1]]))
    ),
    MBESS = {
      type <- c(feldt = "feldt", bootstrap = "perc", robust = if (coefficient == "alpha") "adf" else "mlr")[[method]]
      call <- bquote(MBESS::ci.reliability(items, type = .(coefficient), interval.type = .(type)))
      if (method == "bootstrap") call$B <- 1000
      c(if (method == "bootstrap") list(quote(set.seed(2026))),
        list(bquote(interval <- .(call)), quote(c(interval$ci.lower, interval$ci.upper))))
    },
    ltm = list(
      quote(set.seed(2026)),
      quote(as.numeric(ltm::cronbach.alpha(items, CI = TRUE, B = 1000)$ci))
    ),
    coefficientalpha = {
      call <- if (coefficient == "alpha") quote(coefficientalpha::alpha(items, se = TRUE, test = FALSE))
        else quote(coefficientalpha::omega(items, se = TRUE, test = FALSE))
      if (outliers == "keep") call$varphi <- 0
      # The interval that the package's summary() prints.
      list(bquote(fit <- .(call)),
           bquote(pmax(0, pmin(1, as.numeric(`$`(fit, .(as.name(coefficient)))) +
                                 c(-1, 1) * stats::qnorm(.975) * as.numeric(fit$se)))))
    }
  )
}

# Returns NULL when the package has no interval of its own for this coefficient.
run_interval <- function(engine, coefficient, data, method = NULL, outliers = NULL) {
  row <- interval_methods()
  row <- row[row$engine == engine & row$coefficient == coefficient, ]
  if (!nrow(row)) return(NULL)
  if (is.null(method)) method <- row$default
  if (is.null(outliers)) outliers <- if (engine == "coefficientalpha") "downweight" else "keep"
  lines <- code_interval(engine, coefficient, method, outliers)
  names(data) <- paste0("item", seq_along(data))
  done <- if (engine_installed(engine)) evaluate_lines(lines, data, size = 2)
    else list(value = c(NA_real_, NA_real_), message = "This package is not installed.")
  list(engine = engine, coefficient = coefficient, method = method, outliers = outliers,
       lower = done$value[1], upper = done$value[2], ok = all(is.finite(done$value)),
       message = done$message, call = lines_text(lines))
}

# Intervals exist for alpha and omega with the items treated as numbers.
find_intervals <- function(results, data, tolerance) {
  first <- results[[1]]
  if (!first$coefficient %in% c("alpha", "omega") || first$settings$items_as != "numbers") return(NULL)
  engines <- vapply(Filter(function(r) r$status == "ok", results), `[[`, "", "engine")
  all <- lapply(stats::setNames(engines, engines), run_interval, coefficient = first$coefficient, data = data)
  none <- names(Filter(is.null, all))
  all <- Filter(Negate(is.null), all)
  ok <- Filter(function(i) i$ok, all)
  pairs <- if (length(ok) > 1) utils::combn(names(ok), 2, simplify = FALSE)
  gaps <- vapply(pairs, function(p) interval_gap(ok[[p[1]]], ok[[p[2]]]), 1)
  reasons <- lapply(pairs[!within_tolerance(gaps, tolerance)], function(p) {
    explain_intervals(ok[[p[1]]], ok[[p[2]]], data, tolerance)
  })
  list(intervals = all, none = none, largest_gap = if (length(gaps)) max(gaps) else NA_real_,
       agree = if (length(gaps)) all(within_tolerance(gaps, tolerance)) else NA,
       reasons = do.call(rbind, reasons))
}

interval_gap <- function(a, b) max(abs(a$lower - b$lower), abs(a$upper - b$upper))

# Reruns both packages with the same method, where they share one.
explain_intervals <- function(a, b, data, tolerance) {
  row <- function(label, sentence) {
    data.frame(engine_a = a$engine, engine_b = b$engine, label = label, sentence = sentence)
  }
  differ <- c(
    if (a$method != b$method) paste0(a$engine, " ", interval_words[[a$method]], ", while ",
                                     b$engine, " ", interval_words[[b$method]], "."),
    if (a$outliers != b$outliers) contrast(list(engine = a$engine, settings = a), list(engine = b$engine, settings = b), "outliers")
  )
  allowed <- function(i) {
    m <- interval_methods()
    split_list(m$allowed[m$engine == i$engine & m$coefficient == i$coefficient])
  }
  shared <- intersect(allowed(a), allowed(b))
  if (length(differ) && !length(shared)) {
    return(row("Different method", paste(paste(differ, collapse = " "),
      "Neither package offers the other's method, so we can't test whether that is the whole reason.")))
  }
  gaps <- vapply(shared, function(method) {
    new <- lapply(list(a, b), function(i) run_interval(i$engine, i$coefficient, data, method, "keep"))
    if (new[[1]]$ok && new[[2]]$ok) interval_gap(new[[1]], new[[2]]) else Inf
  }, 1)
  best <- which.min(gaps)
  # With a stricter tolerance, a match within .01 is still named, with what is left.
  if (length(differ) && length(best) && within_tolerance(gaps[[best]], 0.01)) {
    return(row("Different method", paste(c(differ, if (within_tolerance(gaps[[best]], tolerance)) {
      "With that matched, the intervals agree."
    } else {
      c(paste0("With that matched, the ends are still ", format_value(gaps[[best]], tolerance), " apart."),
        if (shared[best] == "bootstrap") "This method draws random samples, so small gaps are expected.")
    }), collapse = " ")))
  }
  row("Unexplained", "We did not find the reason. Matching the methods we know about did not bring the intervals together.")
}

format_interval <- function(i, tolerance) {
  paste(format_value(i$lower, tolerance), "to", format_value(i$upper, tolerance))
}
