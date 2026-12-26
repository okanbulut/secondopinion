# The same calls run in ordinary R (reference.R) and in the browser (app.R).

one_factor <- function(d) paste("f =~", paste(names(d), collapse = " + "))
fit_cfa <- function(d, ...) lavaan::cfa(one_factor(d), data = d, std.lv = TRUE, ...)
first_number <- function(x) as.numeric(unlist(x))[1]
quiet <- function(expr) {
  utils::capture.output(value <- suppressMessages(suppressWarnings(expr)))
  value
}

# d5: 5 response options. d4: 4 response options.
calls <- list(
  list("psych", "alpha", function(d5, d4) psych::alpha(d5)$total$raw_alpha),
  list("psych", "omega total", function(d5, d4) psych::omega(d5, plot = FALSE)$omega.tot),
  list("psych", "omega hierarchical", function(d5, d4) psych::omega(d5, plot = FALSE)$omega_h),
  list("ltm", "alpha", function(d5, d4) ltm::cronbach.alpha(d5)$alpha),
  list("semTools", "alpha", function(d5, d4) semTools::compRelSEM(fit_cfa(d5), tau.eq = TRUE)),
  list("semTools", "omega", function(d5, d4) semTools::compRelSEM(fit_cfa(d5))),
  list("semTools", "categorical omega", function(d5, d4)
    semTools::compRelSEM(fit_cfa(d4, ordered = names(d4)))),
  list("semTools", "robust CFI, ordered items", function(d5, d4)
    lavaan::fitMeasures(fit_cfa(d4, ordered = names(d4)), "cfi.robust")),
  list("coefficientalpha", "alpha, default", function(d5, d4)
    coefficientalpha::alpha(d5, test = FALSE)$alpha),
  list("coefficientalpha", "alpha, all cases equal", function(d5, d4)
    coefficientalpha::alpha(d5, varphi = 0, test = FALSE)$alpha),
  list("coefficientalpha", "omega, default", function(d5, d4)
    coefficientalpha::omega(d5, test = FALSE)$omega),
  list("MBESS", "alpha", function(d5, d4)
    MBESS::ci.reliability(d5, type = "alpha", interval.type = "none")$est),
  list("MBESS", "omega", function(d5, d4)
    MBESS::ci.reliability(d5, type = "omega", interval.type = "none")$est),
  list("MBESS", "categorical omega", function(d5, d4)
    MBESS::ci.reliability(d4, type = "categorical", interval.type = "none")$est),
  list("MBESS", "categorical omega, lavaan attached", function(d5, d4) {
    library(lavaan)
    MBESS::ci.reliability(d4, type = "categorical", interval.type = "none")$est
  }),
  list("haven", "SPSS file, sum of all answers", function(d5, d4)
    sum(as.matrix(haven::read_sav("d5.sav"))))
)

run_calls <- function(d5, d4) {
  loaded <- list()
  rows <- lapply(calls, function(x) {
    pkg <- x[[1]]
    if (is.null(loaded[[pkg]])) {
      loaded[[pkg]] <<- system.time(
        ok <- tryCatch({ loadNamespace(pkg); "" }, error = conditionMessage)
      )[["elapsed"]]
    }
    message <- ""
    secs <- system.time(
      value <- tryCatch(first_number(quiet(x[[3]](d5, d4))),
                        error = function(e) { message <<- conditionMessage(e); NA_real_ })
    )[["elapsed"]]
    version <- tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) "none")
    data.frame(package = pkg, version = version, what = x[[2]],
               value = sprintf("%.12f", value), load_s = loaded[[pkg]], run_s = secs,
               message = gsub("[\t\r\n]+", " ", message))
  })
  do.call(rbind, rows)
}
