# Connectors for confirmatory factor analysis. As for reliability, each returns
# the R lines that produce the result. The last line gives a list with the fit
# measures, the standardized loadings and the correlations between factors.
# groups holds the item numbers of each factor.

cfa_engines <- function() {
  list(
    lavaan = list(needs = "lavaan", code = code_cfa_lavaan),
    sem = list(needs = "sem", code = code_cfa_sem),
    OpenMx = list(needs = "OpenMx", code = code_cfa_openmx)
  )
}

cfa_measures <- c("chisq", "df", "cfi", "rmsea", "srmr")

code_cfa_lavaan <- function(settings, groups) {
  ordered <- settings$items_as == "ordered"
  model <- paste0("factor", seq_along(groups), " =~ ",
                  vapply(groups, function(g) paste0("item", g, collapse = " + "), ""), collapse = "\n")
  fit <- quote(lavaan::cfa(model, data = items, std.lv = TRUE))
  if (ordered) fit$ordered <- TRUE
  if (identical(settings$sample, "n_minus_1")) fit$likelihood <- "wishart"
  # The usual measures miss poor fit with ordered items, so take the robust ones.
  measures <- if (ordered) c("chisq.scaled", "df.scaled", "cfi.robust", "rmsea.robust", "srmr") else cfa_measures
  list(
    bquote(model <- .(model)),
    bquote(fit <- .(fit)),
    quote(stopifnot(`The model did not converge.` = lavaan::lavInspect(fit, "converged"))),
    quote(solution <- lavaan::lavInspect(fit, "std")),
    bquote(list(fit = lavaan::fitMeasures(fit, .(measures)),
                loadings = solution$lambda, correlations = solution$psi))
  )
}

code_cfa_sem <- function(settings, groups) {
  factors <- paste0("factor", seq_along(groups))
  both <- if (length(groups) > 1) utils::combn(factors, 2)
  # One line for each loading, each factor variance (fixed at 1) and each correlation.
  model <- paste(c(
    unlist(Map(function(f, g) paste0(f, " -> item", g, ", load", g), factors, groups)),
    paste0(factors, " <-> ", factors, ", NA, 1"),
    if (length(both)) paste0(both[1, ], " <-> ", both[2, ], ", ", both[1, ], "_", both[2, ])
  ), collapse = "\n")
  # sem multiplies the misfit by N - 1, so N + 1 makes it use the number of people.
  fit <- if (settings$sample == "n") quote(sem::sem(model, S = stats::cov(items), N = nrow(items) + 1))
    else quote(sem::sem(model, S = stats::cov(items), N = nrow(items)))
  list(
    bquote(model <- sem::specifyModel(text = .(model), quiet = TRUE)),
    bquote(fit <- .(fit)),
    quote(stopifnot(`The model did not converge.` = fit$convergence)),
    quote(measures <- summary(fit, fit.indices = c("CFI", "RMSEA", "SRMR"))),
    bquote(factors <- .(factors)),
    quote(list(fit = c(measures$chisq, measures$df, measures$CFI, measures$RMSEA[1], measures$SRMR),
               loadings = fit$A[names(items), factors, drop = FALSE] / sqrt(diag(fit$C)),
               correlations = fit$P[factors, factors, drop = FALSE]))
  )
}

code_cfa_openmx <- function(settings, groups) {
  ordered <- settings$items_as == "ordered"
  factors <- paste0("factor", seq_along(groups))
  paths <- lapply(seq_along(groups), function(i) {
    bquote(OpenMx::mxPath(.(factors[i]), .(paste0("item", groups[[i]])), values = start[.(groups[[i]])]))
  })
  model <- as.call(c(list(quote(OpenMx::mxModel), "cfa", type = "RAM", manifestVars = quote(names(items)),
                          latentVars = quote(factors)), paths,
                     quote(OpenMx::mxPath(factors, arrows = 2, free = FALSE, values = 1)),
                     if (length(groups) > 1) {
                       quote(OpenMx::mxPath(factors, arrows = 2, connect = "unique.bivariate", values = 0.3))
                     },
                     if (ordered) {
                       list(quote(OpenMx::mxPath(names(items), arrows = 2, free = FALSE, values = 1)),
                            quote(OpenMx::mxPath("one", names(items), free = FALSE, values = 0)),
                            quote(OpenMx::mxFitFunctionWLS("DWLS")))
                     } else {
                       list(quote(OpenMx::mxPath(names(items), arrows = 2, values = 0.5 * diag(stats::cov(items)))),
                            quote(OpenMx::mxPath("one", names(items), values = colMeans(items))))
                     },
                     if (ordered) quote(OpenMx::mxData(categories, type = "raw")) else quote(OpenMx::mxData(items, type = "raw"))))
  # A model that fits better than chance expects gives a CFI above 1. OpenMx
  # leaves it there.
  cfi <- if (identical(settings$cfi, "capped")) quote(min(CFI, 1)) else quote(CFI)
  thresholds <- quote(for (i in names(items)) {
    steps <- cumsum(table(items[[i]])) / nrow(items)
    model <- OpenMx::mxModel(model, OpenMx::mxThreshold(
      i, nThresh = length(steps) - 1, free = TRUE, values = stats::qnorm(steps[-length(steps)])
    ))
  })
  c(
    list(bquote(factors <- .(factors))),
    # OpenMx looks for some of its own functions among the attached packages.
    list(quote(library(OpenMx))),
    if (ordered) {
      list(quote(categories <- as.data.frame(lapply(items, function(v) OpenMx::mxFactor(v, levels = sort(unique(v)))))),
           quote(start <- rep(0.7, length(items))))
    } else {
      list(quote(start <- 0.7 * sqrt(diag(stats::cov(items)))))
    },
    list(bquote(model <- .(model))),
    if (ordered) list(thresholds),
    list(
      quote(fit <- OpenMx::mxRun(model, silent = TRUE)),
      quote(stopifnot(`The model did not converge.` = fit$output$status$code %in% c(0, 1))),
      if (ordered) {
        # Its chi-square for ordered items is another statistic than lavaan's.
        quote(measures <- rep(NA, 5))
      } else {
        bquote(measures <- with(summary(fit, refModels = OpenMx::mxRefModels(fit, run = TRUE)),
                               c(Chi, ChiDoF, .(cfi), RMSEA, NA)))
      },
      quote(loadings <- fit$A$values[names(items), factors, drop = FALSE]),
      quote(correlations <- fit$S$values[factors, factors, drop = FALSE]),
      quote(variances <- rowSums((loadings %*% correlations) * loadings) + diag(fit$S$values)[names(items)]),
      quote(list(fit = measures, loadings = loadings / sqrt(variances), correlations = correlations))
    )
  )
}

cfa_settings_table <- function() {
  utils::read.csv(system.file("settings", "cfa_settings.csv", package = "secondopinion"), colClasses = "character")
}

cfa_allowed <- function(engine, setting) {
  s <- cfa_settings_table()
  split_list(s$allowed[s$engine == engine & s$setting == setting])
}

cfa_installed <- function(engine) all(vapply(cfa_engines()[[engine]]$needs, requireNamespace, NA, quietly = TRUE))

run_cfa <- function(engine, data, groups, settings = list()) {
  s <- cfa_settings_table()
  s <- s[s$engine == engine, ]
  all <- as.list(stats::setNames(s$default, s$setting))
  all[names(settings)] <- settings
  for (n in names(all)) {
    if (!all[[n]] %in% cfa_allowed(engine, n)) stop(engine, " can't use ", all[[n]], " for ", n, ".", call. = FALSE)
  }
  labels <- list(items = names(data), factors = names(groups))
  lines <- cfa_engines()[[engine]]$code(all, groups)
  names(data) <- paste0("item", seq_along(data))
  done <- if (cfa_installed(engine)) evaluate_lines(lines, data, size = NULL)
    else list(value = NULL, message = paste0("Install ", engine, " to use this package."))
  ok <- !is.null(done$value) && all(is.finite(done$value$loadings))
  c(list(engine = engine, settings = all, version = engine_version(engine), status = if (ok) "ok" else "no_result",
         message = done$message, call = lines_text(lines)),
    if (ok) tidy_solution(done$value, labels))
}

# A factor can point either way. Turns each one so that most of its loadings
# are positive, and puts the user's names back.
tidy_solution <- function(value, labels) {
  loadings <- matrix(as.numeric(value$loadings), length(labels$items), dimnames = labels)
  correlations <- matrix(as.numeric(value$correlations), length(labels$factors),
                         dimnames = list(labels$factors, labels$factors))
  sign <- ifelse(colSums(loadings) < 0, -1, 1)
  list(fit = stats::setNames(as.numeric(value$fit), cfa_measures),
       loadings = sweep(loadings, 2, sign, "*"),
       correlations = correlations * tcrossprod(sign))
}
