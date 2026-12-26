# The same calls run in ordinary R (reference.R) and in the browser (app.R).

groups <- list(a = c("x1", "x2", "x3"), b = c("x4", "x5", "x6"), c = c("x7", "x8", "x9"))
first_number <- function(x) as.numeric(unlist(x))[1]
quiet <- function(expr) {
  utils::capture.output(value <- suppressMessages(suppressWarnings(expr)))
  value
}
kept <- new.env()

fit_lavaan <- function(d) lavaan::cfa(paste(names(groups), "=~", sapply(groups, paste, collapse = " + ")), d, std.lv = TRUE)
fit_sem <- function(d) {
  model <- sem::cfa(text = paste(paste0(names(groups), ": ", sapply(groups, paste, collapse = ", ")), collapse = "\n"),
                    reference.indicators = FALSE)
  sem::sem(model, data = d)
}
fit_openmx <- function(d) {
  library(OpenMx)
  items <- unlist(groups, use.names = FALSE)
  factors <- names(groups)
  paths <- lapply(factors, function(f) mxPath(f, groups[[f]], values = .7 * mean(sapply(d, sd))))
  model <- do.call(mxModel, c(list("cfa", type = "RAM", manifestVars = items, latentVars = factors), paths, list(
    mxPath(items, arrows = 2, values = .5 * sapply(d[items], var)),
    mxPath(factors, arrows = 2, free = FALSE, values = 1),
    mxPath(factors, arrows = 2, connect = "unique.bivariate", values = .3),
    mxPath("one", items, values = colMeans(d[items])), mxData(d, type = "raw"))))
  fit <- mxRun(model, silent = TRUE)
  summary(fit, refModels = mxRefModels(fit, run = TRUE))
}
communality <- function(l, phi = diag(ncol(l))) sum(diag(unclass(l) %*% phi %*% t(unclass(l))))

calls <- list(
  list("lavaan", "CFA chi-square", function(d) lavaan::fitMeasures(kept$l <- fit_lavaan(d), "chisq")),
  list("lavaan", "CFA CFI", function(d) lavaan::fitMeasures(kept$l, "cfi")),
  list("sem", "CFA chi-square", function(d) summary(kept$s <- fit_sem(d))$chisq),
  list("sem", "CFA CFI", function(d) summary(kept$s, fit.indices = "CFI")$CFI),
  list("sem", "CFA loading of x1", function(d) sem::standardizedCoefficients(kept$s)[1, 2]),
  list("OpenMx", "CFA chi-square", function(d) (kept$m <- fit_openmx(d))$Chi),
  list("OpenMx", "CFA CFI", function(d) kept$m$CFI),
  list("psych", "EFA defaults, communalities", function(d) sum(psych::fa(d, 3)$communality)),
  list("psych", "EFA defaults, largest loading", function(d) max(abs(psych::fa(d, 3)$loadings))),
  list("stats", "factanal, largest loading", function(d) max(abs(factanal(d, 3)$loadings))),
  list("lavaan", "EFA defaults, largest loading", function(d)
    max(abs(lavaan::lavInspect(lavaan::efa(d, 3, output = "lavaan"), "std")$lambda))),
  list("EFAtools", "EFA defaults, communalities", function(d) sum(EFAtools::EFA(as.data.frame(d), 3)$h2)),
  list("EFAtools", "EFA ML oblimin, largest loading", function(d)
    max(abs(EFAtools::EFA(as.data.frame(d), 3, method = "ML", rotation = "oblimin")$rot_loadings))),
  list("EFAtools", "parallel analysis", function(d) {
    set.seed(1)
    p <- EFAtools::PARALLEL(as.data.frame(d), eigen_type = "PCA", n_datasets = 100)
    p$n_fac_PCA
  }),
  list("psych", "parallel analysis", function(d) {
    set.seed(1)
    psych::fa.parallel(d, fa = "fa", plot = FALSE, n.iter = 20)$nfact
  })
)

run_calls <- function(d) {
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
      value <- tryCatch(first_number(quiet(x[[3]](d))),
                        error = function(e) { message <<- conditionMessage(e); NA_real_ })
    )[["elapsed"]]
    version <- tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) "none")
    data.frame(package = pkg, version = version, what = x[[2]],
               value = sprintf("%.12f", value), load_s = loaded[[pkg]], run_s = secs,
               message = gsub("[\t\r\n]+", " ", message))
  })
  do.call(rbind, rows)
}
