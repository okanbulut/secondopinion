# Connectors for exploratory factor analysis. The last line of each gives a list
# with the standardized loadings and the correlations between factors.

efa_engines <- function() {
  list(
    psych = list(needs = c("psych", "GPArotation"), code = code_efa_psych),
    factanal = list(needs = "GPArotation", code = code_efa_factanal),
    lavaan = list(needs = "lavaan", code = code_efa_lavaan),
    EFAtools = list(needs = "EFAtools", code = code_efa_efatools)
  )
}

efa_starts <- 30

code_efa_psych <- function(settings, factors) {
  fit <- bquote(psych::fa(items, nfactors = .(factors), fm = .(c(
    minres = "minres", likelihood = "ml", principal_axis = "pa"
  )[[settings$extraction]]), rotate = .(settings$rotation)))
  if (settings$items_as == "ordered") fit$cor <- "poly"
  if (settings$starts == "many" && settings$rotation == "oblimin") fit$n.rotations <- efa_starts
  list(
    bquote(fit <- .(fit)),
    quote(list(loadings = unclass(fit$loadings), correlations = fit$Phi))
  )
}

code_efa_factanal <- function(settings, factors) {
  oblimin <- settings$rotation == "oblimin"
  rotate <- quote(GPArotation::oblimin(unclass(fit$loadings)))
  if (identical(settings$row_scaling, "yes")) rotate$normalize <- TRUE
  if (settings$starts == "many") rotate$randomStarts <- efa_starts
  c(
    list(bquote(fit <- stats::factanal(items, factors = .(factors),
                                       rotation = .(if (oblimin) "none" else settings$rotation)))),
    if (oblimin && factors > 1) {
      list(bquote(rotated <- .(rotate)),
           quote(list(loadings = unclass(rotated$loadings), correlations = rotated$Phi)))
    } else {
      list(quote(list(loadings = unclass(fit$loadings), correlations = NULL)))
    }
  )
}

code_efa_lavaan <- function(settings, factors) {
  # Standard errors are not compared, and leaving them out saves time.
  fit <- bquote(lavaan::efa(data = items, nfactors = .(factors), rotation = .(settings$rotation), se = "none"))
  if (settings$items_as == "ordered") fit$ordered <- TRUE
  if (settings$extraction == "minres") {
    fit$estimator <- "ULS"
    # Without this, items with more spread would count more.
    if (settings$items_as == "numbers") fit$std.ov <- TRUE
  }
  # lavaan 0.7 writes these names with an underscore.
  new <- "rotation_args" %in% names(formals(lavaan::efa))
  extra <- c(if (identical(settings$row_scaling, "yes") && settings$rotation != "varimax") list(row_weights = "kaiser"),
             if (settings$starts == "one") list(rstarts = 1L))
  if (length(extra)) {
    if (!new) names(extra) <- gsub("_", ".", names(extra))
    fit[[if (new) "rotation_args" else "rotation.args"]] <- as.call(c(quote(list), extra))
  }
  list(
    bquote(fit <- .(fit)[[1]]),
    quote(stopifnot(`The model did not converge.` = lavaan::lavInspect(fit, "converged"))),
    quote(solution <- lavaan::lavInspect(fit, "std")),
    quote(list(loadings = solution$lambda, correlations = solution$psi))
  )
}

code_efa_efatools <- function(settings, factors) {
  fit <- bquote(EFAtools::EFA(items, n_factors = .(factors), method = .(c(
    minres = "ULS", likelihood = "ML", principal_axis = "PAF"
  )[[settings$extraction]]), rotation = .(if (factors == 1) "none" else settings$rotation)))
  if (settings$items_as == "ordered") fit$cor_method <- "poly"
  if (identical(settings$row_scaling, "no")) fit$normalize <- FALSE
  if (settings$starts == "one") fit$random_starts <- 1
  result <- if (settings$rotation == "none" || factors == 1) {
    quote(list(loadings = unclass(fit$unrot_loadings), correlations = NULL))
  } else {
    quote(list(loadings = unclass(fit$rot_loadings), correlations = fit$Phi))
  }
  list(bquote(fit <- .(fit)), result)
}

efa_settings_table <- function() {
  utils::read.csv(system.file("settings", "efa_settings.csv", package = "secondopinion"), colClasses = "character")
}

# The settings that apply, given how the items are treated and the rotation.
efa_rows <- function(engine, items_as, rotation = NULL) {
  s <- efa_settings_table()
  s <- s[s$engine == engine & s$items_as %in% c("any", items_as), ]
  if (is.null(rotation)) rotation <- s$default[s$setting == "rotation"]
  s[s$rotation %in% c("any", rotation), ]
}

efa_allowed <- function(engine, setting, items_as = "numbers", rotation = NULL) {
  s <- efa_rows(engine, items_as, rotation)
  unlist(strsplit(s$allowed[s$setting == setting], "|", fixed = TRUE))
}

efa_can <- function(engine, items_as) nrow(efa_rows(engine, items_as)) > 0
efa_installed <- function(engine) all(vapply(efa_engines()[[engine]]$needs, requireNamespace, NA, quietly = TRUE))

# factanal is part of R, so its version is the version of R.
efa_version <- function(engine) if (engine == "factanal") as.character(getRversion()) else engine_version(engine)

run_efa <- function(engine, data, factors, settings = list(), items_as = "numbers") {
  s <- efa_rows(engine, items_as, settings$rotation)
  all <- as.list(stats::setNames(s$default, s$setting))
  # Row scaling means nothing for some rotations, and is then left out.
  settings <- settings[names(settings) %in% names(all)]
  all[names(settings)] <- settings
  for (n in names(all)) {
    if (!all[[n]] %in% efa_allowed(engine, n, items_as, all$rotation)) {
      stop(engine, " can't use ", all[[n]], " for ", n, ".", call. = FALSE)
    }
  }
  all$items_as <- items_as
  labels <- list(items = names(data), factors = paste("Factor", seq_len(factors)))
  installed <- efa_installed(engine)
  lines <- if (installed) efa_engines()[[engine]]$code(all, as.integer(factors)) else list()
  names(data) <- paste0("item", seq_along(data))
  done <- if (!installed) list(value = NULL, message = paste0("Install ", list_names(efa_engines()[[engine]]$needs), " to use this package."))
    else with_fixed_seed(2026, evaluate_lines(lines, data, size = NULL))
  ok <- !is.null(done$value) && all(is.finite(done$value$loadings))
  if (ok && is.null(done$value$correlations)) done$value$correlations <- diag(factors)
  c(list(engine = engine, settings = all, version = efa_version(engine), status = if (ok) "ok" else "no_result",
         message = done$message, call = lines_text(lines)),
    if (ok) efa_solution(done$value, labels))
}

# Turns each factor so that its larger loadings are positive.
efa_solution <- function(value, labels) {
  loadings <- matrix(as.numeric(value$loadings), length(labels$items), dimnames = labels)
  correlations <- matrix(as.numeric(value$correlations), length(labels$factors),
                         dimnames = list(labels$factors, labels$factors))
  sign <- ifelse(colSums(loadings^3) < 0, -1, 1)
  loadings <- sweep(loadings, 2, sign, "*")
  correlations <- correlations * tcrossprod(sign)
  list(loadings = loadings, correlations = correlations,
       unique = 1 - rowSums((loadings %*% correlations) * loadings))
}
