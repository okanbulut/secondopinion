# Connectors for item response theory. As for the other analyses, each returns
# the R lines that produce the result. tidy_* then puts the package's own
# numbers on one scale: the trait has an average of 0 and a spread of 1.

irt_models <- c("Rasch", "2PL", "3PL", "GRM", "PCM", "GPCM")
binary_models <- c("Rasch", "2PL", "3PL")
one_slope <- c("Rasch", "PCM")

irt_engines <- function() {
  list(
    mirt = list(models = irt_models, code = code_irt_mirt, tidy = tidy_mirt),
    TAM = list(models = c("Rasch", "2PL", "PCM", "GPCM"), code = code_irt_tam, tidy = tidy_tam),
    ltm = list(models = irt_models, code = code_irt_ltm, tidy = tidy_ltm),
    eRm = list(models = c("Rasch", "PCM"), code = code_irt_erm, tidy = tidy_erm)
  )
}

irt_can <- function(engine, model) model %in% irt_engines()[[engine]]$models
irt_installed <- function(engine) requireNamespace(engine, quietly = TRUE)

irt_settings_table <- function() {
  utils::read.csv(system.file("settings", "irt_settings.csv", package = "secondopinion"), colClasses = "character")
}

irt_allowed <- function(engine, setting) {
  s <- irt_settings_table()
  s <- s$allowed[s$engine == engine & s$setting == setting]
  if (length(s)) split_list(s) else character()
}

# Answers are numbered from a first value upwards, without gaps.
number_answers <- function(first) {
  if (first == 0) quote(items[] <- lapply(items, function(v) match(v, sort(unique(v))) - 1))
    else quote(items[] <- lapply(items, function(v) match(v, sort(unique(v)))))
}

code_irt_mirt <- function(settings, model) {
  type <- c(Rasch = "Rasch", `2PL` = "2PL", `3PL` = "3PL", GRM = "graded", PCM = "Rasch", GPCM = "gpcm")[[model]]
  fit <- bquote(mirt::mirt(items, 1, .(type), SE = TRUE, verbose = FALSE))
  if (settings$stop == "strict") {
    fit$TOL <- 1e-6
    fit$technical <- quote(list(NCYCLES = 3000))
  }
  if (settings$points == "many") fit$quadpts <- 121
  list(
    number_answers(0),
    bquote(fit <- .(fit)),
    bquote(list(estimates = mirt::coef(fit, IRTpars = TRUE, simplify = TRUE),
                errors = mirt::coef(fit, IRTpars = TRUE, printSE = TRUE),
                own = mirt::coef(fit, simplify = TRUE)$items,
                loglik = mirt::extract.mirt(fit, "logLik"), n_parameters = mirt::extract.mirt(fit, "nest"),
                settled = mirt::extract.mirt(fit, "converged"),
                scores = mirt::fscores(fit, method = .(settings$scoring))[, 1]))
  )
}

code_irt_tam <- function(settings, model) {
  fit <- if (model %in% one_slope) bquote(TAM::tam.mml(items, irtmodel = .(if (model == "Rasch") "1PL" else "PCM"), verbose = FALSE))
    else bquote(TAM::tam.mml.2pl(items, irtmodel = .(model), verbose = FALSE))
  control <- c(if (settings$stop == "strict") list(conv = 1e-6, convD = 1e-6, maxiter = 3000),
               if (settings$points == "many") list(nodes = quote(seq(-6, 6, length.out = 81))))
  if (length(control)) fit$control <- as.call(c(quote(list), control))
  scores <- if (settings$scoring == "EAP") quote(fit$person$EAP) else quote(TAM::tam.wle(fit, progress = FALSE)$theta)
  list(
    number_answers(0),
    bquote(fit <- .(fit)),
    bquote(list(estimates = fit$item_irt, variance = fit$variance[1], own = fit$xsi, slope_errors = fit$se.B[, 2, 1],
                loglik = stats::logLik(fit), settled = fit$iter < fit$control$maxiter, scores = .(scores)))
  )
}

code_irt_ltm <- function(settings, model) {
  fit <- switch(model,
    Rasch = quote(ltm::rasch(items)), `2PL` = quote(ltm::ltm(items ~ z1)), `3PL` = quote(ltm::tpm(items)),
    GRM = quote(ltm::grm(items, Hessian = TRUE)), PCM = quote(ltm::gpcm(items, constraint = "1PL")),
    GPCM = quote(ltm::gpcm(items))
  )
  if (settings$points == "many") fit$control <- quote(list(GHk = 41))
  method <- if (settings$scoring == "MAP") "EB" else "EAP"
  list(
    number_answers(if (model %in% binary_models) 0 else 1),
    bquote(fit <- .(fit)),
    quote(patterns <- unique(items)),
    bquote(scored <- ltm::factor.scores(fit, resp.patterns = patterns, method = .(method))$score.dat$z1),
    bquote(list(estimates = .(if (model %in% binary_models) quote(stats::coef(fit)) else quote(fit$coefficients)), errors = .(if (model == "PCM") NULL
                  else if (model == "Rasch") quote(sqrt(diag(stats::vcov(fit)))) else quote(summary(fit)$coefficients)),
                loglik = stats::logLik(fit), settled = fit$convergence == 0,
                scores = scored[match(do.call(paste, items), do.call(paste, patterns))]))
  )
}

code_irt_erm <- function(settings, model) {
  list(
    number_answers(0),
    if (model == "Rasch") quote(fit <- eRm::RM(items)) else quote(fit <- eRm::PCM(items)),
    if (model == "Rasch") quote(list(difficulties = -fit$betapar, own = fit$betapar, settled = fit$convergence == 1))
      else quote(list(difficulties = eRm::thresholds(fit)$threshtable[[1]][, -1], settled = fit$convergence == 1))
  )
}

# Each tidy function returns slopes, steps (a difficulty for each item, or one
# threshold in each column), guessing values and standard errors.
tidy_mirt <- function(v, model) {
  e <- as.matrix(v$estimates$items)
  spread <- if (model %in% one_slope) sqrt(v$estimates$cov[1]) else 1
  error <- function(name) vapply(v$errors[seq_len(nrow(e))], function(m) {
    if (nrow(m) > 1 && name %in% colnames(m)) as.numeric(m[2, name]) else NA_real_
  }, 1)
  list(
    slope = e[, "a"] * spread, steps = e[, grep("^b", colnames(e)), drop = FALSE] / spread,
    guessing = if (model == "3PL") e[, "g"],
    se = list(slope = if (!model %in% one_slope) error("a"), difficulty = if (model %in% binary_models) error("b")),
    scores = v$scores / spread, own = if (model %in% binary_models) v$own[, "d"],
    loglik = as.numeric(v$loglik), n_parameters = v$n_parameters
  )
}

tidy_tam <- function(v, model) {
  e <- v$estimates
  spread <- if (model %in% one_slope) sqrt(v$variance) else 1
  between <- as.matrix(e[grep("^tau", names(e))])
  steps <- if (model %in% binary_models || !ncol(between)) as.matrix(e$beta) else e$beta + between
  slopes <- if (!model %in% one_slope) as.numeric(v$slope_errors)
  list(
    slope = e$alpha * spread, steps = steps / spread,
    se = list(slope = slopes, difficulty = if (model == "Rasch") v$own$se.xsi),
    scores = as.numeric(v$scores) / spread, own = if (model %in% binary_models) v$own$xsi,
    loglik = as.numeric(v$loglik), n_parameters = attr(v$loglik, "df")
  )
}

tidy_ltm <- function(v, model) {
  e <- v$estimates
  if (is.list(e)) {
    # Items with different numbers of answers come as a list.
    most <- max(lengths(e))
    e <- t(vapply(e, function(x) c(x[-length(x)], rep(NA, most - length(x)), x[length(x)]), numeric(most)))
    colnames(e)[most] <- "Dscrmn"
    # Here ltm still holds the threshold times the slope.
    if (model == "GRM") e[, -most] <- e[, -most] / e[, most]
  }
  slope <- match("Dscrmn", colnames(e))
  errors <- function(name) {
    if (is.list(v$errors)) return(vapply(v$errors, function(m) m[nrow(m), "std.err"], 1))
    unname(v$errors[grep(paste0("^", name), rownames(v$errors)), "std.err"])
  }
  own_slopes <- !model %in% one_slope
  binary <- model %in% binary_models
  list(
    slope = e[, slope], steps = e[, setdiff(seq_len(ncol(e)), c(slope, match("Gussng", colnames(e)))), drop = FALSE],
    guessing = if (model == "3PL") e[, "Gussng"],
    se = list(slope = if (own_slopes) errors("Dscrmn"),
              difficulty = if (model == "Rasch") unname(v$errors[seq_len(nrow(e))]) else if (binary) errors("Dffclt")),
    scores = v$scores, own = if (binary) e[, "Dffclt"],
    loglik = as.numeric(v$loglik), n_parameters = attr(v$loglik, "df")
  )
}

# eRm does not estimate how spread out the trait is, so its difficulties can't
# go on the shared scale. They are compared with their average set to 0.
tidy_erm <- function(v, model) {
  list(centred = centre(as.matrix(v$difficulties)), own = if (model == "Rasch") v$own)
}

centre <- function(steps) steps - mean(steps, na.rm = TRUE)

run_irt <- function(engine, data, model, settings = list()) {
  s <- irt_settings_table()
  s <- s[s$engine == engine, ]
  all <- as.list(stats::setNames(s$default, s$setting))
  all[names(settings)] <- settings
  for (n in names(all)) {
    if (!all[[n]] %in% irt_allowed(engine, n)) stop(engine, " can't use ", all[[n]], " for ", n, ".", call. = FALSE)
  }
  lines <- irt_engines()[[engine]]$code(all, model)
  items <- names(data)
  names(data) <- paste0("item", seq_along(data))
  done <- if (irt_installed(engine)) evaluate_lines(lines, data, size = NULL)
    else list(value = NULL, message = paste0("Install ", engine, " to use this package."))
  r <- if (!is.null(done$value)) tidy_irt(irt_engines()[[engine]]$tidy(done$value, model), items, model)
  main <- if (is.null(r$slope)) r$centred else c(r$slope, r$steps[, 1], r$loglik)
  ok <- length(main) > 0 && all(is.finite(main[!is.na(main) | is.null(r$centred)]))
  c(list(engine = engine, settings = all, version = engine_version(engine), status = if (ok) "ok" else "no_result",
         message = if (!ok && !nzchar(done$message)) "The package gave no usable numbers." else done$message,
         call = lines_text(lines), settled = !isFALSE(as.logical(done$value$settled))), if (ok) r)
}

tidy_irt <- function(r, items, model) {
  named <- function(v) if (!is.null(v)) stats::setNames(as.numeric(v), items)
  table <- function(m) {
    if (is.null(m)) return(NULL)
    m <- matrix(as.numeric(m), length(items))
    colnames(m) <- if (ncol(m) > 1) paste("step", seq_len(ncol(m))) else "difficulty"
    rownames(m) <- items
    m
  }
  r$slope <- named(r$slope)
  r$steps <- table(r$steps)
  r$guessing <- named(r$guessing)
  r$se <- Filter(length, lapply(r$se, named))
  r$own <- named(r$own)
  # With a slope of 1 for every item, as in eRm.
  if (model %in% one_slope && !is.null(r$steps)) r$centred <- centre(r$steps * r$slope)
  r$centred <- table(r$centred)
  r
}
