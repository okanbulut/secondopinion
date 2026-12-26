code_semtools <- function(coefficient, settings) {
  fit <- quote(lavaan::cfa(model, data = items, std.lv = TRUE))
  reliability <- quote(semTools::compRelSEM(fit))
  if (settings$items_as == "ordered") fit$ordered <- TRUE
  if (coefficient == "alpha") {
    reliability$tau.eq <- TRUE
    if (settings$items_as == "ordered") reliability$ord.scale <- FALSE
  } else if (identical(settings$variance, "model")) {
    reliability$obs.var <- FALSE
  }
  c(standardize_line(settings), list(
    quote(model <- paste("f =~", paste(names(items), collapse = " + "))),
    bquote(fit <- .(fit)),
    quote(stopifnot(`The one-factor model did not converge.` = lavaan::lavInspect(fit, "converged"))),
    bquote(unlist(.(reliability))[[1]])
  ))
}
