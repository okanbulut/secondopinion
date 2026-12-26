code_psych <- function(coefficient, settings, groups) {
  if (coefficient == "alpha") {
    if (settings$items_as == "ordered") {
      return(list(quote(correlations <- psych::polychoric(items)$rho),
                  quote(psych::alpha(correlations)$total$raw_alpha)))
    }
    if (settings$scores == "standardized") return(list(quote(psych::alpha(items)$total$std.alpha)))
    return(list(quote(psych::alpha(items)$total$raw_alpha)))
  }
  if (identical(settings$group_items, "given")) {
    if (settings$scores == "raw") {
      return(list(quote(stop("psych works out omega hierarchical this way only with items on the same scale."))))
    }
    return(c(standardize_line(settings), group_model(groups),
             list(quote(psych::omegaFromSem(fit, plot = FALSE)$omega))))
  }
  call <- quote(psych::omega(items, plot = FALSE))
  if (settings$group_factors != "3") call$nfactors <- as.numeric(settings$group_factors)
  if (settings$auto_reverse == "no") call$flip <- FALSE
  if (settings$scores == "raw") call$covar <- TRUE
  if (settings$estimator == "likelihood") call$fm <- "ml"
  if (coefficient == "omega_hierarchical") return(list(bquote(.(call)$omega_h)))
  # omega.tot takes the items' unique variance away from the total variance. With
  # one factor, omega_h is the same omega worked out from the loadings instead.
  if (settings$variance == "observed") {
    if (settings$group_factors != "1") {
      return(list(quote(stop("psych works out omega this way only with one factor."))))
    }
    return(list(bquote(.(call)$omega_h)))
  }
  list(bquote(.(call)$omega.tot))
}
