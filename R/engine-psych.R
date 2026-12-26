code_psych <- function(coefficient, settings) {
  if (coefficient == "alpha") {
    if (settings$items_as == "ordered") {
      return(list(quote(correlations <- psych::polychoric(items)$rho),
                  quote(psych::alpha(correlations)$total$raw_alpha)))
    }
    if (settings$scores == "standardized") return(list(quote(psych::alpha(items)$total$std.alpha)))
    return(list(quote(psych::alpha(items)$total$raw_alpha)))
  }
  call <- quote(psych::omega(items, plot = FALSE))
  if (settings$group_factors == "1") call$nfactors <- 1
  if (settings$auto_reverse == "no") call$flip <- FALSE
  if (settings$scores == "raw") call$covar <- TRUE
  list(bquote(.(call)$omega.tot))
}
