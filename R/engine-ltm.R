code_ltm <- function(coefficient, settings, groups) {
  if (settings$scores == "standardized") {
    return(list(quote(ltm::cronbach.alpha(items, standardized = TRUE)$alpha)))
  }
  list(quote(ltm::cronbach.alpha(items)$alpha))
}
