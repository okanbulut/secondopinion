code_semtools <- function(coefficient, settings, groups) {
  if (coefficient == "omega_hierarchical") {
    return(c(standardize_line(settings), group_model(groups),
             list(quote(semTools::compRelSEM(fit)[["general"]]))))
  }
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

# A bifactor model: every item measures a general factor, and the items of each
# subscale also share a factor of their own.
group_model <- function(groups) {
  names <- lapply(unname(groups), function(g) paste0("item", g))
  model <- paste(vapply(seq_along(names), function(i) {
    paste0("\ngroup", i, " =~ ", paste(names[[i]], collapse = " + "))
  }, ""), collapse = "")
  list(
    bquote(model <- paste("general =~", paste(names(items), collapse = " + "), .(model))),
    quote(fit <- lavaan::cfa(model, data = items, std.lv = TRUE, orthogonal = TRUE)),
    quote(stopifnot(`The model with a general factor and your subscales did not converge.` =
                      lavaan::lavInspect(fit, "converged")))
  )
}
