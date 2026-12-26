code_coefficientalpha <- function(coefficient, settings, groups) {
  call <- if (coefficient == "alpha") quote(coefficientalpha::alpha(items, test = FALSE))
    else quote(coefficientalpha::omega(items, test = FALSE))
  if (settings$outliers == "keep") call$varphi <- 0
  c(standardize_line(settings), list(bquote(`$`(.(call), .(as.name(coefficient))))))
}
