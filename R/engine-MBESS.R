# MBESS "hierarchical" is a one-factor omega with the observed variance of the
# total score. It is not omega hierarchical.
code_mbess <- function(coefficient, settings, groups) {
  ordered <- settings$items_as == "ordered"
  type <- if (coefficient == "alpha") "alpha"
    else if (ordered) "categorical"
    else if (settings$variance == "observed") "hierarchical"
    else "omega"
  c(
    standardize_line(settings),
    # MBESS 5.0.1 can't find lavaan for categorical omega unless it is attached.
    if (ordered) list(call("library", as.name("lavaan"))),
    list(bquote(MBESS::ci.reliability(items, type = .(type), interval.type = "none")$est))
  )
}
