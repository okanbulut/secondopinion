# Results printed in papers whose data we can get. We use complete rows only, so
# our numbers can differ a little from papers that also used incomplete rows.
estimates <- function(data, engines, coefficient, settings = list()) {
  vapply(engines, function(e) {
    s <- settings[intersect(names(settings), engine_settings(e, coefficient)$setting)]
    run_engine(e, coefficient, data, s)$estimate
  }, 1)
}

test_that("Flora (2020), openness items: alpha .60 and omega .61", {
  engines <- c("psych", "semTools", "MBESS", "ltm", "coefficientalpha")
  for (e in engines) skip_without(e)
  p <- prepare_data(psych::bfi, paste0("O", 1:5), reverse = c("O2", "O5"), range = c(1, 6))
  expect_lt(max(abs(estimates(p$items, engines, "alpha", list(outliers = "keep")) - .600)), .005)
  one_factor <- setdiff(engines, "ltm")
  got <- estimates(p$items, one_factor, "omega", list(outliers = "keep", group_factors = "1"))
  expect_lt(max(abs(got[-1] - .608)), .005)
  # psych finds the loadings another way, which matters a little more here.
  expect_lt(abs(got[["psych"]] - .608), .015)
})

test_that("Zhang and Yuan (2016), package example: omega .779", {
  skip_without("coefficientalpha")
  skip_without("MBESS")
  shelf <- new.env()
  utils::data("example", package = "coefficientalpha", envir = shelf)
  d <- as.data.frame(shelf$example)
  got <- estimates(d, "coefficientalpha", "omega", list(outliers = "keep"))
  expect_lt(abs(got - .779), .001)
})

test_that("Revelle and Condon (2019), anxiety items: alpha .83", {
  testthat::skip_if_not_installed("psychTools")
  engines <- c("psych", "semTools", "MBESS", "ltm", "coefficientalpha")
  for (e in engines) skip_without(e)
  relaxed <- c("at.ease", "calm", "confident", "content", "relaxed")
  d <- psychTools::msqR
  p <- prepare_data(d[d$time == 1, ], c("anxious", "jittery", "nervous", "tense", "upset", relaxed),
                    reverse = relaxed, range = c(0, 3))
  expect_lt(max(abs(estimates(p$items, engines, "alpha", list(outliers = "keep")) - .830)), .005)
  # The paper uses two group factors and gets an omega hierarchical of .42.
  expect_lt(abs(estimates(p$items, "psych", "omega_hierarchical", list(group_factors = "2")) - .42), .02)
})
