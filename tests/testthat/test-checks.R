one_factor_items <- function() exact_items(rep(.7, 8))

test_that("one factor is recognised", {
  skip_if_not_installed("lavaan")
  x <- check_one_factor(one_factor_items(), ordered = FALSE)
  expect_equal(x$result, "yes")
  expect_equal(x$parallel, 1)
  expect_named(x$fit$measures, c("cfi", "rmsea"))
})

test_that("two unrelated factors are recognised", {
  skip_if_not_installed("lavaan")
  x <- check_one_factor(two_factor_items(), ordered = FALSE)
  expect_equal(x$result, "no")
  expect_equal(x$parallel, 2)
})

test_that("three items can't be tested", {
  x <- check_one_factor(exact_items(rep(.7, 3)), ordered = FALSE)
  expect_equal(x$result, "unclear")
  expect_false(x$testable)
  expect_match(x$reasons, "three items")
})

test_that("four and five items use CFI and SRMR", {
  skip_if_not_installed("lavaan")
  for (k in 4:5) {
    x <- check_one_factor(exact_items(rep(.7, k)), ordered = FALSE)
    expect_named(x$fit$measures, c("cfi", "srmr"))
    expect_equal(x$result, "yes")
  }
})

test_that("ordered items use robust fit and polychoric correlations", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("psych")
  d <- as_options(exact_items(rep(.7, 6), n = 400), c(-1, 0, 1))
  x <- check_one_factor(d, ordered = TRUE)
  expect_equal(x$result, "yes")
  expect_match(x$reasons[1], "polychoric")
})

test_that("the fast correction matches polychoric correlations for unrelated items", {
  skip_if_not_installed("psych")
  set.seed(3)
  d <- as_options(as.data.frame(matrix(stats::rnorm(2000), 500)), c(-.5, .3, 1.2))
  strength <- vapply(d, category_strength, 1)
  fast <- stats::cor(d) / tcrossprod(strength)
  off <- upper.tri(fast)
  expect_equal(fast[off], polychoric(d)[off], tolerance = .005, scale = 1)
})

test_that("fit that can't be worked out is unclear", {
  skip_if_not_installed("lavaan")
  d <- one_factor_items()
  d$item8 <- d$item7
  local_mocked_bindings(one_factor_fit = function(...) list(measures = NULL, pass = NA, reason = "No fit."))
  expect_equal(check_one_factor(d, ordered = TRUE)$result, "unclear")
})

test_that("cutoffs can be changed", {
  skip_if_not_installed("lavaan")
  d <- example_items()
  expect_false(check_one_factor(d, FALSE, cutoffs = list(cfi = 1.1))$fit$pass)
  expect_error(check_one_factor(d, FALSE, cutoffs = list(tli = .9)), "cfi")
})

test_that("the same data give the same answer and the user's random state is kept", {
  skip_if_not_installed("lavaan")
  d <- example_items()
  set.seed(5)
  before <- .Random.seed
  a <- check_one_factor(d, FALSE)
  expect_identical(.Random.seed, before)
  expect_equal(check_one_factor(d, FALSE), a)
})

test_that("the loading sets in the design give the gaps in the design", {
  skip_without("semTools")
  sets <- list(rep(.7, 6), c(.8, .75, .7, .7, .65, .6), c(.8, .8, .7, .6, .5, .4), c(.9, .8, .7, .5, .3, .2))
  x <- lapply(sets, function(l) check_similar_loadings(exact_items(l)))
  expect_equal(round(vapply(x, `[[`, 1, "gap"), 3), c(0, .001, .009, .031))
  expect_equal(vapply(x, `[[`, NA, "similar"), c(TRUE, TRUE, TRUE, FALSE))
})
