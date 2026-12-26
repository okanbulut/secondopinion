compare <- function(..., tolerance = 0.01) {
  x <- c(...)
  compare_results(Map(result, letters[seq_along(x)], x), tolerance)
}

test_that("results agree up to and including the tolerance", {
  expect_true(compare(.780, .790)$agree)
  expect_false(compare(.780, .791)$agree)
})

test_that("the largest gap decides", {
  x <- compare(.780, .786, .792)
  expect_false(x$agree)
  expect_equal(x$largest_gap, .012)
  expect_equal(nrow(x$pairs), 3)
  expect_equal(x$pairs$agree, c(TRUE, FALSE, TRUE))
})

test_that("a stricter tolerance is respected", {
  expect_false(compare(.780, .786, tolerance = .001)$agree)
})

test_that("packages with no result are left out and reported", {
  failed <- result("c", NA_real_, status = "no_result", message = "It did not converge.")
  x <- compare_results(list(result("a", .78), result("b", .78), failed))
  expect_true(x$agree)
  expect_equal(x$no_result, "c")
  y <- compare_results(list(result("a", .78), failed))
  expect_identical(y$agree, NA)
  expect_equal(nrow(y$pairs), 0)
})

test_that("alpha is never compared with omega", {
  expect_error(compare_results(list(result("a", .78), result("b", .78, "omega"))), "same coefficient")
})

test_that("the tolerance can only be made stricter", {
  for (bad in list(.02, 0, -.01, NA, "a", c(.01, .001))) {
    expect_error(compare(.78, .78, tolerance = bad), "tolerance")
  }
})
