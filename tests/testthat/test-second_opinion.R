two <- c("psych", "semTools")
skip_two <- function() for (e in two) skip_without(e)

test_that("the example call in the design runs", {
  for (e in c("psych", "ltm", "coefficientalpha")) skip_without(e)
  x <- second_opinion(example_items(), items = 1:6, coefficient = "alpha",
                      packages = c("psych", "ltm", "coefficientalpha"), tolerance = 0.01)
  expect_s3_class(x, "second_opinion")
  expect_false(x$comparisons$alpha$agree)
  expect_equal(x$comparisons$alpha$largest_gap, .043, tolerance = .02)
})

test_that("two packages agree on alpha", {
  skip_two()
  x <- second_opinion(example_items(), 1:6, "alpha", two)
  expect_true(x$comparisons$alpha$agree)
})

test_that("the number of packages is limited to two or three", {
  d <- example_items()
  expect_error(second_opinion(d, 1:6, packages = "psych"), "two or three")
  expect_error(second_opinion(d, 1:6, packages = c("psych", "semTools", "MBESS", "ltm")), "two or three")
  expect_error(second_opinion(d, 1:6, packages = c("psych", "psych")), "two or three")
  expect_error(second_opinion(d, 1:6, packages = c("psych", "spss")), "spss")
})

test_that("ltm has no omega", {
  skip_without("psych")
  expect_error(second_opinion(example_items(), 1:6, "omega", c("psych", "ltm")), "ltm has no omega")
})

test_that("with both coefficients, ltm gives alpha only", {
  skip_without("psych")
  skip_without("ltm")
  x <- second_opinion(example_items(), 1:6, packages = c("psych", "ltm"))
  expect_length(x$results$alpha, 2)
  expect_length(x$results$omega, 1)
  expect_identical(x$comparisons$omega$agree, NA)
  expect_output(print(x), "ltm has no omega")
})

test_that("the printed result has everything the design asks for", {
  skip_two()
  d <- example_items()
  d$item1[1:3] <- NA
  out <- paste(utils::capture.output(print(second_opinion(d, 1:6, "alpha", two))), collapse = "\n")
  expect_match(out, "psych")
  expect_match(out, "\n  psych             0\\.[0-9]{3}\n  semTools          0\\.[0-9]{3}\n")
  expect_match(out, "3 of 300 rows")
  expect_match(out, as.character(utils::packageVersion("psych")), fixed = TRUE)
  expect_match(out, "agree")
})

test_that("untested versions and shared code are pointed out", {
  x <- structure(list(
    data = prepare_data(example_items(), 1:6), tolerance = .01, skipped = character(),
    results = list(omega = list(result("semTools", .7, "omega"), result("MBESS", .7, "omega")))
  ), class = "second_opinion")
  x$comparisons <- lapply(x$results, compare_results)
  out <- paste(utils::capture.output(print(x)), collapse = "\n")
  expect_match(out, "not tested")
  expect_match(out, "lavaan")
})

test_that("few people brings a warning in the output", {
  skip_two()
  x <- second_opinion(example_items()[1:30, ], 1:6, "alpha", two)
  expect_output(print(x), "unstable")
})

test_that("small differences stay visible at strict tolerances", {
  x <- structure(list(
    data = prepare_data(example_items(), 1:6), tolerance = 1e-4, skipped = character(),
    results = list(alpha = list(result("psych", .78000), result("ltm", .78020)))
  ), class = "second_opinion")
  x$comparisons <- lapply(x$results, compare_results, tolerance = 1e-4)
  expect_output(print(x), "0.78020")
})

test_that("categorical omega and ordinal alpha are run only on request", {
  skip_two()
  d <- four_option_items()
  x <- second_opinion(d, 1:6, "ordinal_alpha", two)
  expect_equal(x$results$ordinal_alpha[[1]]$definition, "alpha_ordinal")
  expect_output(print(x), "Chalmers")
  expect_error(second_opinion(d, 1:6, "categorical_omega", two), "psych has no categorical omega")
})
