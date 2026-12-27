test_that("clear factors are counted, and the user's random state is kept", {
  skip_if_not_installed("psych")
  d <- two_factor_items(between = .1)
  set.seed(5)
  before <- .Random.seed
  x <- suggest_factors(d, 1:8)
  expect_identical(.Random.seed, before)
  expect_identical(unname(x$results$psych$counts), c(2L, 2L))
  if (requireNamespace("EFAtools", quietly = TRUE)) {
    expect_identical(unname(x$results$EFAtools$counts), c(2L, 2L))
    expect_true(x$agree)
  } else {
    expect_match(print_text(x), "Install EFAtools")
  }
  expect_identical(x$factors, 2L)
  expect_match(print_text(x), "Suggested number of factors: 2")
})

test_that("a disagreement is shown, with its reason when a rerun finds it", {
  skip_if_not_installed("psych")
  skip_if_not_installed("EFAtools")
  x <- suggest_factors(example_items(), 1:6)
  if (isFALSE(identical(x$results$psych$counts, x$results$EFAtools$counts))) {
    expect_match(x$sentence, "they agree|did not find the reason")
  } else {
    expect_null(x$sentence)
  }
})

test_that("different suggestions are worded as a choice", {
  x <- list(counts = rbind(psych = c(factors = 3L, components = 1L)), results = list(), sentence = NULL, most = 3L,
            data = list(items = example_items()))
  d <- describe_count(x)
  expect_match(d$title, "1 or 3 factors")
  expect_match(paste(d$lines, collapse = " "), "Try each number")
})

test_that("the same data always give the same suggestion, also with extra copies of R", {
  skip_if_not_installed("psych")
  before <- options(mc.cores = 2)
  on.exit(options(before))
  draw <- function() with_fixed_seed(1, unlist(parallel::mclapply(1:4, function(i) stats::runif(1))))
  expect_identical(draw(), draw())
  expect_identical(getOption("mc.cores"), 2)
  values <- function() with_fixed_seed(1, psych::fa.parallel(example_items(), plot = FALSE, n.iter = 5)$fa.sim)
  utils::capture.output(expect_identical(values(), values()))
})
