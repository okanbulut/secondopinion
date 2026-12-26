explain <- function(a, b, data = example_items(), tolerance = 0.01) {
  explain_differences(compare_results(list(a, b), tolerance), data)
}
run <- function(engine, coefficient, data = example_items(), ...) {
  run_engine(engine, coefficient, data, list(...))
}

uneven_items <- function() {
  d <- example_items()
  d$item6 <- d$item6 * 10
  d
}

# Adds a made-up package to the ones we cover.
with_fake_engine <- function(code, settings = NULL, env = parent.frame()) {
  real_engines <- engines()
  real_table <- settings_table()
  rows <- real_table[real_table$engine == "psych" & real_table$coefficient == "alpha", ]
  rows$engine <- "fake"
  if (!is.null(settings)) rows <- settings(rows)
  testthat::local_mocked_bindings(
    engines = function() c(real_engines, list(fake = list(needs = "stats", code = code))),
    settings_table = function() rbind(real_table, rows),
    .env = env
  )
}

test_that("results that agree need no explanation", {
  skip_without("psych")
  skip_without("semTools")
  x <- explain(run("psych", "alpha"), run("semTools", "alpha"))
  expect_equal(nrow(x), 0)
  expect_named(x, c("engine_a", "engine_b", "label", "cause", "matched_a", "matched_b", "sentence"))
})

test_that("outliers are named as the cause", {
  skip_without("psych")
  skip_without("coefficientalpha")
  x <- explain(run("psych", "alpha"), run("coefficientalpha", "alpha"))
  expect_equal(x$label, "Different setting")
  expect_equal(x$cause, "outliers")
  expect_equal(x$matched_a, x$matched_b, tolerance = 1e-8)
  expect_match(x$sentence, "less weight to unusual cases")
})

test_that("standardizing is named as the cause", {
  skip_without("psych")
  skip_without("semTools")
  d <- uneven_items()
  x <- explain(run("psych", "alpha", d), run("semTools", "alpha", d, scores = "standardized"), d)
  expect_equal(x$label, "Different setting")
  expect_equal(x$cause, "scores")
})

test_that("omega total with group factors is a different definition", {
  skip_without("psych")
  for (other in c("semTools", "MBESS")) {
    if (!engine_installed(other)) next
    x <- explain(run("psych", "omega"), run(other, "omega"))
    expect_equal(x$label, "Different definition")
    expect_match(x$cause, "^definition")
    expect_match(x$sentence, "one factor")
    expect_lt(abs(x$matched_a - x$matched_b), 0.01)
  }
})

test_that("ordinal alpha and ordinary alpha are different definitions", {
  skip_without("semTools")
  skip_without("psych")
  d <- four_option_items()
  x <- explain(run("psych", "alpha", d), run("semTools", "alpha", d, items_as = "ordered"), d)
  expect_equal(x$label, "Different definition")
  expect_equal(x$matched_a, x$matched_b, tolerance = 1e-6)
})

test_that("two causes at once are found as a pair", {
  skip_without("semTools")
  skip_without("coefficientalpha")
  x <- explain(run("semTools", "omega"), run("coefficientalpha", "omega"), tolerance = 0.001)
  expect_equal(x$label, "Different setting")
  expect_equal(x$cause, "outliers and variance")
})

test_that("several settings that each close the gap are all named", {
  skip_without("psych")
  with_fake_engine(function(coefficient, settings, groups) {
    extra <- if (settings$scores == "raw" || settings$outliers == "keep") 0 else .2
    list(bquote(psych::alpha(items)$total$raw_alpha + .(extra)))
  }, function(r) {
    r$default[r$setting == "scores"] <- "standardized"
    r$default[r$setting == "outliers"] <- "downweight"
    r$allowed[r$setting == "outliers"] <- "keep|downweight"
    r
  })
  x <- explain(run("psych", "alpha"), run_engine("fake", "alpha", example_items()))
  expect_equal(x$label, "Different setting")
  expect_equal(x$cause, "scores or outliers")
  expect_match(x$sentence, "Either")
})

test_that("a different estimation method is a different calculation", {
  skip_without("psych")
  skip_without("semTools")
  a <- run("psych", "omega", group_factors = "1", auto_reverse = "no", variance = "observed")
  b <- run("semTools", "omega", scores = "standardized")
  gap <- abs(a$estimate - b$estimate)
  expect_gt(gap, 1e-7)
  x <- explain(a, b, tolerance = min(0.01, gap / 2))
  expect_equal(x$label, "Different calculation")
  expect_equal(x$cause, "estimator")
})

test_that("a gap nothing accounts for is unexplained", {
  skip_without("psych")
  with_fake_engine(function(coefficient, settings, groups) list(quote(psych::alpha(items)$total$raw_alpha + .05)))
  x <- explain(run("psych", "alpha"), run_engine("fake", "alpha", example_items()))
  expect_equal(x$label, "Unexplained")
  expect_true(is.na(x$cause))
  expect_match(x$sentence, "did not find")
})

test_that("a calculation is found together with settings at a strict tolerance", {
  skip_without("psych")
  skip_without("semTools")
  x <- explain(run("psych", "omega"), run("semTools", "omega"), tolerance = 0.001)
  expect_equal(x$label, "Different definition")
  expect_match(x$cause, "estimator")
  expect_lte(abs(x$matched_a - x$matched_b), 0.001)
})

test_that("an item reversed by psych alone is explained", {
  skip_without("psych")
  skip_without("semTools")
  d <- example_items()
  d$item2 <- 6 - d$item2
  x <- explain(run("psych", "omega", d), run("semTools", "omega", d), d)
  expect_equal(x$label, "Different definition")
  expect_match(x$cause, "auto_reverse")
})

test_that("packages with no result are not explained", {
  skip_without("psych")
  failed <- result("ltm", NA_real_, status = "no_result", message = "It failed.")
  expect_equal(nrow(explain(run("psych", "alpha"), failed)), 0)
})

test_that("the printed result gives the reason", {
  skip_without("psych")
  skip_without("semTools")
  x <- second_opinion(example_items(), 1:6, "omega", c("psych", "semTools"))
  expect_equal(x$explanations$omega$label, "Different definition")
  out <- paste(utils::capture.output(print(x)), collapse = " ")
  expect_match(out, "Different definition")
  expect_match(out, "group factors")
})
