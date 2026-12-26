two <- c("psych", "semTools")

test_that("item statistics match psych", {
  for (e in two) skip_without(e)
  d <- example_items()
  s <- item_statistics(second_opinion(d, 1:6, "alpha", two))
  p <- psych::alpha(d)
  expect_equal(s$items$item_rest, unname(p$item.stats$r.drop), tolerance = 1e-8)
  expect_equal(s$dropped$without[s$dropped$engine == "psych"], p$alpha.drop$raw_alpha, tolerance = 1e-8)
  expect_equal(s$dropped$without[s$dropped$engine == "semTools"], p$alpha.drop$raw_alpha, tolerance = .001)
  expect_output(print(s), "agree on how much each item matters")
  expect_match(paste(html_items(s), collapse = ""), '<th scope="row">item1</th>')
})

test_that("an item that doesn't fit is named", {
  for (e in two) skip_without(e)
  d <- example_items()
  set.seed(1)
  d$odd <- sample(1:5, nrow(d), TRUE)
  s <- item_statistics(second_opinion(d, 1:7, c("alpha", "omega"), two))
  expect_match(describe_items(s)[[1]]$lines, "below .30, a common rule of thumb: .*odd")
  expect_output(print(s), "Alpha goes up by more than 0.01 in every\\s+package without: odd")
})

test_that("a package that can't run without an item is shown as none", {
  for (e in two) skip_without(e)
  s <- item_statistics(second_opinion(example_items(), 1:3, "omega", two))
  expect_output(print(s), "Omega without each item")
})
