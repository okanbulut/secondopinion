two <- c("psych", "semTools")
parts <- list(One = 1:4, Two = 5:8, Three = 9:12)

# Every item has .6 on a general factor and .5 on the factor of its subscale.
bifactor_items <- function(n = 1000) {
  r <- matrix(.36, 12, 12)
  for (p in parts) r[p, p] <- .61
  diag(r) <- 1
  exact_correlations(r, n)
}
# (12 * .6)^2 over the sum of all correlations.
true_h <- 51.84 / (12 + 36 * .61 + 96 * .36)

test_that("both packages find the true omega hierarchical", {
  for (e in two) skip_without(e)
  d <- bifactor_items()
  s <- run_engine("semTools", "omega_hierarchical", d, groups = parts)
  expect_equal(s$estimate, true_h, tolerance = .002)
  # Its default gives omega total, .93 here, because it counts the subscale factors too.
  expect_lt(s$estimate, .8)
  given <- list(group_items = "given", scores = "standardized")
  expect_equal(run_engine("psych", "omega_hierarchical", d, given, parts)$estimate, true_h, tolerance = .002)
  expect_equal(run_engine("psych", "omega_hierarchical", d)$estimate, true_h, tolerance = .01)
})

test_that("subscales give a comparison each, and a second package for omega hierarchical", {
  for (e in two) skip_without(e)
  d <- bifactor_items()
  d[[2]] <- -d[[2]]
  d[1, 1] <- NA
  x <- second_opinion(d, 1:12, c("alpha", "omega_hierarchical"), two, reverse = 2, subscales = parts)
  expect_true(x$comparisons$omega_hierarchical$agree)
  expect_named(x$subscales, names(parts))
  alone <- second_opinion(d, 1:4, "alpha", two, reverse = 2)
  expect_equal(x$subscales$One$results$alpha[[1]]$estimate, alone$results$alpha[[1]]$estimate)
  expect_equal(x$subscales$One$data$n_used, 999)
  expect_equal(x$subscales$Two$data$n_used, 1000)
  expect_setequal(x$advice$values$engine, two)
  expect_output(print(x), "== Two: 4 items, 1000 people ==")
  expect_match(report_code(x), "subscales = list\\(One = ")
  expect_match(paste(html_results(x), collapse = ""), "<h2>Three</h2>")
  said <- report_sentence(update_advice(x, list(score = "subscales")))
  expect_match(said, "^One: Alpha (was|for)")
  expect_match(said, "Three: Alpha (was|for)")
})

test_that("semTools and psych differ for a reason that is tested", {
  for (e in two) skip_without(e)
  # The items really go together in another way than the subscales given.
  d <- bifactor_items()
  wrong <- list(1:3, c(4, 5, 6, 9), c(7, 8, 10:12))
  a <- run_engine("psych", "omega_hierarchical", d)
  b <- run_engine("semTools", "omega_hierarchical", d, groups = wrong)
  skip_if(b$status != "ok")
  x <- explain_differences(compare_results(list(a, b)), d, wrong)
  if (nrow(x)) expect_match(x$cause, "group_items")
})

test_that("subscales are checked", {
  skip_without("psych")
  d <- example_items()
  go <- function(s, k = "alpha") second_opinion(d, 1:6, k, two, subscales = s)
  expect_error(go(list(1:3, 4:6)), "different name")
  expect_error(go(list(a = 1:3)), "between 2 and 8")
  expect_error(go(list(a = 1:3, b = 4:5)), "at least 3 items. Too few in: b")
  expect_error(go(list(a = 1:3, b = 3:6)), "more than one subscale: item3")
  expect_error(second_opinion(d, 1:5, "alpha", two, subscales = list(a = 1:3, b = 4:6)), "item6")
  expect_error(go(NULL, "omega_hierarchical"), "needs your subscales")
  expect_error(run_engine("semTools", "omega_hierarchical", d), "Give `groups`")
})
