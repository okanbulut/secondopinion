known <- cbind(c(.8, .7, .6, .1, 0, 0, 0, 0, 0), c(0, 0, 0, .8, .7, .6, 0, 0, 0), c(0, 0, .1, 0, 0, 0, .8, .7, .6))
known_items <- function(between = .3) {
  p <- matrix(between, 3, 3)
  diag(p) <- 1
  r <- known %*% p %*% t(known)
  diag(r) <- 1
  exact_correlations(r, 400)
}
hs_items <- paste0("x", 1:9)
hs <- function() lavaan::HolzingerSwineford1939
skip_efa <- function(engines) for (e in engines) if (!efa_installed(e)) testthat::skip(paste("needs", e))

test_that("every package recovers unique variances, and oblimin finds the factors", {
  # A little noise, because an older lavaan stops when a model fits perfectly.
  set.seed(1)
  d <- known_items()
  d <- d + stats::rnorm(length(as.matrix(d)), sd = .05)
  unique <- 1 - rowSums((known %*% matrix(c(1, .3, .3, .3, 1, .3, .3, .3, 1), 3)) * known)
  for (e in names(efa_engines())) {
    if (!efa_installed(e)) next
    r <- run_efa(e, d, 3, list(rotation = "oblimin"))
    expect_identical(r$status, "ok", info = paste(e, r$message))
    expect_equal(unname(r$unique), unique, tolerance = .05, info = e)
    expect_gt(min(diag(abs(congruence(known, match_factors(list(loadings = known), r)$loadings)))), .98)
  }
})

test_that("factors in another order or direction still match", {
  r <- list(loadings = known, correlations = matrix(c(1, .1, .2, .1, 1, .3, .2, .3, 1), 3))
  moved <- list(loadings = known[, c(3, 1, 2)] %*% diag(c(1, -1, 1)),
                correlations = diag(c(1, -1, 1)) %*% r$correlations[c(3, 1, 2), c(3, 1, 2)] %*% diag(c(1, -1, 1)))
  back <- match_factors(r, moved)
  expect_equal(unname(back$loadings), known)
  expect_equal(unname(back$correlations), r$correlations)
  expect_equal(back$congruence, rep(1, 3))
  expect_identical(nrow(unique(permutations(4))), 24L)
})

test_that("factors below .85 congruence are called different and not compared", {
  a <- list(loadings = known, correlations = diag(3), unique = rep(.5, 9))
  b <- a
  b$loadings[, 3] <- rev(known[, 3]) * .2 + known[, 1]
  p <- compare_efa_pair(a, b, .01)
  expect_false(p$same)
  expect_false(p$agree)
  expect_true(is.na(p$gaps[["loadings"]]))
})

test_that("differences come from rotation and estimation, and both are found", {
  skip_efa(c("psych", "factanal", "lavaan"))
  x <- second_opinion_efa(hs(), hs_items, 3)
  expect_false(x$comparison$agree)
  expect_identical(x$explanations$label, rep("Different setting", 3))
  expect_identical(x$explanations$cause, c("rotation and extraction", "rotation and extraction", "rotation"))
  expect_match(x$explanations$sentence[2], "psych rotated with oblimin, while lavaan rotated with geomin")
  expect_length(unique(unlist(lapply(x$comparison$pairs, `[[`, "moved"))), 0)
})

test_that("with maximum likelihood and one rotation, factanal and lavaan agree", {
  skip_efa(c("factanal", "lavaan"))
  for (r in c("oblimin", "varimax")) {
    x <- second_opinion_efa(hs(), hs_items, 3, c("factanal", "lavaan"), rotation = r)
    expect_true(x$comparison$agree, info = r)
  }
  # The published solution of these items, varimax, from stats::factanal itself.
  f <- unclass(stats::factanal(hs()[hs_items], 3)$loadings)
  expect_equal(unname(x$results$factanal$loadings), unname(f)[1:9, ], tolerance = 1e-6)
})

test_that("EFAtools differs in rotation, estimation and row scaling", {
  skip_efa(c("psych", "EFAtools"))
  x <- second_opinion_efa(hs(), hs_items, 3, c("psych", "EFAtools"))
  expect_false(x$comparison$agree)
  expect_match(x$explanations$cause, "rotation")
  same <- second_opinion_efa(hs(), hs_items, 3, c("psych", "EFAtools"), rotation = "oblimin")
  expect_match(same$explanations$cause, "row_scaling")
})

test_that("ordered categories work and factanal is refused", {
  skip_efa(c("psych", "lavaan"))
  d <- as_options(known_items(), c(-1, 0, 1))
  x <- second_opinion_efa(d, 1:9, 3, c("psych", "lavaan"), rotation = "oblimin", items_as = "ordered")
  expect_true(all(vapply(x$results, `[[`, "", "status") == "ok"))
  if (!x$comparison$agree) expect_identical(x$explanations$label, "Different setting")
  expect_error(second_opinion_efa(d, 1:9, 3, items_as = "ordered"), "factanal has no method")
})

test_that("a wrong number of factors is refused in plain words", {
  d <- example_items()
  expect_error(second_opinion_efa(d, 1:6, 4), "6 items can support at most 3 factors")
  expect_error(second_opinion_efa(d, 1:6, 1.5), "whole number")
  expect_error(second_opinion_efa(d, 1:3, 2), "at most 1 factor ")
  expect_error(second_opinion_efa(d, 1:6, 2, "psych"), "two or three")
})

test_that("the advice and the printed result follow the answers", {
  skip_efa(c("factanal", "lavaan"))
  x <- second_opinion_efa(hs(), hs_items, 3, c("factanal", "lavaan"))
  expect_match(x$advice$headline, "lets the factors correlate")
  expect_match(answer_checklist(x, know_groups = "yes")$advice$headline, "confirmatory")
  y <- second_opinion_efa(hs(), hs_items, 3, c("factanal", "lavaan"), rotation = "oblimin",
                          answers = list(ordered = "no", know_groups = "no", related = "yes"))
  expect_match(print_text(y), "What this means: the packages put the same items together", fixed = TRUE)
  one <- second_opinion_efa(hs(), hs_items, 1, c("factanal", "lavaan"))
  expect_match(print_text(one), "1 factor, 9 items")
  expect_null(efa_correlation_table(one))
})

test_that("the report, sentence and code cover an exploratory factor analysis", {
  skip_efa(c("factanal", "lavaan"))
  x <- second_opinion_efa(hs(), hs_items, 3, c("factanal", "lavaan"), answers = list(related = "yes"))
  expect_match(report_sentence(x), "factanal \\(maximum likelihood, varimax\\) and lavaan")
  expect_match(report_sentence(x), "largest loading on the same factor")
  path <- temp_file(".html")
  report_html(x, path)
  page <- paste(readLines(path), collapse = "\n")
  expect_match(page, "Exploratory factor analysis of 9 items, 301 people")
  expect_match(page, "Could the factors be related to each other? yes", fixed = TRUE)
  code <- report_code(x)
  expect_match(code, "second_opinion_efa(", fixed = TRUE)
  env <- new.env()
  env$items <- stats::setNames(hs()[hs_items], paste0("item", 1:9))
  value <- eval(parse(text = x$results$lavaan$call), env)
  expect_equal(max(abs(value$loadings)), max(abs(x$results$lavaan$loadings)), tolerance = 1e-4)
})
