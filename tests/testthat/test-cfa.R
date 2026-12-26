three_factors <- function(n = 400) {
  loadings <- cbind(c(.8, .7, .6, 0, 0, 0, 0, 0, 0), c(0, 0, 0, .8, .7, .6, 0, 0, 0), c(0, 0, 0, 0, 0, 0, .8, .7, .6))
  between <- matrix(.3, 3, 3)
  diag(between) <- 1
  r <- loadings %*% between %*% t(loadings)
  diag(r) <- 1
  exact_correlations(r, n)
}
groups <- list(a = 1:3, b = 4:6, c = 7:9)
skip_cfa <- function(engines = names(cfa_engines())) for (e in engines) testthat::skip_if_not_installed(e)

test_that("each package recovers known loadings and correlations", {
  for (e in names(cfa_engines())) {
    if (!cfa_installed(e)) next
    r <- run_cfa(e, three_factors(), groups)
    expect_identical(r$status, "ok", info = paste(e, r$message))
    expect_equal(unname(r$loadings[cbind(1:9, rep(1:3, each = 3))]), rep(c(.8, .7, .6), 3), tolerance = 1e-3, info = e)
    expect_equal(unname(r$correlations[lower.tri(r$correlations)]), rep(.3, 3), tolerance = 1e-3, info = e)
    expect_equal(r$fit[["df"]], 24, info = e)
    expect_gte(r$fit[["cfi"]], 1 - 1e-3)
    expect_identical(dimnames(r$loadings), list(items = paste0("item", 1:9), factors = c("a", "b", "c")))
  }
})

test_that("the published nine-item example gives the published chi-square", {
  skip_cfa(c("lavaan", "sem"))
  d <- lavaan::HolzingerSwineford1939
  x <- second_opinion_cfa(d, list(visual = paste0("x", 1:3), textual = paste0("x", 4:6), speed = paste0("x", 7:9)))
  # Rosseel (2012), Journal of Statistical Software 48(2).
  expect_equal(x$results$lavaan$fit[["chisq"]], 85.306, tolerance = 1e-5)
  expect_equal(x$results$lavaan$fit[["cfi"]], .931, tolerance = 1e-3)
  expect_equal(x$results$lavaan$fit[["rmsea"]], .092, tolerance = 2e-3)
  expect_equal(x$results$lavaan$fit[["srmr"]], .065, tolerance = 5e-3)
  expect_true(x$comparison$agree)
  expect_identical(x$advice$fit, "mixed")
})

test_that("a stricter limit shows and explains the gap in chi-square", {
  skip_cfa(c("lavaan", "sem"))
  d <- lavaan::HolzingerSwineford1939
  f <- list(visual = paste0("x", 1:3), textual = paste0("x", 4:6), speed = paste0("x", 7:9))
  x <- second_opinion_cfa(d, f, tolerance = .001)
  expect_false(x$comparison$agree)
  expect_identical(x$explanations$cause, "sample")
  expect_match(x$explanations$sentence, "lavaan used the number of people for chi-square, while sem")
  expect_match(x$explanations$sentence, "lavaan gives 85.306 and sem gives 85.306 for chi-square", fixed = TRUE)
  expect_no_match(x$explanations$sentence, "did not find")
})

test_that("OpenMx agrees with lavaan, for numbers and ordered categories", {
  skip_cfa(c("lavaan", "OpenMx"))
  attached <- search()
  x <- second_opinion_cfa(three_factors(), groups, c("lavaan", "OpenMx"))
  # This model fits perfectly, and only OpenMx lets CFI go above 1.
  expect_identical(x$comparison$pairs$measure[!x$comparison$pairs$agree], "cfi")
  expect_identical(x$explanations$cause, "cfi")
  expect_match(x$explanations$sentence, "lavaan gives 1.000 and OpenMx gives 1.000 for CFI", fixed = TRUE)
  expect_false("srmr" %in% x$comparison$pairs$measure)
  o <- second_opinion_cfa(as_options(three_factors(), c(-1, 0, 1)), groups, c("lavaan", "OpenMx"), "ordered")
  expect_true(o$comparison$agree)
  expect_setequal(o$comparison$pairs$measure, c("loadings", "correlations"))
  expect_identical(search(), attached)
})

test_that("a gap no setting explains stays unexplained", {
  a <- list(engine = "lavaan", settings = list(items_as = "numbers", sample = "n"), status = "ok",
            fit = c(chisq = 10, df = 2, cfi = 1, rmsea = 0, srmr = 0), loadings = matrix(.5), correlations = matrix(1))
  b <- a
  b$engine <- "OpenMx"
  b$loadings[] <- .6
  e <- explain_cfa(compare_cfa(list(lavaan = a, OpenMx = b), .01), list(lavaan = a, OpenMx = b), NULL, .01)
  expect_identical(e$label, "Unexplained")
  expect_match(e$sentence, "did not find the reason for the gap in loadings")
})

test_that("chi-square uses a share of the larger value and df must be equal", {
  a <- list(status = "ok", fit = c(chisq = 100, df = 24, cfi = .95, rmsea = .05, srmr = NA),
            loadings = matrix(.5), correlations = matrix(1))
  b <- a
  b$fit[c("chisq", "df")] <- c(99.2, 25)
  p <- compare_cfa(list(x = a, y = b), .01)$pairs
  expect_equal(p$gap[p$measure == "chisq"], .008)
  expect_true(p$agree[p$measure == "chisq"])
  expect_false(p$agree[p$measure == "df"])
  expect_false(any(c("srmr", "correlations") %in% p$measure))
})

test_that("factors that can't be used are refused in plain words", {
  d <- example_items()
  expect_error(second_opinion_cfa(d, list(1:3, 4:6)), "different name")
  expect_error(second_opinion_cfa(d, list(a = 1:3, b = 3:6)), "more than one factor")
  expect_error(second_opinion_cfa(d, list(a = 1:3, b = 4)), "at least 2 items")
  expect_error(second_opinion_cfa(d, list(a = 1:2)), "at least 3 items")
  expect_error(second_opinion_cfa(d, list(a = 1:6), "lavaan"), "two or three")
  expect_error(second_opinion_cfa(d, list(a = 1:6), c("lavaan", "psych")), "does not compare")
  expect_error(second_opinion_cfa(d, list(a = 1:6), items_as = "ordered"), "sem has no method")
  expect_error(second_opinion_cfa(d, list(a = 1:6), tolerance = .05), "stricter")
})

test_that("item and factor names can hold spaces, and a reversed factor is turned", {
  skip_cfa(c("lavaan", "sem"))
  d <- three_factors()
  names(d) <- paste("Item no.", 1:9)
  x <- second_opinion_cfa(d, list(`My first` = 1:3, `if` = 4:6, c = 7:9))
  expect_identical(colnames(x$results$sem$loadings), c("My first", "if", "c"))
  expect_true(all(x$results$sem$loadings >= 0))
  expect_output(print(x), "Item no. 9")
})

test_that("the advice follows the data and the answers", {
  skip_cfa(c("lavaan", "sem"))
  good <- second_opinion_cfa(three_factors(), groups)
  expect_identical(good$advice$fit, "good")
  expect_false(good$advice$final)
  expect_match(print_text(good), "answer_checklist")
  done <- answer_checklist(good, ordered = "no", know_groups = "yes", same_people = "yes")
  expect_true(done$advice$final)
  expect_match(paste(done$advice$notes, collapse = " "), "not an independent test")
  expect_match(answer_checklist(good, know_groups = "no")$advice$headline, "exploratory")
  expect_error(answer_checklist(good, one_thing = "yes"), "can only hold")

  poor <- second_opinion_cfa(three_factors(), list(a = c(1, 4, 7), b = c(2, 5, 8), c = c(3, 6, 9)))
  expect_false(identical(poor$advice$fit, "good"))

  few <- second_opinion_cfa(as_options(three_factors(), c(-1, 0, 1)), groups)
  expect_match(few$advice$headline, "ordered categories")
  no <- answer_checklist(few, ordered = "no", know_groups = "yes", same_people = "no")
  expect_match(no$advice$conflicts, "only 4 response options")
  expect_false(no$advice$final)

  three <- second_opinion_cfa(three_factors(), list(a = 1:3))
  expect_match(three$advice$because, "no degrees of freedom")
  expect_match(print_text(three), "1 factor, 3 items")
})

test_that("the report, sentence and code cover a factor analysis", {
  skip_cfa(c("lavaan", "sem"))
  d <- three_factors()
  names(d)[1] <- "item <one>"
  x <- second_opinion_cfa(d, groups, answers = list(know_groups = "yes"))
  expect_match(report_sentence(x), "with 3 correlated factors \\(9 items, n = 400\\)")
  expect_match(report_sentence(x), "chi-square(24) = 0.00, CFI = 1.000, RMSEA = .000 and SRMR = .000", fixed = TRUE)
  expect_match(report_sentence(x), "ranged from .600 to .800", fixed = TRUE)
  path <- temp_file(".html")
  report_html(x, path)
  page <- paste(readLines(path), collapse = "\n")
  expect_match(page, "Confirmatory factor analysis of 9 items, 400 people")
  expect_match(page, "item &lt;one&gt;", fixed = TRUE)
  expect_match(page, "Did you know which items go together before you saw these data? yes", fixed = TRUE)
  expect_match(page, "a and b")
})

test_that("the code for each package runs on its own and in any order", {
  skip_cfa(c("lavaan", "OpenMx"))
  d <- as_options(three_factors(), c(-1, 0, 1))
  x <- second_opinion_cfa(d, groups, c("OpenMx", "lavaan"), "ordered")
  code <- report_code(x)
  expect_no_error(parse(text = code))
  env <- new.env()
  env$items <- stats::setNames(d, paste0("item", 1:9))
  utils::capture.output(eval(parse(text = x$results$OpenMx$call), env))
  value <- suppressWarnings(eval(parse(text = x$results$lavaan$call), env))
  if ("package:OpenMx" %in% search()) detach("package:OpenMx")
  expect_equal(max(value$loadings), max(x$results$lavaan$loadings), tolerance = 1e-6)
})

test_that("each row of a table gets its own verdict", {
  values <- cbind(a = c(.50, .60, .70), b = c(.50, .65, .705))
  expect_identical(mark_gaps(values, .01)$gap, c("agree", "differ", "agree"))
  expect_identical(mark_gaps(values[, 1, drop = FALSE], .01)$gap, rep("", 3))
})
