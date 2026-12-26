test_items <- function() utils::read.csv(system.file("extdata", "example-test.csv", package = "secondopinion"))
lsat <- function() {
  testthat::skip_if_not_installed("psych")
  as.data.frame(psych::lsat6)
}
science <- function() {
  testthat::skip_if_not_installed("mirt")
  as.data.frame(mirt::Science)
}
skip_irt <- function(engines) for (e in engines) if (!irt_installed(e)) testthat::skip(paste("needs", e))
known <- list(slope = c(a = 1, b = 2, c = .5), steps = rbind(-1, 0, 1), guessing = c(a = .2, b = 0, c = .1))

test_that("the models give the chances worked out by hand", {
  p <- irt_chances(known, "3PL", 0)
  expect_equal(p[[1]][2], .2 + .8 * plogis(1))
  expect_equal(p[[2]][2], .5)
  steps <- list(slope = c(a = 1, b = 2), steps = rbind(c(-1, 1), c(0, NA)))
  p <- irt_chances(steps, "GRM", 0)
  expect_equal(p[[1]][1, ], c(plogis(-1), plogis(1) - plogis(-1), plogis(-1)))
  # Partial credit: exp of the running sums 0, 1, 0.
  p <- irt_chances(steps, "GPCM", 0)
  expect_equal(p[[1]][1, ], c(1, exp(1), 1) / (2 + exp(1)))
  expect_length(p[[2]], 2)
  expect_equal(unname(irt_curves(steps, "GPCM", 0)[1, ]), c(.5, .5))
})

test_that("the log-likelihood and standard errors match published LSAT6 values", {
  r <- list(slope = c(.825, .723, .890, .689, .658), steps = matrix(c(-3.361, -1.370, -.280, -1.866, -3.123)))
  names(r$slope) <- names(lsat())
  expect_equal(irt_posterior(r, "2PL", as.list(lsat()))$loglik, -2466.653, tolerance = 1e-6)
  expect_equal(unname(errors_if_known(r, "2PL", as.list(lsat()))$slope), c(.108, .077, .080, .079, .092), tolerance = .01)
})

test_that("an answer key turns letters into right and wrong", {
  d <- data.frame(q1 = c("a", "B", "", NA), q2 = c("A", "C", "D", "c"), other = 1:4)
  s <- score_answers(d, c("q1", "q2"), c("A", "C"))
  expect_identical(s$q1, c(1, 0, NA, NA))
  expect_identical(s$q2, c(0, 1, 0, 1))
  expect_identical(s$other, 1:4)
  expect_error(score_answers(d, c("q1", "q2"), "A"), "There are 2 items and 1 answers")
  expect_error(score_answers(d, c("q1", "q2"), c("A", "E")), "Nobody gave the right answer in the key to: q2")
})

test_that("the first guess and wrong models are handled", {
  p <- prepare_data(test_items(), 1:8)
  expect_identical(guess_model(p), "2PL")
  expect_identical(guess_model(p, list(same_weight = "yes")), "Rasch")
  expect_identical(guess_model(prepare_data(test_items()[1:100, ], 1:8)), "Rasch")
  expect_identical(guess_model(prepare_data(example_items(), 1:6)), "GRM")
  expect_error(second_opinion_irt(test_items(), 1:8, "GRM", c("mirt", "ltm")), "only two different answers")
  expect_error(second_opinion_irt(example_items(), 1:6, "2PL"), "Give the answer key")
  expect_error(second_opinion_irt(example_items(), 1:6, "GRM"), "TAM is not compared for the GRM model")
  expect_error(second_opinion_irt(test_items(), 1:8, "2PL", "ltm"), "two or three packages")
  expect_error(second_opinion_irt(test_items(), 1:8, "2PL", c("ltm", "sirt")), "does not compare")
})

test_that("Rasch results from every package land on one scale", {
  skip_irt(c("mirt", "TAM", "ltm", "eRm"))
  x <- second_opinion_irt(lsat(), 1:5, "Rasch")
  expect_true(all(vapply(x$comparison$pairs, function(p) all(p$close[c("difficulty", "slope", "loglik", "n_parameters")]), NA)))
  expect_equal(x$results$ltm$steps[[1]], -3.615, tolerance = .001)
  y <- second_opinion_irt(lsat(), 1:5, "Rasch", c("mirt", "eRm"))
  expect_true(y$comparison$agree)
  expect_named(y$comparison$pairs[[1]]$gaps, "centred")
})

test_that("the 2PL agrees, and gaps in scores and standard errors are explained", {
  skip_irt(c("mirt", "TAM", "ltm"))
  x <- second_opinion_irt(lsat(), 1:5, "2PL")
  p <- x$comparison$pairs[[1]]
  expect_true(all(p$close[c("difficulty", "slope", "loglik", "n_parameters", "scores")]))
  why <- x$explanations
  tam <- why[why$part == "errors" & (why$engine_a == "TAM" | why$engine_b == "TAM"), ]
  expect_identical(tam$label, rep("Different calculation", 2))
  expect_match(tam$sentence[1], "For Q3, mirt gives 0.23. and TAM gives 0.080. Worked out TAM's way from mirt's results, it is 0.080")
  scores <- why[why$part == "scores", ]
  expect_identical(scores$cause, c("scoring", "scoring"))
  expect_match(scores$sentence, "average of their likely trait levels .EAP., while ltm scored people by their single most likely")
  expect_match(print_text(x), "agree about the items")
})

test_that("the 3PL shows items that the data can't settle", {
  skip_irt(c("mirt", "ltm"))
  key <- c(1, 4, 5, 2, 3, 1, 2, 1, 3, 1, 2, 4, 2, 1, 5)
  x <- second_opinion_irt(as.data.frame(mirt::SAT12), 1:15, "3PL", c("mirt", "ltm"), key = key)
  expect_true("The data can't settle it" %in% x$explanations$label)
  expect_match(x$advice$headline, "2PL")
})

test_that("ordered models agree, also when items have different numbers of answers", {
  skip_irt(c("mirt", "TAM", "ltm", "eRm"))
  mixed <- science()
  mixed$Work <- pmin(mixed$Work, 3)
  for (d in list(science(), mixed)) {
    for (m in c("GRM", "PCM", "GPCM")) {
      p <- if (m == "GRM") c("mirt", "ltm") else c("mirt", "TAM", "ltm")
      x <- second_opinion_irt(d, 1:4, m, p)
      expect_length(x$comparison$pairs, length(p) * (length(p) - 1) / 2)
      gaps <- unlist(lapply(x$comparison$pairs, function(q) q$gaps[c("difficulty", "slope")]))
      expect_lt(max(gaps), .05)
      expect_false("Unexplained" %in% x$explanations$label[x$explanations$part == "model"])
    }
  }
  x <- second_opinion_irt(science(), 1:4, "PCM", c("TAM", "eRm"))
  expect_match(x$explanations$sentence, "conditional maximum likelihood")
})

test_that("the report repeats the analysis", {
  skip_irt(c("TAM", "ltm"))
  d <- test_items()
  d[] <- lapply(d, function(v) ifelse(v == 1, "B", "A"))
  x <- second_opinion_irt(d, 1:8, "2PL", c("TAM", "ltm"), key = rep("b", 8), answers = list(one_thing = "yes"))
  file <- temp_file(".csv")
  utils::write.csv(d, file, row.names = FALSE)
  code <- report_code(x, file)
  env <- new.env(parent = globalenv())
  eval(parse(text = code), env)
  expect_equal(env$result$results$ltm$slope, x$results$ltm$slope)
  page <- temp_file(".html")
  report_html(x, page)
  html <- paste(readLines(page), collapse = "")
  expect_match(html, "Item response theory for 8 items")
  expect_length(gregexpr("<figure>", html)[[1]], 8)
  expect_match(report_sentence(x), "two-parameter model \\(2PL\\) was fitted to 8 items")
})

test_that("a package that leaves out a number shows none instead of a verdict", {
  shown <- mark_gaps(cbind(a = c(1, NA), b = c(1, 2)), .01)
  expect_identical(shown$a, c("1.000", "none"))
  expect_identical(shown$gap, c("agree", ""))
})
