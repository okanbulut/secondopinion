yes <- list(ordered = "yes", one_thing = "yes", score = "total", reversed_ok = "yes")
change <- function(...) utils::modifyList(yes, list(...))
one <- function(result = "yes", testable = TRUE) {
  list(result = result, testable = testable, reasons = "The reason.")
}
made_up <- function(n_options = 5, skew = 0, negative = character(), dropped = 0) {
  d <- prepare_data(example_items(), 1:6)
  d$n_options[] <- as.integer(n_options)
  d$skew[] <- 0
  d$skew[1] <- skew
  d$negative_items <- negative
  d$n_total <- d$n_used + dropped
  d
}
ask <- function(data = made_up(), answers = yes, factor = one(), similar = TRUE) {
  local_mocked_bindings(suggestion_values = function(...) no_values(),
                        engine_installed = function(...) FALSE)
  advise(data, list(one_factor = factor, similar_loadings = list(similar = similar)), answers)
}

test_that("each row of the design's table gives its suggestion", {
  expect_equal(ask()$suggestion, c("alpha", "omega"))
  expect_equal(ask(similar = FALSE)$suggestion, "omega")
  expect_equal(ask(made_up(4))$suggestion, "categorical_omega")
  expect_equal(ask(answers = change(one_thing = "no"), factor = one("no"))$suggestion, "omega_hierarchical")
  expect_equal(ask(answers = change(one_thing = "no", score = "subscales"), factor = one("no"))$suggestion,
               "per_subscale")
  expect_identical(ask(answers = list(), factor = one("unclear"))$suggestion, NA_character_)
  for (a in list(ask(), ask(made_up(4)))) expect_true(a$final)
})

test_that("with 4 options, ordinary alpha is accepted and not ruled out", {
  a <- ask(made_up(4))
  expect_equal(a$also_accepted, "alpha")
  expect_equal(a$ruled_out, "omega_hierarchical")
})

test_that("lopsided answers bring both omegas", {
  expect_equal(ask(made_up(5, skew = 2.1))$suggestion, c("omega", "categorical_omega"))
  expect_equal(ask(made_up(5, skew = -2.1))$suggestion, c("omega", "categorical_omega"))
  expect_equal(ask(made_up(5, skew = 1.9))$suggestion, c("alpha", "omega"))
  expect_equal(ask(made_up(50, skew = 3))$suggestion, c("alpha", "omega"))
})

test_that("not sure gives a suggestion that is not final", {
  a <- ask(answers = change(one_thing = "not_sure"))
  expect_equal(a$suggestion, c("alpha", "omega"))
  expect_false(a$final)
  expect_output(print(a), "if the scale measures one thing")
})

test_that("missing answers leave a first suggestion", {
  a <- ask(answers = list())
  expect_false(a$final)
  expect_output(print(a), "First suggestion")
  expect_output(print(a), "answer_checklist")
})

test_that("a conflict is shown and no side is chosen", {
  a <- ask(factor = one("no"))
  expect_identical(a$suggestion, NA_character_)
  expect_false(a$final)
  expect_match(a$conflicts, "one thing")
  expect_equal(a$if_user_right, "alpha or omega")
  expect_equal(a$if_data_right, "omega hierarchical")
  expect_match(ask(factor = one("unclear"))$conflicts, "mixed")
  expect_length(ask(answers = change(one_thing = "no"))$conflicts, 1)
  expect_length(ask(made_up(4), change(ordered = "no"))$conflicts, 1)
  b <- ask(made_up(negative = "item2"))
  expect_match(b$conflicts, "item2")
  expect_false(b$final)
})

test_that("with three items the user's answer decides", {
  a <- ask(factor = one("unclear", testable = FALSE))
  expect_true(a$final)
  expect_equal(a$suggestion, c("alpha", "omega"))
  expect_identical(ask(answers = list(), factor = one("unclear", FALSE))$suggestion, NA_character_)
})

test_that("unmarked reversed items stop the suggestion", {
  a <- ask(answers = change(reversed_ok = "no"))
  expect_identical(a$suggestion, NA_character_)
  expect_match(a$notes, "Mark the reversed items")
})

test_that("the item with the fewest options decides, and we say so", {
  d <- made_up(5)
  d$n_options[1] <- 4L
  a <- ask(d)
  expect_equal(a$suggestion, "categorical_omega")
  expect_match(a$notes, "4 to 5", all = FALSE)
})

test_that("answers are checked", {
  expect_error(ask(answers = list(one_thing = "maybe")), "not_sure")
  expect_error(ask(answers = list(colour = "red")), "one_thing")
})

test_that("omega hierarchical comes from psych alone and says so", {
  skip_without("psych")
  d <- prepare_data(two_factor_items(between = .2), 1:8)
  checks <- list(one_factor = one("no"), similar_loadings = list(similar = TRUE))
  a <- advise(d, checks, change(one_thing = "no"))
  expect_equal(a$packages, "psych")
  expect_match(a$notes, "comes from one package, psych", all = FALSE)
  expect_equal(a$values$estimate, suppressWarnings(psych::omega(d$items, plot = FALSE)$omega_h), tolerance = 1e-8)
})

test_that("many dropped rows bring a separate result", {
  skip_without("coefficientalpha")
  d <- example_items()
  d$item1[seq(1, 300, by = 6)] <- NA
  p <- prepare_data(d, 1:6)
  checks <- list(one_factor = one(), similar_loadings = list(similar = TRUE))
  expect_match(advise(p, checks, yes)$notes, "17% of rows", all = FALSE)
  # The limit is 5%: 15 of 300 rows is fine, 16 is not.
  drop_first <- function(n) {
    d <- example_items()
    d$item1[seq_len(n)] <- NA
    advise(prepare_data(d, 1:6), checks, yes)$notes
  }
  expect_false(any(grepl("of rows", drop_first(15))))
  expect_match(drop_first(16), "of rows", all = FALSE)
})

test_that("unusual cases bring a note", {
  skip_without("coefficientalpha")
  checks <- list(one_factor = one(), similar_loadings = list(similar = TRUE))
  expect_match(advise(prepare_data(example_items(), 1:6), checks, yes)$notes, "Unusual cases", all = FALSE)
})

test_that("second_opinion gives advice, and the checklist can be answered later", {
  skip_without("psych")
  skip_without("semTools")
  d <- four_option_items()[-(1:12), ]
  x <- second_opinion(d, 1:6, "alpha", c("psych", "semTools"))
  expect_false(x$advice$final)
  y <- do.call(answer_checklist, c(list(x), yes))
  expect_true(y$advice$final)
  expect_equal(y$advice$suggestion, "categorical_omega")
  expect_true("semTools" %in% y$advice$packages)
  z <- second_opinion(d, 1:6, "alpha", c("psych", "semTools"), answers = yes)
  expect_equal(z$advice$suggestion, y$advice$suggestion)
  expect_output(print(y), "Best option for your data: categorical omega")
})

test_that("a note shows how omega hierarchical changes with the number of group factors", {
  skip_without("psych")
  d <- prepare_data(two_factor_items(between = .3), 1:8)
  note <- group_factor_note(d)
  direct <- function(n) {
    utils::capture.output(v <- suppressWarnings(suppressMessages(psych::omega(d$items, nfactors = n, plot = FALSE)$omega_h)))
    sprintf("%.3f", v)
  }
  expect_match(note, paste("which gives", direct(3)), fixed = TRUE)
  expect_match(note, paste("With two it gives", direct(2)), fixed = TRUE)
})
