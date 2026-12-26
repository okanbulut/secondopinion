interval <- function(engine, coefficient = "alpha", ...) run_interval(engine, coefficient, example_items(), ...)
ends <- function(i) c(i$lower, i$upper)

test_that("psych and MBESS give Feldt's interval", {
  skip_without("psych")
  a <- interval("psych")
  alpha <- run_engine("psych", "alpha", example_items())$estimate
  f <- stats::qf(c(.975, .025), 299, 299 * 5)
  expect_equal(ends(a), 1 - (1 - alpha) * f, tolerance = 1e-6)
  skip_without("MBESS")
  expect_equal(ends(interval("MBESS")), ends(a), tolerance = 1e-4)
})

test_that("ltm gives the same interval every time and leaves the random state alone", {
  skip_without("ltm")
  set.seed(1)
  before <- .Random.seed
  a <- interval("ltm")
  expect_identical(.Random.seed, before)
  expect_equal(ends(a), ends(interval("ltm")))
  expect_true(a$lower < .70 && a$upper > .70)
})

test_that("coefficientalpha gives the interval its summary prints", {
  skip_without("coefficientalpha")
  for (k in c("alpha", "omega")) {
    f <- getExportedValue("coefficientalpha", k)
    out <- utils::capture.output(summary(f(example_items(), se = TRUE, test = FALSE)))
    printed <- as.numeric(regmatches(out, gregexpr("[0-9.]+", out))[[grep("Confidence", out)]])
    expect_equal(ends(interval("coefficientalpha", k)), printed, tolerance = .001)
  }
})

test_that("every interval method in the table runs", {
  m <- interval_methods()
  for (i in seq_len(nrow(m))) {
    if (!engine_installed(m$engine[i])) next
    for (v in split_list(m$allowed[i])) {
      r <- interval(m$engine[i], m$coefficient[i], method = v)
      expect_true(r$ok && r$lower < r$upper, info = paste(m$engine[i], m$coefficient[i], v, r$message))
    }
  }
})

test_that("different intervals are explained only by a rerun", {
  d <- example_items()
  same <- function(e) run_interval(e, "alpha", d)
  skip_without("ltm")
  skip_without("psych")
  wide <- replace(same("ltm"), "upper", 1)
  expect_match(explain_intervals(same("psych"), wide, d, .01)$sentence, "can't test")
  skip_without("MBESS")
  x <- explain_intervals(same("MBESS"), wide, d, .01)
  expect_equal(x$label, "Different method")
  expect_match(x$sentence, "the intervals agree")
})

test_that("a stricter tolerance shows the gap that random samples leave", {
  skip_without("MBESS")
  skip_without("ltm")
  d <- example_items()
  x <- explain_intervals(run_interval("MBESS", "alpha", d), run_interval("ltm", "alpha", d), d, 1e-4)
  expect_equal(x$label, "Different method")
  expect_match(x$sentence, "still 0\\.0[0-9]+ apart. This method draws random samples")
})

test_that("intervals appear in every output, unless they are turned off", {
  skip_without("psych")
  skip_without("semTools")
  d <- example_items()
  x <- second_opinion(d, 1:6, c("alpha", "ordinal_alpha"), c("psych", "semTools"))
  expect_output(print(x), "0.645 to 0.750")
  expect_output(print(x), "No interval of its own from: semTools")
  expect_null(x$intervals$ordinal_alpha)
  expect_match(report_sentence(x), "95% confidence interval from psych was \\[\\.645, \\.750\\]")
  expect_match(report_code(x), "95% confidence interval for alpha")
  expect_match(paste(html_results(x), collapse = ""), "0.645 to 0.750")
  off <- second_opinion(d, 1:6, "alpha", c("psych", "semTools"), intervals = FALSE)
  expect_null(off$intervals)
  expect_match(report_code(off), "intervals = FALSE")
})
