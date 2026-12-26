small <- data.frame(a = c(1:5, 1:5), b = c(1, 2, 3, 5, 4, 1, 3, 2, 4, 5), c = c(2, 1, 3, 4, 5, 1, 2, 3, 5, 4))

test_that("rows with missing answers are dropped and counted", {
  d <- small
  d$a[1] <- NA
  d$b[2] <- NA
  p <- prepare_data(d, 1:3)
  expect_s3_class(p, "so_data")
  expect_equal(p$n_total, 10)
  expect_equal(p$n_used, 8)
  expect_equal(nrow(p$items), 8)
})

test_that("reversing flips a 1 to 5 item", {
  p <- prepare_data(small, c("a", "b", "c"), reverse = "a", range = c(1, 5))
  expect_equal(p$items$a, 6 - small$a)
  expect_length(p$notes, 0)
})

test_that("without a range, reversing uses the range across all items and says so", {
  d <- small
  d$a <- pmin(d$a, 4)
  p <- prepare_data(d, 1:3, reverse = 1)
  expect_equal(p$items$a, 6 - d$a)
  expect_match(p$notes, "1 to 5", all = FALSE)
})

test_that("answers outside the given range stop", {
  expect_error(prepare_data(small, 1:3, reverse = 1, range = c(1, 4)), "outside")
})

test_that("an unmarked reversed item is found", {
  d <- example_items()
  expect_identical(prepare_data(d, 1:6)$negative_items, character())
  d$item2 <- 6 - d$item2
  expect_identical(prepare_data(d, 1:6)$negative_items, "item2")
  expect_identical(prepare_data(d, 1:6, reverse = 2, range = c(1, 5))$negative_items, character())
})

test_that("options and skewness are reported for each item", {
  p <- prepare_data(small, 1:3)
  expect_equal(p$n_options, c(a = 5L, b = 5L, c = 5L))
  expect_equal(p$skew, c(a = 0, b = 0, c = 0))
})

test_that("a given range counts options nobody chose", {
  d <- small
  d$a <- pmin(d$a, 4)
  expect_equal(prepare_data(d, 1:3)$n_options, c(a = 4L, b = 5L, c = 5L))
  expect_equal(prepare_data(d, 1:3, range = c(1, 5))$n_options, c(a = 5L, b = 5L, c = 5L))
})

test_that("bad items stop with a message naming the item", {
  d <- small
  d$words <- "often"
  d$same <- 3
  expect_error(prepare_data(d, c("a", "b", "words")), "words")
  expect_error(prepare_data(d, c("a", "b", "same")), "same")
  expect_error(prepare_data(d, c("a", "b")), "at least 3")
  expect_error(prepare_data(d, c("a", "b", "missing_one")), "missing_one")
  expect_error(prepare_data(d, c(1, 2, 99)), "99")
  expect_error(prepare_data(d, c("a", "a", "b")), "more than once")
  expect_error(prepare_data(d, 1:3, reverse = "same"), "same")
})

test_that("numbers stored as text are read as numbers", {
  d <- small
  d$a <- as.character(d$a)
  expect_equal(prepare_data(d, 1:3)$items$a, small$a)
})

test_that("no complete rows stops", {
  d <- small
  d$a[1:5] <- NA
  d$b[6:10] <- NA
  expect_error(prepare_data(d, 1:3), "complete")
})

test_that("a likely missing code brings a warning", {
  d <- example_items()
  d$item1[1:3] <- 99
  expect_warning(prepare_data(d, 1:6), "99")
  d$item1[1:3] <- -9
  expect_warning(prepare_data(d, 1:6), "-9")
})

test_that("a likely ID column brings a warning", {
  d <- cbind(id = 1:300, example_items())
  expect_warning(prepare_data(d, 1:7), "id")
})

test_that("CSV files are read", {
  f <- temp_file(".csv")
  utils::write.csv(small, f, row.names = FALSE)
  expect_equal(read_data(f), small)
  writeLines(c("a;b;c", "1;2;3,5"), f)
  expect_equal(read_data(f), data.frame(a = 1L, b = 2L, c = 3.5))
  writeLines(character(), f)
  expect_error(read_data(f), "empty")
  expect_error(read_data("nothing_here.csv"), "find")
  g <- temp_file(".xlsx")
  writeLines("x", g)
  expect_error(read_data(g), "CSV or SPSS")
})

test_that("SPSS files are read, and marked missing codes become missing", {
  skip_if_not_installed("haven")
  d <- small
  d$a[1] <- 99
  d$a <- haven::labelled_spss(d$a, na_values = 99)
  f <- temp_file(".sav")
  haven::write_sav(d, f)
  x <- read_data(f)
  expect_true(is.na(x$a[1]))
  expect_equal(prepare_data(x, 1:3)$n_used, 9)
})
