two <- c("psych", "semTools")
made <- function(data = example_items(), items = 1:6, ...) second_opinion(data, items, "alpha", two, ...)

test_that("the sentence has the coefficient, value, packages, versions and people", {
  for (e in two) skip_without(e)
  d <- four_option_items()[-(1:12), ]
  s <- report_sentence(made(d))
  expect_match(s, "^Categorical omega")
  expect_match(s, "n = 288")
  expect_match(s, "\\.7[0-9]{2}")
  expect_match(s, paste("semTools", utils::packageVersion("semTools")), fixed = TRUE)
})

test_that("without a suggestion, the sentence reports what was compared", {
  for (e in two) skip_without(e)
  s <- report_sentence(made())
  expect_match(s, "^Alpha was \\.700 for the 6 items \\(n = 300\\)")
  expect_match(s, "psych")
})

test_that("packages with different values are each reported", {
  x <- list(advice = list(values = data.frame(coefficient = "omega", engine = c("psych", "ltm", "MBESS"),
                                              estimate = c(.71, .72, .73))),
            data = prepare_data(example_items(), 1:6))
  expect_match(report_sentence(x), "was \\.710 with psych .*, \\.720 with ltm .* and \\.730 with MBESS")
})

test_that("the R code gives the same numbers in a fresh session", {
  for (e in two) skip_without(e)
  skip_if(!nzchar(system.file("settings", "advice_rules.csv", package = "secondopinion", lib.loc = .libPaths())),
          "needs the installed package")
  d <- example_items()
  d$item2 <- 6 - d$item2
  names(d)[1] <- "item one"
  folder <- tempfile()
  dir.create(folder)
  utils::write.csv(d, file.path(folder, "my data.csv"), row.names = FALSE)
  x <- made(d, reverse = "item2", range = c(1, 5), answers = list(one_thing = "yes"))
  code <- c(report_code(x, "my data.csv"),
            "cat('\\nCHECK', format(result$results$alpha[[1]]$estimate, digits = 12))",
            "cat('\\nCHECK', format(psych::alpha(items)$total$raw_alpha, digits = 12))")
  writeLines(code, file.path(folder, "code.R"))
  old <- setwd(folder)
  on.exit(setwd(old))
  out <- system2(file.path(R.home("bin"), "Rscript"), "code.R", stdout = TRUE, stderr = TRUE)
  numbers <- as.numeric(sub("CHECK ", "", grep("^CHECK", out, value = TRUE)))
  expect_equal(numbers, rep(x$results$alpha[[1]]$estimate, 2), tolerance = 1e-10)
})

test_that("the report stands alone and shows names as plain text", {
  for (e in two) skip_without(e)
  d <- example_items()
  names(d)[1] <- "<script>alert(1)</script>"
  f <- temp_file(".html")
  report_html(made(d), f)
  h <- paste(readLines(f), collapse = "\n")
  expect_false(grepl("<script", h, fixed = TRUE))
  expect_match(h, "&lt;script&gt;", fixed = TRUE)
  expect_false(grepl("(src|href)=|@import|url\\(", h))
  expect_match(h, "Alpha")
  expect_match(h, "Sentence for your paper")
})

test_that("marks sit inside the band when results agree", {
  d <- list(engines = c("a", "b"), estimates = c(.780, .790), values = c("0.780", "0.790"))
  h <- html_line(d, .01, TRUE)
  number <- function(pattern) as.numeric(sub(pattern, "\\1", regmatches(h, regexpr(pattern, h))))
  left <- number("band\" style=\"left:([0-9.]+).*")
  expect_equal(number(".*mark\" style=\"left:([0-9.]+).*"), c(left[1], 100 - left[1]))
})
