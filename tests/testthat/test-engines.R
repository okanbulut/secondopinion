run <- function(engine, coefficient, data = example_items(), ...) {
  run_engine(engine, coefficient, data, list(...))
}

test_that("psych matches direct calls", {
  skip_without("psych")
  d <- example_items()
  expect_equal(run("psych", "alpha")$estimate, psych::alpha(d)$total$raw_alpha, tolerance = 1e-10)
  expect_equal(run("psych", "alpha", scores = "standardized")$estimate,
               psych::alpha(d)$total$std.alpha, tolerance = 1e-10)
  o <- run("psych", "omega")
  expect_equal(o$estimate, psych::omega(d, plot = FALSE)$omega.tot, tolerance = 1e-10)
  expect_equal(o$definition, "omega_total_group_factors")
  one <- run("psych", "omega", group_factors = "1", variance = "observed")
  expect_equal(one$definition, "omega_one_factor")
  loadings <- psych::fa(d, 1)$loadings
  expect_equal(one$estimate, sum(loadings)^2 / sum(stats::cor(d)), tolerance = 1e-6)
  expect_equal(run("psych", "omega", variance = "observed")$status, "no_result")
})

test_that("semTools matches direct calls", {
  skip_without("semTools")
  d <- example_items()
  model <- "f =~ item1 + item2 + item3 + item4 + item5 + item6"
  fit <- lavaan::cfa(model, d, std.lv = TRUE)
  one <- function(x) unlist(x)[[1]]
  expect_equal(run("semTools", "alpha")$estimate,
               one(semTools::compRelSEM(fit, tau.eq = TRUE)), tolerance = 1e-10)
  expect_equal(run("semTools", "omega")$estimate,
               one(semTools::compRelSEM(fit)), tolerance = 1e-10)
  expect_equal(run("semTools", "omega", variance = "model")$estimate,
               one(semTools::compRelSEM(fit, obs.var = FALSE)), tolerance = 1e-10)
  d4 <- four_option_items()
  fit4 <- lavaan::cfa(model, d4, std.lv = TRUE, ordered = TRUE)
  r <- run("semTools", "omega", d4, items_as = "ordered")
  expect_equal(r$estimate, one(semTools::compRelSEM(fit4)), tolerance = 1e-10)
  expect_equal(r$definition, "omega_categorical")
})

test_that("ltm matches direct calls", {
  skip_without("ltm")
  d <- example_items()
  expect_equal(run("ltm", "alpha")$estimate, ltm::cronbach.alpha(d)$alpha, tolerance = 1e-10)
  expect_equal(run("ltm", "alpha", scores = "standardized")$estimate,
               ltm::cronbach.alpha(d, standardized = TRUE)$alpha, tolerance = 1e-10)
})

test_that("coefficientalpha matches direct calls", {
  skip_without("coefficientalpha")
  d <- example_items()
  expect_equal(run("coefficientalpha", "alpha")$estimate,
               as.numeric(coefficientalpha::alpha(d, test = FALSE)$alpha), tolerance = 1e-10)
  expect_equal(run("coefficientalpha", "alpha", outliers = "keep")$estimate,
               as.numeric(coefficientalpha::alpha(d, varphi = 0, test = FALSE)$alpha), tolerance = 1e-10)
  expect_equal(run("coefficientalpha", "omega")$estimate,
               as.numeric(coefficientalpha::omega(d, test = FALSE)$omega), tolerance = 1e-10)
})

test_that("MBESS matches direct calls", {
  skip_without("MBESS")
  d <- example_items()
  direct <- function(type) MBESS::ci.reliability(d, type = type, interval.type = "none")$est
  expect_equal(run("MBESS", "alpha")$estimate, direct("alpha"), tolerance = 1e-10)
  expect_equal(run("MBESS", "omega")$estimate, direct("omega"), tolerance = 1e-10)
  expect_equal(run("MBESS", "omega", variance = "observed")$estimate, direct("hierarchical"),
               tolerance = 1e-10)
})

test_that("MBESS categorical omega works without lavaan attached and leaves things as they were", {
  skip_without("MBESS")
  skip_if("package:lavaan" %in% search())
  before <- search()
  r <- run("MBESS", "omega", four_option_items(), items_as = "ordered")
  expect_equal(r$status, "ok")
  expect_equal(r$definition, "omega_categorical")
  expect_identical(search(), before)
  s <- run("semTools", "omega", four_option_items(), items_as = "ordered")
  expect_equal(r$estimate, s$estimate, tolerance = 1e-3)
})

test_that("every package gives the hand-worked alpha when all cases count equally", {
  for (engine in engine_names()) {
    if (!engine_installed(engine)) next
    s <- if (engine == "coefficientalpha") list(outliers = "keep") else list()
    r <- run_engine(engine, "alpha", hand_items(), s)
    expect_equal(r$estimate, 0.75, tolerance = 1e-6, info = paste(engine, r$message))
  }
})

test_that("ordinal alpha comes only when asked for", {
  skip_without("semTools")
  d4 <- four_option_items()
  plain <- run("semTools", "alpha", d4)
  ordinal <- run("semTools", "alpha", d4, items_as = "ordered")
  expect_equal(plain$definition, "alpha")
  expect_equal(ordinal$definition, "alpha_ordinal")
  expect_gt(ordinal$estimate, plain$estimate + 0.01)
  skip_without("psych")
  expect_equal(plain$estimate, run("psych", "alpha", d4)$estimate, tolerance = 1e-6)
  expect_equal(ordinal$estimate, run("psych", "alpha", d4, items_as = "ordered")$estimate, tolerance = 1e-2)
})

test_that("a model that fails gives no result and a message, not an error", {
  skip_without("semTools")
  set.seed(1)
  noise <- as.data.frame(matrix(sample(1:5, 40, TRUE), 10, 4))
  noise$V5 <- noise$V1 # an exact copy, so the model can't be estimated
  r <- expect_no_error(run("semTools", "omega", noise))
  expect_equal(r$status, "no_result")
  expect_true(is.na(r$estimate))
  expect_true(nzchar(r$message))
})

test_that("a rare option in an ordered item never crashes", {
  d <- four_option_items()
  d$item1 <- ifelse(seq_len(300) == 1, 1L, pmax(d$item1, 2L))
  for (engine in c("semTools", "MBESS")) {
    if (!engine_installed(engine)) next
    r <- expect_no_error(run(engine, "omega", d, items_as = "ordered"))
    expect_true(r$status == "ok" || nzchar(r$message))
  }
})

test_that("item names with spaces work", {
  skip_without("semTools")
  d <- example_items()
  names(d) <- paste("Item no.", 1:6)
  expect_equal(run("semTools", "omega", d)$estimate, run("semTools", "omega")$estimate)
})

test_that("the R code gives the same number", {
  items <- example_items()
  for (engine in engine_names()) {
    for (coefficient in engine_coefficients(engine)) {
      if (!engine_installed(engine)) next
      r <- run_engine(engine, coefficient, items, groups = list(1:3, 4:6))
      utils::capture.output(value <- suppressWarnings(eval(parse(text = r$call), list(items = items))))
      expect_equal(as.numeric(value), r$estimate, tolerance = 1e-10, info = engine)
    }
  }
})

test_that("unknown settings and missing packages are handled", {
  expect_error(run("ltm", "omega"), "ltm has no omega")
  expect_error(run("nope", "alpha"), "nope")
  expect_error(run("ltm", "alpha", colour = "red"), "colour")
  expect_error(run("ltm", "alpha", outliers = "downweight"), "downweight")
})

test_that("the settings table matches what each package does by default", {
  default_of <- function(f, arg) eval(formals(f)[[arg]])
  s <- settings_table()
  value <- function(engine, coefficient, setting) {
    s$default[s$engine == engine & s$coefficient == coefficient & s$setting == setting]
  }
  if (engine_installed("psych")) {
    expect_equal(value("psych", "omega", "group_factors"), as.character(default_of(psych::omega, "nfactors")))
    expect_equal(value("psych", "omega", "auto_reverse"), if (default_of(psych::omega, "flip")) "yes" else "no")
    expect_equal(value("psych", "omega", "scores"), if (default_of(psych::omega, "covar")) "raw" else "standardized")
    expect_false(default_of(psych::omega, "poly"))
  }
  if (engine_installed("semTools")) {
    expect_equal(value("semTools", "omega", "variance"), if (default_of(semTools::compRelSEM, "obs.var")) "observed" else "model")
    expect_true(default_of(semTools::compRelSEM, "ord.scale"))
  }
  if (engine_installed("MBESS")) expect_equal(default_of(MBESS::ci.reliability, "type"), "omega")
  if (engine_installed("ltm")) expect_false(default_of(ltm::cronbach.alpha, "standardized"))
  if (engine_installed("coefficientalpha")) {
    expect_equal(default_of(coefficientalpha::alpha, "varphi"), 0.1)
    expect_equal(default_of(coefficientalpha::omega, "varphi"), 0.1)
  }
})

test_that("every setting the table allows can be run", {
  s <- settings_table()
  for (i in seq_len(nrow(s))) {
    if (!engine_installed(s$engine[i])) next
    for (v in strsplit(s$allowed[i], "|", fixed = TRUE)[[1]]) {
      settings <- stats::setNames(list(v), s$setting[i])
      # psych allows this one only with one factor.
      if (s$engine[i] == "psych" && v == "observed") settings$group_factors <- "1"
      # psych works with given subscales only on standardized items.
      if (s$engine[i] == "psych" && v == "given") settings$scores <- "standardized"
      groups <- if (s$coefficient[i] == "omega_hierarchical") list(1:3, 4:6)
      # Six items are too few for more than three groups.
      if (s$setting[i] == "group_factors" && as.numeric(v) > 3) next
      r <- run_engine(s$engine[i], s$coefficient[i], example_items(), settings, groups)
      expect_equal(r$status, "ok", info = paste(s$engine[i], s$coefficient[i], s$setting[i], v, r$message))
    }
  }
})

test_that("engine_info lists each package and coefficient", {
  info <- engine_info()
  expect_named(info, c("engine", "coefficient", "installed", "version", "tested_version"))
  expect_equal(nrow(info), 11)
  expect_false("omega" %in% info$coefficient[info$engine == "ltm"])
})
