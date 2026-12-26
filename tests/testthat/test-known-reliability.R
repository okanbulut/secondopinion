# Data made from a model whose reliability we can work out exactly. With 5,000
# people, every package should come close to it.
make_scores <- function(loadings, n = 5000) {
  set.seed(1)
  trait <- stats::rnorm(n)
  as.data.frame(sapply(loadings, function(l) l * trait + stats::rnorm(n, sd = sqrt(1 - l^2))))
}
true_omega <- function(l) sum(l)^2 / (sum(l)^2 + sum(1 - l^2))
true_alpha <- function(l) {
  k <- length(l)
  k / (k - 1) * (1 - k / (sum(l)^2 + sum(1 - l^2)))
}
# Share of the total score's variance that comes from the trait, when scores
# are cut into options. Worked out by adding up over the trait.
true_categorical <- function(l, cuts) {
  trait <- seq(-6, 6, by = 0.01)
  weight <- stats::dnorm(trait) / sum(stats::dnorm(trait))
  per_item <- lapply(l, function(li) {
    above <- sapply(cuts, function(cut) stats::pnorm((li * trait - cut) / sqrt(1 - li^2)))
    first <- rowSums(above)
    # E(x^2) for a score that counts the cuts passed.
    second <- as.vector(above %*% (2 * seq_along(cuts) - 1))
    list(mean = first, var = second - first^2)
  })
  expected <- Reduce(`+`, lapply(per_item, `[[`, "mean"))
  noise <- sum(weight * Reduce(`+`, lapply(per_item, `[[`, "var")))
  signal <- sum(weight * expected^2) - sum(weight * expected)^2
  signal / (signal + noise)
}
expect_close <- function(engine, coefficient, data, truth, settings = list()) {
  r <- run_engine(engine, coefficient, data, settings)
  expect_equal(r$status, "ok", label = engine)
  expect_lt(abs(r$estimate - truth), .015, label = paste(engine, coefficient, "gap"))
}
equal <- rep(.6, 6)
unequal <- c(.3, .4, .5, .6, .7, .8)

for (engine in engine_names()) {
  test_that(paste(engine, "comes close to a known reliability"), {
    skip_without(engine)
    one <- if (engine == "psych") list(group_factors = "1") else list()
    for (l in list(equal, unequal)) {
      d <- make_scores(l)
      expect_close(engine, "alpha", d, true_alpha(l))
      if (can_run(engine, "omega")) expect_close(engine, "omega", d, true_omega(l), one)
    }
    if (can_run(engine, "categorical_omega")) {
      cuts <- c(-1, 0, 1.2)
      d <- as.data.frame(lapply(make_scores(unequal), findInterval, vec = cuts))
      expect_close(engine, "omega", d, true_categorical(unequal, cuts), list(items_as = "ordered"))
    }
  })
}
