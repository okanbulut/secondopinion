# The models themselves, worked out here without any of the packages. This is
# used to draw the curves and to test two reasons for a difference.

# For each item, the chance of each answer (columns) at each trait level (rows).
irt_chances <- function(r, model, trait) {
  lapply(seq_along(r$slope), function(i) {
    steps <- r$steps[i, ]
    steps <- steps[!is.na(steps)]
    lines <- r$slope[i] * outer(trait, steps, "-")
    if (model == "GRM") {
      above <- cbind(1, stats::plogis(lines), 0)
      p <- above[, -ncol(above), drop = FALSE] - above[, -1, drop = FALSE]
    } else if (model %in% binary_models) {
      right <- stats::plogis(lines[, 1])
      if (length(r$guessing)) right <- r$guessing[i] + (1 - r$guessing[i]) * right
      p <- cbind(1 - right, right)
    } else {
      height <- t(apply(cbind(0, lines), 1, cumsum))
      height <- exp(height - apply(height, 1, max))
      p <- height / rowSums(height)
    }
    unname(pmax(p, 1e-300))
  })
}

# The expected answer, from 0 for the lowest to 1 for the highest.
irt_curves <- function(r, model, trait = seq(-3, 3, by = 0.05)) {
  curves <- vapply(irt_chances(r, model, trait), function(p) {
    drop(p %*% (seq_len(ncol(p)) - 1)) / (ncol(p) - 1)
  }, numeric(length(trait)))
  matrix(curves, length(trait), dimnames = list(NULL, names(r$slope)))
}

irt_points <- seq(-6, 6, length.out = 241)

# How likely each trait level is for each person, and the log-likelihood.
irt_posterior <- function(r, model, items) {
  weight <- stats::dnorm(irt_points)
  weight <- weight / sum(weight)
  chances <- irt_chances(r, model, irt_points)
  joint <- log(weight) + Reduce(`+`, lapply(seq_along(items), function(i) {
    log(chances[[i]])[, match(items[[i]], sort(unique(items[[i]]))), drop = FALSE]
  }))
  top <- apply(joint, 2, max)
  each <- colSums(exp(sweep(joint, 2, top)))
  list(loglik = sum(top + log(each)), at_point = rowSums(sweep(exp(sweep(joint, 2, top)), 2, each, "/")),
       chances = chances)
}

# Standard errors that come out when each person's place on the trait is treated
# as known. They are too small, because it is estimated too. TAM's own standard
# errors are of this kind.
errors_if_known <- function(r, model, items) {
  if (!model %in% c("Rasch", "2PL", "GPCM")) return(NULL)
  post <- irt_posterior(r, model, items)
  spread <- vapply(post$chances, function(p) {
    k <- seq_len(ncol(p)) - 1
    drop(p %*% k^2) - drop(p %*% k)^2
  }, numeric(length(irt_points)))
  name <- function(v) stats::setNames(v, names(r$slope))
  if (model == "Rasch") list(difficulty = name(1 / sqrt(colSums(post$at_point * spread))))
    else list(slope = name(1 / sqrt(colSums(post$at_point * irt_points^2 * spread))))
}
