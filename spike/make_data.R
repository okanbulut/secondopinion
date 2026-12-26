# Fixed test data: 400 people, 9 items, three related factors.
set.seed(2026)
r <- matrix(.3, 3, 3); diag(r) <- 1
f <- matrix(rnorm(1200), 400) %*% chol(r)
load <- c(.8, .7, .6, .75, .7, .65, .8, .6, .5)
z <- sapply(1:9, function(i) load[i] * f[, (i - 1) %/% 3 + 1] + sqrt(1 - load[i]^2) * rnorm(400))
z <- apply(z, 2, function(v) as.integer(cut(v, c(-Inf, -1.5, -.5, .5, 1.5, Inf))))
colnames(z) <- paste0("x", 1:9)
write.csv(z, "app/d.csv", row.names = FALSE)
