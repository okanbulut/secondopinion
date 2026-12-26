# Fixed test data: 300 people, 6 items, one factor.
set.seed(2026)
f <- rnorm(300)
load <- c(.8, .8, .7, .6, .5, .4)
z <- sapply(load, function(l) l * f + sqrt(1 - l^2) * rnorm(300))
cut_at <- function(z, b) as.data.frame(apply(z, 2, function(v) as.integer(cut(v, c(-Inf, b, Inf)))))
d5 <- cut_at(z, c(-1.5, -.5, .5, 1.5))
d4 <- cut_at(z, c(-1, 0, 1))
# A few people answer at random extremes, so the robust default has something to do.
d5[1:12, ] <- matrix(sample(c(1L, 5L), 72, replace = TRUE), 12)
names(d5) <- names(d4) <- paste0("item", 1:6)
write.csv(d5, "app/d5.csv", row.names = FALSE)
write.csv(d4, "app/d4.csv", row.names = FALSE)
haven::write_sav(d5, "app/d5.sav")
