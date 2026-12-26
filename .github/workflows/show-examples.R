# Prints real comparisons in the check log, so changes in wording are easy to see.
library(secondopinion)
d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
d4 <- as.data.frame(lapply(d, pmin, 4))
print(second_opinion(d, 1:6, "alpha", c("psych", "ltm", "coefficientalpha")))
print(second_opinion(d, 1:6, "omega"))
print(second_opinion(d, 1:6, "omega", c("semTools", "MBESS", "coefficientalpha"), tolerance = .001))
print(second_opinion(d, 1:6, "omega", c("psych", "coefficientalpha")))
print(second_opinion(d4, 1:6, "categorical_omega", c("semTools", "MBESS")))
