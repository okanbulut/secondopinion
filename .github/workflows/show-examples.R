# Prints real comparisons in the check log, so changes in wording are easy to see.
library(secondopinion)
d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
d4 <- as.data.frame(lapply(d, pmin, 4))
print(second_opinion(d, 1:6, "alpha", c("psych", "ltm", "coefficientalpha")))
print(second_opinion(d, 1:6, "omega"))
print(second_opinion(d, 1:6, "omega", c("semTools", "MBESS", "coefficientalpha"), tolerance = .001))
print(second_opinion(d, 1:6, "omega", c("psych", "coefficientalpha")))
print(second_opinion(d4, 1:6, "categorical_omega", c("semTools", "MBESS")))
yes <- list(ordered = "yes", one_thing = "yes", score = "total", reversed_ok = "yes")
print(second_opinion(d4[-(1:12), ], 1:6, "alpha", c("psych", "ltm"), answers = yes))
print(second_opinion(d[-(1:12), ], 1:6, "alpha", c("psych", "ltm"), answers = yes)$advice)

x <- second_opinion(d, 1:6, c("alpha", "omega"), c("psych", "MBESS", "coefficientalpha"))
print(x)
print(item_statistics(x))
print(second_opinion(d, 1:6, "alpha", c("MBESS", "ltm", "coefficientalpha"), tolerance = .001))

# Published examples, for docs/published-examples.md
shelf <- new.env()
data("example", package = "coefficientalpha", envir = shelf)
z <- as.data.frame(shelf$example)
cat("\nZhang and Yuan:", dim(z), "missing", sum(is.na(z)), "\n")
for (phi in c(0, .02, .1)) {
  invisible(capture.output(o <- coefficientalpha::omega(z, varphi = phi, se = FALSE)))
  cat("coefficientalpha omega, varphi", phi, ":", round(o$omega, 4), "\n")
}
relaxed <- c("at.ease", "calm", "confident", "content", "relaxed")
msq <- psychTools::msqR[psychTools::msqR$time == 1, ]
three <- c("psych", "semTools", "MBESS")
print(second_opinion(z, names(z), c("alpha", "omega"), c("semTools", "MBESS", "coefficientalpha"), tolerance = .001))
print(second_opinion(psych::bfi, paste0("O", 1:5), c("alpha", "omega"), three, reverse = c("O2", "O5"), range = c(1, 6)))
print(second_opinion(msq, c("anxious", "jittery", "nervous", "tense", "upset", relaxed), c("alpha", "omega"),
                     three, reverse = relaxed, range = c(0, 3)))

# A general factor with three subscales (Holzinger and Swineford, 1939)
hs <- lavaan::HolzingerSwineford1939
print(second_opinion(hs, paste0("x", 1:9), c("alpha", "omega_hierarchical"), c("psych", "semTools"),
                     subscales = list(visual = paste0("x", 1:3), textual = paste0("x", 4:6), speed = paste0("x", 7:9))))

# Confirmatory factor analysis
hs <- lavaan::HolzingerSwineford1939
three <- list(visual = paste0("x", 1:3), textual = paste0("x", 4:6), speed = paste0("x", 7:9))
print(second_opinion_cfa(hs, three, c("lavaan", "sem", "OpenMx"), tolerance = .001))
print(second_opinion_cfa(d4, list(first = 1:3, second = 4:6), c("lavaan", "OpenMx"), items_as = "ordered"))

# Exploratory factor analysis
print(second_opinion_efa(hs, paste0("x", 1:9), 3))
print(second_opinion_efa(hs, paste0("x", 1:9), 3, c("psych", "lavaan", "EFAtools"), rotation = "oblimin"))
print(second_opinion_efa(hs, paste0("x", 1:9), 3, c("psych", "EFAtools", "lavaan"))$explanations$sentence)
print(second_opinion_efa(d4, 1:6, 2, c("psych", "lavaan", "EFAtools"), items_as = "ordered"))
print(system.time(print(suggest_factors(hs, paste0("x", 1:9)))))
print(system.time(print(suggest_factors(d, 1:6))))

# Item response theory
shelf <- new.env()
data("Science", "SAT12", package = "mirt", envir = shelf)
print(second_opinion_irt(as.data.frame(psych::lsat6), 1:5, "Rasch", c("mirt", "ltm", "eRm")))
print(second_opinion_irt(as.data.frame(psych::lsat6), 1:5, "2PL"))
print(second_opinion_irt(as.data.frame(shelf$Science), 1:4, "GPCM"))
print(system.time(print(second_opinion_irt(as.data.frame(shelf$SAT12), 1:15, "3PL", c("mirt", "ltm"),
                                           key = c(1, 4, 5, 2, 3, 1, 2, 1, 3, 1, 2, 4, 2, 1, 5)))))
