# Second Opinion <img src="man/figures/logo.png" align="right" height="139" alt="Second Opinion logo">

Second Opinion runs one analysis through several R packages, compares the results and explains the differences. It covers reliability, factor analysis and item response theory.

There are three ways to use it:

- **[Fast version](https://okanbulut-secondopinion.share.connect.posit.cloud/)**: gives results in a few seconds. Your file is sent to a server.
- **[Private version](https://www.okanbulut.com/secondopinion/)**: runs in your browser, so your file stays on your device. It can take 30 to 40 seconds to load at first.
- **R package**: see below.

## Try it in R

```r
install.packages(c("remotes", "psych", "GPArotation", "semTools", "MBESS", "ltm", "coefficientalpha", "haven", "sem", "OpenMx", "EFAtools", "mirt", "TAM", "eRm"))
remotes::install_github("okanbulut/secondopinion")

library(secondopinion)
d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
second_opinion(d, items = 1:6, coefficient = "alpha",
               packages = c("psych", "ltm", "coefficientalpha"))
```

The example data are made up.

To use the app on your own computer, install shiny and run `secondopinion::run_app()`. Your data stay on your computer.

Give your `subscales` to compare each one and to get omega hierarchical from two packages. `item_statistics()` shows what each item adds.

For an exploratory factor analysis, choose the number of factors. `suggest_factors()` asks psych and EFAtools for a number first:

```r
suggest_factors(d, items = 1:6)
second_opinion_efa(d, items = 1:6, factors = 2, packages = c("psych", "factanal", "lavaan"))
```

For a confirmatory factor analysis, say which items belong to each factor:

```r
second_opinion_cfa(d, factors = list(first = 1:3, second = 4:6), packages = c("lavaan", "sem", "OpenMx"))
```

The private version compares lavaan and sem, because OpenMx has no browser version.

For item response theory, choose a model, or leave it out to get a first guess from the data:

```r
test <- read_data(system.file("extdata", "example-test.csv", package = "secondopinion"))
second_opinion_irt(test, items = 1:8, model = "2PL", packages = c("mirt", "TAM", "ltm"))
```

The models are Rasch, 2PL and 3PL for right or wrong items, and GRM, PCM and GPCM for ordered answers. For a multiple choice test that isn't scored yet, give the `key`.

`report_html()` saves a report, `report_sentence()` writes a sentence for your paper and `report_code()` gives the R code. The help page `?debated_points` lists the choices that experts disagree on.

## Documents

- [Design](docs/design.md): the version 1 design. It is the source of truth.
- [Design review](docs/design-review.md): what the open checks found, and the changes that followed.
- [Factor analysis design](docs/design-factor-analysis.md): version 2, approved. Built.
- [Item response theory design](docs/design-irt.md): version 3, approved. Built.
- [Build plan](docs/build-plan.md): the order of work.
- [Published examples](docs/published-examples.md): how our numbers compare with three papers.
- [Browser test](docs/browser-test.md): results of Stage A.
