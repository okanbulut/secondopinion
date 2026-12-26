# Second Opinion <img src="man/figures/logo.png" align="right" height="139" alt="Second Opinion logo">

Second Opinion runs one analysis through several R packages, compares the results and explains the differences. It is being built as an R package (`secondopinion`) and a website that runs in the visitor's browser.

The design and build plan were approved on Dec 26, 2026. Stages A (browser test), B (comparing packages), C (explaining differences) and D (suggesting a coefficient) are done. Stage E (the report and the website) is done too.

## Try it

```r
install.packages(c("remotes", "psych", "GPArotation", "semTools", "MBESS", "ltm", "coefficientalpha", "haven", "sem", "OpenMx", "EFAtools", "mirt", "TAM", "eRm"))
remotes::install_github("okanbulut/secondopinion")

library(secondopinion)
d <- read_data(system.file("extdata", "example.csv", package = "secondopinion"))
second_opinion(d, items = 1:6, coefficient = "alpha",
               packages = c("psych", "ltm", "coefficientalpha"))
```

The example data are made up.

To use the website version on your own computer, install shiny and run `secondopinion::run_app()`. Your data stay on your computer. The public website is at [www.okanbulut.com/secondopinion](https://www.okanbulut.com/secondopinion/).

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

The website compares lavaan and sem, because OpenMx has no browser version.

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
