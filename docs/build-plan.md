# Second Opinion version 1 build plan

Dec 26, 2026. Status: **approved by Okan on Dec 26, 2026.**

**Goal:** an R package and a browser website that run one reliability analysis through several R packages, compare the results and explain differences.

**Based on:** [the design](design.md), which now includes the changes from [the design review](design-review.md).

## The plan in brief

| Stage | Tasks | What you can check at the end |
|---|---|---|
| A. Prove it works in a browser | 1 | A table: each package, right or wrong in the browser, and load time |
| B. Compare | 2 to 5 | `second_opinion()` runs in R and shows results side by side |
| C. Explain | 6 | Every difference has a tested cause or says "unexplained" |
| D. Advise | 7 to 8 | The checklist leads to a best option |
| E. Share | 9 to 11 | Report, website and scheduled checks |

Each stage ends with something you can try, and I stop there for your review. Stage A comes first because its result could change which packages the website offers.

## How it is built

Second Opinion is an R package. The website is a Shiny app inside it, turned into a browser-only site with shinylive and hosted on GitHub Pages.

| Way to build the website | Gains | Costs |
|---|---|---|
| Shiny with shinylive (recommended) | One app for the website and for R users, all in R | Slower first load |
| Hand-written page with webR | Faster first load, full control of the look | A second app in JavaScript, and R users don't get it |

If Task 1 shows that shinylive is too slow or can't load the packages, I will come back to you before switching.

## Rules for every task

- Default tolerance is .01. Results agree when the largest gap is no more than the tolerance. Compare unrounded numbers, allowing 1e-8 for computer rounding.
- Every package gets the same complete rows, and the output says how many rows were dropped.
- No data leaves the browser. The site has no analytics and makes no requests except to load itself and its packages.
- No AI produces results or explanations.
- No package is ever called the best. Only a coefficient is.
- Text shown to users is plain and has no em dashes.
- The five compared packages go in `Suggests`. If one is missing, its choice is greyed out.
- Random steps use a fixed seed (default 2026), and the user's own random state is restored afterwards.
- License: GPL version 3 or later, which fits the licenses of the compared packages. This is my choice, so tell me if you want another.
- Each task starts with a failing test, then the code, then a commit. Tests run with `Rscript -e 'devtools::test(filter = "<name>")'`. A full `R CMD check` with no errors or warnings ends each stage.

## Files

| File | Job |
|---|---|
| `R/data.R` | Read and prepare the data |
| `R/engines.R`, `R/engine-<package>.R` | Shared connector format, then one connector per package |
| `inst/settings/settings.csv` | Defaults, definitions and tested versions |
| `R/compare.R` | Find differences |
| `R/explain.R` | Search for causes |
| `R/checks.R` | One-factor and similar-loadings checks |
| `R/advise.R` | Checklist and suggestions |
| `R/second_opinion.R` | The main function and how it prints |
| `R/report.R` | Summary, sentence for a paper, R code |
| `inst/app/app.R`, `R/run_app.R` | The website |
| `.github/workflows/` | Checks, website publishing, scheduled update test |

## Shared settings

These names mean the same thing for every package. The defaults come from the packages' documentation, and Task 3 confirms each one by running it.

| Setting | Values | Known defaults that differ |
|---|---|---|
| `items_as` | numbers, ordered | All start as numbers |
| `outliers` | keep, downweight | coefficientalpha downweights (`varphi = 0.1`); the others keep |
| `scores` | raw, standardized | psych omega uses standardized items; the others use raw |
| `variance` | observed, model, leftover | semTools uses observed; MBESS type "omega" and coefficientalpha use model; psych uses leftover |
| `group_factors` | 1, 3 | psych omega uses 3; the others use 1 |
| `auto_reverse` | yes, no | psych omega reverses items by itself (`flip = TRUE`); the others don't |
| `estimator` | minres, likelihood | psych omega uses minimum residuals; the others use maximum likelihood |

Definitions: `alpha`, `alpha_ordinal`, `omega_one_factor`, `omega_categorical`, `omega_total_group_factors`, `omega_hierarchical`.

---

## Stage A

### Task 1: Browser test

This is a throwaway test, kept outside the package in `spike/`.

**Done Dec 26, 2026.** All five packages passed. See [the results](browser-test.md).

- [x] Write `spike/reference.R`. It makes one fixed dataset (300 people, 6 items, 5 options, seed 2026) and saves alpha and omega from each package in ordinary R.
- [x] Write a small shinylive app that loads each package, runs the same calls and shows value, load time and download size.
- [x] Run both in GitHub Actions and open the app in headless Chrome.
- [x] Write `docs/browser-test.md` with one row per package and coefficient.

**A package passes** if its value matches ordinary R within 1e-6. Under the design, a package that fails stays in the R package and leaves the website.

**Also record:** total first-load time, whether MBESS can load only when chosen, and whether `haven` can read an SPSS file in the browser.

**Stop for review.**

## Stage B

**Done Dec 26, 2026.** All 201 test checks passed with the current version of each package, and the full package check had no errors or warnings.

Three small differences from the plan:

- `coefficient` also takes `"ordinal_alpha"` and `"categorical_omega"`, so users can ask for them by name.
- `second_opinion()` also takes `range`, the lowest and highest possible answers, for reversing items.
- `answers` and `seed` are added in Stage D, where they are first used.

The warning about too few people appears below 50. That is a starting value.

### Task 2: Package setup and data

**Makes:**
- `read_data(path) -> data.frame`, for `.csv` and `.sav`
- `prepare_data(data, items, reverse = NULL, range = NULL) -> so_data`, a list with `items` (numeric data frame), `n_total`, `n_used`, `n_options`, `skew`, `negative_items`

**Tests:**
- 10 rows with 2 incomplete gives `n_total` 10 and `n_used` 8
- Reversing an item scored 1 to 5 turns 1, 2, 5 into 5, 4, 1
- Reversing uses `range` when given. Without it, it uses the lowest and highest values across all chosen items, and says so
- A reversed item left unmarked appears in `negative_items`
- An item with text, an item where everyone gave the same answer, and fewer than 3 items each stop with a clear message naming the item

### Task 3: Connectors

**Makes:**
- `run_engine(engine, coefficient, data, settings = list()) -> so_result`, a list with `engine`, `coefficient`, `definition`, `estimate`, `settings`, `version`, `n`, `status` ("ok" or "no_result"), `message`, `call` (R code as text)
- `engine_info() -> data.frame` with `engine`, `coefficient`, `installed`, `version`, `tested_version`
- `settings.csv` with columns `engine`, `coefficient`, `setting`, `default`, `allowed`, `argument`, `tested_version`, `source`

**Calls:**

| Package | Alpha | Omega |
|---|---|---|
| psych | `alpha()`, `raw_alpha` | `omega()`, `omega.tot` |
| semTools | one-factor `lavaan::cfa()`, then `compRelSEM(tau.eq = TRUE)` | the same model, `compRelSEM()` |
| MBESS | `ci.reliability(type = "alpha", interval.type = "none")` | the same with `type = "omega"`, or `"categorical"` for ordered items |
| ltm | `cronbach.alpha()` | none |
| coefficientalpha | `alpha()` | `omega()` |

**Tests:**
- Each connector matches a direct call to its package within 1e-10
- Alpha for a 3-item dataset worked out by hand matches in all five packages within 1e-6, with outliers kept
- MBESS categorical omega works when lavaan is not attached, and leaves the user's attached packages as they were
- A model that does not converge gives `status = "no_result"` and a message, not an error
- Every default in `settings.csv` matches what the installed package does
- Ordinal alpha is never returned unless asked for

### Task 4: Comparer

**Makes:** `compare_results(results, tolerance = 0.01) -> so_comparison`, with `agree`, `largest_gap` and a table of `pairs`. Alpha is compared only with alpha, and omega only with omega.

**Tests:**
- .780 and .790 agree at .01; .780 and .791 do not
- .780, .786 and .792 do not agree, because the largest gap is .012
- At a tolerance of .001, .780 and .786 do not agree
- One "no result" is left out and reported. If fewer than two results remain, `agree` is `NA`
- A tolerance above .01, zero or negative stops with a message, since users can only make it stricter

### Task 5: Main function

**Makes:** `second_opinion(data, items, coefficient = c("alpha", "omega"), packages, reverse = NULL, tolerance = 0.01, answers = NULL, seed = 2026) -> second_opinion`, with a `print()` method.

**Tests:**
- The example call in the design runs
- One package, or more than three, stops with a message
- ltm with omega stops and says ltm has no omega
- Printed output shows packages, values, rows dropped, versions, untested versions and which packages share code

**Stop for review.**

## Stage C

**Done Dec 26, 2026.** All 247 test checks passed with the current version of each package, and the full package check had no errors or warnings.

Three things were added while building:

- psych works out omega total with a different formula. It takes each item's unique part away from the total, while the others start from the loadings. This is now a value of the `variance` setting, called `leftover`.
- psych also uses minimum residuals where the others use maximum likelihood. This is the first known "Different calculation".
- When definitions differ and matching them leaves a gap, the search goes on and names what explains the rest.

### Task 6: Cause search

**Makes:** `explain_differences(comparison, data) -> data.frame` with `engine_a`, `engine_b`, `label`, `cause`, `matched_a`, `matched_b`, `sentence`.

For each pair that differs, in this order:

1. If the definitions differ, label it "Different definition".
2. Change one setting at a time in either package to match the other. If the gap is then within the tolerance, label it "Different setting".
3. Try pairs of settings listed in `inst/settings/known_pairs.csv`.
4. If `inst/settings/known_calculations.csv` lists a reason, and rerunning with it closes the gap, label it "Different calculation".
5. Otherwise label it "Unexplained".

If several single settings close the gap, name all of them. Do not pick one.

**Tests, each with a planted cause:**
- Outliers added, psych against coefficientalpha: "Different setting", `outliers`
- One dataset where items have very different spreads, raw against standardized alpha: "Different setting", `scores`
- psych omega with three group factors against MBESS omega: "Different definition"
- Two settings changed at once: found as a pair
- A made-up connector that adds .05: "Unexplained"
- Ordinal alpha against ordinary alpha on 4-option items: "Different definition"

**Stop for review.** You see real explained differences here, including the new example for the sample page.

## Stage D

**Done Dec 26, 2026.** All 332 test checks passed with the current version of each package, and the full package check had no errors or warnings.

Three things were settled while building:

- When the user's answers conflict with the data, the tool names no suggestion. It shows what would follow if the user is right and if the data are right.
- `answer_checklist()` updates the advice without running the comparison again. The website will use it too.
- Parallel analysis for ordered items uses a fast correction for the shuffled data. For 20 items it took 2 seconds instead of 20, with nearly the same cutoffs.

### Task 7: The two checks

**Makes:**
- `answers` and `seed` arguments for `second_opinion()`
- `check_one_factor(data, ordered, cutoffs = list(cfi = .95, rmsea = .06, srmr = .08), seed = 2026) -> list` with `parallel`, `fit`, `result` ("yes", "no", "unclear") and `reasons`
- `check_similar_loadings(data, cutoff = .01) -> list` with `alpha`, `omega`, `gap`, `similar`. Both values come from semTools

**Tests:**
- Simulated one-factor data (500 people, 8 items) gives "yes"; two unrelated factors gives "no"
- Three items gives "unclear", with the reason that fit can't be tested
- Five items uses CFI and SRMR, not RMSEA
- Ordered items where robust fit can't be computed gives "unclear"
- The four loading sets in the design give gaps of .000, .001, .009 and .031, and only the last is not similar
- Changing the user's tolerance does not change `similar`
- The same data gives the same answer twice, and the user's random state is unchanged

### Task 8: Checklist and suggestions

**Makes:** `advise(data, checks, answers) -> so_advice` with `suggestion`, `final` (yes or no), `packages`, `also_accepted`, `ruled_out`, `conflicts`, `notes`. Answers are `ordered` (yes, no), `one_thing` (yes, no, not_sure), `score` (total, subscales), `reversed_ok` (yes, no).

The rules live in `inst/settings/advice_rules.csv`, one row per rule with its source, so you can read and correct them without reading code.

**Tests:**
- One test for each row of the design's suggestion table
- 4 options and one factor: categorical omega, with ordinary alpha in `also_accepted`
- 5 options and an item with skewness beyond 2: both omega and categorical omega
- "Not sure" about one thing: a suggestion with `final` set to no
- The user says one factor and the data say two: a conflict is shown and `final` is no
- More than one factor, total score: omega hierarchical from psych, labelled as one package only
- More than 5% of rows dropped: a note with a separate coefficientalpha result
- `reversed_ok` is no: no suggestion until the items are fixed

**Stop for review.**

## Stage E

**Done Dec 26, 2026.** The website is at [www.okanbulut.com/secondopinion](https://www.okanbulut.com/secondopinion/). All 387 test checks passed with the current version of each package.

What the website test found in Chrome, over a connection held to 25 megabits per second:

- Every number matched ordinary R to three decimals, with all five packages and with both CSV and SPSS files.
- The first visit was ready after 23 seconds and downloaded 44 MB. A second visit took 9 seconds. The statistics packages, 50 MB more, download while the visitor picks a file. The first version took 44 to 51 seconds, because it loaded everything before opening.
- A 5.3 MB file with 44,000 rows took 72 to 104 seconds.
- No request carried data, and no other website was contacted.
- The keyboard alone was enough, and nothing scrolled sideways at phone width.

With 5,000 made-up people and a known reliability, every package came within .015 of the true value.

### Task 9: Report

**Makes:** `report_sentence(x) -> character`, `report_code(x) -> character`, `report_html(x, path) -> path`.

**Tests:**
- The R code, run in a fresh session, gives the same numbers
- The sentence names the coefficient, value, packages, versions and number of people
- The report opens without an internet connection
- Item names with HTML in them are shown as plain text

### Task 10: Website

The app follows the design's six steps and uses only the package's own functions. `run_app()` starts it from R. A GitHub Actions workflow publishes it to GitHub Pages.

**Tests:**
- A browser test uploads a CSV, goes through all six steps and gets the same numbers as `second_opinion()`
- Packages that can't compute the chosen coefficient are greyed out
- During that test, the browser sends no request containing data
- Every step works by keyboard and at phone width
- A loading message shows until the app is ready, and the first visit is timed over a normal connection
- The page shows the package versions it uses
- A 5 MB file, an empty file and a file with a wrong extension each give a clear message or a result

### Task 11: Checks and release

- [x] Compare results with [published examples](published-examples.md).
- [x] Simulate data with known reliability and confirm the results come close.
- [x] Add a weekly workflow that tests the newest package versions and opens a GitHub issue if anything changes.
- [x] Write the help pages, including the debated points: the five-option cutoff, the fit cutoffs and ordinal alpha.

**Not now:** CRAN. Okan decided on Dec 26, 2026 to keep the package on GitHub until it is fully checked. When the time comes, check the name again. Okan submits it.

The package lists Okan's GitHub no-reply address as the contact. CRAN will need a working email address.

**Final review.**

## Stage F: the rest of reliability

Added on Dec 26, 2026. Okan asked to include every comparison before the hosted Shiny app is published.

- [x] 95% confidence intervals for alpha and omega, with a reason when they differ.
- [x] Item statistics: item-rest correlations, and each result without each item.
- [x] Subscales, each with its own comparison, suggestion and sentence.
- [x] Omega hierarchical from psych and semTools, using the subscales.

## Stage G: factor analysis

Okan approved [the design](design-factor-analysis.md) on Dec 26, 2026.

- [x] Browser test of EFAtools, sem and OpenMx.
- [x] Confirmatory factor analysis in lavaan, sem and OpenMx, in R. lavaan and sem on the website.
- [x] Exploratory factor analysis in psych, factanal, lavaan and EFAtools.
- [x] The number of factors in psych and EFAtools.

## Stage H: item response theory

Okan approved [the design](design-irt.md) on Dec 26, 2026.

- [x] Browser test of mirt, TAM, ltm and eRm.
- [x] Rasch, 2PL and 3PL for right or wrong items, with an answer key.
- [x] GRM, PCM and GPCM for ordered answers.
- [x] Standard errors, scores and item curves.
- [x] Suggestions, the report and the website.

## Stage I: the hosted Shiny app

- [x] The same app on a server, with every analysis and OpenMx.
- [x] A link to the private version, with a note about its loading time.
- [x] Publish it from Okan's Posit Connect Cloud account: https://okanbulut-secondopinion.share.connect.posit.cloud/

## Most likely to trip up a real user

| Situation | What should happen | Tested in |
|---|---|---|
| SPSS missing codes such as 99 | Codes marked as missing in the file are treated as missing. An unmarked value far from the rest brings a warning | Task 2 |
| An ID column picked by mistake | A warning that the column has a different value in nearly every row | Task 2 |
| Items with different numbers of options | Use the smallest number of options for the suggestion, and say so | Task 8 |
| An ordered item with an option almost nobody chose | "No result" with a plain reason, not a crash | Task 3 |
| Very few people, such as 30 | Results are shown with a warning that they are unstable | Task 5 |

Each of these gets a test in the task named.
