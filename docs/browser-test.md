# Browser test results

Dec 26, 2026. Stage A of the [build plan](build-plan.md).

**All five packages work in the browser.** Every value matched ordinary R to at least 11 decimal places, far inside the pass mark of 1e-6. No package has to leave the website.

The test used one made-up dataset: 300 people and 6 items, 12 of the people answering at random extremes. It ran the same calls in ordinary R 4.6.2 and in Chrome with R 4.6.0. Categorical omega used a version of the items with 4 options, and the rest used 5.

| Package | Coefficient | Value | Browser matches |
|---|---|---|---|
| psych 2.6.9 | Alpha | .7004 | Yes |
| psych | Omega total, 3 group factors | .8141 | Yes |
| psych | Omega hierarchical | .5163 | Yes |
| ltm 1.2.0 | Alpha | .7004 | Yes |
| semTools 0.5.10 | Alpha | .7004 | Yes |
| semTools | Omega | .7010 | Yes |
| semTools | Categorical omega | .7766 | Yes |
| coefficientalpha 0.7.2 | Alpha, its default | .7434 | Yes |
| coefficientalpha | Alpha, all cases counted equally | .7004 | Yes |
| coefficientalpha | Omega, its default | .7565 | Yes |
| MBESS 5.0.1 | Alpha | .7004 | Yes |
| MBESS | Omega | .7106 | Yes |
| MBESS | Categorical omega | .7766 | Yes, after a fix |

SPSS files also open correctly in the browser.

## What we learned

- **The new sample page example is real.** psych and coefficientalpha differ by .043 here. Counting all cases equally in coefficientalpha closes the gap completely.
- **MBESS categorical omega fails unless lavaan is attached first.** This happens in ordinary R too, with the message `could not find function "lavaan"`. Our connector can attach lavaan and avoid it. It may be worth reporting to the MBESS authors.
- **psych's omega total stands out**, at .81 against .70 and .71. This fits the design's point that it is a different definition.
- **The browser copy of haven is older** (2.5.5, not 2.6.1) and needs the readr package. Other browser packages can also lag behind, so the website must show the versions it uses.

## Speed and size

| Measure | Result |
|---|---|
| Page appears | 9 to 12 seconds |
| All results shown | 21 to 24 seconds |
| R packages to download | at least 40 MB, all loaded at the start |
| Everything on the site | 108 MB, not all of it downloaded |
| Requests to other sites | None seen |

These times come from a test machine serving the site to itself, so they leave out download time. A real first visit will be slower. I did not measure the full download a visitor makes.

The plan asked whether MBESS could load only when chosen. I did not test that, because it no longer seems needed: MBESS is under 1 MB and works without the large OpenMx package.

## Changes to the plan

- The MBESS connector attaches lavaan before categorical omega and detaches it afterwards if it was not attached before.
- MBESS alpha differs from the others by about 1e-9, so the hand-worked alpha test in Task 3 uses 1e-6 instead of 1e-10. Each connector must still match a direct call to its own package within 1e-10.
- Task 10 adds a loading message and measures the first visit over a normal connection.

## Factor analysis packages

Dec 26, 2026. The same kind of test, with one made-up dataset of 400 people, 9 items and 3 related factors. It compared Chrome (R 4.6.0) with ordinary R 4.6.2.

| Package | Result | Browser | Ordinary R | Time to load in the browser |
|---|---|---|---|---|
| lavaan 0.7.3 | CFA chi-square | 27.802688 | 27.802688 | 0.3 s |
| sem 3.1.16 | CFA chi-square | 27.733181 | 27.733181 | 4.9 s |
| OpenMx | CFA chi-square | No browser version | 27.802688 | |
| psych 2.6.9 | EFA, largest loading | .762539 | .762541 | |
| stats | EFA, largest loading | .755603 | .755603 | |
| lavaan | EFA, largest loading | .748344 | .748344 | |
| EFAtools 1.1.0 | EFA, largest loading | .759716 | .759716 | 0.4 s |

- **sem and EFAtools can go on the website.** The gaps are far below the .01 used for agreement. The psych loading missed the pass mark of 1e-6 by a hair: its gap is 1.2e-6. That is what I would expect from a search that stops when it is close enough, but I did not test the reason.
- **OpenMx has no browser version** in the place the website gets its packages. It stays in the R package, and later in the Shiny app. The website compares CFA in lavaan and sem. sem can't treat items as ordered categories, so the website can't compare that yet.
- **lavaan was 0.7.3 in the browser and 0.7.4 in ordinary R.** The results match.
- **psych's parallel analysis fails in the browser** because it tries to start extra processes. The next step is to try it with one process. EFAtools' parallel analysis ran without an error, but the test did not record its answer.

## Item response theory packages

Dec 26, 2026. Made-up data with 600 people, 8 right or wrong items and 6 ordered items, in Chrome (R 4.6.0) and ordinary R 4.6.2.

- **TAM 4.3-25, ltm 1.2.0 and eRm 1.0-10 match ordinary R** to at least 7 decimal places in Rasch, 2PL, 3PL, GRM, PCM and GPCM runs, for the models each one has.
- **mirt did not start at first.** It loads SimDesign for one helper, and SimDesign needs qs2, which has no browser version in the library we use. `site/build.R` adds a small stand-in with that one name. We never call the function that uses it.
- **With the stand-in, mirt 1.46.1 in the browser gives the same numbers as mirt 1.49 in ordinary R**, to the three decimals the page shows, for a 2PL, a Rasch model and a GRM.
- **These comparisons took 3 to 9 seconds**, including the download of the packages on a fast connection. mirt, TAM and eRm are only downloaded when someone asks for them.
