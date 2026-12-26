# Second Opinion version 2 design: factor analysis

Dec 26, 2026. Status: **approved by Okan on Dec 26, 2026.**

Version 2 does for factor analysis what version 1 does for reliability: run one analysis through several packages, compare the results and explain differences with tested reruns. It keeps the decisions already made: agreement within .01 by default, users can only make it stricter, a first guess from the data followed by a checklist, no AI, and the same complete rows for every package.

## What it covers

| Part | Question it answers | Packages |
|---|---|---|
| Number of factors | How many factors do the packages suggest? | psych, EFAtools |
| Exploratory factor analysis (EFA) | Which items go together? | psych, stats (`factanal`, part of R), lavaan (`efa`), EFAtools |
| Confirmatory factor analysis (CFA) | Does the structure I expect fit the data? | lavaan, sem, OpenMx |

Left out of version 2: comparing groups (measurement invariance), multilevel models, structural paths between factors, and missing data methods beyond complete rows.

## Why this is worth comparing

These packages start from different defaults. Their documentation says:

| Setting | psych | factanal | lavaan `efa` | EFAtools |
|---|---|---|---|---|
| Estimation | minimum residuals | maximum likelihood | maximum likelihood | principal axis |
| Rotation | oblimin | varimax | geomin | none |

I tried nine ability items from Holzinger and Swineford (1939, 301 people) to see whether the idea works.

**EFA.** With maximum likelihood in all three, the unrotated solutions from psych, factanal and lavaan leave the same unexplained variance in each item, to within .00001. With their own rotations, the smaller of the two main loadings of item x9 is .38 in psych, .31 in lavaan and .37 in factanal with promax. So rotation is a cause we can name and test.

**CFA.** The same three-factor model:

| Package | Chi-square (24 df) | CFI | RMSEA |
|---|---|---|---|
| lavaan | 85.306 | .9306 | .0921 |
| OpenMx | 85.306 | .9306 | .0921 |
| sem | 85.022 | .9306 | .0921 |

The gap in chi-square closes completely when lavaan is told to use n - 1 as sem does (`likelihood = "wishart"`): it then gives 85.022. That is the kind of explanation version 1 gives.

These runs used the versions on my test machine, not the newest ones. EFAtools was not part of them.

There is published support too. [Grieder and Steiner (2022)](https://pmc.ncbi.nlm.nih.gov/articles/PMC8863761) found that principal axis factoring with promax differs between psych and SPSS, and traced this to a few choices in the calculation. EFAtools can imitate psych or SPSS, which lets us test some causes directly.

## What the user sees

The website keeps its six steps. Step 3 asks what to run first: reliability, exploratory or confirmatory factor analysis.

1. Choose the data.
2. Pick the items, and mark reversed ones.
3. Choose the analysis. For EFA, choose the number of factors or ask for a suggestion. For CFA, put each item in a factor. This is the same menu as the new subscales, so subscales carry over.
4. Pick two or three packages.
5. Read the results side by side.
6. Answer a short checklist and get the best option.

In R:

```r
second_opinion_efa(mydata, items = 1:12, factors = 3, packages = c("psych", "factanal", "lavaan"))
second_opinion_cfa(mydata, factors = list(verbal = 1:4, speed = 5:8), packages = c("lavaan", "sem"))
```

## How results are compared

**Lining up factors.** Packages may put the same factors in a different order or with opposite signs. Before comparing, factors are matched by Tucker's congruence coefficient, and signs are flipped to agree. If the best match for any factor is below .85, the page says the packages found different factors and doesn't compare loadings one by one. The value .85 is where [Lorenzo-Seva and ten Berge (2006)](https://econtent.hogrefe.com/doi/10.1027/1614-2241.2.2.57) start calling factors fairly similar.

**What counts as agreement.**

| Result | Agree when |
|---|---|
| Standardized loadings, correlations between factors, CFI, RMSEA, SRMR | The largest gap is within .01 |
| Chi-square | The gap is within 1% of the larger value, because it has no fixed scale |
| Degrees of freedom, number of factors | They are the same |

**What the page shows.** One line for each result, with the largest gap. The full loading tables sit below, with cells that differ marked. If a gap would change which factor an item belongs to, that comes first.

## Causes we would test

| Cause | Example |
|---|---|
| Estimation method | psych uses minimum residuals, factanal uses maximum likelihood |
| Rotation | psych uses oblimin, lavaan uses geomin |
| Scaling before rotation | Some rotations first give every item the same weight |
| Several solutions | Rotation can stop at different answers. More random starts test this |
| n or n - 1 | sem and lavaan differ in chi-square |
| CFI above 1 | OpenMx reports a CFI above 1 when a model fits very well, and lavaan and sem stop at 1 (found while building) |
| Baseline model | CFI depends on the model it is compared with |
| Items as numbers or ordered categories | Polychoric against ordinary correlations |

Each one is a rerun with one setting matched. If no rerun closes the gap, it stays "Unexplained".

### What building it showed

- **Every EFA gap we met closes.** On the nine Holzinger and Swineford items, rotation, estimation and row scaling explain every difference between psych, factanal, lavaan and EFAtools. With those matched, loadings differ by .005 at most.
- **Fit measures are not compared for EFA.** I expected the packages to define them differently, but I did not test it.
- **Promax is left out for now.** The packages carry it out in different ways, and I could not match them all with one setting. None of them uses it by default.
- **Geomin is only available as lavaan's own default.** Other packages use another small constant inside it, which changes the loadings.
- **Number of factors.** By default EFAtools keeps a factor that beats the average of random data. psych asks it to beat 95% of random data. EFAtools also uses 1000 random datasets, and psych uses 20.

## Suggestions

| The data and answers | Suggestion |
|---|---|
| The user knows which items should go together | CFA |
| The user doesn't know | EFA |
| 4 or fewer response options, or very lopsided answers | Treat items as ordered categories |
| Several factors | A rotation that lets factors correlate |
| Fit is poor in CFA | Say so, and point to EFA. Never suggest changes to the model |

The checklist asks: Are the items ordered categories? Do you know which items should go together? Could the factors be related? Is this the same sample you used to build the scale? If the last answer is yes, the page warns that a CFA on the same people isn't an independent test.

The fit cutoffs stay as in version 1 (CFI at least .95, RMSEA at most .06, SRMR at most .08). They are debated, and the page says so. 

### What the literature says

Checked on Dec 26, 2026. I read the abstracts of these papers, not the full papers, so the rules are worth your own check.

| Rule | Support | Against, or limits |
|---|---|---|
| 4 or fewer options: treat items as ordered | [Rhemtulla et al. (2012)](https://doi.org/10.1037/a0029315): categorical methods for fewer than 5 categories, ordinary ones for 5 or more when the sample is small and answers are roughly symmetric | [Robitzsch (2020)](https://doi.org/10.3389/feduc.2020.589965) argues that ordered items can almost always be treated as numbers |
| Small samples need care with ordered items | Rhemtulla et al.: categorical methods are more sensitive to sample size | The limit of 200 people used for the note is my choice, not a published rule |
| Cutoffs .95, .06 and .08 are a guide | Hu and Bentler (1999) proposed them. [Marsh et al. (2004)](https://doi.org/10.1207/s15328007sem1103_2) and McNeish and Wolf (2023) warn against using them as fixed rules | They are still the most common choice |
| Leave out RMSEA with few degrees of freedom | [Kenny et al. (2015)](https://doi.org/10.1177/0049124114543236): RMSEA too often calls a correct model poor. Shi et al. (2021): rely more on SRMR and CFI | "Few" has no agreed limit. We use 5 or fewer, the same as version 1 |
| Cutoffs are weaker for ordered items | [Xia and Yang (2019)](https://doi.org/10.3758/s13428-018-1055-2): CFI and RMSEA look better with categorical methods than with maximum likelihood | |
| Warn when the same people were used to build the scale | Fokkema and Greiff (2017), an editorial | I saw only the summary page |
| Let factors correlate in EFA | Costello and Osborne (2005) | |

I did not find a paper to cite for "never suggest changes to the model" in this search. That rule comes from the approved design.

## Order of work

1. **Browser test.** Check that EFAtools, sem and OpenMx give the right numbers in a browser, and how much they add to the download. Browser builds of [EFAtools](https://cran.r-universe.dev/EFAtools) and [OpenMx](https://cran.r-universe.dev/OpenMx) are listed. I could not confirm sem. A package that fails, or is too slow, stays in the R package and later in the Shiny app.
2. **CFA.** It is simpler, because the user names the factors and nothing is rotated.
3. **EFA**, with factor matching and rotation causes.
4. **Number of factors.**
5. **Suggestions, report and website.**

Each step ends with something to try. Tests use data with known loadings, and published examples.

## Risks

- **OpenMx has no browser version**, as the [browser test](browser-test.md) found. sem and lavaan still give a CFA comparison on the website. OpenMx stays in the R package, and later in the Shiny app.
- **Two packages can share code.** psych and lavaan both offer rotations based on the GPArotation methods, so agreement on a rotation is weaker evidence. The page will say so.
- **Long tables.** Twelve items and three factors in three packages is 108 loadings. The page leads with the gaps, not the tables.

## Please confirm

- The packages in the first table.
- The rules for what counts as agreement, above all the 1% for chi-square and .85 for matching factors.
- CFA before EFA.
