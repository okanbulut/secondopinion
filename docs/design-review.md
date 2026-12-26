# Design review

Dec 26, 2026. Status: **approved by Okan on Dec 26, 2026.** These changes are now in [the design](design.md).

The design holds up and can be built. Three things need to change first: the sample result with .89 from semTools no longer matches how semTools works, two suggestion rules say more than their sources do, and the two proposed rules need small fixes to be reliable.

## The two open rules

### One factor: agree, with four changes

Keep the three signs (parallel analysis, model fit, the user's answer). Change how they are applied.

| Situation | Proposed change | Why |
|---|---|---|
| Three items | Say "can't be checked from the data" and rely on the user's answer | A one-factor model with three items always fits perfectly, so passing means nothing |
| Four or five items | Use CFI of .95 or higher and SRMR of .08 or lower, not RMSEA | RMSEA [often rejects correct models](https://consensus.app/papers/details/w:0572f7e1-3276-4959-b2be-6480ab6378c8/) when a model is this small. [Shi and others](https://consensus.app/papers/details/w:cd1d8daf-cd64-4cd6-8d65-5f2e6ffd312e/) advise relying more on SRMR and CFI |
| Items treated as ordered categories | Use lavaan's robust CFI and RMSEA. If they can't be computed, say the fit is unclear | The usual cutoffs [miss poor fit](https://consensus.app/papers/details/w:19fc5a2a-b12d-4cb0-88da-5de3f48d047c/) with the standard method for ordered items |
| User answers "Not sure" | Show the suggestion as "if the scale measures one thing", and do not call it final | The design lists this answer but does not say what happens |

Parallel analysis uses random data, so the tool will fix the random seed. The same file then always gives the same answer. For items with four or fewer options it will use polychoric correlations, which [Garrido and others](https://consensus.app/papers/details/w:c3efc68f-6f7e-49db-b55e-5c07e073cb7f/) recommend, and fall back to ordinary correlations if those fail. Studies disagree on this point, so the help page should say so.

The SRMR cutoff of .08 is a common convention. Like the other cutoffs, users can change it.

### Similar loadings: agree, with one change

Keep the idea: loadings count as similar when alpha and omega are close. I recalculated the four rows in the design's table and all are correct.

**Change:** give this rule its own cutoff of .01 instead of linking it to the user's tolerance.

The tolerance answers "do the packages agree?" This rule answers "do unequal loadings matter?" Linking them causes trouble at strict settings, because chance alone moves alpha and omega apart. I simulated six items with exactly equal loadings of .70, 500 times per sample size:

| People | Pass at .01 | Pass at .001 |
|---|---|---|
| 100 | 99.8% | 25% |
| 300 | 100% | 86% |
| 1,000 | 100% | 100% |

With 100 people, a user who set the tolerance to .001 would wrongly be told that the loadings differ three times out of four.

Two details to add:

- Alpha and omega for this check must come from the same package and the same rows. Otherwise a package difference could look like unequal loadings.
- The help page should say that longer scales pass more easily. The design's last example (.90 to .20) has a gap of .031 with 6 items, but .011 with 18 items of the same mix. That is right for this purpose, but it means "the difference doesn't matter here", not "the loadings are equal".

## Suggestion rules against the papers

| Rule in the design | Finding | Proposed change |
|---|---|---|
| Similar loadings: alpha or omega | Supported. [Doval and others (2023)](https://www.psicothema.com/pdf/4785.pdf) find alpha works well in most cases and would report both to be cautious | None |
| Unequal loadings: omega | Supported by Doval and others and by [Flora (2020)](https://journals.sagepub.com/doi/full/10.1177/2515245920951747) | None |
| Five or more options count as numbers | Supported only when answers are not heavily lopsided. [Rhemtulla and others (2012)](https://psychmodels.ucdavis.edu/sites/g/files/dgvnsk12156/files/inline-files/rhemtullabrosseauliardsavalei_pm.pdf) and Doval and others both add this condition | If any item has skewness beyond 2 in either direction, suggest categorical omega next to omega and say why. The value 2 is my starting point, not from these papers |
| Four or fewer options: categorical omega | Supported by Flora | Keep it as the suggestion |
| Four or fewer options: ordinary alpha is "ruled out" on the sample page | **Not supported.** Doval and others, whom the design cites for the cutoff, accept either ordinary alpha or categorical omega here | Show ordinary alpha as "also accepted by some experts", not as ruled out |
| More than one factor: omega hierarchical | Supported by Flora, when a general factor runs through all items | See "Omega hierarchical" below |
| Missing answers or outliers: coefficientalpha | Supported by [its authors](https://pmc.ncbi.nlm.nih.gov/articles/PMC5965561). They give no advice for items with few options | See "Missing answers" below |
| Standing note on ordinal alpha | [Chalmers (2018)](https://pmc.ncbi.nlm.nih.gov/articles/PMC6293415) does argue against routine use. [Zumbo and Kroc (2019)](https://pmc.ncbi.nlm.nih.gov/articles/PMC6777067) published a reply defending it | Cite both papers in the note |

## Problems found in the design

### 1. The .78 against .89 example is out of date

The .889 in the forum post came from an older semTools function, `reliability()`. That function is [now deprecated](https://www.rdocumentation.org/packages/semTools/versions/0.5-9/topics/semTools-deprecated). Its replacement, `compRelSEM()`, [does not give that number by default](https://www.rdocumentation.org/packages/semTools/versions/0.5-9/topics/compRelSEM). A user now has to ask for ordinal alpha.

**Proposed change:** the first run treats items as numbers in every package. Ordinal alpha appears only when the user asks for it, always with its note. The sample page needs a new example. A real one is coefficientalpha, which by default gives less weight to unusual cases, so it can differ from psych. Switching that off should close the gap. The build will confirm this with real numbers.

### 2. "Omega" and "hierarchical" mean different things in these packages

- psych's omega total uses three group factors by default. The other packages use one factor.
- MBESS has a type called "hierarchical", but it is a one-factor omega that allows for imperfect fit. It is not the omega hierarchical in the design's table.

**Proposed change:** record these as different definitions from the start, and never compare MBESS "hierarchical" with psych omega hierarchical.

### 3. Omega hierarchical has only one source in version 1

Of the five packages, only psych works it out from the data alone. semTools can do it only if the user describes the group factors.

**Proposed change:** show it from psych alone, labelled "from one package, no second opinion yet". A proper comparison fits version 2, with factor analysis.

### 4. Missing answers: two rules conflict

Every package gets only complete rows, but coefficientalpha is suggested because it can use incomplete rows. As written, its strength would never be used.

**Proposed change:** keep complete rows for the comparison. If more than 5% of rows are dropped, also run coefficientalpha on all rows and show it separately, not as part of the agreement check. For outliers, make the robust suggestion when the robust and ordinary results differ by more than the tolerance on the same rows. I first proposed 10%. Okan lowered it to 5% on Dec 26, 2026.

### 5. One dataset can match several suggestion rows

A scale can have four options and missing answers at once, and the design does not say which row wins.

**Proposed change:** check the number of factors first, then response options, then loadings. Missing answers and outliers add a note and never replace the main suggestion.

### 6. Some results have no label

A package can fail to give an answer, for example when a model does not converge.

**Proposed change:** add "No result", with the package's own message in plain words. It is not a fifth kind of difference.

### 7. The packages are less independent than they look

semTools, MBESS and coefficientalpha all rely on lavaan, and MBESS also uses semTools. Three matching omegas may be close to one opinion.

**Proposed change:** the results page says which packages share code whenever they agree.

## The remaining checks

| Check | Result |
|---|---|
| coefficientalpha browser build | **Found**, [version 0.7.2](https://johnnyzhz.r-universe.dev/coefficientalpha) |
| Browser builds for all five | All built successfully for the same R version, 4.6.0. Whether they give correct answers there is still untested |
| Download size | MBESS brings in OpenMx, a large package. It may be slow to load, so the test will measure it |
| CRAN name | **Looks free.** No package called secondopinion is in the [CRAN list](https://cran.r-project.org/web/packages/available_packages_by_name.html). I could not check names of removed packages, so check once more before submitting |

## Where the two limits come from

Added Dec 26, 2026, after a quick literature scan.

**Skewness beyond 2.** West, Finch and Curran (1995) recommend concern when skewness is above 2 and kurtosis is above 7, as [reported by Newsom](https://web.pdx.edu/~newsomj/ho_estimate2.pdf). That advice is about fitting models, not about reliability. The evidence on reliability is mixed:

- [Yang and Green (2015)](https://consensus.app/papers/details/w:d00e51a2-4a67-4b9d-82f5-ba605a5ae1be/) found that a categorical-type omega did as well as or better than the ordinary kind in most conditions. It was badly off when items were extremely skewed and the skewness differed a lot between items.
- [Xiao and Hau (2022)](https://consensus.app/papers/details/w:a6b54e7f-d6fe-40f5-aa46-39a657fb3c64/) found most coefficients acceptable for non-normal rating items with at least four options.
- [Cho and others (2025)](https://consensus.app/papers/details/w:928cec51-7bc7-4f64-ab99-4e5b9f26ec97/) found coefficients for ordered items slightly less accurate on average, by less than .01.

So the limit has a source, but the papers do not show that categorical omega is the better choice beyond it. Showing both omegas, as the rule does, fits the evidence.

**More than 5% of rows dropped.** Bennett (2001) says results are likely to be biased when more than 10% of data are missing, and Schafer (1999) calls 5% or less inconsequential. Both are quoted in [Dong and Peng (2013)](https://pmc.ncbi.nlm.nih.gov/articles/PMC3701793). They seem to mean missing data in general, not rows dropped. [Madley-Dowd and others (2019)](https://pmc.ncbi.nlm.nih.gov/articles/PMC6547017) argue that the amount missing should not decide the method, because the reason answers are missing matters more. Our limit only decides when to show an extra result, so it is safe either way.

This scan used abstracts and web pages. The books and papers by West, Bennett and Schafer were read only as quoted by others.

## How far the reading went

I used an automated reader on the full-text pages of Doval, Flora, Rhemtulla, Chalmers, Zumbo and Kroc, and the coefficientalpha paper. For four of these it stopped before the last few pages. For the papers on fit measures and parallel analysis I read only the abstracts. Package behaviour comes from their documentation and has not been run. You know this literature better than I do, so the table of suggestion rules is the part most worth your own read.
