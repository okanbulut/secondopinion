# Second Opinion version 3 design: item response theory

Dec 26, 2026. Status: **approved by Okan on Dec 26, 2026.**

Version 3 does for item response theory (IRT) what the first two versions do for reliability and factor analysis: run one model through several packages, compare the results and explain differences with tested reruns. The earlier decisions stay: agreement within .01 by default, users can only make it stricter, a first guess from the data followed by a checklist, no AI, and the same complete rows for every package.

## What it covers

One trait at a time, with these models:

| Items | Model | mirt | TAM | ltm | eRm |
|---|---|---|---|---|---|
| Right or wrong | Rasch | yes | yes | yes | yes |
| Right or wrong | Two-parameter (2PL) | yes | yes | yes | |
| Right or wrong | Three-parameter (3PL, with guessing) | yes | not compared | yes | |
| Ordered answers | Graded response (GRM) | yes | | yes | |
| Ordered answers | Partial credit (PCM) | yes | yes | yes | yes |
| Ordered answers | Generalized partial credit (GPCM) | yes | yes | yes | |

"Yes" means the package is planned for that model. I tried every one of them except ltm for PCM. TAM can fit a 3PL, but its run here took 10.7 seconds and ended at a worse fit than the other two, so I would leave it out of that model.

For each model we compare item difficulties (or thresholds), slopes, guessing values, standard errors, log-likelihood and people's scores.

Left out: several traits at once, comparing groups (differential item functioning), linking test forms, nominal models, and item fit. Item fit is left out because the packages compute different things under similar names. For the first LSAT6 item under the Rasch model, "infit" is 1.00 in TAM, 0.83 in eRm and 1.08 in mirt.

## Why this is worth comparing

I ran the newest versions (mirt 1.49, TAM 4.3-25, ltm 1.2.0, eRm 1.0-10) on data that come with mirt: LSAT6 (1000 people, 5 items), Science (392 people, 4 items) and the first 15 items of SAT12 (600 people).

**The same model can look different at first.** Difficulty of the first LSAT6 item under a "Rasch" model:

| Package, with its defaults | Difficulty | Slope | Log-likelihood |
|---|---|---|---|
| mirt (`Rasch`) | -2.731 | 1 | -2466.938 |
| TAM | -2.731 | 1 | -2466.938 |
| ltm (`rasch`) | -3.615 | 0.755 | -2466.938 |
| eRm | -1.256 | 1 | not comparable |

These all describe the data equally well. mirt and TAM fix the slope at 1 and estimate the spread of the trait. ltm fixes the spread at 1 and estimates one shared slope. eRm sets the average difficulty to 0 and uses another estimation method. Put on the same scale, mirt and eRm differ by .002 at most.

**The 2PL agrees.** Slopes and difficulties from mirt, TAM and ltm differ by .001 on LSAT6 and by less than .01 on the SAT12 items.

**Standard errors do not.** For the slope of the first LSAT6 item, the standard error is .258 in mirt, .258 in ltm and **.108 in TAM**. A user of TAM would think the slope is more than twice as precise. TAM's help page for [`tam.se`](https://rdrr.io/cran/TAM/man/tam.se.html) says covariances between estimates are ignored there. I think the same shortcut explains this gap, but I have not tested it.

**The 3PL is where a second opinion matters most.** mirt and ltm reach nearly the same fit (log-likelihood -4650.8 and -4651.1), and most items agree roughly. Three items do not:

| Item | mirt slope, difficulty, guessing | ltm slope, difficulty, guessing |
|---|---|---|
| 6 | 4.62, 1.50, .09 | 12.09, 1.43, .09 |
| 11 | 2.87, -1.33, .87 | 1.61, -3.23, .06 |
| 14 | 3.34, 0.29, .54 | 10.55, 0.50, .58 |

Two very different answers with the same fit mean the data cannot settle these items. One package alone doesn't show that. ltm reported success. mirt's own check said it had not settled, even with a much stricter stop. My runs hid warning messages, so I can't say what a user would see on screen.

**Scores depend on the method, not the package.** With the same method, scores from mirt, TAM and ltm agree within .002. With different methods, the lowest scorer on LSAT6 gets -1.90 or -5.70.

There is published support:

- [Hong et al. (2018)](https://consensus.app/papers/details/w:cac65bdb-ea58-41ee-a558-7bb1f2394235/) found ltm, mirt and TAM comparably accurate for the 2PL.
- [Kim et al. (2017)](https://consensus.app/papers/details/w:a3a7c227-0200-4afa-ba38-2a44e0a4f5e2/) compared item parameters and standard errors from eRm, ltm, mirt, sirt and TAM on the same five kinds of model. The abstract doesn't give the results.

## What the user sees

The website keeps its six steps. Step 3 gets a fourth choice, item response theory.

1. Choose the data.
2. Pick the items, and mark reversed ones. For a test with right answers, give the answer key or use items already scored 0 and 1.
3. Choose IRT and a model. The page suggests one.
4. Pick two or three packages. Only packages that offer the model are shown.
5. Read the results side by side, with each item's curve drawn once per package.
6. Answer a short checklist and get the best option.

In R:

```r
second_opinion_irt(mydata, items = 1:15, model = "2PL", packages = c("mirt", "TAM", "ltm"))
```

## How results are compared

**First, one scale.** Every result is turned into slope and difficulty, with the trait at mean 0 and spread 1. The page says it did this and shows each package's own numbers too. eRm doesn't estimate the spread of the trait, so with eRm we compare difficulties with their average set to 0.

**What counts as agreement.**

| Result | Agree when |
|---|---|
| Slopes, difficulties, guessing, standard errors, scores | The largest gap is within .01 |
| Log-likelihood | The gap is within .1, because it has no fixed scale |
| Number of estimated values | They are the same |

**Item curves.** Large slopes and extreme difficulties can differ a lot and still predict nearly the same answers. So for every item that differs, the page also gives the largest gap between the two curves for trait levels from -3 to 3. In the 3PL example it is .26 for items 6 and 11, .15 for item 14, and at most .024 for the others. This is extra information. It never turns "differs" into "agrees".

## Causes we would test

| Cause | Example |
|---|---|
| Scale of the trait | The Rasch table above |
| Slope against intercept form | mirt's own output gives an intercept, not a difficulty |
| When the program stops | One GPCM slope is 2.204 in mirt and 2.236 in TAM. With a stricter stop both give 2.237 |
| Number of points used for the trait | It hardly mattered here (.002 on one slope) |
| Scoring method | mirt and TAM average over the possible values (EAP). ltm takes the most likely one (MAP) |
| How standard errors are computed | TAM against mirt and ltm |
| Estimation method | eRm uses conditional maximum likelihood, the others marginal |
| The data cannot settle the item | Nearly the same log-likelihood, different values. Tested by starting again from the other package's answer |

Each one is a rerun with one setting matched. If no rerun closes the gap, it stays "Unexplained".

Two gaps may stay open. TAM's standard errors may have no setting that matches mirt. And for PCM on the Science items, eRm's thresholds differ from mirt's by up to .18, which I would expect from its estimation method but cannot switch off.

### What building it showed

- **The reason for TAM's smaller standard errors is now tested.** TAM treats each person's place on the trait as known. Working out mirt's or ltm's standard errors in that way gives TAM's numbers. On LSAT6, a slope of item 3 has .232 in mirt and .080 in TAM, and mirt's worked out TAM's way is .080. My first guess, that TAM leaves out links between estimates, gave .203, so it was wrong.
- **Every gap in the 2PL, GRM, PCM and GPCM between mirt, TAM and ltm closes** on LSAT6, Science and 15 SAT12 items. The causes were when a package stops, the scoring method and TAM's standard errors.
- **eRm's thresholds stay "Unexplained"** for the PCM on Science (.18). For the Rasch model on LSAT6 it agrees with mirt within .002.
- **Items the data can't settle are tested another way than planned.** Instead of starting each package again from the other's answer, we work out the log-likelihood of both answers with the same formula. If they are less than 1.92 apart, the usual limit for a 95% interval, the page says the data can't tell which is right.
- **Standard errors are not compared for the PCM**, and TAM's difficulties have none in the 2PL and GPCM. Packages give them on scales we can't line up.
- **All four packages work on the website** and gave the same numbers as ordinary R. mirt needs a small stand-in for SimDesign, a package it loads for one helper we don't use, because part of SimDesign has no browser version.

## Suggestions

| The data and answers | Suggestion |
|---|---|
| Right or wrong items | 2PL |
| Ordered answers | GRM |
| The user wants total scores to carry all the information | Rasch, or PCM for ordered answers |
| Multiple choice items where guessing is likely | 2PL first. Offer the 3PL with 1000 people or more, and compare the two |
| Fewer than 250 people | Rasch or PCM, with a warning that slopes are unstable |
| The items don't seem to measure one thing | Say so, and point to factor analysis |

The checklist asks: Are these right or wrong items? Can people guess the answer? Should every item count the same? Do the items measure one thing?

When people skip items, complete rows are used, as before. The page also says how many people that drops.

### What the literature says

Checked on Dec 26, 2026. I read abstracts, not full papers, so the rules are worth your own check. The limits of 250 and 1000 are my choices from a range, not a published rule.

| Rule | Support | Against, or limits |
|---|---|---|
| About 250 people for ordered items with slopes | [Svetina et al. (2023)](https://consensus.app/papers/details/w:e9a2e419-e096-4af9-9365-fda468c822ac/): about 250 is typically enough. [Dai et al. (2021)](https://consensus.app/papers/details/w:9e19edd5-9388-4462-8096-09085fbc8d96/): at least 300 people, at least 5 items, or both | [Ikeda (2026)](https://consensus.app/papers/details/w:21bf12bd-8898-4174-af9a-cdcac0b6c528/): 1000 for precise slopes |
| More people for more complex models | [Suwarto et al. (2020)](https://consensus.app/papers/details/w:45683421-36af-46f3-a447-ccaa8d77a1e2/): 1000 did best, and difficulties were recovered best by the one-parameter model and worst by the 3PL | [Şahin and Anıl (2017)](https://consensus.app/papers/details/w:48935896-9fce-43c1-a11d-3f741cea4bee/): 150 to 750 can be enough, depending on test length and model |
| No single number fits everyone | [Schroeders et al. (2025)](https://consensus.app/papers/details/w:2520f183-8b09-4033-b869-21099f7459e9/) recommend a simulation for your own study | |
| Scores: explain the method, don't rank methods | [Baldwin (2026)](https://consensus.app/papers/details/w:aa8c4c7b-9c65-430d-a645-4df30b4238d1/): under the Rasch model and 2PL, the common methods put people in the same order. Under the 3PL they may not | [Warm (1989)](https://consensus.app/papers/details/w:05a697a3-b80a-4886-b9c1-d2d0a2fe7faf/) found weighted likelihood less biased than maximum likelihood |

I did not look for a paper on choosing between the 2PL and GRM as a first suggestion and their alternatives. Those are my proposals.

## Order of work

1. **Browser test.** The browser library lists all four packages: mirt 1.46.1, TAM 4.3-25, ltm 1.2-0 and eRm 1.0-10. I have not run them in a browser. mirt pulls in 81 other packages, so its download needs a check.
2. **Right or wrong items:** Rasch and 2PL in all packages, with the shared scale.
3. **Ordered items:** GRM, PCM and GPCM.
4. **3PL**, with the test for items the data cannot settle.
5. **Scores and standard errors.**
6. **Suggestions, report and website.**

Each step ends with something to try. Tests use the published datasets above and data with known values. After this comes the single hosted Shiny app.

## Risks

- **Download size.** If mirt makes the first visit slow, the website loads it only when someone picks IRT.
- **3PL results can look alarming.** That is honest, but the page must explain it in one plain sentence.
- **Agreement isn't proof.** All packages share the same model. If the model is wrong for the data, they can agree and all mislead.
- **Older mirt in the browser.** The browser library has 1.46.1 and R has 1.49. The site's test will compare the two.

## Please confirm

- The four packages and six models in the first table.
- Leaving item fit out.
- The rules for what counts as agreement, above all one shared scale and .1 for log-likelihood.
- 250 and 1000 people as the limits for suggestions.
