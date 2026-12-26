# Second opinion: version 1 design

Dec 26, 2026 · @Okan Bulut

## Purpose

Version 1 lets anyone run one reliability analysis through several R packages at once, see whether they agree, and learn why when they don’t.

The project is called Second Opinion, and the R package is secondopinion. Version 1 includes both the R package and the website.

People usually pick one package and never see how its answer compares. In one [forum exchange](https://groups.google.com/g/lavaan/c/djRbZcrHijo), a researcher got an alpha of .778 from psych and .889 from semTools and had to ask why.

It serves three groups:

- Researchers who don’t use R, through a website

- R users, through the package

- Package authors who want to check new code against established packages

It succeeds when a person with a data file and no R gets a comparison they can act on, and when every difference has either a tested cause or a clear “unexplained” label.

## Scope

Version 1 covers coefficient alpha and omega for one scale at a time, using five packages.

| Package                | Alpha | Omega | Browser build                                   |
|------------------------|-------|-------|-------------------------------------------------|
| psych                  | Yes   | Yes   | [Found](https://revelle.r-universe.dev/psych)   |
| semTools (with lavaan) | Yes   | Yes   | [Found](https://simsem.r-universe.dev/semTools) |
| MBESS                  | Yes   | Yes   | [Found](https://yelleknek.r-universe.dev/MBESS) |
| ltm                    | Yes   | No    | [Found](https://drizopoulos.r-universe.dev/ltm) |
| coefficientalpha       | Yes   | Yes   | To confirm                                      |

A browser build existing does not prove the functions we need run correctly there. That is the first thing to test.

Left out of version 1:

- Factor analysis (version 2) and IRT (version 3)

- Python, SPSS and SAS as comparison engines

- Accounts, saved projects and stored data

- Any use of AI to produce results or explanations

## What the user sees

The website takes six steps. In R, one call runs the comparison, and the checklist answers can be given in the call or when asked.

1.  Upload a CSV or SPSS file.

2.  Pick the items and mark any that are reverse-worded.

3.  Choose alpha, omega or both.

4.  Pick two or three packages. Choices that can’t compute the coefficient are greyed out.

5.  Read the results side by side, with a first suggestion.

6.  Go through a short checklist to confirm or correct what the tool assumed, and get the best option for the data.

The results page might look like this. The numbers are made up.

Reliability of your 12 items (4 response options, n = 640)  
  
psych semTools ltm  
Alpha 0.78 0.89 0.78  
  
These differ by more than .01. Why? \[Change tolerance\]  
semTools treated the items as ordered categories.  
psych and ltm treated them as numbers.  
With that setting matched, all three give 0.78.  
  
First suggestion: categorical omega  
Confirm a few things to get your final answer.  
  
Items are ordered categories \[Yes\] \[No\]  
(we found 4 response options)  
The scale measures one thing \[Yes\] \[No\] \[Not sure\]  
You'll report one total score \[Yes\] \[Subscales\]  
Reversed items are marked \[Yes\] \[Fix\]  
  
Best option for you: categorical omega  
Computed by: semTools, MBESS  
Ruled out: ordinary alpha, omega hierarchical  
  
\[Sentence for your paper\] \[R code\] \[Download report\]

In R:

second_opinion(mydata, items = 1:12,  
coefficient = "alpha",  
packages = c("psych", "semTools", "ltm"),  
tolerance = 0.01)

Missing data gets one shared rule: every package analyses the same complete rows by default, and the page says how many rows were dropped. Otherwise the packages could differ only because they handle missing answers differently.

## How differences are explained

The tool finds causes by rerunning the analysis, not by guessing. Every difference gets one of four labels.

| Label                 | Meaning                                                                       | Example                                           |
|-----------------------|-------------------------------------------------------------------------------|---------------------------------------------------|
| Different setting     | A default differs, and matching it closes the gap                             | Items treated as numbers or as ordered categories |
| Different definition  | The same name covers different coefficients                                   | Omega total in psych and in MBESS                 |
| Different calculation | Same definition and settings, but the numbers still differ for a known reason | A different estimation method                     |
| Unexplained           | No tested rule accounts for it                                                | Logged as a lead for the white paper              |

The search runs in this order:

1.  Run each package with its own defaults.

2.  Compare the results. Differences within the tolerance count as agreement. The default is .01, and users can make it stricter, such as .001 or less.

3.  Check whether the packages define the coefficient the same way.

4.  Change one setting at a time to match, and rerun. If the gap closes, that setting is the cause.

5.  Try known pairs of settings if no single one closes the gap.

6.  Label anything left as unexplained.

This depends on a maintained table of each package’s settings, defaults, definitions and tested versions. A scheduled check reruns the tests when a package updates. If a user has a version we haven’t tested, the results say so.

## Conditional suggestions

The tool makes a first guess from the data, the user confirms or corrects it, and only then does it name the best option. That option is a coefficient, with the packages that compute it. No package is ever called the best.

### Checklist

| Question for the user                         | What the tool checks first               |
|-----------------------------------------------|------------------------------------------|
| Are the items ordered categories?             | Number of response options found         |
| Was the scale built to measure one thing?     | Whether the data look like one factor    |
| Will you report one total score or subscales? | Nothing; only the user knows             |
| Are all reversed items marked?                | Items that relate negatively to the rest |

Each answer rules out options, and the page shows what was ruled out and why. If an answer conflicts with the data, the tool shows the conflict and doesn’t quietly choose a side.

### From answers to a suggestion

| If the data and answers show                             | Suggest                                                               | Because                                                                                            |
|----------------------------------------------------------|-----------------------------------------------------------------------|----------------------------------------------------------------------------------------------------|
| One factor, 5 or more response options, similar loadings | Alpha or omega                                                        | They should be nearly the same here                                                                |
| One factor, 5 or more response options, unequal loadings | Omega                                                                 | Alpha assumes the items relate equally to the trait                                                |
| One factor, 4 or fewer response options                  | Categorical omega                                                     | It describes the [observed total score](https://journals.sagepub.com/doi/10.1177/2515245920951747) |
| More than one factor                                     | One coefficient per subscale, or omega hierarchical for a total score | A single alpha hides the separate factors                                                          |
| Many missing answers or outliers                         | Robust estimates from coefficientalpha                                | It was [built for these cases](https://cran.r-project.org/package=coefficientalpha)                |
| Mixed or unclear signs                                   | No suggestion                                                         | The page lists what was unclear                                                                    |

Ordinal alpha gets a standing note whenever it appears. It describes hypothetical continuous answers, and [Chalmers (2018)](https://journals.sagepub.com/doi/full/10.1177/0013164417727036) argues against using it in routine reports.

The five-option cutoff follows [common guidance](https://www.psicothema.com/pdf/4785.pdf), but experts disagree. Some accept ordinary alpha for items with few options. The help page should say so.

These rules are a first draft and need an expert check against the full papers before any code uses them.

### Proposed rule: one factor

Status: proposed, not yet agreed. The tool would treat a scale as one factor only when all three of these agree:

1.  Parallel analysis suggests one factor.

2.  A one-factor model fits acceptably. The starting cutoffs are CFI of .95 or higher and RMSEA of .06 or lower. They are common but debated, so users could change them.

3.  The user confirms the scale was built to measure one thing.

If they disagree, the tool explains the disagreement and asks about subscales.

### Proposed rule: similar loadings

Status: proposed, not yet agreed. Loadings count as similar when alpha and omega are within the user’s tolerance. This check runs only after the one-factor rule is met.

The rule asks whether unequal loadings change the answer, so it needs no separate loading cutoff. These values are worked out for six standardized items with one factor.

| Loadings                     | Alpha | Omega | Gap  | Similar at .01? |
|------------------------------|-------|-------|------|-----------------|
| All .70                      | .852  | .852  | .000 | Yes             |
| .80, .75, .70, .70, .65, .60 | .852  | .853  | .001 | Yes             |
| .80, .80, .70, .60, .50, .40 | .798  | .807  | .009 | Yes             |
| .90, .80, .70, .50, .30, .20 | .728  | .759  | .031 | No              |

A stricter tolerance also makes this rule stricter.

## Approach and structure

The R package does all the work, and the website is a thin layer that runs in the visitor’s browser.

| Option           | Gains                                                         | Costs                                                     |
|------------------|---------------------------------------------------------------|-----------------------------------------------------------|
| Browser (chosen) | Data never leaves the user’s computer; hosting is nearly free | Only packages with browser builds; slower first load      |
| Server           | Any package; faster                                           | Holds other people’s data; hosting fees and privacy rules |
| R package only   | Least work                                                    | Leaves out people who don’t use R                         |

If a package we need fails in the browser, version 1 drops it from the website and keeps it in the R package.

The R package has six parts:

- **Connectors:** one per package, turning a shared request into that package’s call and its output into a shared format

- **Settings table:** defaults, definitions and tested versions

- **Comparer:** finds differences and searches for causes

- **Advisor:** runs the checklist and applies the conditional suggestions

- **Report:** the summary, the sentence for a paper and the R code

- **App:** the website, which also runs locally from R

Factor analysis and IRT later add connectors, settings and rules without changing the comparer.

## Testing

Each connector must match a direct call to its package before it ships. The full tool is then tested on three kinds of data:

- Small datasets where alpha can be worked out by hand

- Simulated data where the true reliability is known

- Published examples with reported results

The cause search is tested by planting a known difference and checking that the tool names it.

## Risks

- **Agreement isn’t proof.** Packages can share the same mistake or the same underlying code. The results page says this.

- **Upkeep.** Packages change, so the scheduled check is part of version 1.

- **Close neighbours.** [CAMIS](https://psiaims.github.io/CAMIS) documents differences between SAS, R and Python for clinical trials. Version 1 differs by running on the user’s own data and covering psychometrics.

## White paper

The same engine can later run across many public datasets to show how often packages disagree and why. Package authors should see any problem and have time to respond before it is published.

## Decisions made

- **Name:** Second Opinion, with the R package secondopinion

- **Agreement:** within .01 by default, and users can make it stricter

- **Hosting:** the website runs in the visitor’s browser, alongside the R package

- **Suggestions:** a first guess from the data, then a checklist, then the best option

- **Order:** reliability, then factor analysis, then IRT

## Still open

- [ ] Agree on the proposed one-factor rule

- [ ] Agree on the proposed similar-loadings rule

- [ ] Check the suggestion rules against the full papers

- [ ] Confirm that secondopinion is free on CRAN (it did not appear in the CRAN mirror on GitHub)

- [ ] Test all five packages in a browser, starting with whether coefficientalpha has a browser build
