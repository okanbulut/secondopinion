# Published examples

Checked on Dec 26, 2026. Unless noted below, this used psych 2.6.9, semTools 0.5.10, MBESS 5.0.1, ltm 1.2.0 and coefficientalpha 0.7.2. The automatic tests repeat the starred rows.

Second Opinion uses only rows with no missing answers. The papers used incomplete rows too, so small gaps are expected.

| Example | Coefficient | Paper | Same rows as the paper | Second Opinion |
|---|---|---|---|---|
| [Flora (2020)](https://journals.sagepub.com/doi/full/10.1177/2515245920951747), 5 openness items | Alpha* | .600 | .600 | .603 (all packages) |
| | Omega, one factor* | .608 | .608 | .610 (semTools and MBESS), .618 (psych) |
| Flora (2020), 4 psychoticism items | Alpha | .77 | .768 | .768 (psych and semTools) |
| | Ordinal alpha | .801 | .801 | .801 (psych and semTools) |
| | Categorical omega | .790 | .790 | .793 (semTools) |
| [Zhang and Yuan (2016)](https://pmc.ncbi.nlm.nih.gov/articles/PMC5965561), example data in coefficientalpha | Omega* | .779 | .779 | .789 (MBESS and coefficientalpha), .630 (semTools) |
| | Omega, unusual cases count less | .921 | .921 | .913 |
| [Revelle and Condon (2019)](https://www.personality-project.org/revelle/publications/rc.pa.19.pdf), 10 anxiety items | Alpha* | .83 | .83 | .829 (all packages) |
| | Omega hierarchical | .42 | .42 | .581 |

The "same rows" column comes from calling the packages directly, with the paper's rows and settings. The Flora and Revelle values in it used older versions of semTools, lavaan and psych.

In the Zhang and Yuan data, 40 of 100 rows have a missing answer and a few cases are unusual on purpose. semTools differs because it uses the variance found in the data, and Second Opinion says so. The paper's .921 downweights a little less than the default Second Opinion uses.

## The one real gap

The paper gets an omega hierarchical of .42 with two group factors. psych uses three unless told otherwise, and Second Opinion keeps that default, so it reports .581. On the paper's own rows, three group factors give .62. The number of group factors changes this coefficient a lot, so when Second Opinion suggests it, a note shows the values for two, three and four group factors.

## Flora's second example uses five options, not four

The paper says the four psychoticism items have a 4-point scale. The data file has answers from 1 to 5, and all five are common. The results still match the paper, so it is the right file.

Second Opinion therefore treats these items as numbers and suggests omega, while the paper uses categorical omega. That follows the five-option rule, which experts debate. Someone who wants categorical omega can still pick it.

Okan supplied this file from the paper's [OSF page](https://osf.io/m94rp/). It is not stored in this repository, so the automatic tests don't cover it. It was checked with psych 2.4.1 and semTools 0.5.6, not the newest versions.
