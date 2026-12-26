#' Points that experts debate
#'
#' Second Opinion has to pick limits and defaults that researchers don't all
#' agree on. This page lists them, with the papers on each side.
#'
#' @section Five response options:
#' Items with five or more ordered options are treated as numbers, and items
#' with four or fewer as ordered categories. Rhemtulla and others (2012) and
#' Doval and others (2023) support this when answers are not very lopsided.
#' Others accept ordinary alpha for items with few options, so the advice lists
#' it as also accepted.
#'
#' @section Fit cutoffs:
#' A one-factor model counts as fitting well when CFI is at least .95 and RMSEA
#' is at most .06. With four or five items, CFI and SRMR (at most .08) are used,
#' because RMSEA often rejects correct models that small. These cutoffs are
#' common but strict, and no single set works for every scale. Change them with
#' the `cutoffs` argument of [second_opinion()].
#'
#' @section Parallel analysis:
#' For items with four or fewer options it uses polychoric correlations, as
#' Garrido and others (2013) recommend. Studies disagree on whether these work
#' better than ordinary correlations here.
#'
#' @section Ordinal alpha:
#' Ordinal alpha describes hypothetical continuous answers, not the scores you
#' have. Chalmers (2018) argues against routine use. Zumbo and Kroc (2019)
#' defend it. Second Opinion computes it if you ask, but never suggests it.
#'
#' @section Group factors in omega hierarchical:
#' This coefficient needs a number of group factors, and the answer can change
#' a lot with it. For ten anxiety items in Revelle and Condon (2019), two group
#' factors give .42 and three give .62. The default in psych is three. The
#' advice shows the values for two, three and four. Choose the number that
#' matches how the scale was built.
#'
#' When you give your subscales, semTools computes it too, from a model with a
#' general factor and one factor for each subscale. psych finds the groups of
#' items from the data instead, so the two can differ. On its own, semTools
#' counts the subscale factors as reliable too, which gives omega total. We tell
#' it to count only the general factor.
#'
#' @section Confidence intervals:
#' The packages use different methods for a 95% confidence interval. For alpha,
#' psych uses Feldt's formula, ltm draws new samples from your data and
#' coefficientalpha uses a robust standard error. MBESS offers many methods and
#' no default, so we use Feldt's formula for alpha and robust standard errors
#' for omega. Its authors recommend bootstrapping (Kelley and Pornprasertmanit,
#' 2016), which takes much longer.
#'
#' @section Dropping items:
#' An item-rest correlation below .30 gets a note. It is a rule of thumb.
#' Dropping an item because it raises alpha in your sample can make a scale
#' narrower, so look at what the item asks first.
#'
#' @section Lopsided answers and dropped rows:
#' The skewness limit of 2 and the 5% limit for dropped rows are rules of
#' thumb. They decide when an extra result or note is shown. They don't rule
#' anything out.
#'
#' @references
#' Chalmers, R. P. (2018). On misconceptions and the limited usefulness of
#' ordinal alpha. \emph{Educational and Psychological Measurement}.
#' <https://pmc.ncbi.nlm.nih.gov/articles/PMC6293415>
#'
#' Doval, E., and others (2023). \emph{Psicothema}.
#' <https://www.psicothema.com/pdf/4785.pdf>
#'
#' Garrido, L. E., Abad, F. J., and Ponsoda, V. (2013). A new look at Horn's
#' parallel analysis with ordinal variables. \emph{Psychological Methods}.
#'
#' Kelley, K., and Pornprasertmanit, S. (2016). Confidence intervals for
#' population reliability coefficients. \emph{Psychological Methods}.
#'
#' Revelle, W., and Condon, D. M. (2019). Reliability from alpha to omega: A
#' tutorial. \emph{Psychological Assessment}.
#'
#' Rhemtulla, M., Brosseau-Liard, P. E., and Savalei, V. (2012). When can
#' categorical variables be treated as continuous? \emph{Psychological Methods}.
#'
#' Zumbo, B. D., and Kroc, E. (2019). A measurement is a choice and Stevens'
#' scales of measurement do not help make it. \emph{Educational and
#' Psychological Measurement}. <https://pmc.ncbi.nlm.nih.gov/articles/PMC6777067>
#'
#' @name debated_points
NULL
