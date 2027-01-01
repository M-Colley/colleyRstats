# Internal consistency of a questionnaire's subscales

Cronbach's alpha per subscale – and for the whole scale, where the
instrument defines an overall score (the SUS, the SSQ Total, RTLX, the
UEQ-S Overall) – computed on the same recoded item matrix that
[`score_questionnaire()`](https://m-colley.github.io/colleyRstats/reference/score_questionnaire.md)
aggregates. Reverse-coded items are therefore already flipped, and a
negative alpha means a genuine problem rather than a forgotten reversal.

## Usage

``` r
score_reliability(
  data,
  instrument,
  items = NULL,
  prefix = NULL,
  scale = NULL,
  reverse_items = NULL,
  verbose = TRUE,
  unreverse_items = NULL,
  ci = TRUE,
  ordinal = FALSE,
  conf_level = 0.95
)
```

## Arguments

- data:

  A data frame with one row per respondent (or per respondent and
  condition) and one column per item.

- instrument:

  Instrument key, e.g. `"sus"`, `"nasa_tlx"`, `"ueq_s"`, `"tia"`,
  `"ssq"`. See
  [`list_questionnaires()`](https://m-colley.github.io/colleyRstats/reference/list_questionnaires.md).

- items:

  Optional. Either the item columns in the instrument's own order, or a
  character vector *named* after the item codes
  (`c(mental = "tlx_md", effort = "tlx_ef", ...)`), which is order-proof
  and the safer choice for a survey export you did not lay out yourself.

- prefix:

  Optional column-name prefix selecting the item columns, e.g. `"sus_"`.
  Must select exactly as many columns as the instrument has items. The
  columns are then matched to items *by their names*, never by sort
  order: either what follows the prefix is the item's code, label or
  (for a single-item subscale) subscale name, compared without case or
  punctuation (`tlx_mental`, `tlx_Mental_Demand`, `tia_rc1`, `ipq_SP2`);
  or it carries one item number per column, and those numbers are
  exactly `1..n` (`sus_2`, `SUS[2]`, `Q5_2`; in `SUS_2_1` the number
  that varies across the columns is the item). Anything else – numbering
  from 0, numbers that do not run `1..n`, names that only partly match –
  is an error asking for a named `items` mapping, rather than a guess.

- scale:

  Optional two-element vector giving the response range your survey
  used, e.g. `c(1, 21)` for the 21-point NASA-TLX sheet or `c(0, 4)` for
  a zero-based SUS. Responses are rescaled onto the instrument's own
  range before scoring. Defaults to the instrument's range; responses
  outside it are an error rather than a silent rescale. Without `scale`,
  a coding that fits the range but looks shifted against it draws a
  warning (see Details); passing `scale` explicitly confirms the coding
  and silences it.

- reverse_items:

  Optional items to reverse-code in addition to the scoring key's own,
  given as item numbers or item codes – for a survey that printed a pair
  the other way round. For backward compatibility it *toggles*: naming
  an item the key already reverses un-reverses it, and because passing
  an instrument's own reverse set (e.g. `c(2, 4, 6, 8, 10)` for the SUS)
  is a common mistake that would do exactly that, it raises a warning.
  Use `unreverse_items` to undo a key reversal on purpose.

- verbose:

  Logical. If `TRUE` (default), emit the one-time mapping message
  described above.

- unreverse_items:

  Optional items the scoring key reverses that should *not* be reversed,
  because the export already stored them reverse-coded. Naming an item
  the key does not reverse is an error.

- ci:

  whether to add confidence intervals for alpha and omega (see Details).
  The omega interval fits a model per scale; use `ci = FALSE` to skip
  it.

- ordinal:

  whether to add ordinal (polychoric-based) alpha and omega.

- conf_level:

  confidence level of the intervals, default 0.95.

## Value

A data frame with one row per subscale, plus a final row named after the
overall score where the instrument defines one: the number of items, the
number of complete cases it was computed on, `alpha` with
`alpha_ci_low`/`alpha_ci_high`, `omega` (omega total) with
`omega_ci_low`/`omega_ci_high`, `alpha_ordinal` and `omega_ordinal`
(when `ordinal = TRUE`), `spearman_brown` (two-item scales only), the
mean inter-item correlation, and a `note` saying why a coefficient is
missing (a single item, two items, too few complete responses, psych not
installed, or the reason the factor solution failed). Subscales of a
single item yield `NA` – internal consistency is not defined for them.

## Details

McDonald's omega (total) is the reliability of the item sum in a
one-factor model: \\(\sum \lambda)^2 / ((\sum \lambda)^2 + \sum
\theta)\\. The model is estimated by maximum likelihood
([`stats::factanal()`](https://rdrr.io/r/stats/factanal.html)), which
needs more complete responses than items. Otherwise it is estimated by
minimum residuals
([`psych::fa()`](https://rdrr.io/pkg/psych/man/fa.html)), without an
interval, and `note` says so. Loadings and error variances are in the
unit of the items, because the scores are sums or means of
unstandardized items. colleyRstats up to 0.3.2 used standardized items,
which differs when the items have unequal variances. Items that load
negatively are not flipped, since that would hide the reverse-coding
error this function is meant to expose. Omega needs at least three
items; for two-item scales it is not identified.

Items to which everyone gave the same response are left out of the
coefficients, as in
[`psych::alpha()`](https://rdrr.io/pkg/psych/man/alpha.html). They add
nothing to the variance of the score. `note` names them.

For two-item scales (the SUS Learnability scale, three TiA subscales)
the Spearman-Brown coefficient \\2r / (1 + r)\\ is reported as well,
which Eisinga, te Grotenhuis & Pelzer (2013) recommend over alpha: alpha
underestimates the reliability of a two-item scale whenever the two item
variances differ.

Confidence intervals (`ci = TRUE`, the default) are added for alpha,
using Feldt's exact F-based interval
([`psych::alpha()`](https://rdrr.io/pkg/psych/man/alpha.html) and
[`psych::alpha.ci()`](https://rdrr.io/pkg/psych/man/alpha.html))
(`alpha_ci_low`, `alpha_ci_high`), and for omega, using a Wald interval
with robust standard errors from the same one-factor model
(`lavaan::cfa(estimator = "MLR")`; Kelley & Pornprasertmanit, 2016),
limited to the range from 0 to 1 (`omega_ci_low`, `omega_ci_high`). An
interval is `NA` when psych / lavaan is not installed, or when the model
did not converge or has a negative error variance (see `note`).

Alpha and omega computed from Pearson correlations assume continuous
items. With `ordinal = TRUE` the columns `alpha_ordinal` and
`omega_ordinal` are added: alpha and omega computed from the polychoric
correlation matrix
([`psych::polychoric()`](https://rdrr.io/pkg/psych/man/tetrachor.html)),
which is the better choice for few-category Likert items (Gadermann,
Guhn & Zumbo, 2012). No interval is given for them.

## Caution – verify the mapping against your own survey

**Item numbers, item order and item polarity are properties of the sheet
a study actually administered, not of the instrument in the abstract.**
Survey tools renumber items, translations reorder them, short forms drop
them from the middle, and semantic differentials get printed with the
poles the other way round.

This package applies each instrument's **published** scoring key, which
is the right default and is still only a default. If the sheet your
participants saw differed, the scores will be wrong – and wrong quietly,
because a mismatched mapping raises no error and produces entirely
plausible numbers.

So: run
[`check_questionnaire()`](https://m-colley.github.io/colleyRstats/reference/check_questionnaire.md)
once per instrument per study and read the mapping it prints, and
double-check any figure before it goes into a paper. The mapping used is
also attached to the result as the `"mapping"` attribute, and summarised
in a console note the first time each distinct mapping is scored in a
session (silence it with
`options(colleyRstats.quiet_questionnaires = TRUE)`).

A named `items` argument (`items = c(mental = "tlx_md", ...)`) removes
the positional assumption altogether and is the safer choice for an
export you did not lay out yourself. A `prefix` maps columns by what
their names say – an item code or label, or one item number per column
running 1 to the number of items – never by sort order, and stops when
the names do not identify the items. Note that the `attrakdiff` key is
blocked by dimension with the negative pole first; data stored as
answered on the official AttrakDiff sheet belong to
`attrakdiff_official`.

## References

Eisinga, R., te Grotenhuis, M., & Pelzer, B. (2013). The reliability of
a two-item scale: Pearson, Cronbach, or Spearman-Brown? *International
Journal of Public Health, 58*(4), 637–642.
[doi:10.1007/s00038-012-0416-3](https://doi.org/10.1007/s00038-012-0416-3)

Feldt, L. S., Woodruff, D. J., & Salih, F. A. (1987). Statistical
inference for coefficient alpha. *Applied Psychological Measurement,
11*(1), 93–103.

Gadermann, A. M., Guhn, M., & Zumbo, B. D. (2012). Estimating ordinal
reliability for Likert-type and ordinal item response data: A
conceptual, empirical, and practical guide. *Practical Assessment,
Research, and Evaluation, 17*(3).
[doi:10.7275/n560-j767](https://doi.org/10.7275/n560-j767)

Kelley, K., & Pornprasertmanit, S. (2016). Confidence intervals for
population reliability coefficients: Evaluation of methods,
recommendations, and software for composite measures. *Psychological
Methods, 21*(1), 69–92.
[doi:10.1037/a0040086](https://doi.org/10.1037/a0040086)

McDonald, R. P. (1999). *Test theory: A unified treatment*. Erlbaum.

## See also

[`score_questionnaire()`](https://m-colley.github.io/colleyRstats/reference/score_questionnaire.md)

## Examples

``` r
set.seed(3)
trait <- rnorm(60)
d <- as.data.frame(lapply(1:10, function(i) {
  round(pmin(pmax(3 + trait + rnorm(60, sd = 0.6), 1), 5))
}))
names(d) <- paste0("sus_", 1:10)
# Items 2, 4, 6, 8, 10 are negatively worded on the real SUS, so flip them
d[paste0("sus_", c(2, 4, 6, 8, 10))] <- 6 - d[paste0("sus_", c(2, 4, 6, 8, 10))]
score_reliability(d, "sus", prefix = "sus_")
#>       subscale n_items n_complete     alpha     omega spearman_brown
#> 1    Usability       8         60 0.9335244 0.9350567             NA
#> 2 Learnability       2         60 0.7700840        NA      0.7711052
#> 3          SUS      10         60 0.9441290 0.9450837             NA
#>   mean_item_cor alpha_ci_low alpha_ci_high omega_ci_low omega_ci_high
#> 1     0.6401712    0.9046961     0.9562061    0.9139761     0.9561372
#> 2     0.6274786    0.6150903     0.8626656           NA            NA
#> 3     0.6307151    0.9204148     0.9630317    0.9278752     0.9622921
#>                                                                               note
#> 1                                                                                 
#> 2 two items: report spearman_brown (Eisinga et al., 2013); omega is not identified
#> 3                                                                                 
```
