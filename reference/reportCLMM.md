# Report a cumulative link (mixed) model in LaTeX/APA style

Reporter for ordinal proportional-odds models fitted with ordinal:
cumulative link mixed models
([`ordinal::clmm`](https://rdrr.io/pkg/ordinal/man/clmm.html)) and their
fixed-effects counterpart
([`ordinal::clm`](https://rdrr.io/pkg/ordinal/man/clm.html)). Each model
term is first tested with a Type III Wald \\\chi^2\\ test
([`emmeans::joint_tests()`](https://rvlenth.github.io/emmeans/reference/joint_tests.html),
independent of the contrast coding); each location coefficient is then
reported – as an odds ratio for the logit link (the multiplicative
change in the odds of being in a higher outcome category), as the raw
coefficient with the link named otherwise – with its confidence
interval, z statistic and p-value, labelled as the contrast it is (see
[`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)).
Likelihood-ratio tests replace all Wald tests when a condition has only
the lowest or only the highest category.

## Usage

``` r
reportCLMM(
  model,
  dv = "Testdependentvariable",
  exponentiate = "auto",
  conf_level = 0.95,
  write_to_clipboard = FALSE,
  sink_to = NULL,
  omnibus = TRUE,
  alpha = 0.05,
  coefficients = TRUE
)

report_clmm(
  model,
  dv = "Testdependentvariable",
  exponentiate = "auto",
  conf_level = 0.95,
  write_to_clipboard = FALSE,
  sink_to = NULL,
  omnibus = TRUE,
  alpha = 0.05,
  coefficients = TRUE
)
```

## Arguments

- model:

  A fitted [`ordinal::clmm`](https://rdrr.io/pkg/ordinal/man/clmm.html)
  or [`ordinal::clm`](https://rdrr.io/pkg/ordinal/man/clm.html) model.

- dv:

  Name of the (ordinal) dependent variable, used in the sentence text.

- exponentiate:

  `"auto"` (default; odds ratios for the logit link, raw coefficients
  for probit, cloglog and other links) or `TRUE`/`FALSE` to force it.
  `FALSE` reports raw log-odds.

- conf_level:

  Confidence level for the intervals. Default 0.95.

- write_to_clipboard:

  Whether to copy the sentences to the clipboard.

- sink_to:

  Optional path of a `.tex` file to write the sentences to.

- omnibus:

  Logical. Report the Type III omnibus test of every model term before
  the coefficients. Default `TRUE`; needs emmeans.

- alpha:

  Significance level used for "was significant" in the sentences.
  Default 0.05.

- coefficients:

  Logical. Report one sentence per fixed-effect coefficient. Default
  `TRUE`; these are unadjusted tests, and factor coefficients are
  contrasts against the reference level, not pairwise comparisons.
  `FALSE` keeps the omnibus tests and the slopes of numeric covariates;
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  uses it and writes the pairwise sentences from its
  multiplicity-adjusted post hoc contrasts instead.

## Value

Invisibly returns the reported sentence(s) as a character vector; the
text is also emitted via
[`message()`](https://rdrr.io/r/base/message.html).

## Details

Only the location coefficients are reported: the thresholds (cut-points,
including the `threshold.1`/`spacing` parameters of equidistant
thresholds), scale effects and nominal effects are not predictor effects
on the location, so unlike
[`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
this reporter has no `include_intercept` argument. The text names the
scale and nominal effects. With scale effects, the odds ratio of a
condition differs between the ratings, so the coefficients are then on
the logit scale.

Models of
[`ordinal::clmm2()`](https://rdrr.io/pkg/ordinal/man/clmmOld.html), the
older version of `clmm()`, are refused, because their standard errors
can be far too small. In simulated ratings of 40 participants in three
conditions, with scale effects but no other effect, 62% of the tests
were significant. ordinal gave a warning for 98% of the wrong models.
Fit the same model with `clmm()`.

Fit a `clmm()` with one random intercept with `nAGQ = 20`. Without
quadrature, ordinal can return standard errors that are far too small,
so that p is 0 without any effect. `reportCLMM()` compares the standard
errors of such a model with those from quadrature and stops when they
differ by more than 25%. When the SD of the random intercepts is above
5, these standard errors are not reliable either, and all tests are
likelihood-ratio tests.

Standardize numeric predictors with
[`scale()`](https://rdrr.io/r/base/scale.html). The sections "Numeric
predictors", "Random slopes", "Data of the model" and "R squared and
ICC" of
[`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
also apply here.

## Naming

`report_clmm()` is the spelling used throughout the documentation and
the one to prefer in new code: the `report_*` / `plot_*` / `check_*`
prefixes make the API discoverable through autocomplete.

`reportCLMM()` **\[superseded\]** is the original name. Both names refer
to the same function object, so they are entirely interchangeable; the
original remains fully supported and is not scheduled for removal, and
existing scripts keep working unchanged.

## Examples

``` r
# \donttest{
if (requireNamespace("ordinal", quietly = TRUE) &&
  requireNamespace("parameters", quietly = TRUE)) {
  m <- ordinal::clmm(rating ~ temp + contact + (1 | judge), data = ordinal::wine, nAGQ = 20)
  reportCLMM(m, dv = "wine rating")
}
#> A cumulative link mixed model (logit link) was fitted for wine rating. Model terms were tested with Type III Wald $\chi^2$ tests. Coefficients are reported as odds ratios (OR) and are unadjusted treatment contrasts against each factor's reference level. Odds ratios above 1 indicate higher odds of a higher rating.
#> The main effect of \textit{temp} on wine rating was significant ($\chi^2(1) = 26.47$, \pminor{.001}).
#> The main effect of \textit{contact} on wine rating was significant ($\chi^2(1) = 12.81$, \pminor{.001}).
#> The contrast \textit{warm} vs.\ \textit{cold} of \textit{temp} on wine rating was significant ($OR = 21.37$, 95\% CI $[6.66, 68.60]$, $z = 5.15$, \pminor{.001}).
#> The contrast \textit{yes} vs.\ \textit{no} of \textit{contact} on wine rating was significant ($OR = 6.26$, 95\% CI $[2.29, 17.07]$, $z = 3.58$, \pminor{.001}).
#> The model was based on 72 observations from 9 levels of \textit{judge}.
#> The model had marginal $R^2$ = .41 and conditional $R^2$ = .58 (Nakagawa's method) and an adjusted intraclass correlation of .28.
#> The random effects had SD Intercept (judge) = 1.13.
# }
```
