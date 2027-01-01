# Report a (generalized) linear mixed model in LaTeX/APA style

Turns a fitted mixed model into ready-to-paste manuscript sentences:
first a Type III omnibus test per model term (main effects and
interactions), then one sentence per fixed-effect coefficient with its
estimate (or odds / incidence-rate ratio), confidence interval, test
statistic and p-value. Works with linear mixed models
([`lme4::lmer`](https://rdrr.io/pkg/lme4/man/lmer.html),
[`lmerTest::lmer`](https://rdrr.io/pkg/lmerTest/man/lmer.html)),
generalized linear mixed models
([`lme4::glmer`](https://rdrr.io/pkg/lme4/man/glmer.html),
[`glmmTMB::glmmTMB`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html)) and,
for convenience, ordinary `lm`, `glm` and
[`MASS::glm.nb`](https://rdrr.io/pkg/MASS/man/glm.nb.html) fits.

## Usage

``` r
reportGLMM(
  model,
  dv = "Testdependentvariable",
  exponentiate = "auto",
  include_intercept = FALSE,
  conf_level = 0.95,
  write_to_clipboard = FALSE,
  sink_to = NULL,
  omnibus = TRUE,
  alpha = 0.05,
  coefficients = TRUE
)

report_glmm(
  model,
  dv = "Testdependentvariable",
  exponentiate = "auto",
  include_intercept = FALSE,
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

  A fitted model (`lmer`, `glmer`, `glmmTMB`, `lm`, `aov` without
  `Error()`, `glm`, or `glm.nb`). Other classes give a warning.

- dv:

  Name of the dependent variable, used in the sentence text.

- exponentiate:

  `"auto"` (default; exponentiate for logit-link binomial and log-link
  count families), or `TRUE`/`FALSE` to force it.

- include_intercept:

  Whether to also report the intercept. Default `FALSE`.

- conf_level:

  Confidence level for the intervals. Default 0.95.

- write_to_clipboard:

  Whether to copy the sentences to the clipboard.

- sink_to:

  Optional path of a `.tex` file to write the sentences to, so a
  manuscript can `\input{}` them.

- omnibus:

  Logical. Report the Type III omnibus test of every model term before
  the coefficients. Default `TRUE`; needs lmerTest (linear mixed models)
  or emmeans (all other models).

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

**Omnibus tests.** With treatment (dummy) coding – R's default – a
coefficient such as `aa2` in `y ~ a * b` is the a2 - a1 difference *at
the reference level of b*, not "the effect of a", and a factor with
three or more levels has no single coefficient at all. The omnibus tests
answer the questions a results section asks: for linear mixed models,
lmerTest's Type III \\F\\-tests with Satterthwaite's degrees of freedom;
for all other models,
[`emmeans::joint_tests()`](https://rvlenth.github.io/emmeans/reference/joint_tests.html)
(Type III Wald \\F\\ for `lm`, Wald \\\chi^2\\ otherwise). Both are
independent of the contrast coding. A numeric predictor with a curved
effect (`poly(x, 2)`, `x + I(x^2)`, a spline) has one test for all of
its coefficients. The coefficient sentences that follow are labelled as
what they are, e.g. "the contrast a2 vs. a1 of a (at b = b1)", "the
slope of age (at cond = A)". Wald tests are not valid when a condition
of a model for a binary, count or ordinal outcome has only the lowest or
only the highest value. All tests are then likelihood-ratio tests, and
the text says why; see "Conditions in which all values are equal" in
[`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md).
The reports stop for a model with a factor and without an intercept,
such as `y ~ 0 + a`. Its tests compare each level with zero.

**Data of the model.** Other packages read the data of a model again
from the object that its call names. The reports use the data of the fit
when this object has changed, is gone, or belongs to another analysis.
They stop when a test needs the values of a predictor in a function,
such as `log(age)`, and these values are gone.

**Quadrature.** Fit a `glmer()` with one random intercept and few
observations per participant with `nAGQ = 20`. The default of lme4, the
Laplace approximation of the likelihood, is far off for few binary
observations. Likelihood-ratio tests use quadrature for such a model in
any case. A warning says when the Wald tests of a model without
quadrature are not valid, because participants differ too much. With
`nAGQ = 0`, the estimates of `glmer()` are not those with the highest
likelihood. The reports stop when they differ from the right ones as
described in the next paragraph.

**Numeric predictors.** Standardize them with
[`scale()`](https://rdrr.io/r/base/scale.html) before you fit a
generalized mixed model. `glmer()`, `glmmTMB()` and
[`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) have
numerical errors when a predictor has very large values, very small
values, or a mean far from zero. Examples are times in milliseconds and
a year. In 1000 simulated data sets without an effect (20 participants,
the years 2016 to 2025), 74% of the Wald tests of `year` in a logistic
`glmer()` were significant, and 4% of those of `scale(year)`. The
reports check such models with a second calculation. They stop when an
estimate is wrong by a quarter of its standard error, or a standard
error by 25%. A warning says when no check is possible. The reports also
stop for models with `autoscale = TRUE`, because lme4 2.1-0 does not
convert all results into the units of the data.

**Unit of the outcome.** `glmmTMB()` can stop before the maximum of the
likelihood when the standard deviation of a continuous outcome is far
from 1. In 1000 simulated data sets of times in milliseconds without an
effect (20 participants with an SD of 150, residual SD 250), the
estimated SD of the participants was almost zero in 18% of the linear
models, and in 58% with `REML = TRUE`. In these models, 30% of the tests
of a condition between participants were significant. `reportGLMM()`
stops for such models. Use seconds, or
[`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html).

**Random slopes.** Standardize the predictor of a random slope in a
linear mixed model, too. In `(year | id)`, the intercept describes the
year 0. Its variance is huge, and its correlation with the slope is
almost -1. [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) and
`glmmTMB()` with `REML = TRUE` often stop before the maximum of the
likelihood then. In 1000 simulated data sets without an effect on
average, 17% of the tests of `year` were significant with `lmer()`, and
5% of those of `scale(year)`. The reports fit the same model with
standardized predictors. They stop when its log-likelihood is more than
0.1 higher, or when its results differ as described above. When the
variance of a random slope is almost zero, or a correlation almost 1,
the standard errors of `glmer()` and `glmmTMB()` can be wrong, and
`glmer()` can stop at a local maximum of the likelihood. `reportGLMM()`
stops for such a model when its results are wrong. Simplify the random
effects then, as
[`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
does.

**Response times.** For a `glmer()` with an estimated dispersion, such
as a Gamma model of response times, lme4 2.1-0 can return standard
errors that are far too small. The reasons are an identity link and
times in milliseconds, a numeric predictor as described above, a random
effect without variance, 10,000 or more observations, and the settings
`nAGQ = 0` and `calc.derivs = FALSE`. In simulated times in milliseconds
without an effect and with an identity link, 12% of the Wald tests of
Gamma models and 32% of those of inverse Gaussian models were
significant. `reportGLMM()` uses the standard errors for known variances
of the random effects then (3% and 5%), and a warning and the text say
so.

**R squared and ICC.** The variances of the fixed effects and of the
residuals come from insight (Nakagawa et al., 2017). The variance of the
random effects is its mean over the observations (Johnson, 2014), also
for random slopes and autocorrelated trials. The residual variance of a
model of proportions is that of one trial, so the same model of single
trials has the same values. R squared and the ICC are left out with a
message for beta-binomial models, and when the residual variance differs
between observations, as with `weights` in `lmer()` or a formula for the
dispersion. They are also left out when insight 1.8.0 has no valid
residual variance for the family and link of the model. Examples are an
identity or inverse link of a Gamma model, the inverse Gaussian family,
`nbinom1()`, and the zeros in a model of a continuous outcome. The
values would depend on the unit of the outcome or differ much from the
variance of simulated values.

**Settings of `glmer()`.** With the defaults of lme4, the fit can stop
below the maximum of the likelihood, and the standard errors can be far
too small, both without a message. `reportGLMM()` stops when such
standard errors are more than 25% off. Use
`control = glmerControl(optimizer = "bobyqa", tolPwrss = 1e-10)`.

**Degrees of freedom.** Coefficient \\t\\-tests of linear mixed models
use Satterthwaite's degrees of freedom (lmerTest; the asymptotic normal
approximation when it is not installed), and the sentence says so –
never the residual degrees of freedom.

**Effect labels.** Coefficients are exponentiated automatically only
where the ratio has a name: odds ratios (OR) for a logit link, risk
ratios (RR) for a binomial log link, incidence-rate ratios (IRR) for a
log-link count family (Poisson, negative binomial). Other links (probit,
cloglog, identity) report the raw coefficient and name the link. Only
the conditional-mean (location) coefficients are reported:
zero-inflation, dispersion and scale parameters are not predictor
effects on the mean.

The reported statistics rely on the parameters package. The LaTeX output
uses the `\p`/`\pminor` and `\F` macros from
[`latex_preamble()`](https://m-colley.github.io/colleyRstats/reference/latex_preamble.md).

## Naming

`report_glmm()` is the spelling used throughout the documentation and
the one to prefer in new code: the `report_*` / `plot_*` / `check_*`
prefixes make the API discoverable through autocomplete.

`reportGLMM()` **\[superseded\]** is the original name. Both names refer
to the same function object, so they are entirely interchangeable; the
original remains fully supported and is not scheduled for removal, and
existing scripts keep working unchanged.

## References

Johnson, P. C. D. (2014). Extension of Nakagawa & Schielzeth's R2GLMM to
random slopes models. *Methods in Ecology and Evolution*, 5(9), 944–946.
[doi:10.1111/2041-210X.12225](https://doi.org/10.1111/2041-210X.12225)

Nakagawa, S., Johnson, P. C. D., & Schielzeth, H. (2017). The
coefficient of determination R2 and intra-class correlation coefficient
from generalized linear mixed-effects models revisited and expanded.
*Journal of the Royal Society Interface*, 14(134), 20170213.
[doi:10.1098/rsif.2017.0213](https://doi.org/10.1098/rsif.2017.0213)

## Examples

``` r
# \donttest{
if (requireNamespace("lme4", quietly = TRUE) &&
  requireNamespace("parameters", quietly = TRUE)) {
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  reportGLMM(m, dv = "reaction time")
}
#> A linear mixed model was fitted for reaction time. Model terms were tested with Type III $F$-tests and coefficients with $t$-tests, using Satterthwaite's degrees of freedom.
#> The main effect of \textit{Days} on reaction time was significant (\F{1}{161}{169.40}, \pminor{.001}, approximate $\eta_{p}^{2}$ = .51, 95\% CI: [.41, .60]).
#> The slope of \textit{Days} on reaction time was significant ($b = 10.47$, 95\% CI $[8.88, 12.06]$, $t(161) = 13.02$, \pminor{.001}).
#> The model was based on 180 observations from 18 levels of \textit{Subject}.
#> The model had marginal $R^2$ = .28 and conditional $R^2$ = .70 (Nakagawa's method) and an adjusted intraclass correlation of .59.
#> The random effects had SD Intercept (Subject) = 37.12; SD of the residuals = 30.99.
# }
```
