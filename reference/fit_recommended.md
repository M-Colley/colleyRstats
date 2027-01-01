# Fit the model that the data call for, and report it

Runs
[`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
to choose an analysis, then actually fits it: coerces the outcome and
predictors into the classes that model family needs, builds the
random-effect structure for a repeated-measures design, fits, computes
post-hoc contrasts with the matching machinery, and produces the
APA/LaTeX sentence via this package's reporter for that model family.

## Usage

``` r
fit_recommended(
  data,
  outcome,
  predictors = NULL,
  cluster = NULL,
  design = c("auto", "between", "within"),
  outcome_type = c("auto", "continuous", "ordinal", "binary", "count", "nominal"),
  ordinal_max_levels = 11L,
  interaction = TRUE,
  contrasts = TRUE,
  adjust = "holm",
  sink_to = NULL,
  verbose = TRUE,
  factors = NULL,
  random_slopes = NULL,
  alpha = 0.05,
  selection = c("prespecified", "pretest"),
  rm_method = c("anova", "lmm"),
  art_error = c("strata", "mixed"),
  re_reduction = c("stepwise", "legacy"),
  omnibus_test = c("Wald", "LRT"),
  equivalence_bounds = NULL
)
```

## Arguments

- data:

  The data frame. Column names can contain any character. The model is
  fitted on syntactic versions of names such as `Time (s)` or `estimate`
  (a column of the emmeans tables). `$model` shows these versions, and
  `$emmeans` shows them for names that emmeans uses itself. All other
  results have the names of the data.

- outcome:

  The dependent variable (column name as string).

- predictors:

  Character vector of independent variable column names. Each column
  needs at least two different values. A time difference keeps its unit,
  and dates count from the first one, in days or seconds.

- cluster:

  Optional column identifying the subject or cluster for
  repeated-measures data – the random-effect grouping factor.

- design:

  One of `"auto"` (default; clustered when some `cluster` has several
  rows), `"between"`, or `"within"`.

- outcome_type:

  `"auto"` (default; use
  [`classify_outcome()`](https://m-colley.github.io/colleyRstats/reference/classify_outcome.md))
  or an explicit `"continuous"`, `"ordinal"`, `"binary"`, `"count"`,
  `"nominal"` to override the classification. Pass it when the automatic
  choice is wrong – a 1-7 Likert item and a small count are genuinely
  ambiguous from the data alone.

- ordinal_max_levels:

  Passed to
  [`classify_outcome()`](https://m-colley.github.io/colleyRstats/reference/classify_outcome.md).
  Default 11.

- interaction:

  Logical. With more than one predictor, fit the full factorial model
  (`TRUE`, default) or main effects only (`FALSE`). The aligned rank
  transform always needs the full model, so `FALSE` is refused on that
  route. A design without observations in one of the cells is refused
  with `TRUE`, because its main effects are not defined in a model with
  interactions.

- contrasts:

  Logical. Compute post-hoc contrasts between the levels of the
  categorical predictors. Default `TRUE`.

- adjust:

  Multiplicity adjustment for those contrasts, passed to emmeans or
  ARTool. Default `"holm"`.

- sink_to:

  Optional path of a `.tex` file; the methods sentence and the result
  sentence are written there (LaTeX-escaped) so a manuscript can
  `\input{}` them.

- verbose:

  Logical. If `TRUE` (default), report every coercion, the model being
  fitted, and every simplification of the random effects.

- factors:

  Optional character vector naming the numeric predictors that are
  categorical (condition codes); see
  [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md).
  `NULL` (default) decides from the data, and every resulting coercion
  is announced.

- random_slopes:

  Optional character vector of by-cluster random-slope predictor names;
  `NULL` selects slopes from the design and `character(0)` requests
  random intercepts only. See
  [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md).

- alpha:

  Significance level used in the result sentences ("was significant")
  and to decide which interactions get simple-effect follow-ups. Default
  0.05. The ART and nparLD reporters
  ([`reportART()`](https://m-colley.github.io/colleyRstats/reference/reportART.md),
  [`reportNparLD()`](https://m-colley.github.io/colleyRstats/reference/reportNparLD.md))
  have their own fixed level.

- selection:

  `"prespecified"` (default) chooses the analysis of a continuous
  outcome from the measurement scale and the design only (Welch's test
  for independent groups, Type III HC3 tests for factorial
  between-subjects designs, a linear mixed model or repeated-measures
  ANOVA for clustered data); no rank-based test is chosen, and the
  Shapiro-Wilk and Brown-Forsythe results are stored in
  `recommendation$assumptions` as diagnostics only. `"pretest"`
  reproduces the routing of colleyRstats 0.3.2 and earlier (a residual
  Shapiro-Wilk test chooses between parametric and rank-based tests).
  Known problem of `"pretest"`: normal but heteroscedastic data are
  routed to rank tests, which do not protect against unequal variances.
  See
  [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md).

- rm_method:

  `"anova"` (default): a complete repeated-measures design (within
  factors only, or mixed with between-subjects factors) with a
  continuous outcome, one value per participant and within cell, and
  either a within factor with more than two levels or several within
  factors is analysed with a repeated-measures ANOVA
  ([`afex::aov_car()`](https://rdrr.io/pkg/afex/man/aov_car.html),
  `Error(id/(W1*W2))`, Greenhouse-Geisser corrected degrees of freedom,
  generalized eta squared) and post hoc contrasts from `emmeans` with
  `model = "multivariate"` (a separate error term per contrast). `"lmm"`
  fits the 0.3.2 model, `lmer(y ~ cond + (1 | id))`, which assumes
  compound symmetry. A main-effects-only model (`interaction = FALSE`)
  is always a mixed model. See
  [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md).

- art_error:

  Error term of the aligned rank transform in a complete
  repeated-measures design with one value per participant and within
  cell: `"strata"` (default, `Error(id/(W1*W2))` over the within
  factors) or `"mixed"` (the 0.3.2 random intercept `(1 | id)`). The
  result sentences name the error term.

- re_reduction:

  How the random-effects structure of a mixed model is reduced when the
  full structure fails. `"stepwise"` (default) fits the full structure
  with correlated random slopes first. Each fit of an lme4 model that is
  singular, almost singular or does not converge is repeated with two
  other optimizers, and the converged fit with the highest likelihood is
  used. A singular fit is preferred to another one with the same
  likelihood. If the full structure is still singular or does not
  converge, uncorrelated variance components replace the random slopes.
  For a factor this is a random intercept per combination of cluster and
  level, e.g. `(1 | id) + (1 | id:a)` (complex random intercepts;
  Scandola & Tidoni, 2024). For a numeric predictor it is
  `(0 + scale(x) | id)`. With more than two levels, `(1 | id:a)` assumes
  that all differences between levels vary equally between participants
  (sphericity). A binary, count or ordinal outcome with fewer than five
  clusters per random coefficient gets these components from the start,
  because its tests with correlated slopes find effects too often.
  Components that are practically zero are then removed one at a time,
  the smallest first. The random intercept of the cluster is removed
  only when its variance is zero and another component stays. This does
  not change the model, but the standard errors of lme4 are less
  accurate with a variance of zero. Every step is recorded in
  `$random_effects_steps` and `$methods`. A fit counts as singular when
  a component of the random effects has a standard deviation below 1% of
  the residual one, or below 0.01 on the scale of the linear predictor
  in a generalized or cumulative link model. For correlated slopes this
  is the smallest principal component of their contribution to the
  linear predictor, which depends neither on the order of the factor
  levels nor on the unit of a numeric predictor. In a generalized or
  cumulative link model, correlated slopes whose random effects have a
  standard deviation above 5 count as singular, too, see "Participants
  who differ extremely". `"legacy"` is the 0.3.2 rule: full structure,
  main-effect slopes only, then intercepts only. It drops every slope
  when one variance component is degenerate, which inflates the type I
  error of the corresponding fixed effects (Barr et al., 2013).

- omnibus_test:

  Test of the terms in a model of a binary, count, ordinal or nominal
  outcome: `"Wald"` (default) or `"LRT"`. `"LRT"` gives Type III
  likelihood-ratio tests, for which the model is refitted under the null
  hypothesis of each term. This takes longer. Wald chi-square tests of
  mixed models are liberal with few clusters (Bolker et al., 2009). The
  sentences and `$methods` name the test. The tests of continuous
  outcomes do not change, and a nominal outcome without a `cluster`
  always gets likelihood-ratio tests.

- equivalence_bounds:

  `NULL` (default) or equivalence bounds in raw units of the outcome:
  one positive number (symmetric, \\\pm\Delta\\) or `c(lower, upper)`. A
  non-significant contrast cannot show that there is no effect (Lakens,
  2017); with bounds, each contrast is also tested for equivalence with
  two one-sided tests (TOST), stored in `$equivalence` and written as a
  sentence for every non-significant contrast. Contrasts from emmeans
  use `emmeans::test(side = "equivalence")` with the same `adjust`; this
  accepts one symmetric `delta` only, so asymmetric bounds there are an
  error. The Welch and Wilcoxon routes (no emmeans contrasts) use
  [`TOSTER::t_TOST()`](https://aaroncaldwell.us/TOSTERpkg/reference/t_TOST.html)
  for each pair of groups or
  [`TOSTER::wilcox_TOST()`](https://aaroncaldwell.us/TOSTERpkg/reference/wilcox_TOST.html),
  which also take asymmetric bounds. Only outcomes analysed on the raw
  scale (linear and rank-free continuous routes) are supported; the
  package TOSTER is needed for the Welch and Wilcoxon routes. Bayes
  factors are not provided.

## Value

An object of class `"colley_fit"`: a list with `recommendation` (the
[`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
object, updated to record the function, call and random effects actually
used), `formula`, `model` (the fitted object), `data` (the final
analyzed data, with model coercions and any incomplete-participant
exclusions applied), `engine`, `model_function` (the function actually
called, e.g. `"lmerTest::lmer"`), `random` (the random-effects terms
kept), `random_effects_steps` (a data frame with one row per
random-effects fit tried: `step`, `formula`, `random`, `singular`,
`converged`; `NULL` for other routes), `singular` and `converged`
(flags), `separation` (if a coefficient is infinite, the conditions with
only one outcome value or without a category of a nominal outcome; an
empty vector with the attribute `why` if the standard errors are not
valid for another reason; otherwise `NULL`), `anova` (the omnibus table:
term, df1, df2, statistic, stat_name, p, method; `NULL` for nparLD,
whose tests are in `model` and `text`), `emmeans` (a named list of the
estimated marginal means grids) and `contrasts` (a data frame with one
row per comparison: `term`, `by`, `contrast`, `level1` and `level2` (the
two levels compared, named as in the data), `estimate`, `scale`, `SE`,
`df`, confidence limits, `statistic`, `p.value`, `adjust`, `ci_adjust`
for emmeans contrasts and Welch t-tests, `r_rb`, `r_rb_low`, `r_rb_high`
for ART-C contrasts, `test` (`"LRT"`) if likelihood-ratio tests replace
Wald tests, `note` and `averaged`, see "Post-hoc contrasts"; or `NULL`),
`equivalence` (a data frame with one row per equivalence test, or
`NULL`), `proportional_odds` (for cumulative link models: `note`, the
tables `nominal` and `scale`, and `violated`, which is `NA` when no test
was significant and at least one could not be computed), `warnings`
(those of the fitting functions), `methods` (plain text), `methods_tex`
(LaTeX-escaped), `text` (result sentences, LaTeX), and `sentences`
(`methods_tex` and `text`, in manuscript order – what `sink_to` writes).
A `print` method summarises it.

## Details

The point is that the test you justify in the methods section and the
model you actually ran are produced by the same call, from the same
data, and therefore cannot drift apart – the failure mode of a pipeline
where
[`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
prints advice that someone then re-types by hand.

## What it can fit

Cumulative link models with and without random effects (ordinal),
generalized and linear mixed models (lme4, lmerTest, glmmTMB for
negative-binomial counts), Poisson, negative-binomial (MASS) and
logistic GLMs, Type III factorial ANOVA (afex, or car),
heteroscedasticity-robust (HC3) factorial ANOVA (car), the aligned rank
transform (ARTool), rank-based repeated measures (nparLD), multinomial
regression (nnet) and its mixed counterpart (glmmTMB), and the classical
one-way ANOVA / Welch / Kruskal-Wallis / Wilcoxon tests. Model packages
live in `Suggests`: a branch you use needs its package installed, and
says which one if it is not.

## Random effects

A repeated-measures model starts from the maximal random-effects
structure the design supports (Barr et al., 2013): by-cluster random
slopes for every within-cluster factor with repeated rows per cluster
and level, numeric covariates with enough repeated observations to
estimate a slope, and the interaction slope when there are several
trials per cluster and cell. For a binary or nominal outcome with one
answer per cell, a slope needs at least three answers per level. The
slopes of a binary, count or ordinal outcome are uncorrelated when there
are fewer than five clusters per random coefficient, e.g. fewer than 20
participants with four conditions. Such a model assumes that the effects
of all conditions vary equally between participants. In simulated counts
with 24 participants, six conditions and no effect on average, 7% of the
tests were significant when this was true. It was 12% when the largest
standard deviation of these effects was 3 times the smallest one, and
15% to 24% when it was 20 times the smallest one. Correlated slopes did
not have lower rates.

When a fit is singular or does not converge, the structure is simplified
step by step down to random intercepts; what was dropped, and why, is
announced and written into `$methods`. A singular final fit is flagged
in `$singular`.

## Numeric predictors

Mixed, ordinal and multinomial models are fitted by numerical
optimization. They get each numeric predictor as `scale(x)`, so that its
unit does not decide whether the model converges. The coefficients of
`$model` are therefore per standard deviation. The result sentences give
each slope per unit of the data. With interactions, they name the levels
and means of the other predictors at which the slope was computed. The
test of a factor is taken at the mean of the numeric predictors.
`re_reduction = "legacy"` fits the numeric predictors of mixed models as
they are.

## Post-hoc contrasts

Each categorical predictor gets its own family of pairwise comparisons
of its marginal means (averaged over the other factors), adjusted with
`adjust` within that family. Simple effects – one factor compared within
each level of the others – are added only for interactions that are in
the model and significant in the Type III omnibus test.

A comparison that averages over a variable with which the factor
interacts significantly describes no existing condition. If there are
simple effects with more variables held constant, `$contrasts$note`
flags the comparison and it is not written out. Otherwise the sentence
names what it averages over, e.g. "(at b = b1, averaged over c)".
Numeric predictors are held at their mean.

Welch's ANOVA is followed up with pairwise Welch t-tests
([`stats::t.test()`](https://rdrr.io/r/stats/t.test.html)), which do not
assume equal variances either, and the Kruskal-Wallis test with Dunn's
test
([`FSA::dunnTest()`](https://fishr-core-team.github.io/FSA/reference/dunnTest.html)).
Both take the corrections of
[`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html) and use
Holm for any other. A test of two groups is the comparison itself, so it
has no `$contrasts`.

Every contrast is written out as a result sentence for the mixed models,
the ANOVA routes (`aov`, `afex`, HC3, Welch and repeated-measures
ANOVA), the Kruskal-Wallis test and the aligned rank transform. The
sentences name the adjustment of the p-value and of the confidence
interval; emmeans cannot invert step-down adjustments such as Holm into
intervals and Bonferroni-adjusts those intervals. ART-C contrasts are
differences in aligned ranks, so their sentences give the t test and a
rank-biserial correlation with a two-sided 95% CI on the raw outcome
instead of the estimate. A correlation of 1 or -1 has no interval. When
the omnibus ART uses `Error()` strata, main-effect ART-C contrasts use
those strata (each within effect against its own error term), and simple
effects come from the random-intercept ART model: ART-C on the strata
model cannot estimate cell comparisons across between-subjects levels,
and ARTool up to 0.11.2 returns invalid cell contrasts for it.

## Conditions in which all values are equal

Welch's test and the HC3 tests have a limit when the variance of one
group goes to zero, e.g. because nobody made an error there. They are
computed with a tiny variance in this group, and `$methods` says so. For
two groups the result is the one of
[`stats::t.test()`](https://rdrr.io/r/stats/t.test.html). Every group
needs at least two observations. The comparison of two groups with the
same single value has p = 1. Two groups with different single values
have no test: their comparison is `NA`, and an omnibus test that depends
on such a comparison is an error. In a repeated-measures ANOVA, two
conditions have no test when their difference is the same for all
participants.

In a model of a binary, count or ordinal outcome, a coefficient is
infinite when a condition has only the lowest or only the highest value
(separation). A Wald test is then not significant, however large the
effect is (Hauck & Donner, 1977). All tests of such a model are
likelihood-ratio tests, and `$methods` names the condition. An infinite
ratio is `Inf` or 0 in `$contrasts` and has no confidence interval. With
fewer than 10 successes or fewer than 10 failures, these tests can find
effects too often, and `$methods` says so. In simulated data of two
factors without an effect, 25% of the tests of the main effects were
significant with 3 or 4 successes, and 10% with 5 to 8. For a nominal
outcome with a `cluster`, it was 11% to 15% with 3 to 14 answers in the
rarest category, and 29% when this category never occurred in a
condition. Without a cluster, it was 10% with fewer than five such
answers per coefficient, and 7% with more. Combine rare categories if
this makes sense for your question.

In a model with interactions, a main effect is an average over all
conditions. When all levels of the factor have the same single value in
one condition, their difference is not defined there, so this main
effect has no test (`NA`), and a warning says so. The slope of a numeric
predictor is not defined in such a condition, either. Use
`interaction = FALSE` or leave this condition out. The interaction is
tested with the other conditions and has fewer degrees of freedom. The
same happens in a model of a nominal outcome when a category never
occurs in a condition.

## Quadrature

The likelihood of a mixed model for a binary, count or ordinal outcome
is an integral over the random effects. The default of the fitting
functions is the Laplace approximation, which is far off when a
participant has few binary answers. A model with one random intercept in
[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) or
[`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) is fitted
with adaptive Gauss-Hermite quadrature: `nAGQ = 20`, or 50 when the SD
of the random intercepts is above 5. These functions have no quadrature
for several random effects, and
[`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html) has
none at all.

The optimizer for
[`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) is `bobyqa`.
The default of lme4 often stops below the maximum of the likelihood
without a message. In simulated yes/no data with several random effects,
this changed p-values by up to .065. The tolerance is
`tolPwrss = 1e-10`. With the default, lme4 can return standard errors
that are far too small, in 2 of 1460 simulated models.

## Participants who differ extremely

Some participants give almost the same answer in all trials of a
condition. The random effects of a model for yes/no answers or ratings
then have a very large SD, and its p-values can be far too small.
`fit_recommended()` compares one value per cluster and combination of
the predictors instead: the share of successes, the mean rating or the
mean count. A warning and `$methods` say so, and
`recommendation$outcome_type` is `"continuous"`. In simulated data
without an effect, 3% to 5% of these tests were significant. With the
mixed model, it was up to 83%.

This happens when a model with several random terms has an SD above 10
(ratings: above 5) on the scale of the linear predictor, or a model with
one random intercept an SD above 20. It also happens when a model cannot
be estimated with one of its random terms, although no variance is zero.

With one random intercept and an SD above 5, the standard errors of
[`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) are not
reliable. All tests of such a model are likelihood-ratio tests, and its
estimates have no confidence interval.

With few trials per condition, a model with correlated random slopes can
have a huge SD and p-values that are far too small. Above 5,
uncorrelated components replace the slopes, e.g.
`(1 | id) + (1 | id:cond)`. In simulated yes/no data with 2 or 3 trials
and an effect that differs much between participants, but is zero on
average, 16% of the tests with correlated slopes were significant, and
5% of those with uncorrelated components.

## Nominal outcomes

A multinomial model compares each category with a reference category,
and the test of a predictor covers all of these comparisons. Independent
observations get Type III likelihood-ratio tests. An outcome with two
categories is binary.

When the only predictor is a condition that varies within participants,
a permutation test compares the answers of each participant. With one
answer per condition, this is the generalized Cochran-Mantel-Haenszel
test
([`coin::cmh_test()`](https://rdrr.io/pkg/coin/man/ContingencyTests.html);
Agresti, 2013). With several answers, the same test compares the shares
of the answers
([`coin::independence_test()`](https://rdrr.io/pkg/coin/man/IndependenceTest.html);
Hothorn et al., 2006). The p-value comes from 99,999 random permutations
with a fixed seed. Participants who always give the same answer or who
have only one condition have no information about the effect.

In simulations with 16 participants, three conditions and no effect, 5%
of these tests were significant. With one answer per condition, it was
16% for a mixed model. The conditions should have similar numbers of
answers: with 1, 10 and 10 answers, 7% to 9% of the tests were
significant. `random_slopes` requests the mixed model, with random
intercepts per participant (`character(0)`) and also per participant and
condition (the name of the predictor).

All other designs with a `cluster` get a mixed model. With one answer
per combination of conditions, it often cannot be estimated: the SD of a
random effect becomes larger than 20. Its likelihood-ratio tests are
missing then, and a warning says so. Test one predictor at a time, or
combine predictors that vary within participants, e.g. with
`interaction(data$a, data$b)`.

The mixed model has independent random effects for each category: an
intercept per cluster and, when trials repeat, one per cluster and
condition, e.g. `(1 | id) + (1 | id:cond)`. A numeric predictor gets an
uncorrelated random slope.
[`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html)
fits it with REML as the equivalent Poisson model of the number of rows
with each category (Chen & Kuo, 2001), and `$model` is this Poisson
model. Its tests are the Type III Wald tests of the interactions with
the outcome. They do not depend on the choice of the reference category.
Likelihood-ratio tests (`omnibus_test = "LRT"`) use maximum likelihood.
Pairwise contrasts are not computed.

## References

Agresti, A. (2013). *Categorical data analysis* (3rd ed.). Wiley.

Barr, D. J., Levy, R., Scheepers, C., & Tily, H. J. (2013). Random
effects structure for confirmatory hypothesis testing: Keep it maximal.
*Journal of Memory and Language, 68*(3), 255–278.

Bates, D., Kliegl, R., Vasishth, S., & Baayen, H. (2015). Parsimonious
mixed models.
[doi:10.48550/arXiv.1506.04967](https://doi.org/10.48550/arXiv.1506.04967)

Chen, Z., & Kuo, L. (2001). A note on the estimation of the multinomial
logit model with random effects. *The American Statistician, 55*(2),
89–95.
[doi:10.1198/000313001750358545](https://doi.org/10.1198/000313001750358545)

Hauck, W. W., & Donner, A. (1977). Wald's test as applied to hypotheses
in logit analysis. *Journal of the American Statistical Association,
72*(360a), 851–853.
[doi:10.1080/01621459.1977.10479969](https://doi.org/10.1080/01621459.1977.10479969)

Hothorn, T., Hornik, K., van de Wiel, M. A., & Zeileis, A. (2006). A
Lego system for conditional inference. *The American Statistician,
60*(3), 257–263.
[doi:10.1198/000313006X118430](https://doi.org/10.1198/000313006X118430)

Matuschek, H., Kliegl, R., Vasishth, S., Baayen, H., & Bates, D. (2017).
Balancing Type I error and power in linear mixed models. *Journal of
Memory and Language, 94*, 305–315.

Scandola, M., & Tidoni, E. (2024). Reliability and feasibility of linear
mixed models in fully crossed experimental designs. *Advances in Methods
and Practices in Psychological Science, 7*(1).
[doi:10.1177/25152459231214454](https://doi.org/10.1177/25152459231214454)

## See also

[`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
for the choice alone,
[`plot_fit()`](https://m-colley.github.io/colleyRstats/reference/plot_fit.md)
for a figure using this model's tests,
[`analyze_and_report()`](https://m-colley.github.io/colleyRstats/reference/analyze_and_report.md)
for the figure-plus-sentence path through ggstatsplot.

## Examples

``` r
# \donttest{
set.seed(1)
d <- data.frame(
  id = factor(rep(1:20, each = 3)),
  cond = factor(rep(c("A", "B", "C"), times = 20)),
  score = rnorm(60)
)
if (requireNamespace("lme4", quietly = TRUE)) {
  fit <- fit_recommended(d, outcome = "score", predictors = "cond", cluster = "id")
  fit
}
#> Fitted: Repeated-measures ANOVA (Greenhouse-Geisser corrected) -- afex::aov_car(score ~ cond + Error(id/(cond)), data = your_data, type = 3, anova_table = list(correction = "GG", es = "ges"))
#> <colleyRstats fitted analysis>
#>   Outcome     : score (continuous)
#>   Model       : Repeated-measures ANOVA (Greenhouse-Geisser corrected) [afex_rm]
#>   Fitted with : afex::aov_car(score ~ cond + Error(id/(cond)), data = your_data, type = 3, anova_table = list(correction = "GG", es = "ges"))
#>   Contrasts   : 3 comparison(s) in $contrasts
#>   Reported as :
#>     A repeated-measures ANOVA with Greenhouse--Geisser corrected degrees of freedom was fitted for score.
#>     The main effect of \textit{cond} on score was not significant (\F{1.84}{34.93}{0.20}, \p{.805}, $\varepsilon_{\mathrm{GG}}$ = .92, approximate $\eta_{p}^{2}$ = .01, 95\% CI: [.00, .11], $\eta_{G}^{2}$ = .01, 95\% CI: [.00, .08]).
#>     The contrast \textit{A} vs.\ \textit{B} of \textit{cond} on score was not significant ($b = -0.05$, Bonferroni-adjusted 95\% CI $[-0.67, 0.56]$, $t(19) = -0.23$, \padj{1.000}, Holm-adjusted).
#>     The contrast \textit{A} vs.\ \textit{C} of \textit{cond} on score was not significant ($b = 0.12$, Bonferroni-adjusted 95\% CI $[-0.68, 0.91]$, $t(19) = 0.38$, \padj{1.000}, Holm-adjusted).
#>     The contrast \textit{B} vs.\ \textit{C} of \textit{cond} on score was not significant ($b = 0.17$, Bonferroni-adjusted 95\% CI $[-0.60, 0.94]$, $t(19) = 0.58$, \padj{1.000}, Holm-adjusted).
#> 
#> Omnibus tests:
#>  term  df1   df2 statistic     p
#>  cond 1.84 34.93  F = 0.20 0.805
#> 
#> Anova Table (Type 3 tests)
#> 
#> Response: score
#>   Effect          df  MSE    F  ges p.value
#> 1   cond 1.84, 34.93 0.85 0.20 .007    .805
#> ---
#> Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘+’ 0.1 ‘ ’ 1
#> 
#> Sphericity correction method: GG 
# }
```
