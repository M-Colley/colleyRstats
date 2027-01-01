# Recommend a principled analysis for one outcome

Works out, from the data alone, which statistical model is appropriate
for a given outcome and set of predictors, and – crucially – *why*. The
decision follows a transparent three-question tree:

1.  **What is the outcome's measurement scale?** (via
    [`classify_outcome()`](https://m-colley.github.io/colleyRstats/reference/classify_outcome.md):
    continuous, ordinal, binary, count, nominal.) This fixes the model
    family. A count is checked for over-dispersion: with the Pearson
    \\\chi^2\\ statistic for independent observations
    ([`performance::check_overdispersion()`](https://easystats.github.io/performance/reference/check_overdispersion.html)),
    and with a likelihood-ratio test of a negative-binomial against a
    Poisson model for clustered observations. The Pearson statistic
    misses the over-dispersion of clustered counts, because its degrees
    of freedom ignore the random intercepts. Both models let the effects
    of replicated conditions vary between clusters. An over-dispersed
    count is modelled as negative binomial
    (`glmmTMB::glmmTMB(family = nbinom2)` when clustered,
    [`MASS::glm.nb()`](https://rdrr.io/pkg/MASS/man/glm.nb.html)
    otherwise).

2.  **Are the observations independent or clustered?** A `cluster`
    column in which some cluster contributes several rows makes the
    design clustered, whatever `design` says: the cluster then needs a
    random effect, i.e. a *mixed* model. For a categorical predictor
    that varies within clusters and whose levels are replicated within a
    cluster, or a numeric covariate with enough repeated observations,
    by-cluster random slopes are added (Barr et al., 2013). They are
    uncorrelated for a binary, count or ordinal outcome with fewer than
    five clusters per random coefficient (Scandola & Tidoni, 2024).
    [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
    simplifies the structure when the fit is singular. For a binary or
    nominal outcome with one answer per combination of conditions, a
    random slope needs at least three answers per cluster and level.

3.  **For a continuous outcome, which test does the design call for?**
    By default (`selection = "prespecified"`) the design alone decides:
    Welch's test for independent groups, Type III HC3 tests for a
    between-subjects factorial, and a repeated-measures ANOVA or a
    linear mixed model for clustered data. A Shapiro–Wilk test on the
    residuals of the model that would be fitted (all predictors, their
    interactions and the random effects) and, for between-subjects
    designs, a Brown–Forsythe test (Levene's test centred on the median)
    across all design cells are stored as diagnostics. With
    `selection = "pretest"` these two tests decide between a parametric
    model and a rank-based alternative.

## Usage

``` r
recommend_test(
  data,
  outcome,
  predictors = NULL,
  cluster = NULL,
  design = c("auto", "between", "within"),
  outcome_type = c("auto", "continuous", "ordinal", "binary", "count", "nominal"),
  ordinal_max_levels = 11L,
  factors = NULL,
  random_slopes = NULL,
  selection = c("prespecified", "pretest"),
  rm_method = c("anova", "lmm"),
  art_error = c("strata", "mixed")
)

recommend_analysis(
  data,
  outcome,
  predictors = NULL,
  cluster = NULL,
  design = c("auto", "between", "within"),
  outcome_type = c("auto", "continuous", "ordinal", "binary", "count", "nominal"),
  ordinal_max_levels = 11L,
  factors = NULL,
  random_slopes = NULL,
  selection = c("prespecified", "pretest"),
  rm_method = c("anova", "lmm"),
  art_error = c("strata", "mixed")
)
```

## Arguments

- data:

  The data frame.

- outcome:

  The dependent variable (column name as string).

- predictors:

  Optional character vector of predictor (independent variable) column
  names. A time difference keeps its unit, and dates count from the
  first one, in days or seconds.

- cluster:

  Optional column name identifying the subject/cluster for
  repeated-measures or otherwise non-independent data (the random-effect
  grouping factor).

- design:

  One of `"auto"` (default; clustered when some `cluster` has several
  rows), `"between"`, or `"within"`. Repeated rows per cluster are
  modelled with a random effect even with `"between"` – ignoring them
  would be pseudo-replication.

- outcome_type:

  One of `"auto"` (default; use
  [`classify_outcome()`](https://m-colley.github.io/colleyRstats/reference/classify_outcome.md))
  or an explicit `"continuous"`, `"ordinal"`, `"binary"`, `"count"`,
  `"nominal"` to override the automatic classification.

- ordinal_max_levels:

  Passed to
  [`classify_outcome()`](https://m-colley.github.io/colleyRstats/reference/classify_outcome.md).
  Default 11 (covers 0-10 and 1-11 scales).

- factors:

  Optional character vector naming the numeric predictors that are
  categorical (condition codes). `NULL` (default) decides from the data:
  a numeric predictor is categorical only when it looks like codes – at
  most 10 consecutive whole numbers starting at 0 or 1, each observed at
  least twice (and for at least two clusters). Factor, character and
  logical predictors are always categorical; `factors = character(0)`
  keeps every numeric predictor numeric.

- random_slopes:

  Optional character vector of predictors to include as by-cluster
  random slopes. `NULL` (default) includes numeric covariates that vary
  within clusters with at least three observations in most clusters, and
  within-cluster factors with repeated rows per cluster and level. These
  are at least one additional row per two clusters, or per two
  combinations of cluster and level for a binary or nominal outcome. For
  such an outcome with one answer per combination of conditions, a
  factor needs at least three answers per cluster and level. Every named
  predictor must vary within `cluster`. `character(0)` requests random
  intercepts only. Unidentifiable or nonconverged structures may still
  be simplified by
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md).

- selection:

  How the test for a continuous outcome is chosen. `"prespecified"`
  (default): from the measurement scale and the design only. Independent
  groups are compared with Welch's t-test or Welch's one-way ANOVA,
  factorial between-subjects designs with Type III tests based on
  heteroscedasticity-consistent (HC3) standard errors, and clustered
  data with a linear mixed model. No rank-based test is chosen for a
  continuous outcome. The Shapiro-Wilk and Brown-Forsythe results are
  still computed and stored in `$assumptions`, as descriptive
  diagnostics that do not route the analysis. `"pretest"` reproduces the
  routing of colleyRstats 0.3.2 and earlier, so that published analyses
  stay reproducible: a residual Shapiro-Wilk test chooses between a
  parametric and a rank-based test. That procedure has a known problem:
  unequal variances make the pooled residuals non-normal, so normal but
  heteroscedastic data are routed to rank tests, which do not protect
  against unequal variances (Zimmerman, 2000; Rochon et al., 2012).
  Ordinal, count, binary and nominal outcomes are not affected.

- rm_method:

  `"anova"` (default) or `"lmm"`. For a complete repeated-measures
  design (within factors only, or a mixed design whose between-subjects
  factor levels each hold at least two participants) with a continuous
  outcome, one value per participant and within cell, and either a
  within factor with more than two levels or several within factors, the
  default is a repeated-measures ANOVA
  ([`afex::aov_car()`](https://rdrr.io/pkg/afex/man/aov_car.html) with
  `Error(id/(W1*W2))` over the within factors) with Greenhouse-Geisser
  corrected degrees of freedom and generalized eta squared; post hoc
  contrasts use a separate error term per contrast (`emmeans` with
  `model = "multivariate"`). A linear mixed model with a random
  intercept assumes compound symmetry and gives uncorrected F tests,
  which are liberal when sphericity fails (Greenhouse & Geisser, 1959),
  and pools the error strata of several within factors. Between-subjects
  effects of a mixed design are tested against the between-participant
  error, without correction. `"lmm"` reproduces the 0.3.2 model,
  `lmer(y ~ cond + (1 | id))`. Other designs are unaffected.

- art_error:

  For the aligned rank transform (reached with `selection = "pretest"`)
  in a complete repeated-measures design with one value per participant
  and within cell: `"strata"` (default) uses `Error(id/(W1*W2))` over
  the within factors, a separate error term per within effect; `"mixed"`
  uses the 0.3.2 random intercept `(1 | id)`. With a pooled random
  intercept the denominator degrees of freedom and the partial eta
  squared differ (the error strata remove the participant-by-effect
  variance).

## Value

An object of class `"colley_recommendation"` (a list) with components
including `outcome_type`, `clustered`, `design` (`"between"`,
`"within"`, `"mixed"`, or `"between (clustered)"` for between-cluster
predictors with repeated rows per cluster), `n_obs` (complete rows),
`categorical` (which predictors are categorical), `within` (which
predictors vary within clusters), `random` (the random-effect
structure), `family`, `assumptions` (normality and homogeneity results
with their test statistics), `dispersion` (for counts), `recommendation`
(human-readable label), `model_function` (the R function to call, e.g.
`"ordinal::clmm"`), `reporter` (the matching colleyRstats reporter),
`fit_call` (a ready-to-edit call as a string), `alternatives`,
`rationale`, `methods_text` (an APA-style sentence) and `methods_tex`
(the same, escaped for LaTeX). A `print` method summarises it.

## Details

The recommendation ranges over Welch tests, heteroscedasticity-robust
(HC3) ANOVA, repeated-measures ANOVA (afex), linear and generalized
linear models, cumulative link models, multinomial models, and their
mixed-model counterparts: linear mixed models (LMM), generalized linear
mixed models (GLMM, `lme4`/`glmmTMB`), cumulative link mixed models
(CLMM, `ordinal`) and multinomial mixed models (fitted with `glmmTMB` as
the equivalent Poisson model; Chen & Kuo, 2001). A nominal outcome with
one categorical predictor that varies within clusters gets a permutation
test (coin), unless `random_slopes` is given. `selection = "pretest"`
adds ordinary ANOVA (Type III sums of squares for factorial designs) and
the rank-based methods (Kruskal–Wallis with Dunn's test, Wilcoxon, the
Aligned Rank Transform, nparLD). Only models that can actually be fitted
to the design are recommended: continuous covariates take the (mixed)
regression route, because ART and nparLD accept only categorical
predictors; ART is used only for all-factor full-factorial models;
nparLD only for a single within-subject factor.

## Naming

`recommend_test()` is the canonical name. `recommend_analysis()` is an
alias for the same function object, kept for backward compatibility.

## References

Barr, D. J., Levy, R., Scheepers, C., & Tily, H. J. (2013). Random
effects structure for confirmatory hypothesis testing: Keep it maximal.
*Journal of Memory and Language, 68*(3), 255–278.

Chen, Z., & Kuo, L. (2001). A note on the estimation of the multinomial
logit model with random effects. *The American Statistician, 55*(2),
89–95.
[doi:10.1198/000313001750358545](https://doi.org/10.1198/000313001750358545)

Delacre, M., Lakens, D., & Leys, C. (2017). Why psychologists should by
default use Welch's t-test instead of Student's t-test. *International
Review of Social Psychology, 30*(1), 92–101.

Rochon, J., Gondan, M., & Kieser, M. (2012). To test or not to test:
Preliminary assessment of normality when comparing two independent
samples. *BMC Medical Research Methodology, 12*, 81.

Scandola, M., & Tidoni, E. (2024). Reliability and feasibility of linear
mixed models in fully crossed experimental designs. *Advances in Methods
and Practices in Psychological Science, 7*(1).
[doi:10.1177/25152459231214454](https://doi.org/10.1177/25152459231214454)

## Examples

``` r
set.seed(1)
d <- data.frame(
  id    = factor(rep(1:20, each = 3)),
  cond  = factor(rep(c("A", "B", "C"), times = 20)),
  score = rnorm(60),
  rating = factor(sample(1:5, 60, TRUE), ordered = TRUE)
)
# Ordinal outcome measured repeatedly within subject -> CLMM
recommend_test(d, outcome = "rating", predictors = "cond", cluster = "id")
#> <colleyRstats analysis recommendation>
#>   Outcome        : rating (ordinal)
#>   Predictors     : cond (categorical, within)
#>   Design         : within (cluster: id)
#>   Random effects : (1 | id)
#>   Recommendation : Cumulative Link Mixed Model (CLMM)
#>   Family         : cumulative link (logit)
#>   Fit with       : ordinal::clmm(rating ~ cond + (1 | id), nAGQ = 20, data = your_data)
#>   Report with    : reportCLMM()
#>   Alternative(s) : nparLD (rank-based repeated measures) if proportional odds is untenable
#>   Rationale      : the outcome is ordinal and the observations are clustered, so an ordinal (proportional-odds) model with random effects is appropriate
# Continuous, between-subjects -> Welch's ANOVA
recommend_test(d, outcome = "score", predictors = "cond")
#> <colleyRstats analysis recommendation>
#>   Outcome        : score (continuous)
#>   Predictors     : cond (categorical)
#>   Design         : between
#>   Normality      : not rejected (residuals)
#>   Homogeneity    : not rejected (Brown-Forsythe, all cells)
#>   Recommendation : Welch's ANOVA
#>   Family         : gaussian
#>   Fit with       : stats::oneway.test(score ~ cond, data = your_data, var.equal = FALSE)
#>   Alternative(s) : a rank-based test if the outcome is only ordinal
#>   Rationale      : the outcome is continuous and the groups are independent, so a Welch-corrected ANOVA is appropriate; it loses almost no power when the variances are equal; the test is chosen from the measurement scale and the design, not from tests of normality or equal variances
```
