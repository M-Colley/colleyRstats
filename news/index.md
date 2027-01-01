# Changelog

## colleyRstats 0.4.0

The design of a study now determines the test for a continuous outcome,
and non-significant results are reported by default. Both change the
output of existing scripts. To reproduce the tests and numbers of 0.3.2
with
[`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
and
[`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md),
pass `selection = "pretest"`, `rm_method = "lmm"`, `art_error = "mixed"`
and `re_reduction = "legacy"`, and `outcome_type = "count"` for outcomes
that 0.3.2 classified as counts. The corrections under “Wrong or missing
results” apply to every setting.

### BREAKING CHANGES

#### Choice of the test

- Test selection no longer depends on Shapiro-Wilk or Levene pre-tests.
  [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md),
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md),
  [`analyze_and_report()`](https://m-colley.github.io/colleyRstats/reference/analyze_and_report.md),
  [`report_all()`](https://m-colley.github.io/colleyRstats/reference/report_all.md),
  [`assumption_methods_text()`](https://m-colley.github.io/colleyRstats/reference/assumption_methods_text.md)
  and the four `gg*WithPriorNormalityCheck*()` plot wrappers gain
  `selection = c("prespecified", "pretest")`. The default chooses the
  test for a continuous outcome from the design: Welch’s t-test or
  one-way ANOVA for independent groups, Type III HC3 tests for a
  between-subjects factorial, and a repeated-measures ANOVA or a linear
  mixed model for repeated measures. No rank-based test is chosen for a
  continuous outcome. The Shapiro-Wilk and Brown-Forsythe results are
  stored in `$assumptions` as diagnostics, and the methods text states
  that the test was chosen a priori. In simulations with normal data and
  SD 1/1/4 (n = 30/20/10), the pre-test route chose Kruskal-Wallis in
  91% of runs and had a type I error of .13. `selection = "pretest"`
  restores the old route. Published p-values change whenever the old
  route led to a rank test or to Student’s test: re-run those analyses.
- Complete repeated-measures designs with one value per participant and
  cell are analysed with a repeated-measures ANOVA
  ([`afex::aov_car()`](https://rdrr.io/pkg/afex/man/aov_car.html),
  Greenhouse-Geisser correction, generalized eta squared) when a
  within-subjects factor has more than two levels or when there are
  several within-subjects factors. 0.3.2 fitted
  `lmer(y ~ cond + (1 | id))`. Mixed designs whose between-subjects
  levels each hold at least two participants are fitted as split-plot
  ANOVAs. The sentences give the corrected df and epsilon. Each post hoc
  contrast has its own error term
  (`emmeans(..., model = "multivariate")`). The levels are renamed for
  the fit when a condition has the name of another variable, because
  ‘afex’ gives wrong tests then without a message. In an example with a
  non-spherical covariance (N = 16, k = 4), the mixed model gave
  F(3, 45) = 3.93, p = .014 and the corrected ANOVA F(2.00, 29.98) =
  3.93, p = .031. The null rejection rate fell from .075 to .043.
  `rm_method = "lmm"` gives the model of 0.3.2.
- The aligned rank transform of these designs, which
  `selection = "pretest"` can lead to, uses `Error(id/(A*B))`. The
  result sentences name the error term. `art_error = "mixed"` gives the
  random intercept of 0.3.2.
- [`classify_outcome()`](https://m-colley.github.io/colleyRstats/reference/classify_outcome.md)
  and
  [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
  no longer infer “count” from whole numbers alone. Whole numbers with
  at most 11 distinct values are “ordinal” (`ordinal_max_levels` was 7).
  With more distinct values they are “count” when they include zeros and
  do not look like a 0-100 score, and “continuous” otherwise. A message
  names the rule that was applied. MISC ratings, 1-10 ratings and summed
  Likert scores used to get a Poisson or negative-binomial model and now
  get an ordinal or linear one: re-run those analyses.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  reduces the random effects of mixed models step by step. It fits the
  full structure with correlated random slopes first. A fit of ‘lme4’
  that is almost singular or does not converge is repeated with two
  other optimizers, and the highest likelihood decides. If the full
  structure still fails, uncorrelated variance components replace the
  slopes: `(1 | id) + (1 | id:a)` for a factor (complex random
  intercepts, Scandola & Tidoni, 2024, <doi:10.1177/25152459231214454>)
  and `(0 + scale(x) | id)` for a numeric predictor. Components that are
  practically zero are then removed one at a time, the smallest first.
  The random intercept is removed only when its variance is zero and
  another component stays, because the standard errors of ‘lme4’ are
  less accurate with a variance of zero. `$methods` and the new
  `$random_effects_steps` record every step. The old rule dropped all
  slopes when one component was degenerate, and the test then had too
  small an error term. In simulated data without an effect, tests at the
  .05 level were significant in 16.8% (linear, 20 participants, 6
  levels) and 19.5% (negative binomial, 16 participants, 4 levels) of
  400 data sets. The new rule gives 7.7% and 6.5%. **Re-run mixed models
  whose random slopes were dropped.** `re_reduction = "legacy"` restores
  the old rule.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  gives a binary, count or ordinal outcome uncorrelated components from
  the start when there are fewer than five participants per random
  coefficient, e.g. fewer than 20 participants with four conditions. The
  tests of such a model with correlated slopes find effects too often.
  In simulated counts with 24 participants, six conditions and no effect
  on average, 15% of the tests were significant, and 7% with
  uncorrelated components. The second rate is higher when the effects of
  some conditions vary more between participants than those of others:
  12% for standard deviations that differ by a factor of 3, and 15% to
  24% for a factor of 20. Correlated slopes are not better then. The
  fits with components are faster: 7 instead of 35 seconds on average
  for six data sets with 12 participants, 3 x 4 conditions and a rating.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  also replaces correlated random slopes of a binary, count or ordinal
  model by uncorrelated components when the random effects have a
  standard deviation above 5. Such a model can have p-values that are
  far too small. In an example with 15 and 13 successes in 40 trials,
  the odds ratio was 9260, p = .002. It is 2.24 now, p = .66. In
  simulated data with 2 or 3 trials per condition and an effect that
  differs much between participants, but is zero on average, 16% of the
  tests with correlated slopes were significant, and 5% of those with
  uncorrelated components.
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  warn about such a model. **Re-run binary mixed models with random
  slopes.**
- Mixed, ordinal and multinomial models of
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  get numeric predictors as `scale(x)`. The unit of a predictor used to
  decide whether such a model converged, which random slopes it kept and
  how large p was. In an example with an ordinal outcome and 12
  participants, the test of the condition gave p = .051 with the
  predictor in seconds and p = .007 with the same predictor in
  milliseconds. The sentences give each slope per unit of the data, with
  as many decimals as its confidence interval needs. The coefficients of
  `$model` are per standard deviation. `re_reduction = "legacy"` fits
  the numeric predictors of mixed models as they are.

#### Reported results

- [`reportART()`](https://m-colley.github.io/colleyRstats/reference/reportART.md),
  [`reportNPAV()`](https://m-colley.github.io/colleyRstats/reference/reportNPAV.md),
  [`reportNparLD()`](https://m-colley.github.io/colleyRstats/reference/reportNparLD.md),
  [`reportDunnTest()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTest.md),
  [`reportDunnTestTable()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTestTable.md),
  [`reportArtCon()`](https://m-colley.github.io/colleyRstats/reference/reportArtCon.md),
  [`reportArtConTable()`](https://m-colley.github.io/colleyRstats/reference/reportArtConTable.md)
  and
  [`reportggstatsplotPostHoc()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplotPostHoc.md)
  gain `only_significant = FALSE`. By default they report every term or
  comparison with its statistics, and the tables mark significance in a
  `Sig.` column. `only_significant = TRUE` restores the shorter output.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  writes the pairwise sentences of mixed models from the adjusted
  `$contrasts`, with confidence intervals and the name of the
  adjustment. The unadjusted coefficient tests against the reference
  level are no longer part of the text. The omnibus statistics are
  unchanged.
- Bounded statistics (p, r, eta squared, omega squared, epsilon squared,
  rank-biserial r, Kendall’s W) are printed without the leading zero
  (APA 7, sec. 6.36): `.03` instead of `0.03`.
  `options(colleyRstats.leading_zero = TRUE)` restores the old format.
  [`rFromWilcox()`](https://m-colley.github.io/colleyRstats/reference/rFromWilcox.md)
  and
  [`rFromNPAV()`](https://m-colley.github.io/colleyRstats/reference/rFromNPAV.md)
  follow the option as well.
- [`score_reliability()`](https://m-colley.github.io/colleyRstats/reference/score_reliability.md)
  computes omega for the sum of the items as they are, which is what the
  scores are based on. It used standardized items. The two differ when
  the items have unequal variances: .87 instead of .81 in an example
  with raw TLX ratings. The estimates come from maximum likelihood
  ([`stats::factanal()`](https://rdrr.io/r/stats/factanal.html)). With
  no more complete responses than items, they come from minimum
  residuals (‘psych’).
- [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  and
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  stop for models of
  [`ordinal::clmm2()`](https://rdrr.io/pkg/ordinal/man/clmmOld.html),
  the older version of
  [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html). Its
  standard errors can be far too small. In simulated ratings of 40
  participants in three conditions, with scale effects but no other
  effect, 62% of the tests were significant. ‘ordinal’ gave a warning
  for 98% of the wrong models, and the report did not mention it. Fit
  the same model with
  [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html). For
  scale or nominal effects, use a rank-based analysis (‘nparLD’).
  **Re-run analyses with
  [`ordinal::clmm2()`](https://rdrr.io/pkg/ordinal/man/clmmOld.html).**
- [`emit_overleaf()`](https://m-colley.github.io/colleyRstats/reference/emit_overleaf.md)
  writes full-width figures by default (`columns = 2`), because the test
  results in the figures of the pipeline do not fit into one column.
  `columns = 1` restores the old size.

### NEW FEATURES

- Welch’s ANOVA is followed by pairwise Welch t-tests (Holm-adjusted by
  default) in
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md).
  0.3.2 computed no comparisons for it.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  writes every post hoc contrast as a sentence, including those of
  ANOVA, HC3 and repeated-measures ANOVA fits, Dunn’s test and the
  aligned rank transform. ART-C sentences give t, the adjusted p and a
  rank-biserial correlation with its 95% CI, stored as `r_rb`,
  `r_rb_low` and `r_rb_high`. `$contrasts` names the two compared levels
  in `level1` and `level2`.
- The result sentences carry effect sizes with two-sided 95% confidence
  intervals: partial eta squared from the F statistic (labelled
  approximate for Satterthwaite, asymptotic and HC3 tests), generalized
  eta squared for repeated-measures ANOVA, omega squared for Welch’s
  test, rank epsilon squared for Kruskal-Wallis and the rank-biserial
  correlation for the Wilcoxon test. Omega squared and its interval do
  not come from
  [`effectsize::F_to_omega2()`](https://easystats.github.io/effectsize/reference/F_to_eta2.html).
  This function takes the degrees of freedom of Welch’s test for the
  number of observations, which doubled the effect with five groups. Its
  interval is too narrow and covered a true value of .03 in 61% of
  simulated samples instead of 95%.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  gains `equivalence_bounds` in units of the outcome. Each contrast is
  then also tested for equivalence with two one-sided tests, using
  ‘emmeans’ or ‘TOSTER’. `$equivalence` holds the results, and every
  non-significant contrast gets a sentence.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  gains `omnibus_test = c("Wald", "LRT")`. `"LRT"` gives Type III
  likelihood-ratio tests for all models of binary, count, ordinal and
  nominal outcomes. Wald chi-square tests of mixed models are liberal
  with few clusters.
- The texts say when a binary outcome with likelihood-ratio tests has
  fewer than 10 successes or fewer than 10 failures, because these tests
  can find effects too often then. They also say when a category of a
  nominal outcome has few answers: fewer than 15 with a cluster, and
  fewer than five per coefficient without one.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  checks the proportional-odds assumption of cumulative link models with
  [`ordinal::nominal_test()`](https://rdrr.io/pkg/ordinal/man/nominal.test.html)
  and
  [`ordinal::scale_test()`](https://rdrr.io/pkg/ordinal/man/nominal.test.html)
  on the fixed-effects model. The result is in `$methods` and
  `$proportional_odds`. The text names the terms that could not be
  tested, which is common in small studies because not every rating
  occurs in every condition.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md),
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  gain `alpha`.
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  add the number of observations and clusters, marginal and conditional
  R squared, the adjusted ICC, and the random-effect SDs and
  correlations. The SDs of ‘glmmTMB’ models have 95% Wald intervals.
  `coefficients = FALSE` leaves out the coefficient sentences, which are
  now labelled as unadjusted contrasts against the reference level.
- R squared and the ICC can differ from those of
  [`performance::r2_nakagawa()`](https://easystats.github.io/performance/reference/r2_nakagawa.html)
  and
  [`performance::icc()`](https://easystats.github.io/performance/reference/icc.html).
  The variance of the random effects is its mean over the observations
  (Johnson, 2014). ‘insight’ 1.8.0 leaves out random effects without a
  fixed effect and autocorrelated trials, such as `ar1()`. For
  `cbind(hits, misses)`, the residual variance is that of one trial, so
  the same model of single trials has the same ICC. ‘insight’ divides it
  by the number of trials. In an example with 40 trials, the ICC is .22,
  and .92 in ‘insight’.
- Both values are left out with a message for beta-binomial models, and
  when the residual variance differs between observations, for example
  with `weights` in `lmer()`. They are also left out when ‘insight’ has
  no valid residual variance for the model. This applies to a Gamma
  model with an identity or inverse link, the inverse Gaussian family, a
  Gaussian family with a log link, `nbinom1()`, a negative binomial
  model with a square-root link, and a continuous outcome with a model
  of its zeros. For Poisson counts, the ICC of ‘insight’ was .02 with
  `nbinom1()` and .21 with
  [`poisson()`](https://rdrr.io/r/stats/family.html).
- [`analyze_and_report()`](https://m-colley.github.io/colleyRstats/reference/analyze_and_report.md)
  and
  [`report_all()`](https://m-colley.github.io/colleyRstats/reference/report_all.md)
  warn when a dependent variable looks like an ordinal rating, because
  their pipeline treats it as metric or by ranks.
- [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
  stores the convergence status of the models behind its diagnostics in
  `$assumptions$probe`.
- [`reportNparLD()`](https://m-colley.github.io/colleyRstats/reference/reportNparLD.md)
  adds the relative treatment effects with confidence intervals
  (`rte = TRUE`).
- [`reportDunnTest()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTest.md)
  and
  [`reportDunnTestTable()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTestTable.md)
  gain `subject` and stop when a subject occurs in more than one group.
  Dunn’s test assumes independent groups.
- [`reportMeanAndSD()`](https://m-colley.github.io/colleyRstats/reference/reportMeanAndSD.md)
  gains `descriptives = c("mean", "median", "trimmed")`.
- [`generateEffectPlot()`](https://m-colley.github.io/colleyRstats/reference/generateEffectPlot.md),
  [`generateMoboPlot()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot.md)
  and
  [`generateMoboPlot2()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot2.md)
  gain `seed` for reproducible bootstrap error bars.
- [`expand_latex_macros()`](https://m-colley.github.io/colleyRstats/reference/expand_latex_macros.md)
  gains `format = "markdown"` for Quarto and R Markdown.
- [`score_reliability()`](https://m-colley.github.io/colleyRstats/reference/score_reliability.md)
  adds confidence intervals for alpha (Feldt,
  [`psych::alpha.ci()`](https://rdrr.io/pkg/psych/man/alpha.html)) and
  omega (robust maximum likelihood, ‘lavaan’), and ordinal alpha and
  omega from polychoric correlations (`ordinal = TRUE`).

### BUG FIXES

#### Wrong or missing results

- [`reverse_code()`](https://m-colley.github.io/colleyRstats/reference/reverse_code.md)
  used the position of a factor level instead of its label. The answers
  1, 3 and 5 of a factor with the levels 5, 3 and 1 became 3, 4 and 5
  instead of 5, 3 and 1. It also turned text into missing values.
  Factors are now read by label and text is an error. **Check scores
  that were computed with
  [`reverse_code()`](https://m-colley.github.io/colleyRstats/reference/reverse_code.md)
  on a factor.**
  [`score_questionnaire()`](https://m-colley.github.io/colleyRstats/reference/score_questionnaire.md)
  is not affected.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md),
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  missed the largest effects on binary, count and ordinal outcomes. When
  a condition has only the lowest or only the highest value, for example
  no error at all, a coefficient of the model is infinite, and its Wald
  test is not significant. With 7, 9 and 0 successes of 15 participants,
  p was .766. These models get likelihood-ratio tests now, which give p
  \< .001 in the example. The text names the condition and gives the
  ratio as infinity or zero. `$separation` holds the condition. In a
  model with interactions, the main effect of another factor is not
  defined when all its levels have the same single value in one
  condition. The same applies to the slope of a numeric predictor, which
  had p = 1.000 then. Such an effect has no test, and a warning says so.
  **Re-run models with a condition that has 0% or 100% successes, only
  zero counts, or only the lowest or the highest rating.**
- Tests of ordinal mixed models with one random intercept could be
  wrong. With its default,
  [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) can
  return standard errors that are far too small, so that p is 0 without
  any effect, or none at all. In simulated data without an effect (20
  participants, three conditions, one rating per condition),
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  gave p \< .000001 in 4% of the data sets and no test in 15%. It fits
  these models with adaptive quadrature now (`nAGQ = 20`, or 50 if
  participants differ very much).
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  compares the standard errors of a model without quadrature with those
  from quadrature, and stops when they differ by more than 25%. **Re-run
  ordinal mixed models with one random intercept.**
- Tests of binary and count mixed models with one random intercept used
  the default of
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), the
  Laplace approximation of the likelihood. It is far off when a
  participant has few binary answers. In two simulated data sets with 24
  participants and three trials, p was .001 and .398. With the exact
  likelihood, it is .219 and .024.
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  fits these models with adaptive quadrature now (`nAGQ = 20`, or 50 if
  participants differ very much), and the methods text says so.
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  uses quadrature for the likelihood-ratio tests of such a model. It
  warns when a model without quadrature has random intercepts with an SD
  above 10 (probit link: above 3). In simulated yes/no data, 44% of the
  Wald tests of a between-participants factor were then significant
  without an effect.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  fits binary and count mixed models with the optimizer `bobyqa`. The
  default of [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html)
  often stops below the maximum of the likelihood without a message, and
  where it stops can depend on the order of the rows. In simulated
  binary data with several random effects, this changed p-values by up
  to .065, and by more than .02 in 5% of the data sets. `bobyqa` takes
  half the time.
- With the default tolerance of
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), numerical
  noise can make the standard errors far too small without a message.
  For one data set, 0.3.2 gave p = .458, and p = .0009 with the rows in
  reverse order. In ‘lme4’ 2.1-0, this happened in 2 of 1460 simulated
  models.
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  uses a smaller tolerance, and
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  stops for a model with such standard errors. In your own models,
  standardize numeric predictors with
  [`scale()`](https://rdrr.io/r/base/scale.html) and use
  `control = glmerControl(optimizer = "bobyqa", tolPwrss = 1e-10)`.
  **Re-run binary and count mixed models.**
- The values of a predictor can make the results of a generalized mixed
  model wrong.
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html), ‘glmmTMB’
  and [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html)
  have numerical errors when a predictor has very large values, very
  small values, or a mean far from zero. Examples are times in
  milliseconds and a year. In 1000 simulated data sets without an effect
  (20 participants, the years 2016 to 2025), 74% of the tests of `year`
  in a logistic `glmer()` were significant, and 4% of those of
  `scale(year)`. In another data set, ‘glmmTMB’ gave p = .0004, .106 and
  .673 for three units of the same predictor, without a message.
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  check such models with a second calculation. They stop when an
  estimate is wrong by a quarter of its standard error, or a standard
  error by 25%. A warning says when no check is possible. **Standardize
  numeric predictors with
  [`scale()`](https://rdrr.io/r/base/scale.html), and re-run such
  models.**
- [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html) and
  `glmmTMB::glmmTMB(REML = TRUE)` often stop too early when a raw year
  or day has a random slope. In 1000 simulated data sets without an
  effect on average (20 participants, the years 2016 to 2025), 17% of
  the tests of `year` in `lmer(y ~ year + (year | id))` were
  significant, and 5% of those of `scale(year)`.
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  fit the same model with standardized predictors. They stop when its
  log-likelihood is more than 0.1 higher, or when the results differ as
  described above. **Standardize predictors with random slopes, and
  re-run such models.**
- [`glmmTMB::glmmTMB()`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html)
  can stop before the maximum of the likelihood when the standard
  deviation of a continuous outcome is far from 1. In 1000 simulated
  data sets of times in milliseconds without an effect (20 participants
  with an SD of 150, residual SD 250), the SD of the participants in
  `rt ~ g + (1 | id)` was almost zero in 18% of the models, and in 58%
  with `REML = TRUE`. In these models, 30% of the tests of `g`, which
  varies between participants, were significant. ‘glmmTMB’ warns about
  the convergence of most of them, and
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  stops for them now. **Use seconds, or
  [`lme4::lmer()`](https://rdrr.io/pkg/lme4/man/lmer.html), and re-run
  such models.**
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  stops for a generalized mixed model with random slopes when a variance
  of almost zero leads to wrong results.
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) and
  ‘glmmTMB’ can have wrong standard errors then, and
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) can stop at
  a local maximum of the likelihood.
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  simplifies such random effects.
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  stops for a `glmer()` with `nAGQ = 0` when its results are wrong. With
  few trials per participant, this setting can give estimates far from
  those with the highest likelihood. In an example with two trials per
  condition, the odds ratio was 13.5 instead of 23.6.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md),
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  could use the wrong data. Other packages read the data of a model
  again from the object that its call names. This object can have
  changed after the fit, or belong to another analysis. In an example, p
  was .043 instead of .077. Linear mixed models of
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  were affected when the workspace had a data frame with the name
  `data`. The reports use the data of the fit now. They stop when a test
  needs the values of a predictor in a function, such as `log(age)`, and
  these values are gone. **Re-run reports of models whose data changed
  after the fit, and linear mixed models that were fitted next to a data
  frame called `data`.**
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  stop for a model with a factor and without an intercept, such as
  `y ~ 0 + cond`. Its tests compare the mean of each condition with
  zero. The text called them contrasts and the main effect of `cond`,
  which was significant without any effect.
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  stops for a model of ‘lme4’ with `autoscale = TRUE`. ‘lme4’ 2.1-0,
  ‘lmerTest’ 3.2-1 and ‘insight’ 1.8.0 do not convert all results into
  the units of the data. For `Reaction ~ Days + (1 | Subject)` and the
  data
  [`lme4::sleepstudy`](https://rdrr.io/pkg/lme4/man/sleepstudy.html),
  the slope was 30.1 instead of 10.5.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  left participants with missing values out of a linear mixed model that
  could use them. This happened when the residuals were normal only
  without these participants. ‘nparLD’ stays the test then, and
  `$methods` says how many participants it excludes.
- With `selection = "pretest"`, a few repeated rows led to a
  recommendation for ‘nparLD’, which needs one value per participant and
  condition, so
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  stopped. The recommendation is a linear mixed model now.
- Repeated trials of a participant in one condition counted as
  independent when fewer than half of the combinations of participant
  and condition had several rows. The model had random intercepts only.
  In simulated data with 16 participants, 1, 1 and 6 trials in the three
  conditions, and an effect that differs between participants, but is
  zero on average, 21% of the tests of a continuous outcome and 24% of
  those of a count were significant. With random slopes, it is 9% and
  8%. A condition gets random slopes now when there is at least one
  additional row per two participants. **Re-run mixed models of data in
  which the number of trials per condition varies.**
- A mixed model of a binary outcome with several within-participants
  factors and one answer per combination had random slopes for all
  factors. In 167 simulated data sets without an interaction, 11% of its
  tests were significant. A slope needs at least three answers per level
  now, and it is 6%. `random_slopes` adds the other slopes.
- The figures of three or more independent groups showed pairwise
  p-values that were adjusted twice, so they missed differences. The
  Games-Howell test adjusts its p-values for all pairs, and
  ‘ggstatsplot’ adds the Holm adjustment by default. In simulated data
  with five groups of 20, a difference of one SD was significant in 30%
  of the data sets. With one adjustment it is significant in 62%, and
  the family-wise error rate is 4.8%. The plot functions for independent
  groups use the values of the test now.
  [`reportggstatsplotPostHoc()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplotPostHoc.md)
  warns when a figure of ‘ggstatsplot’ has both adjustments. **Redraw
  figures with asterisks or pairwise p-values of three or more
  independent groups.**
- Binary and ordinal mixed models gave p-values that are far too small
  when participants give almost the same answer in all trials of a
  condition.
  [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) often
  stops for such data with a random intercept per participant and
  condition.
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  then left this intercept out, and 52% of 54 such tests were
  significant in simulated ratings without an effect. In an example with
  12 participants and three trials, 0.3.2 gives p = .0008.
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  compares one value per participant and condition now, the share of
  successes or the mean rating (p = .291). It does the same when the
  random effects have an SD that is too large for a valid test. In 400
  simulated data sets without an effect, 34% of the tests were
  significant for yes/no answers and 35% for ratings. It is 2.5% and
  5.8% now. A warning and `$methods` say so.
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  warn about such a model. **Re-run binary and ordinal mixed models with
  several trials per condition.**
- Above an SD of 5, the standard errors of
  [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) with
  one random intercept are not reliable: with an SD between 10 and 30,
  18% of the Wald tests were significant in 379 simulated data sets
  without an effect.
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  use likelihood-ratio tests then (7%).
- The check for over-dispersion missed most over-dispersed counts of
  repeated-measures designs, so
  [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
  and
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  used a Poisson model whose p-values are too small. With 20
  participants, two conditions and one count per condition, the check
  found 16% of the over-dispersed data sets, and 15.5% of 400 data sets
  without any effect were significant. A likelihood-ratio test against a
  negative-binomial model decides now. It finds 62%, and 11.0% are
  significant. A condition with zeros only no longer hides the
  over-dispersion of the other conditions. With several trials per
  condition, differences between participants in the effect counted as
  over-dispersion. The negative-binomial model that followed often did
  not converge with its random slopes and lost them. The check includes
  these differences in both models now. **Re-run mixed models of
  counts.**
- [`reportArtCon()`](https://m-colley.github.io/colleyRstats/reference/reportArtCon.md)
  and
  [`reportArtConTable()`](https://m-colley.github.io/colleyRstats/reference/reportArtConTable.md)
  computed the rank-biserial correlation of within-subjects contrasts as
  if the samples were independent, which understated it (.23 instead of
  .79 in an example with 16 participants). With `id`, the matched-pairs
  correlation is now the default. Without `id` they stop when the model
  has a participant term. **Re-run published ART-C effect sizes of
  repeated-measures designs.** `paired = FALSE` gives the old value.
- [`reportggstatsplot()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplot.md)
  overstated omega squared of Welch’s ANOVA: .21 instead of .15 in an
  example with three groups of 20. The value comes from ‘effectsize’,
  which uses the degrees of freedom of Welch’s test in place of the
  number of observations. The text and the figures of this package have
  the corrected value and interval now. A figure of ‘ggstatsplot’ still
  shows the old value, and a message says so. **Check published values
  of omega squared from Welch’s ANOVA.**
- A between-subjects factorial with a cell in which all values are equal
  stopped with an error about a singular covariance matrix. It is
  analysed with a tiny variance in this cell now, and the methods text
  says so. Welch’s test handles such a group in the same way, and the
  printed calls contain this variance. With one observation in a group,
  the error names the group. Two groups that are constant with different
  values have no test, and a warning names them. The same applies to two
  conditions of a repeated-measures ANOVA whose difference is the same
  for all participants.
- The four plot wrappers treat groups without variation as
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  does. When no test is defined, e.g. because all values are equal, the
  figure shows the data only, and a warning gives the reason. Such data
  used to stop the wrappers with “arguments imply differing number of
  rows: 0, 1”.
- Figures of repeated measures could have a test without the
  Greenhouse-Geisser correction. ‘afex’ leaves it out, without a
  message, when there are fewer participants than conditions or when two
  conditions have the same value for every participant, for example no
  errors in both. With 4 participants, 5 conditions and unequal
  variances, 10.5% of these tests were significant in simulated data
  without an effect. The figures and
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  add the correction now (3.4%), also to interactions such as 4 x 4
  conditions with 8 participants.
- The factorial and the repeated-measures ANOVA of
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  are of Type III whatever `afex_options(type = )` says. With Type II in
  this option, the text named Type III and gave the tests of Type II.
- Degrees of freedom, equivalence bounds and the test statistics in
  tables do not depend on `options(digits = )` and `options(OutDec = )`.
  A sentence could have “24.2” or “25,79” instead of “24.20” and
  “25.79”.
- A time difference such as `end - start` stopped the plot wrappers with
  “missing value where TRUE/FALSE needed” and
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  with “Cannot classify an outcome”. Its numbers are analysed now, and a
  message names their unit. Dates and times as predictors count from the
  first one. Times had no test before.
- [`check_homogeneity_by_group()`](https://m-colley.github.io/colleyRstats/reference/check_homogeneity_by_group.md)
  stopped with “non-conformable arrays” for an outcome from
  [`scale()`](https://rdrr.io/r/base/scale.html).
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  left out the contrast of a level with the sign `|` in its name,
  e.g. “tap\|swipe”, without a message.
- [`report_all()`](https://m-colley.github.io/colleyRstats/reference/report_all.md)
  lost all results when one dependent variable could not be analysed. It
  continues with the other ones now, and a warning names the variable
  and the reason.
- [`reportggstatsplotPostHoc()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplotPostHoc.md)
  names the pairs of conditions that have no test, e.g. two conditions
  in which all participants have the value 0. ‘ggstatsplot’ leaves such
  pairs out of its table, so they were missing in the text.
- Contrasts and covariate tests of linear mixed models with more than
  3000 rows were z-tests and chi-square tests, although the methods text
  named Satterthwaite degrees of freedom. ‘emmeans’ switches to them for
  large data sets. In an example with 16 participants, p was .027
  instead of .054.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  gave wrong main effects in an aligned rank transform when a factor
  carried its own contrasts (`contrasts(data$x) <- ...`): p = .015
  instead of .231 in an example. The Type III tests need sum-to-zero
  contrasts.
- [`replace_values()`](https://m-colley.github.io/colleyRstats/reference/replace_values.md)
  stopped with an error of ‘conflicted’ after
  `colleyRstats_setup(set_conflicts = TRUE)`, because ‘dplyr’ 1.2.0 has
  a function with the same name. The same happened to
  [`normalize()`](https://m-colley.github.io/colleyRstats/reference/normalize.md)
  with ‘datawizard’. The functions of this package have preference then.
  The help pages say how to call them in other scripts.
  [`replace_values()`](https://m-colley.github.io/colleyRstats/reference/replace_values.md)
  stops for a vector and names the function of ‘dplyr’.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  tests the predictors of a nominal outcome. It used to return the
  fitted model without any test or sentence. Independent observations
  get likelihood-ratio tests, a single condition that varies within
  participants gets a permutation test, and mixed models get Wald tests.
- The likelihood-ratio tests of a multinomial regression do not come
  from [`car::Anova()`](https://rdrr.io/pkg/car/man/Anova.html). When a
  category never occurs in a condition, the effects of other variables
  on it are not defined there. ‘car’ counts them in the degrees of
  freedom, which gave p = .176 instead of .085 in an example. In such
  data, ‘car’ 3.1-5 can also stop too early, so that the p-values were
  wrong by up to .07 and depended on the order of the categories.
- The mixed model for a nominal outcome is fitted with ‘glmmTMB’ instead
  of ‘mclogit’. ‘mclogit’ 0.9.15 did not reach the optimum for three or
  more categories and warned about “false convergence” for every model.
  With its numeric gradient, it reported no variation between
  participants in up to 28% of simulated data sets that had such
  variation. The new model is the equivalent Poisson model of the counts
  (Chen & Kuo, 2001), and `$model` is this ‘glmmTMB’ object. Its tests
  do not depend on the reference category.
- A nominal outcome with one condition that varies within participants
  is analysed with a permutation test of ‘coin’. With one answer per
  participant and condition, it is the generalized
  Cochran-Mantel-Haenszel test
  ([`coin::cmh_test()`](https://rdrr.io/pkg/coin/man/ContingencyTests.html)).
  With several answers, the same test compares the shares of the answers
  ([`coin::independence_test()`](https://rdrr.io/pkg/coin/man/IndependenceTest.html)).
  The p-value comes from 99,999 random permutations with a fixed seed.
  In simulations with 16 participants, three conditions and no effect,
  5% of these tests were significant. With one answer per condition, it
  was 16% for a mixed model. `random_slopes` requests the mixed model.
- With several predictors and a cluster, a nominal outcome gets a mixed
  model. A model whose random effects have an SD above 20 gets no
  likelihood-ratio tests. In an example without an effect, the
  interaction had chi-square(2) = 100.
- The mixed model for a nominal outcome has random effects per
  participant and condition when trials repeat. A test with random
  intercepts only was significant in 17% to 37% of simulated data sets
  without an effect. With the new random effects, it is 0% to 6%. The
  model gets likelihood-ratio tests when a category never occurs in a
  condition.
- [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  called exp(b) an odds ratio for a model of
  [`ordinal::clm()`](https://rdrr.io/pkg/ordinal/man/clm.html) with
  scale effects. The odds ratio differs between the ratings then. The
  coefficients of such a model are now on the logit scale, and the text
  names its scale and nominal effects.
- Unusual column names no longer change the results of
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md).
  With a numeric predictor such as `log(x)` or `cost $`, the main effect
  of the condition was tested where this predictor is zero (p = .481
  instead of p \< .001 in an example), and other tests were missing.
  With a cluster such as `P ID`, models of counts had an R squared and
  an ICC of 1.00. A predictor named `pi` had no tests, because ‘emmeans’
  reads it as the number. The model is now fitted on syntactic names,
  which `$model` shows. All other results have the names of the data.
  **Re-run analyses with such names.**
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  says so when it has to leave out a test or R squared for this reason.
- Printing a multinomial model no longer shows the source code of
  [`nnet::multinom()`](https://rdrr.io/pkg/nnet/man/multinom.html) and
  all data.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  stops when a combination of factor levels has no observations and the
  model has interactions. The message says how to analyse such a design.
  It used to report main effects that are not defined, to leave out
  other tests without a word, or to stop with “aliased coefficients”.
- [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
  and
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  stop when the outcome or a predictor has a single value or infinite
  values, and they name the column. A constant numeric predictor used to
  disappear from the model without a word. A constant outcome could give
  p = 1.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  stops when the effects of the predictors cannot be separated, such as
  age and year of birth, or a condition and its numeric code. The
  message names them. The model used to drop one of them without a word,
  and a condition with three levels could be tested with one degree of
  freedom.
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  give a warning for such models.
- [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
  and
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  stop when an outcome has the same value in all rows of each
  participant, e.g. a questionnaire score that is repeated in every
  trial. The message says to keep one row per participant.
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  also stops when the predictors explain a continuous outcome exactly.
  Both cases gave results without a meaning, such as F(2, 33) =
  22801782226.71.
- The Shapiro-Wilk result in the methods text of
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  could belong to another model than the fitted one, for example with
  `interaction = FALSE`. It now describes the residuals of the fitted
  model, or it names the model.
- [`score_reliability()`](https://m-colley.github.io/colleyRstats/reference/score_reliability.md)
  leaves out items to which everyone gave the same response, as
  [`psych::alpha()`](https://rdrr.io/pkg/psych/man/alpha.html) does, and
  names them in `note`. One such item was enough to lose omega, and
  alpha was too small (.90 instead of .92 with one of seven items).
- The adjusted p-values of Dunn’s test could contradict each other: with
  `method = "bh"`, the comparison with p = .023 was significant
  (adjusted p = .046) and the one with p = .017 was not (adjusted p =
  .050). ‘FSA’ and ‘dunn.test’ leave out the last step of the Holm,
  Hochberg, Benjamini-Hochberg and Benjamini-Yekutieli methods.
  [`reportDunnTest()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTest.md),
  [`reportDunnTestTable()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTestTable.md)
  and
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  complete them now, so the values are those of
  [`p.adjust()`](https://rdrr.io/r/stats/p.adjust.html).
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md),
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  treated a numeric predictor with exactly two values as a factor in
  some steps, because ‘emmeans’ does so. With an interaction, the main
  effect of the condition was tested where this predictor is zero:
  F(2, 267) = 2.85, p = .059 instead of F(2, 267) = 36.04, p \< .001 in
  an example with the values 2 and 4. Contrasts belonged to the midpoint
  of the two values instead of their mean. **Re-run models with an
  interaction of a condition and such a predictor.**
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  missed curved effects of a numeric predictor. The omnibus test of
  `poly(x, 2)`, `x + I(x^2)` or a spline compared only two values of
  `x`, one SD below and one SD above the mean. A U-shaped effect had p =
  .568 instead of p \< .001 in an example. The test covers all
  coefficients of the predictor now. **Re-run reports of models with
  such terms.**
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  tested [`glm()`](https://rdrr.io/r/stats/glm.html) models with an
  estimated dispersion, such as Gamma, inverse Gaussian and quasi
  families, with the normal and chi-square distributions, although the
  sentences showed t with its degrees of freedom. In a quasi-binomial
  example with 30 participants, the main effect gave p = .046 instead of
  .063. The tests and intervals use the residual degrees of freedom now,
  as [`summary()`](https://rdrr.io/r/base/summary.html) does. **Re-run
  reports of such models with small samples.**
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  gave p-values that are far too small for many
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) models of
  response times. ‘lme4’ 2.1-0 can return wrong standard errors for a
  Gamma or inverse Gaussian model. The reasons are an identity link and
  times in milliseconds, a predictor with very large values, a random
  effect without variance, 10,000 or more observations, and the settings
  `nAGQ = 0` and `calc.derivs = FALSE`. In simulated times in
  milliseconds without an effect and with an identity link, 12% of the
  tests of Gamma models and 32% of those of inverse Gaussian models were
  significant. It is 3% and 5% now. The report uses the standard errors
  for known variances of the random effects, and a warning says so. It
  stops when predictors of very different units make this impossible.
  **Re-run reports of such models.**
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  tested the coefficients of these models with t and the residual
  degrees of freedom, next to Wald chi-square tests of the terms. It
  reports z now, as for other `glmer()` models.
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  stopped for a
  [`lme4::glmer()`](https://rdrr.io/pkg/lme4/man/glmer.html) with
  `family = gaussian("log")`, and called a
  [`glm()`](https://rdrr.io/r/stats/glm.html) with this family a linear
  model.
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  stopped for the link `"loglog"`.
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  accepts models of [`aov()`](https://rdrr.io/r/stats/aov.html). It used
  to write a sentence without numbers about “the coefficient Residuals”.
  It stops for [`aov()`](https://rdrr.io/r/stats/aov.html) with
  `Error()`. It warns about a class that it does not know, and it does
  not call such a model, e.g. of
  [`nlme::lme()`](https://rdrr.io/pkg/nlme/man/lme.html), a generalized
  linear model.
- [`add_pareto_emoa_column()`](https://m-colley.github.io/colleyRstats/reference/add_pareto_emoa_column.md)
  and
  [`add_pareto_moocore_column()`](https://m-colley.github.io/colleyRstats/reference/add_pareto_moocore_column.md)
  ignored the names of `maximise`. With
  `maximise = c(workload = FALSE, trust = TRUE)` and the objectives in
  the opposite order, workload was maximised and trust was minimised.
  **Check Pareto fronts that were computed with a named `maximise`.**
- [`generateEffectPlot()`](https://m-colley.github.io/colleyRstats/reference/generateEffectPlot.md)
  and the plot wrappers could label the conditions wrongly. The labels
  in `xLabelsOverwrite` and `xlabels` were assigned by position, so a
  condition without data shifted the labels of all conditions after it.
  Labels belong to the levels of the factor now, and they can have
  names, e.g. `c(a = "Baseline")`. **Check figures with own labels when
  a condition has no data.**
- [`generateEffectPlot()`](https://m-colley.github.io/colleyRstats/reference/generateEffectPlot.md),
  [`generateMoboPlot()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot.md),
  [`generateMoboPlot2()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot2.md),
  the plot wrappers,
  [`analyze_and_report()`](https://m-colley.github.io/colleyRstats/reference/analyze_and_report.md)
  and
  [`report_all()`](https://m-colley.github.io/colleyRstats/reference/report_all.md)
  stop when the outcome is text or a factor. ggplot2 draws such values
  at the positions 1, 2, 3, so a “7” could be drawn at 2.
- [`replace_values()`](https://m-colley.github.io/colleyRstats/reference/replace_values.md)
  did not find 100000 in an integer or text column, because R writes
  this number as `1e+05`.
- [`replace_values()`](https://m-colley.github.io/colleyRstats/reference/replace_values.md)
  turned an ordered factor into an unordered one, so
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  analysed ratings as a nominal outcome. It now renames the levels of a
  factor in place. The order of the levels does not change, and the
  replaced value does not stay as an unused level.
- [`remove_outliers_REI()`](https://m-colley.github.io/colleyRstats/reference/remove_outliers_REI.md)
  compared a rounded percentile with its limits. It flagged the outer
  5.5% as suspicious instead of the outer 5%.
- [`reshape_data()`](https://m-colley.github.io/colleyRstats/reference/reshape_data.md)
  read another sheet when the requested one was missing, and it renamed
  an output file that is not `.xlsx`. It now says so and returns the
  path of the file.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  warns about every test, contrast or sentence that it could not
  compute, for example because ‘emmeans’ is not installed, and keeps the
  warning in `$warnings`. Only `verbose = TRUE` used to report this.
- [`reportART()`](https://m-colley.github.io/colleyRstats/reference/reportART.md)
  and
  [`reportNPAV()`](https://m-colley.github.io/colleyRstats/reference/reportNPAV.md)
  warn when `sink_to` names a file but the table has no p-values. The
  old file used to stay in place without a word.
- [`check_normality_by_group()`](https://m-colley.github.io/colleyRstats/reference/check_normality_by_group.md)
  warns when the outcome holds text. It used to report non-normal data.
- The Shapiro-Wilk test of groups above 5000 values uses an evenly
  spaced subset instead of a random one, so the result no longer depends
  on the seed.

#### Reported text

- The methods text of
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  named the test ungrammatically and told the reader which reporter to
  call. It now names the test and the function that was run, and it
  describes the random effects of the final model.
- Contrasts that are averaged over a significant interaction are flagged
  in a new `note` column of `$contrasts` and are not written as
  sentences. The simple effects are reported instead. This includes the
  simple effects of a two-way interaction when the three-way interaction
  is significant. When there are no such simple effects, the sentence
  names what the contrast averages over, for example “(at b = b1,
  averaged over c)” or “(with load at its mean of 45.86)”. The new
  column `averaged` holds this text.
- Post hoc comparisons of linear mixed models use Satterthwaite degrees
  of freedom, as the omnibus test does. They used Kenward-Roger.
- Contrasts of cumulative link models are labelled
  `"log odds (latent)"`, and the sentences give the odds ratio as well.
- The subtitle of
  [`plot_fit()`](https://m-colley.github.io/colleyRstats/reference/plot_fit.md)
  gives one degree of freedom for a chi-square test. It was
  “chi-squared(2, Inf)”.
- [`reportggstatsplot()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplot.md),
  [`reportDunnTest()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTest.md),
  [`reportDunnTestTable()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTestTable.md),
  [`reportArtCon()`](https://m-colley.github.io/colleyRstats/reference/reportArtCon.md)
  and
  [`reportArtConTable()`](https://m-colley.github.io/colleyRstats/reference/reportArtConTable.md)
  print effect sizes with confidence intervals. One-sided intervals of
  ‘statsExpressions’ are recomputed as two-sided ones where possible and
  labelled as one-sided otherwise. A rank-biserial correlation of 1 or
  -1 has no interval, because ‘effectsize’ returns \[1.00, 1.00\] for
  any number of participants.
- [`reportART()`](https://m-colley.github.io/colleyRstats/reference/reportART.md)
  labels its partial eta squared as computed on aligned ranks.
- [`print()`](https://rdrr.io/r/base/print.html) of a fit shows its
  warnings. It labelled the W statistic of a Wilcoxon test “Chisq”.
- Odds, rate and count ratios within a level such as `low - fast` were
  labelled `low / fast`.
- Small negative numbers are printed as `0.00` instead of `-0.00`.
- Estimates and intervals of small units have more decimals. A
  difference of 0.0025 m was printed as `0.00 [0.00, 0.00]`.
- A confidence level of 99.5% is no longer printed as 100%.
- The printed call of a Type III ANOVA used an identifier that the data
  do not have. It now runs on the data of the user.
- The printed calls give the reported result with the raw data.
  Conditions that are coded as numbers become factors in the call.
  Before, a model of the conditions 1, 2 and 3 became a linear trend
  when the call was repeated. Numeric ratings become an ordered factor,
  and [`ARTool::art()`](https://rdrr.io/pkg/ARTool/man/art.html) and
  [`ordinal::clmm()`](https://rdrr.io/pkg/ordinal/man/clmm.html) get
  factors for the conditions and participants. Before, these calls
  stopped with an error. Rows with missing values are removed before a
  numeric predictor is standardized. An outcome that is a time becomes a
  number. For functions that stop at a name such as `P ID` (‘afex’,
  ‘ARTool’, ‘glmmTMB’, ‘nparLD’), the call renames the columns. It also
  renames levels that ‘afex’ confuses with a variable.

#### Other fixes

- The list of names that cannot become a LaTeX command includes all
  commands of the ACM class ‘acmart’. A condition called `MR` stopped
  the compilation there.
- [`rFromWilcox()`](https://m-colley.github.io/colleyRstats/reference/rFromWilcox.md)
  warns when an exact p-value gives an r above 1.
- [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  stopped for a `clm()` with an empty combination of conditions. It
  warns now that the effects cannot be separated.
- [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  and
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  report models that were read from a file in a new session. They
  stopped for models of ‘ordinal’ and ‘lme4’, and left out the main
  effects for ‘glmmTMB’.
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  needs one second instead of 20 for an `lmer()` with a numeric
  predictor and 2000 rows. It computed Kenward-Roger matrices that it
  did not use.
- `reportGLMM(omnibus = "LRT")` left out the omnibus tests without a
  word. Both reporters stop now for a value other than `TRUE` and
  `FALSE`.
- The help pages of the plot wrappers,
  [`analyze_and_report()`](https://m-colley.github.io/colleyRstats/reference/analyze_and_report.md)
  and
  [`report_all()`](https://m-colley.github.io/colleyRstats/reference/report_all.md)
  said that `selection = "pretest"` sends normal data with unequal
  variances to rank tests. The figures use Welch’s test for such data.
- The plot wrappers,
  [`analyze_and_report()`](https://m-colley.github.io/colleyRstats/reference/analyze_and_report.md)
  and
  [`report_all()`](https://m-colley.github.io/colleyRstats/reference/report_all.md)
  accept columns with names such as `max`, `min` or `estimate`, which
  ‘ggstatsplot’ uses itself. They stopped with “Names must be unique”.
- The plot wrappers drew the asterisks or the p-value of one bracket
  over the next bracket. The brackets have more distance now.
- [`save_paper_figure()`](https://m-colley.github.io/colleyRstats/reference/save_paper_figure.md)
  cut the test results of the plot wrappers at one column without a
  word. It warns now and names the titles that do not fit. It also saves
  grid graphics, such as the result of
  [`gridExtra::arrangeGrob()`](https://rdrr.io/pkg/gridExtra/man/arrangeGrob.html),
  where it stopped and left a blank file.
- Without `xtext` and `ytext`, the axis titles of
  [`generateEffectPlot()`](https://m-colley.github.io/colleyRstats/reference/generateEffectPlot.md)
  were “testxlab” and “testylab”. They are the names of the columns now.
- `generateEffectPlot(effectLegend = TRUE)` drew a black point over the
  colour of each group in the legend.
- [`generateEffectPlot()`](https://m-colley.github.io/colleyRstats/reference/generateEffectPlot.md),
  [`generateMoboPlot()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot.md)
  and
  [`generateMoboPlot2()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot2.md)
  accept numeric codes in `fillColourGroup`. With `xLabelsOverwrite`,
  [`generateEffectPlot()`](https://m-colley.github.io/colleyRstats/reference/generateEffectPlot.md)
  accepts them in `x` as well.
- [`animate_mobo2()`](https://m-colley.github.io/colleyRstats/reference/animate_mobo2.md)
  gave a group the colour of another one until all groups had started.
- [`generateMoboPlot2()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot2.md)
  warns when the optimization of a group starts before the boundary in
  the plot, because it draws one boundary for all groups.
- The text of `generateEffectPlot(useLatexMarkup = TRUE)` follows the
  size of the theme. It had 17 and 18 pt, also after
  [`save_paper_figure()`](https://m-colley.github.io/colleyRstats/reference/save_paper_figure.md).
- `report_all(sink_dir)` failed or wrote into a subfolder when the name
  of a dependent variable contains characters such as `/`, `:` or `?`.
- [`summarize_sickness()`](https://m-colley.github.io/colleyRstats/reference/summarize_sickness.md)
  accepts column names with spaces, and it warns about ratings without
  an `id` or `by` value. It stops when a grouping column has the name of
  a summary column, such as `peak`. The result used to have two columns
  with this name.
- [`use_study_project()`](https://m-colley.github.io/colleyRstats/reference/use_study_project.md)
  wrote invalid YAML for a project name with quotes, and it scored a
  questionnaire twice when it was listed twice.
- A study project of
  [`use_study_project()`](https://m-colley.github.io/colleyRstats/reference/use_study_project.md)
  left out all rows of a condition that is not in `R/prepare.R`, without
  a word. It stops now and names the condition. The HTML report shows
  the names of conditions and variables, which Pandoc had removed.
  `descriptives.tex` names each outcome. `tar_make()` writes
  `paper/colleyRstats.sty` as well. The README of the project names its
  own outcomes and questionnaires.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  runs the alignment check of ‘ARTool’ for aligned rank transforms. An
  error stops the fit and a warning is recorded.
- [`stat_sum_df()`](https://m-colley.github.io/colleyRstats/reference/stat_sum_df.md)
  accepts its own `colour` and `width`.
- The help pages of
  [`figure_base_size()`](https://m-colley.github.io/colleyRstats/reference/figure_base_size.md),
  [`generateEffectPlot()`](https://m-colley.github.io/colleyRstats/reference/generateEffectPlot.md)
  and
  [`save_paper_figure()`](https://m-colley.github.io/colleyRstats/reference/save_paper_figure.md)
  lost the text after a percent sign.
- The data in the example of
  [`reportART()`](https://m-colley.github.io/colleyRstats/reference/reportART.md)
  had two factors with the same values, so the report left out one of
  them.
- The scoring notes of the SSQ said that its scores have no upper limit.
  They now give the maxima: 200.34 (nausea), 159.18 (oculomotor), 292.32
  (disorientation) and 235.62 (total).

### DEPRECATIONS

- [`rFromWilcox()`](https://m-colley.github.io/colleyRstats/reference/rFromWilcox.md)
  and
  [`rFromNPAV()`](https://m-colley.github.io/colleyRstats/reference/rFromNPAV.md)
  are soft-deprecated in favour of
  [`effectsize::rank_biserial()`](https://easystats.github.io/effectsize/reference/rank_biserial.html).
  Their values do not change. For paired tests, their convention N = 2n
  is not comparable to the matched-pairs rank-biserial correlation.

### PACKAGING

- ‘insight’ is a new import. ‘coin’, ‘lavaan’, ‘Matrix’, ‘mgcv’ and
  ‘TOSTER’ are new suggested packages. ‘ARTool’ (\>= 0.11.2) is
  required. ‘Cairo’, ‘MBESS’ and ‘mclogit’ are no longer suggested.
- The README, the vignettes and the study templates describe the new
  defaults.
- `citation("colleyRstats")` names the installed version and uses the
  DOI that covers all versions.
- CI runs for every pull request and compiles the generated LaTeX.
- `data-raw/type1_error.R` in the repository repeats the simulations of
  the type I error rates. `data-raw/replay_calls.R` compares the printed
  calls with the reported results for random designs.

## colleyRstats 0.3.2

CRAN release: 2026-11-15

### BUG FIXES

- [`reportNparLD()`](https://m-colley.github.io/colleyRstats/reference/reportNparLD.md),
  and the sentences
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  writes for nparLD fits, reported every model fitted with nparLD 2.3.4
  as having no significant effects, however small its p-values: nparLD
  2.3.4 renamed the p-value column of its ANOVA-type statistic from
  `p-value` to `p.value`. Both names are read now, and a result table
  without a recognisable p-value column is an error instead of a “no
  significant effects” sentence. Re-run nparLD reports made with nparLD
  2.3.4.
- [`reportDunnTest()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTest.md)
  and
  [`reportDunnTestTable()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTestTable.md)
  reported “no significant differences” for an object that is not an
  [`FSA::dunnTest()`](https://fishr-core-team.github.io/FSA/reference/dunnTest.html)
  result, such as the output of
  [`dunn.test::dunn.test()`](https://rdrr.io/pkg/dunn.test/man/dunn.test.html)
  or
  [`rstatix::dunn_test()`](https://rpkgs.datanovia.com/rstatix/reference/dunn_test.html):
  its missing `res$P.adj` column read as empty. Both now stop with an
  error that names the structure they expect, as does the Dunn follow-up
  in
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md).
- Examples and tests no longer fail when suggested packages are missing
  (as in CRAN’s `noSuggests` check): the examples of
  [`add_pareto_emoa_column()`](https://m-colley.github.io/colleyRstats/reference/add_pareto_emoa_column.md),
  [`add_pareto_moocore_column()`](https://m-colley.github.io/colleyRstats/reference/add_pareto_moocore_column.md)
  and
  [`checkAssumptionsForAnova()`](https://m-colley.github.io/colleyRstats/reference/checkAssumptionsForAnova.md)
  run only when ‘emoa’, ‘moocore’ and ‘rstatix’ are installed, and tests
  that need ‘emmeans’, ‘av’ or ‘rstatix’ are skipped without them.

## colleyRstats 0.3.1

CRAN release: 2026-11-05

### BUG FIXES

- Continuous predictors that vary within a cluster now receive random
  slopes when the design supports them.
  [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
  and
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  gain `random_slopes` to request particular slopes or an intercept-only
  structure.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  reports Welch, Wilcoxon and Kruskal-Wallis test statistics and
  p-values in its omnibus table and manuscript sentences. Single-model
  engines now report their actual convergence status.
- Incomplete participants are excluded before the final nparLD
  recommendation and assumption checks. Sample sizes, methods, figures
  and the fitted model use the same analyzed rows, which are available
  as `fit$data`.
- Both Pareto helpers ignore grouping columns when selecting objectives
  while preserving grouping on their returned data.
- [`replace_values()`](https://m-colley.github.io/colleyRstats/reference/replace_values.md)
  promotes integer columns when a replacement requires a fraction, a
  non-finite value or a value outside the integer range.
- Saving a figure resizes this package’s significance-bracket labels
  along with its theme, including nested patchwork panels, without
  changing the original plot or user-added annotation layers.

### FUNCTIONALITY AND PERFORMANCE

- New
  [`plot_fit()`](https://m-colley.github.io/colleyRstats/reference/plot_fit.md)
  draws the analyzed observations and the tests stored by
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md),
  without running a separate model or significance test.
- Generated study projects cache a `plots` target and reuse those plots
  in individual PDFs, combined figures and the Quarto report.
  Re-scaffolded projects retain existing files unless `overwrite = TRUE`
  is requested; update the pipeline and figure/report scripts together
  to adopt the new workflow.
- Dunn and ART contrast reporting builds the contrast-label lookup once
  per report instead of regenerating every level pair for each
  comparison.

## colleyRstats 0.3.0

This release fixes a set of defects that could put a wrong number, a
wrong direction or a wrong label into a manuscript without any error.
**Re-run within-subjects analyses, post-hoc sentences from rank-based
tests, mixed-model reports and `prefix =` questionnaire scoring made
with earlier versions.**

### BREAKING CHANGES

- [`ggwithinstatsWithPriorNormalityCheck()`](https://m-colley.github.io/colleyRstats/reference/ggwithinstatsWithPriorNormalityCheck.md)
  /
  [`plot_within_stats()`](https://m-colley.github.io/colleyRstats/reference/ggwithinstatsWithPriorNormalityCheck.md),
  the asterisk variant, and
  [`analyze_and_report()`](https://m-colley.github.io/colleyRstats/reference/analyze_and_report.md)
  /
  [`report_all()`](https://m-colley.github.io/colleyRstats/reference/report_all.md)
  with `design = "within"` require a new `subject =` argument naming the
  participant column. Without it, `ggstatsplot` paired the k-th row of
  each condition: shuffling one condition’s rows moved p from 3e-7 to
  0.30, and one participant missing a condition shifted every later
  pair. Participants lacking a condition are now dropped with a message
  naming them, and more than one row per participant and condition is an
  error (aggregate repeated trials first). `subject` is the last
  argument, so existing positional calls are not silently remapped.
- R (\>= 4.3.0) is required: the declared `ggstatsplot` (\>= 1.0.0) and
  `statsExpressions` (\>= 2.0.0) need it, so the previous R (\>= 4.2.0)
  could not be satisfied. `ggplot2` (\>= 3.5.0) is required for the
  inside-legend placement used by the themes and plots.
- [`score_questionnaire()`](https://m-colley.github.io/colleyRstats/reference/score_questionnaire.md)
  stops with an error when an item column holds text (“Strongly agree”,
  “5 - Strongly agree”, “2,5”), names duplicate columns, or gets a
  `prefix` whose column names do not identify the items. All three used
  to score silently and wrongly.
- [`use_study_project()`](https://m-colley.github.io/colleyRstats/reference/use_study_project.md)
  no longer initialises renv by default; pass `renv = TRUE`, which now
  runs
  [`renv::init()`](https://rstudio.github.io/renv/reference/init.html)
  in a separate R process so the calling session’s library paths,
  environment variables and options are untouched.
- [`not_empty()`](https://m-colley.github.io/colleyRstats/reference/not_empty.md)
  rejects a data frame without rows.

### BUG FIXES

#### Within-subjects analyses

- [`check_normality_by_group()`](https://m-colley.github.io/colleyRstats/reference/check_normality_by_group.md)
  gains `subject =` and then tests what a repeated-measures analysis
  assumes to be normal: the per-participant differences (two conditions)
  or the residuals of `y ~ condition + participant` (more), not the raw
  scores per condition. Between subjects, the per-group p-values are now
  Holm-corrected (six normal groups used to send about one analysis in
  four to the non-parametric branch), and a group that cannot be tested
  – fewer than three values, or a rating item at ceiling – counts as
  non-normal instead of passing silently.
- [`assumption_methods_text()`](https://m-colley.github.io/colleyRstats/reference/assumption_methods_text.md)
  gains `subject` and describes the check that was actually run, names
  untestable groups, labels adjusted p-values as such, and names the
  variance test as run (Brown-Forsythe, the median-centred Levene test
  `rstatix` uses). With `subject`, `include_homogeneity` is ignored with
  a message: equal variances across conditions are not a
  repeated-measures assumption, and the Welch clause it could add has no
  meaning there.
- [`checkAssumptionsForAnova()`](https://m-colley.github.io/colleyRstats/reference/checkAssumptionsForAnova.md)
  treats every factor as categorical (numeric condition codes were
  fitted as one linear covariate, so identical data got opposite advice
  depending on the coding), Holm-corrects its per-cell tests, reports
  cells too small to test instead of crashing, and gains `subject =` to
  test the residuals a repeated-measures ANOVA assumes.
- With a single two-level within-subject factor,
  [`checkAssumptionsForAnova()`](https://m-colley.github.io/colleyRstats/reference/checkAssumptionsForAnova.md)
  and
  [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
  test the per-participant differences, as
  [`check_normality_by_group()`](https://m-colley.github.io/colleyRstats/reference/check_normality_by_group.md)
  does, rather than the model residuals: each participant’s two
  residuals are mirror images, a symmetrised sample in which
  Shapiro-Wilk missed skewed differences about half the time.
- Every within-subjects entry point – the plot wrappers,
  [`check_normality_by_group()`](https://m-colley.github.io/colleyRstats/reference/check_normality_by_group.md),
  [`checkAssumptionsForAnova()`](https://m-colley.github.io/colleyRstats/reference/checkAssumptionsForAnova.md),
  the post-hoc descriptives and
  [`generateEffectPlot()`](https://m-colley.github.io/colleyRstats/reference/generateEffectPlot.md)’s
  within-subject intervals – now decides who is analysed by one shared
  rule (one row per participant and condition; participants lacking a
  condition are left out), so the methods sentence, the test, the figure
  and the descriptives always describe the same participants.
- [`generateEffectPlot()`](https://m-colley.github.io/colleyRstats/reference/generateEffectPlot.md)’s
  main-effect line uses unweighted marginal means (it drew 9 vs 1 where
  the cell means average 5 vs 5 in an unbalanced design); a new
  `subject` gives within-subject (Cousineau-Morey) intervals matching
  `afex`.

#### Post-hoc and omnibus sentences

- [`reportDunnTest()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTest.md),
  [`reportArtCon()`](https://m-colley.github.io/colleyRstats/reference/reportArtCon.md)
  and
  [`reportggstatsplotPostHoc()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplotPostHoc.md)
  decided which level “was significantly higher” from the raw means,
  which contradicts a rank-based test exactly when outliers or skew made
  one necessary: a Dunn test with Z = -4.05 was reported as “A was
  significantly higher (M = 10.87)”. The direction now comes from the
  test (sign of Z, the ART-C estimate, mean ranks, within-participant
  rank sums, or trimmed means), and the descriptives match it by default
  – `\mdn{}`/`\iqr{}` for rank-based tests – via a new `descriptives`
  argument, with a warning when forced means would contradict the test.
- Dunn and ART-C results computed without a correction were labelled
  $`p_{adj}`$ and “p-adjusted”; they now use `\p{}` and “p”, and the
  sentences name the test and the correction (“A Dunn post-hoc test
  (Holm-adjusted) found …”).
- [`reportArtCon()`](https://m-colley.github.io/colleyRstats/reference/reportArtCon.md)
  crashed (and
  [`reportArtConTable()`](https://m-colley.github.io/colleyRstats/reference/reportArtConTable.md)
  printed NA effect sizes) for numeric-looking levels or levels
  containing `-`, `+`, `*` or `/`, which emmeans rewrites in its labels.
- The partial eta squared “95% CI” of
  [`reportART()`](https://m-colley.github.io/colleyRstats/reference/reportART.md)
  and
  [`reportNPAV()`](https://m-colley.github.io/colleyRstats/reference/reportNPAV.md)
  was one-sided (upper bound always 1.00); it is now two-sided.
- [`reportggstatsplotPostHoc()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplotPostHoc.md)
  gains `subject`, so its descriptives describe the participants
  [`ggwithinstats()`](https://www.indrapatil.com/ggstatsplot/reference/ggwithinstats.html)
  tested; it writes `sink_to` when nothing is significant, so a stale
  significant result no longer survives in the manuscript; and it
  refuses Bayesian tables instead of calling them non-significant.
  [`reportggstatsplot()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplot.md)
  reports Bayes factors and Yuen’s t(df), and no longer writes “An A
  heteroscedastic …”.
- p-values are never rounded across .10, .05 or .01: p = 0.0496 used to
  print as “p = .050” inside a sentence calling the result significant.
  Beyond eight digits they are truncated (0.0499999999 prints as
  0.04999999).
- [`reportggstatsplotPostHoc()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplotPostHoc.md)
  warns whenever a within-subjects plot is reported without `subject`
  (equal row counts per level do not show that every participant is
  complete); its direction warning under `descriptives = "auto"` no
  longer recommends the setting already in use. Between-subjects Yuen
  plots are no longer mistaken for within-subjects ones (“independent
  samples” contains “dependent samples”). Bayes factors below 1 keep two
  significant digits (0.014, not 0.01).

#### Mixed models, `recommend_test()` and `fit_recommended()`

- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  reported linear mixed models with the residual df: t(116), p = .030
  where lmerTest’s Satterthwaite test gives t(10), p = .053. LMM
  coefficients now use Satterthwaite df, and the sentence says so.
- [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  /
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  report a Type III omnibus test for every model term (Satterthwaite F
  for LMMs, Wald chi-square via
  [`emmeans::joint_tests()`](https://rvlenth.github.io/emmeans/reference/joint_tests.html)
  otherwise) before the coefficients, which are labelled as the
  treatment contrasts they are (“B vs. A of cond, at b = b1”) instead of
  “the effect of condB” – in a model with an interaction that
  coefficient is a simple effect, and a 2x2 example had read
  “significant, p \< .001” where the Type III test gave p = .26. New
  argument `omnibus = TRUE`.
- Odds-ratio and IRR labels follow the link (a probit model printed
  “OR”); thresholds, scale effects and zero-inflation coefficients are
  no longer reported as predictor effects.
- Count outcomes are checked for over-dispersion and fitted as negative
  binomial when needed (Poisson had given p = .037 where the
  negative-binomial model gives p = .43).
  [`classify_outcome()`](https://m-colley.github.io/colleyRstats/reference/classify_outcome.md)
  no longer silently treats bounded scores as counts (raw NASA-TLX in
  steps of 5 is continuous, and every count classification is announced)
  or a two-valued non-0/1 item as binary.
- [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
  tests normality on the residuals of the model it recommends and
  homogeneity across all design cells; recommends HC3-robust Type III
  ANOVA instead of a one-way Welch test for heteroscedastic factorial
  designs; and only recommends models that can be fitted (no ART with
  covariates, no nparLD without a within factor). A clustered nominal
  outcome is fitted with
  [`mclogit::mblogit()`](https://melff.github.io/mclogit/reference/mblogit.html)
  instead of a `multinom()` that ignored the clustering.
- In a model with a numeric covariate, the omnibus test of a factor is
  taken at the covariate’s mean. Type III tests are independent of how
  factors are coded but not of where the covariate is zero: in
  `y ~ cond * age`, the “main effect of cond” was the effect at age 0 –
  reported as F = 0.11, p = .74 next to post-hoc contrasts with p \<
  .001 for the same effect at the mean age. The tests now equal those of
  the model with the covariate centred, for linear mixed models as for
  GLM(M)s.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  fits every engine on the same complete cases (ART, nparLD and
  `mblogit` refused data with a missing value), turns a nominal outcome
  stored as text into a factor (`mblogit` refused it), fits nparLD on
  the participants observed in every condition instead of recommending a
  model it then could not fit, writes ART sentences with plain factor
  names (a factor called `B` became the undefined `\B{}`), and handles
  an intercept-only model. ART-C simple effects read their cells from
  the contrast coefficients rather than by splitting labels, so levels
  such as “low - fast” or “b,1” no longer make them fail; the methods
  text describes simple effects only when they were computed, and names
  the correction actually applied (ART-C simple effects fall back from
  Tukey to Holm). The Kruskal-Wallis route runs the Dunn’s test its
  methods sentence names. Declaring a three-valued outcome binary warns
  that the binomial model compares the first value with all the others.
- [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  uses order-independent Type III sums of squares for unbalanced
  between-subjects factorials (Type I gave F = 2.03 or 0.14 depending on
  predictor order); fits by-participant random slopes when trials repeat
  within a condition, simplifying them when the fit is singular;
  computes post-hoc contrasts per factor, with simple effects only for a
  significant interaction in the model; no longer turns a numeric
  covariate with few values into a factor (new `factors =` argument
  declares categorical predictors); handles column names with spaces;
  records singular and non-converged fits and the function actually
  called; and escapes its LaTeX methods sentence.

#### Questionnaire scoring

- `score_questionnaire(prefix =)` matched columns to items by sort
  order: NASA-TLX Mental Demand was filled from the Effort column, TiA
  and IPQ reversals landed on the wrong items, AttrakDiff PQ and ATT
  swapped, and `SUS_10_1` was read as item 2. Columns are now matched by
  name or by an unambiguous item number running 1..n.

- The scoring message shows the observed response range; NASA-TLX data
  that never exceed 21 (other than the 0-100 sheet’s own steps of 5),
  and responses that fill exactly the assumed range shifted by one point
  (an IPQ exported 1-7, a SUS exported 0-4), draw a warning unless
  `scale` is given. An unused scale end alone does not: nobody choosing
  the top of a 7-point scale is unremarkable in a small sample.

- An item column stored as a factor that mixes numeric and text levels
  (`"0"`-`"3"` plus `"no answer"`) is refused, naming the text levels,
  instead of being scored by level position – which put every SSQ answer
  one point too high and doubled the Total. Blank factor levels are
  missing responses, as blank text cells are.
  [`define_questionnaire()`](https://m-colley.github.io/colleyRstats/reference/define_questionnaire.md)
  refuses a missing subscale.

- `reverse_items` warns when it un-reverses an item the published key
  already reverses (passing `c(2, 4, 6, 8, 10)` for the SUS gave a
  perfect respondent 50); new `unreverse_items` does that on purpose.

- With `min_valid < 1`, missing SUS items count as the centre point, as
  Brooke (1996) instructs; new `impute =` chooses the rule explicitly.

- [`score_reliability()`](https://m-colley.github.io/colleyRstats/reference/score_reliability.md)
  adds a whole-scale row, a Spearman-Brown coefficient for two-item
  scales, and a `note` column; omega comes from an unrotated one-factor
  solution, so it no longer silently returns `NA` without ‘GPArotation’.

- The scaffolded figures follow the design declared in `analysis.R`:
  with `CLUSTER <- NULL`, or a condition that does not vary within
  participants, they are between-subjects plots (`make_figures()` used
  to stop with “`subject` is required”), and repeated trials are
  averaged per participant first. The report draws the same figures by
  reusing the pipeline’s own `plot_outcome()` instead of hard-coding
  column names, and the combined figure grows with the number of
  outcomes instead of failing for a long questionnaire battery.

#### Utilities

- [`rFromWilcox()`](https://m-colley.github.io/colleyRstats/reference/rFromWilcox.md)
  and
  [`rFromNPAV()`](https://m-colley.github.io/colleyRstats/reference/rFromNPAV.md)
  no longer halve one-sided p-values, which overstated r;
  [`rFromNPAV()`](https://m-colley.github.io/colleyRstats/reference/rFromNPAV.md)
  warns for omnibus F tests with more than one numerator df.
- [`remove_outliers_REI()`](https://m-colley.github.io/colleyRstats/reference/remove_outliers_REI.md)
  takes proportions over the items each respondent answered, as
  Tawa (2021) defines the index; matches `variables` by exact name
  rather than as regular expressions; and flags nobody, instead of
  everybody, when all indices are equal.
- [`add_pareto_moocore_column()`](https://m-colley.github.io/colleyRstats/reference/add_pareto_moocore_column.md)
  and
  [`add_pareto_emoa_column()`](https://m-colley.github.io/colleyRstats/reference/add_pareto_emoa_column.md)
  agree on tied points (moocore kept only the first copy); emoa accepts
  integer columns; rows with a missing objective get `NA`.
- [`check_homogeneity_by_group()`](https://m-colley.github.io/colleyRstats/reference/check_homogeneity_by_group.md)
  and the plot wrappers accept column names with spaces and numeric
  condition codes.
  [`debug_contr_error()`](https://m-colley.github.io/colleyRstats/reference/debug_contr_error.md)
  reported unobserved factor levels as real when a character column came
  first.
  [`reshape_data()`](https://m-colley.github.io/colleyRstats/reference/reshape_data.md)
  stacked the columns before the first marker as a data slice.

### LATEX OUTPUT

- Variable names that are already LaTeX commands (`time`, `L`, `small`,
  `value`, …) are written as text instead of `\time` (a compile error),
  `\L` (the letter Ł) or `\small` (a font switch). The list of reserved
  names is generated from TeX itself (`data-raw/latex_reserved.R`). Name
  macros are written as `\Name{}`, so TeX no longer swallows the
  following space (“cylon mpg”).
- [`reportNparLD()`](https://m-colley.github.io/colleyRstats/reference/reportNparLD.md)
  output did not compile (nested math in `\F{..}{$\infty$}{..}`),
  rounded the ATS df to an integer, and promised a relative treatment
  effect that real fits never carry.
  [`reportART()`](https://m-colley.github.io/colleyRstats/reference/reportART.md),
  [`reportNPAV()`](https://m-colley.github.io/colleyRstats/reference/reportNPAV.md)
  and
  [`reportNparLD()`](https://m-colley.github.io/colleyRstats/reference/reportNparLD.md)
  decided “interaction” by searching for a capital X (a main effect `UX`
  became an interaction) and emitted names like `Video_Type` as
  uncompilable macros.
- [`emit_overleaf()`](https://m-colley.github.io/colleyRstats/reference/emit_overleaf.md)
  no longer lets sections overwrite each other (`Q1` and `Q2` both
  became `Q.tex`), checks every path before writing anything, and
  produces a non-empty bibliography (`\nocite{*}`, and
  [`cite_methods()`](https://m-colley.github.io/colleyRstats/reference/cite_methods.md)
  now gives each BibTeX entry a key).
  [`define_result_macro()`](https://m-colley.github.io/colleyRstats/reference/define_result_macro.md)
  spells digits out (`tlx_1` becomes `\tlxOne`), refuses names that
  would redefine a command, and replaces an existing definition instead
  of duplicating it.
  [`cite_methods()`](https://m-colley.github.io/colleyRstats/reference/cite_methods.md)
  cites a method named twice (`c("art", "ART")`) only once.
- [`reportMeanAndSD()`](https://m-colley.github.io/colleyRstats/reference/reportMeanAndSD.md)
  wrote only LaTeX comments, and
  [`latexify_report()`](https://m-colley.github.io/colleyRstats/reference/latexify_report.md)
  left `_ & # ^ < >` unescaped.
- New `\mdn{}` and `\iqr{}` macros in
  [`latex_preamble()`](https://m-colley.github.io/colleyRstats/reference/latex_preamble.md)
  and `colleyRstats.sty`; re-copy the `.sty` into existing Overleaf
  projects with `use_colleyrstats_sty(overwrite = TRUE)`.

### NEW FEATURES

- New questionnaire key `attrakdiff_official`: the AttrakDiff 2 word
  pairs in the order and with the poles of the administered sheet. The
  existing `attrakdiff` key (blocked by dimension, negative pole first)
  is unchanged.
- `showPairwiseComp` and `plotType` work again (ignored since
  ‘ggstatsplot’ 0.12.0); non-parametric figures label medians; two-group
  asterisk brackets use the test shown in the subtitle.
- A factor iteration axis in
  [`generateMoboPlot()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot.md)
  /
  [`generateMoboPlot2()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot2.md)
  lines up with its phase guides and fitted equation.
  `numberSamplingSteps` counts iteration steps from the first iteration,
  so an iteration missing from the log no longer moves the sampling
  boundary, and a value covering every iteration warns instead of
  stopping.

### DEPRECATIONS

- [`rFromWilcoxAdjusted()`](https://m-colley.github.io/colleyRstats/reference/rFromWilcoxAdjusted.md)
  is deprecated: inflating p by the number of comparisons shrank r (0.34
  to 0.21 with six comparisons) although the effect was unchanged.
  Effect sizes are not multiplicity-adjusted; use
  [`rFromWilcox()`](https://m-colley.github.io/colleyRstats/reference/rFromWilcox.md).
- `generateEffectPlot(numberColors =)` is deprecated; it was never used.

### PACKAGING

- Removed ten suggested packages that nothing used, and the unused
  `roxyglobals` configuration. Added ‘callr’, ‘MASS’, ‘mclogit’,
  ‘performance’ and ‘WRS2’ to Suggests.
- CI also checks on the previous R release. The spell-check workflow
  passes again.

## colleyRstats 0.2.1

### NEW FEATURES

- [`reportggstatsplotPostHoc()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplotPostHoc.md)
  names the post-hoc test it is reporting, and the multiplicity
  correction that produced the p-value: “A Games-Howell post-hoc test
  (Holm-adjusted) found that …”. Both are read from the pairwise table
  ‘ggstatsplot’ attaches to the plot rather than assumed, because which
  test ran is not something a reader can infer from the call: `type` and
  the between/within distinction select between Games-Howell, Dunn,
  Durbin-Conover, Student’s t and Yuen’s trimmed means, and
  ‘ggstatsplot’ may change its defaults between releases. A sentence
  that says only “A post-hoc test found that …” is therefore not
  reproducible, and the methods section it lands in cannot be written
  from it ([\#31](https://github.com/M-Colley/colleyRstats/issues/31)).
- The same naming reaches the branch where nothing is significant, which
  previously reported “A post-hoc test found no significant differences”
  whatever had been run.
- Where the plot reports `p.adjust.method = "None"`, the p-values are
  uncorrected and are now emitted with `\p{}` / `\pminor{}` instead of
  `\padj{}` / `\padjminor{}`. Labelling a raw p-value $`p_{adj}`$ claims
  a correction that was never applied. Both macros are already part of
  [`latex_preamble()`](https://m-colley.github.io/colleyRstats/reference/latex_preamble.md)
  and the shipped `colleyRstats.sty`, so no preamble changes are needed.
  A plot whose table carries no `p.adjust.method` column says nothing
  either way and keeps the `\padj{}` macros it has always used.

### BUG FIXES

- [`reportggstatsplot()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplot.md)
  opened a Welch ANOVA sentence with “An One-way analysis of means …”.
  The article was chosen from the first letter of the method name, and
  “One” is a vowel letter read as a consonant (“wun”). It is now chosen
  from how the name is spoken, which also covers the “yoo” openings (“a
  unique …”, “a European …”). The “un-” prefix is deliberately
  untouched, so “an unpaired Wilcoxon rank sum test” is unchanged.

### DOCUMENTATION

- Six terms used in the 0.2.0 changelog – a statistician’s name, a
  package name, a file extension and the package’s usual British
  spelling – were added to `inst/WORDLIST`, so the spell-check workflow
  passes again.

## colleyRstats 0.2.0

CRAN release: 2026-09-02

### NEW FEATURES

#### Questionnaire scoring

- New
  [`score_questionnaire()`](https://m-colley.github.io/colleyRstats/reference/score_questionnaire.md)
  applies a published instrument’s own scoring key to raw item columns:
  reverse-coding, the recoding it prescribes (centring a semantic
  differential to -3..+3, zero-basing the SUS), its subscale structure,
  and its published weights or multipliers. Ten instruments ship:
  **NASA-TLX** (raw/RTLX), **SUS** with the Lewis & Sauro
  usability/learnability subscales, **UEQ-S**, the full 26-item **UEQ**,
  **TiA** (Körber), **AttrakDiff 2**, **IPQ**, **SSQ** (with the Kennedy
  et al. weights and its overlapping subscales), **FMS** and **MISC**.
  The scoring is checked against published reference values in the test
  suite: the SUS anchors (100/0/50), the SSQ weighting (21 raw on each
  subscale gives 200.34/159.18/292.32, total 235.62), the TLX rescale
  from any sheet onto 0-100, and the UEQ’s balanced polarity, where
  answering the positive pole of all 26 pairs must give +3 on all six
  scales.
- `scale =` declares the response range a survey actually used, so a
  21-point TLX sheet, a 20-point slider and a 0-100 slider all score
  onto the conventional 0-100. Responses outside the declared range are
  an error, not a silent rescale.
- `min_valid =` governs incomplete responses. The default scores only
  complete subscales and returns `NA` otherwise – no silent imputation.
  Relaxing it scales a sum-scored instrument up proportionally so it
  stays on its published range.
- A standing **caution prints in the console**, not only in the help
  pages: item numbers, order and polarity depend on how a questionnaire
  was administered, this package applies the *published* key, and a
  mismatch produces plausible numbers rather than an error – so any
  figure must be double-checked before it goes into a paper. It appears
  from
  [`score_questionnaire()`](https://m-colley.github.io/colleyRstats/reference/score_questionnaire.md)
  (once per distinct mapping per session, alongside the mapping itself),
  and from
  [`check_questionnaire()`](https://m-colley.github.io/colleyRstats/reference/check_questionnaire.md),
  [`questionnaire_items()`](https://m-colley.github.io/colleyRstats/reference/questionnaire_items.md)
  and
  [`score_reliability()`](https://m-colley.github.io/colleyRstats/reference/score_reliability.md)
  every time. The wording lives in one place, so the console text and
  the help pages cannot drift apart. Silence the repeated note in a
  pipeline with `options(colleyRstats.quiet_questionnaires = TRUE)`;
  that quiets the note, not the errors.
- New
  [`check_questionnaire()`](https://m-colley.github.io/colleyRstats/reference/check_questionnaire.md)
  prints the mapping that will be used – which column supplies which
  item, its subscale, whether it is reverse-coded, and the observed
  range of each column – along with the instrument’s scoring notes. This
  is the guard against the failure mode that motivates the whole
  feature: item order and polarity belong to the sheet a study actually
  administered, so a shifted or re-ordered survey export scores
  silently, plausibly, and wrongly.
  [`score_questionnaire()`](https://m-colley.github.io/colleyRstats/reference/score_questionnaire.md)
  also attaches the mapping as an attribute and announces it once per
  session.
- New
  [`score_reliability()`](https://m-colley.github.io/colleyRstats/reference/score_reliability.md)
  gives Cronbach’s alpha (and McDonald’s omega where ‘psych’ is
  installed) per subscale, computed on the same recoded matrix that is
  aggregated – so a negative alpha means a real problem rather than a
  forgotten reversal, and it warns when one appears.
- New
  [`define_questionnaire()`](https://m-colley.github.io/colleyRstats/reference/define_questionnaire.md)
  registers a lab-specific, translated or shortened instrument, which
  then behaves exactly like a built-in one. Put it in a project’s setup
  script and every analysis in that project scores it identically.
- New `reverse_code(x, min, max)` flips a response scale using the
  *possible* range rather than the observed one, and warns about
  out-of-range values. Taking the endpoints from the data is the classic
  reverse-coding bug: if nobody picked the lowest option, every flipped
  response is off by a point.
- New
  [`summarize_sickness()`](https://m-colley.github.io/colleyRstats/reference/summarize_sickness.md)
  reduces a repeated single-item sickness rating (FMS, MISC) to the
  measures those studies actually analyse: peak, mean, final value,
  trapezoidal area under the curve, the time-weighted mean, and time to
  a threshold.
- New
  [`list_questionnaires()`](https://m-colley.github.io/colleyRstats/reference/list_questionnaires.md)
  and
  [`questionnaire_items()`](https://m-colley.github.io/colleyRstats/reference/questionnaire_items.md)
  describe the registry and one instrument’s items.

#### Fitting the recommended model

- New
  [`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
  carries
  [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
  through to a fitted model. It coerces the outcome and predictors into
  the classes the model family needs (announcing each coercion, since
  turning a numeric rating into an ordered factor changes what is
  estimated), builds the random-effect term for a clustered design,
  fits, computes pairwise post-hoc contrasts with the machinery that
  matches the fit, and produces the manuscript sentence via this
  package’s reporter for that family. It covers cumulative link models
  with and without random effects, linear and generalized linear mixed
  models, GLMs, the aligned rank transform, nparLD, multinomial
  regression, and the classical ANOVA / Welch / Kruskal-Wallis /
  Wilcoxon tests.
- The point is that the test justified in the methods section and the
  model actually run come from one call on one data frame, so they
  cannot drift apart – the failure mode of a workflow where
  [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
  prints advice that is then re-typed by hand.
- `outcome_type =` overrides the automatic classification. This matters
  more than it sounds: an outcome whose scores stay whole numbers is
  taken for a count and fitted with a Poisson model. That catches the
  six raw NASA-TLX subscales, a single MISC rating, and item-level
  ratings; SUS and RTLX escape it only because their multipliers and
  means make them fractional.

#### Pareto fronts in the direction you actually optimise

- [`add_pareto_moocore_column()`](https://m-colley.github.io/colleyRstats/reference/add_pareto_moocore_column.md)
  and
  [`add_pareto_emoa_column()`](https://m-colley.github.io/colleyRstats/reference/add_pareto_emoa_column.md)
  gain `maximise`. Both minimised unconditionally:
  [`moocore::is_nondominated()`](https://multi-objective.github.io/moocore/r/reference/nondominated.html)
  was called with its `maximise = FALSE` default and
  [`emoa::is_dominated()`](https://rdrr.io/pkg/emoa/man/dom_op.html) has
  no direction argument at all. Since trust, acceptance, perceived
  safety and most other rating-scale objectives are *maximised*, using
  them meant passing negated copies of your own columns and remembering
  to negate them everywhere else too. Pass `maximise = TRUE`, or a
  logical vector with one entry per objective for a mixed problem
  (`c(TRUE, TRUE, FALSE)` to maximise two and minimise a workload
  score). The default stays `FALSE`, so existing results are unchanged.
- The length of `maximise` is validated.
  [`moocore::is_nondominated()`](https://multi-objective.github.io/moocore/r/reference/nondominated.html)
  accepts three flags for two objectives and quietly uses the first two,
  which would produce a plausible, wrong front; passing the wrong number
  here is an error naming the objectives instead.
- A test asserts the two backends agree on the same front under every
  direction setting, and that `maximise = TRUE` matches the
  negate-your-columns workaround it replaces.

#### Starting a study

- New
  [`use_study_project()`](https://m-colley.github.io/colleyRstats/reference/use_study_project.md)
  scaffolds a study analysis as a reproducible pipeline: a ‘targets’
  pipeline that recomputes only what changed, R scripts split along the
  stages every user study goes through (read, clean, score, model,
  plot), a Quarto report, a directory the generated LaTeX lands in so a
  manuscript `\input{}`s the numbers instead of having them re-typed,
  `renv` for version pinning, and a `.gitignore` that keeps generated
  output out of the repository.
- It ships synthetic example data with a column per item of every
  instrument named, so a freshly scaffolded project runs end to end
  before any real data exists. The generated `OUTCOMES` and
  `OUTCOME_TYPES` vectors are derived by scoring a dummy row through the
  real code path, so the scaffold cannot name a column that
  [`score_questionnaire()`](https://m-colley.github.io/colleyRstats/reference/score_questionnaire.md)
  does not produce.
- It never overwrites an existing file unless asked, so it can be re-run
  on a live project to pick up new pieces.

### BUG FIXES

- [`reportggstatsplot()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplot.md)
  named every effect size `r`. Each branch pasted a literal `, r=`, but
  only the rank-based tests actually produce an *r*: a t-test yields
  Hedges’ g, an ANOVA Omega2, a Friedman test Kendall’s W, a
  Kruskal-Wallis Epsilon2 (rank). The sentence therefore put a wrong
  statistic name in the manuscript, and for the standardised mean
  differences an impossible one – a paired t-test on 16 pairs emitted
  `r=-1.38`, a correlation outside the range *r* can take. The reporter
  now reads the effect-size name that statsExpressions supplies in the
  `effectsize` column of
  [`extract_stats()`](https://www.indrapatil.com/ggstatsplot/reference/extract_stats.html)
  and renders the matching symbol ($`g_{Hedges}`$, $`d_{Cohen}`$,
  $`\eta_{p}^{2}`$, $`\omega_{p}^{2}`$, $`\epsilon_{ordinal}^{2}`$,
  $`W_{Kendall}`$, $`V_{Cramer}`$), keeping the existing
  `\rankbiserial{}` macro where the effect size really is a
  rank-biserial correlation, so this reporter and
  [`reportArtCon()`](https://m-colley.github.io/colleyRstats/reference/reportArtCon.md)
  stay consistent and no LaTeX preamble changes. Names it does not
  recognise – the robust tests return long descriptive ones – are
  printed verbatim rather than guessed at. **Any .tex generated by this
  function before 0.2.0 needs its effect-size label checked.**

- The same values were formatted with the internal bounded-statistic
  formatter, which drops the leading zero under
  `options(colleyRstats.leading_zero = FALSE)`. That is APA-correct only
  for statistics bounded within \[-1, 1\]. Hedges’ g and Cohen’s d are
  unbounded and now keep their leading zero.

- [`save_paper_figure()`](https://m-colley.github.io/colleyRstats/reference/save_paper_figure.md)
  resized only the last panel of a multi-panel figure. It applied the
  type size with `plot + .resize_theme(base_size)`, and on a
  **patchwork** object `+` modifies the last plot only – so a
  seven-panel grid came out with six panels at whatever size they were
  built with and one at the figure size, which reads as a single
  oversized panel. Resizing now dispatches on the object: `&` for a
  patchwork, so it reaches every panel, `+` for a single plot as before.
  A test asserts every panel of a grid ends up at one size. \##
  DOCUMENTATION

- New
  [`vignette("scoring-questionnaires")`](https://m-colley.github.io/colleyRstats/articles/scoring-questionnaires.md)
  covers the scoring key, verifying a mapping before trusting it,
  incomplete responses, reliability, registering your own instrument,
  and the sickness time course.

- The `pkgdown` reference index gains **Questionnaires** and **Starting
  a study** sections.

## colleyRstats 0.1.6

CRAN release: 2026-08-25

### BUG FIXES

- [`reportNparLD()`](https://m-colley.github.io/colleyRstats/reference/reportNparLD.md)
  announced “no significant effects” for every model fitted with
  ‘nparLD’ 2.3.0, however strong the effect actually was. That release
  rewrote the object
  [`nparLD::nparLD()`](https://rdrr.io/pkg/nparLD/man/nparLD.html)
  returns: it now has class `nparld_fit` and carries the ANOVA-type
  statistic in `$ATS`, where earlier versions used `$ANOVA.test`. Asking
  for the old name yielded `NULL`, and `as.data.frame(NULL)` is a table
  with no rows – which the code that followed could not tell apart from
  a table in which nothing crossed p \< .05. A toy fit with ATS = 92.8
  and p \< 1e-10 was reported as effect-free. Both layouts are now
  recognised, and an object carrying neither raises an error instead of
  silently reporting nothing.
- The example on
  [`?reportNparLD`](https://m-colley.github.io/colleyRstats/reference/reportNparLD.md)
  passed `description = FALSE` to
  [`nparLD::nparLD()`](https://rdrr.io/pkg/nparLD/man/nparLD.html).
  ‘nparLD’ 2.3.0 dropped that argument, so `R CMD check --run-donttest`
  failed on CRAN with `unused argument (description = FALSE)`. The call
  now uses only arguments both versions accept, and the toy data carries
  a trend over time so the example demonstrates a reported sentence
  rather than the no-effect message.

### NEW FEATURES

- New
  [`animate_mobo2()`](https://m-colley.github.io/colleyRstats/reference/animate_mobo2.md),
  the video counterpart of
  [`generateMoboPlot2()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot2.md).
  It draws one frame per iteration and encodes them with `av`, so an
  optimisation run can be shown building up rather than only in its
  finished state; the file extension picks the container (`.mp4`,
  `.gif`, `.mov`, …). The plot is built once from the complete data and
  each frame only hides rows, which is what keeps the axes, the
  sampling/optimisation guides and the legend still while the points,
  intervals, fitted line and its equation move. It is also the only way
  the early frames can be drawn:
  [`generateMoboPlot2()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot2.md)
  requires both phases to be present, and the first iterations are all
  sampling. `av` is a `Suggests`, so nothing changes for installations
  that do not want it.

## colleyRstats 0.1.5

CRAN release: 2026-08-19

### BUG FIXES

- [`colleyRstats_setup()`](https://m-colley.github.io/colleyRstats/reference/colleyRstats_setup.md)
  made it impossible to attach a meta-package afterwards.
  [`library(colleyRstats)`](https://github.com/M-Colley/colleyRstats),
  [`colleyRstats_setup()`](https://m-colley.github.io/colleyRstats/reference/colleyRstats_setup.md),
  [`library(easystats)`](https://easystats.github.io/easystats/) died on
  the third line with
  `.onAttach failed in attachNamespace() for 'easystats': object 'quietly' not found`,
  which broke every downstream analysis script that opens that way. The
  cause was the `set_conflicts = TRUE` default:
  [`conflicted::conflict_prefer()`](https://conflicted.r-lib.org/reference/conflict_prefer.html)
  does not merely record a preference, it *activates* `conflicted`,
  which attaches a `.conflicts` environment carrying its own
  [`library()`](https://rdrr.io/r/base/library.html) and
  [`require()`](https://rdrr.io/r/base/library.html) shims. Every later
  attach in the session then went through those shims, which forward
  `quietly` and `verbose` into
  [`base::library()`](https://rdrr.io/r/base/library.html) as
  unevaluated symbols; a package whose `.onAttach` inspects the calling
  [`library()`](https://rdrr.io/r/base/library.html) frame –
  meta-packages do this to decide whether to print their banner –
  evaluated those symbols in a frame that does not bind them, and the
  attach failed outright. `set_conflicts` now defaults to `FALSE`, so
  nothing takes over [`library()`](https://rdrr.io/r/base/library.html)
  unless it is asked to. The preference list is unchanged and still
  takes effect when you opt in.

- Preferences that fail to register are no longer discarded silently.
  The [`try()`](https://rdrr.io/r/base/try.html) around the loop existed
  so that one unsettable preference could not abort the rest, but it
  also swallowed the fact that it had failed; with `verbose = TRUE` the
  failures are now named.

- Figures saved at the column presets came out unreadable.
  [`colleyRstats_setup()`](https://m-colley.github.io/colleyRstats/reference/colleyRstats_setup.md)
  set text sizes in **absolute** points (axis text 17 pt, axis titles 20
  pt, plot titles 28 pt, strip text 22 pt) while
  `save_paper_figure(columns = 1)` writes a **3.33 x 2.22 in** PDF.
  Points do not shrink with the canvas, so on a single-column figure the
  type came out about three times what fits: axis titles ran off the
  page entirely, and three-level factor labels such as
  `demonstration`/`language`/`reward` overprinted into an unreadable
  smear. Type size is now derived from the width the figure is actually
  written at.

- [`generateEffectPlot()`](https://m-colley.github.io/colleyRstats/reference/generateEffectPlot.md)
  fixed its legend title at 14 pt, and the four `ggstatsplot` wrappers
  fixed `text` at 16 pt and `plot.subtitle` at 17 pt. These absolute
  values overrode whatever theme the caller had chosen, so they survived
  any attempt to scale a figure down. They are now relative to the
  theme.

- Significance-bracket labels were fixed at 4 mm (about 11 pt).
  `ggsignif` measures text in millimetres while themes measure it in
  points, so the label kept its physical size no matter how small the
  figure was drawn and ended up larger than the axis text beside it.
  Bracket text now follows the active theme; at the historical 17 pt
  base it is still 4 mm, so existing figures do not shift.

### NEW FEATURES

- New `colley_theme(base_size, base_family)`, the package theme as a
  function. Every text element is a multiple of `base_size` rather than
  an absolute point size, so one theme serves a journal column, a
  full-width figure and a slide – only the number changes. The
  multipliers are axis titles 1.15, axis text 1.0, plot title 1.65,
  subtitle 1.0, caption 0.8, legend text 0.9, strip text 1.3.
- New `figure_base_size(width)`, the rule that turns a figure width into
  a type size: 3.33 in gives 7 pt and 7 in gives 9 pt, interpolated
  between and clamped outside. Exported so the choice is inspectable
  rather than buried.
- [`save_paper_figure()`](https://m-colley.github.io/colleyRstats/reference/save_paper_figure.md)
  gains `base_size`. The default `NULL` derives it from the width, which
  is the fix above; pass a number to choose it, or `NA` to leave the
  plot’s own text sizes untouched. The confirmation message now names
  the size used.
- [`colleyRstats_setup()`](https://m-colley.github.io/colleyRstats/reference/colleyRstats_setup.md)
  gains `base_size` (default 17), passed through to
  [`colley_theme()`](https://m-colley.github.io/colleyRstats/reference/colley_theme.md).
- A `pkgdown` site (`_pkgdown.yml` plus a deploy workflow) puts the 56
  help topics into a grouped reference index – session setup, pipelines,
  test selection, assumptions, plots, reporting, effect sizes, LaTeX
  output, data preparation – instead of one alphabetical wall.

### DOCUMENTATION

- The README and
  [`vignette("getting-started")`](https://m-colley.github.io/colleyRstats/articles/getting-started.md)
  now show the session-setup pattern, including where
  [`colleyRstats_setup()`](https://m-colley.github.io/colleyRstats/reference/colleyRstats_setup.md)
  belongs relative to your
  [`library()`](https://rdrr.io/r/base/library.html) calls and what
  happens if it goes first. Neither had covered this, which is how the
  `conflicted` defect above reached three downstream analysis
  repositories.
- The `snake_case` spellings
  ([`report_art()`](https://m-colley.github.io/colleyRstats/reference/reportART.md),
  [`plot_effect()`](https://m-colley.github.io/colleyRstats/reference/generateEffectPlot.md),
  [`check_assumptions_anova()`](https://m-colley.github.io/colleyRstats/reference/checkAssumptionsForAnova.md),
  …) are now stated to be the canonical ones, and the documentation uses
  them throughout: README, vignettes, and the `pkgdown` reference index.
  Every affected help page gained a **Naming** section saying which
  spelling to prefer and that the other is not going away. Previously
  the aliases file described `snake_case` as the discoverable API while
  the README taught `camelCase` exclusively, and nothing told a reader
  which to use.

### BACKWARD COMPATIBILITY

- The `camelCase` function names
  ([`reportART()`](https://m-colley.github.io/colleyRstats/reference/reportART.md),
  [`generateEffectPlot()`](https://m-colley.github.io/colleyRstats/reference/generateEffectPlot.md),
  and the rest) are now marked **superseded**. Nothing changes at
  runtime: they are the same function objects, they emit no warnings,
  and they are not scheduled for removal. Only the documentation’s
  recommendation has changed.
- `colleyRstats_setup(set_options = TRUE)` now emits a deprecation
  warning instead of an easily missed message, and the warning is no
  longer suppressed by `verbose = FALSE`. The argument has had no effect
  since global [`options()`](https://rdrr.io/r/base/options.html)
  handling was removed for CRAN compliance; `set_options = FALSE` is
  unaffected.
- [`colleyRstats_setup()`](https://m-colley.github.io/colleyRstats/reference/colleyRstats_setup.md)
  no longer sets `conflicted` preferences by default. Pass
  `set_conflicts = TRUE` for them, and place that call **after** every
  [`library()`](https://rdrr.io/r/base/library.html) call in the script
  rather than before. That ordering is a requirement – once `conflicted`
  is active, attaching a meta-package fails – and it is also where the
  preferences do most good, since `conflicted` resolves only those names
  that are ambiguous among the packages attached at the time.
- [`colleyRstats_setup()`](https://m-colley.github.io/colleyRstats/reference/colleyRstats_setup.md)
  with no arguments produces the same text sizes as before: the default
  `base_size = 17` reproduces the previous absolute values exactly (17 /
  19.55 / 28.05 / 15.3 / 22.1 pt), and there is a regression test
  pinning them.
- Figures written through
  [`save_paper_figure()`](https://m-colley.github.io/colleyRstats/reference/save_paper_figure.md)
  **do** change, which is the point of the fix – they become legible at
  the size they are placed at. To keep a figure exactly as it was, pass
  `base_size = NA`.
- Because the theme is now built as `see::theme_lucid(base_size = ...)`
  rather than `theme_lucid()` with sizes overridden on top, margins and
  spacing scale with the text instead of staying at the 11 pt defaults.
  This is part of why elements used to collide.

## colleyRstats 0.1.4

CRAN release: 2026-07-25

### BUG FIXES

- [`reportART()`](https://m-colley.github.io/colleyRstats/reference/reportART.md)
  reported no F statistic and no effect size for **mixed** ART models.
  [`stats::anova()`](https://rdrr.io/r/stats/anova.html) names the F
  column `F value` for a between-only (`lm`) fit but plain `F` for a
  mixed (`lmer`) one, and only the former was read – so every model
  containing a random term (`+ (1 | participant)`, i.e. any
  within-subjects design) produced `\F{3}{108}{}` with the statistic
  missing, silently dropped the partial eta-squared, and left the
  opening parenthesis unclosed. The F column is now resolved by
  whichever name it carries.
- [`reportART()`](https://m-colley.github.io/colleyRstats/reference/reportART.md)
  now always closes the statistics parenthesis. It was appended only
  when an effect size could be computed, so sentences without one
  shipped unbalanced parentheses into LaTeX.
- [`reportggstatsplotPostHoc()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplotPostHoc.md)
  emitted a stray `)` after the p-value:
  `... (\m{3.8}, \sd{1.6}); \padj{0.001}).` The mean/SD parenthetical
  closed too early, leaving the p-value outside the parentheses it
  belongs to and the sentence unbalanced. It now reads
  `... (\m{3.8}, \sd{1.6}; \padj{0.001}).`, matching
  [`reportArtCon()`](https://m-colley.github.io/colleyRstats/reference/reportArtCon.md).
- Degrees of freedom are formatted for display. Greenhouse-Geisser
  corrected, Kenward-Roger and Welch dfs are fractional and were pasted
  at full double precision,
  e.g. `\F{1.80875305770353}{66.9238631350305}{0.11}` and
  `F(2, 180.000000000002)`. Whole dfs stay whole; fractional ones are
  rounded to two decimals.
- [`reportggstatsplot()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplot.md)
  chooses the indefinite article from the method name, so it reads “An
  ANOVA …” rather than “A ANOVA …”.

### DOCUMENTATION

- Updated the Datanovia ANOVA-assumptions link, which had moved (README
  and the
  [`check_assumptions_anova()`](https://m-colley.github.io/colleyRstats/reference/checkAssumptionsForAnova.md)
  guidance message).

## colleyRstats 0.1.3

CRAN release: 2026-07-16

### NEW FEATURES

- New vignette “Analyzing a typical user study”
  ([`vignette("analyzing-a-user-study")`](https://m-colley.github.io/colleyRstats/articles/analyzing-a-user-study.md)):
  a complete walkthrough from raw within-subjects data to
  manuscript-ready figures and LaTeX text.
- Friendlier errors everywhere a column name is passed: plotting and
  reporting functions now validate
  `x`/`y`/`iv`/`dv`/`factors`/`objectives` up front and report which
  column is missing plus the available columns, instead of failing later
  with a cryptic dplyr/rlang error.
- The plot wrappers warn when `xlabels` does not match the number of
  observed groups (previously the axis labels silently misaligned).
- [`not_empty()`](https://m-colley.github.io/colleyRstats/reference/not_empty.md)
  now names the offending argument in its default error message.
- [`remove_outliers_REI()`](https://m-colley.github.io/colleyRstats/reference/remove_outliers_REI.md)
  accepts `variables` as a character vector (e.g. `c("var1", "var2")`)
  in addition to the comma-separated string.
- [`add_pareto_emoa_column()`](https://m-colley.github.io/colleyRstats/reference/add_pareto_emoa_column.md)
  /
  [`add_pareto_moocore_column()`](https://m-colley.github.io/colleyRstats/reference/add_pareto_moocore_column.md)
  verify that the objective columns exist and are numeric.

### BUG FIXES

- [`?replace_values`](https://m-colley.github.io/colleyRstats/reference/replace_values.md)
  works again: a malformed roxygen `@name` tag had redirected its
  documentation to a stray `data-the-data-frame` help page.
- [`reportArtCon()`](https://m-colley.github.io/colleyRstats/reference/reportArtCon.md)
  now escapes the dependent variable and condition names for LaTeX and
  renders the IV via the same name-macro policy as
  [`reportDunnTest()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTest.md);
  previously names with underscores produced uncompilable LaTeX.
- The
  [`reshape_data()`](https://m-colley.github.io/colleyRstats/reference/reshape_data.md)
  example was not runnable
  ([`requireNamespace()`](https://rdrr.io/r/base/ns-load.html) was
  called with a vector and a misspelled package name).
- [`latex_preamble()`](https://m-colley.github.io/colleyRstats/reference/latex_preamble.md)
  no longer documents its `path` argument twice;
  [`rFromNPAV()`](https://m-colley.github.io/colleyRstats/reference/rFromNPAV.md)’s
  documentation block is no longer split by a stray comment line.
- [`reportNPAV()`](https://m-colley.github.io/colleyRstats/reference/reportNPAV.md)
  no longer refers to the non-existent `reportNPAVChi()` when the input
  lacks a `Pr(>F)` column.
- README: removed the section documenting the non-existent
  `reportNPAVChi()`, refreshed the stale
  [`reportNPAV()`](https://m-colley.github.io/colleyRstats/reference/reportNPAV.md)
  deprecation date, fixed the double
  [`anova()`](https://rdrr.io/r/stats/anova.html) call in the
  [`reportART()`](https://m-colley.github.io/colleyRstats/reference/reportART.md)
  example, and documented the newer API (recommend_test, pipelines,
  Overleaf output) and all vignettes.

### PERFORMANCE

- [`ggwithinstatsWithPriorNormalityCheck()`](https://m-colley.github.io/colleyRstats/reference/ggwithinstatsWithPriorNormalityCheck.md)
  no longer runs an unused Levene test (the asterisk variant was already
  fixed in 0.1.0).

## colleyRstats 0.1.2

CRAN release: 2026-07-06

### NEW FEATURES

- Principled model selection:
  [`classify_outcome()`](https://m-colley.github.io/colleyRstats/reference/classify_outcome.md)
  determines a variable’s measurement scale (continuous, ordinal,
  binary, count, nominal) and
  [`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
  turns scale x clustering x assumption checks into a concrete
  recommendation – including mixed models – with the matching reporter,
  a ready-to-edit fit call, a rationale, and an APA-style methods
  sentence.
- Mixed-model reporters:
  [`reportGLMM()`](https://m-colley.github.io/colleyRstats/reference/reportGLMM.md)
  (lme4 / glmmTMB / lm / glm; odds and incidence-rate ratios are chosen
  automatically from the family) and
  [`reportCLMM()`](https://m-colley.github.io/colleyRstats/reference/reportCLMM.md)
  (ordinal::clmm / clm).
- Overleaf-oriented output layer:
  [`use_colleyrstats_sty()`](https://m-colley.github.io/colleyRstats/reference/use_colleyrstats_sty.md)
  ships the macro package,
  [`emit_name_macros()`](https://m-colley.github.io/colleyRstats/reference/emit_name_macros.md)
  /
  [`define_result_macro()`](https://m-colley.github.io/colleyRstats/reference/define_result_macro.md)
  generate `\newcommand` stubs and single-source-of-truth result macros,
  [`expand_latex_macros()`](https://m-colley.github.io/colleyRstats/reference/expand_latex_macros.md)
  – with `options(colleyRstats.macros = FALSE)` – expands everything to
  plain math, and
  [`emit_overleaf()`](https://m-colley.github.io/colleyRstats/reference/emit_overleaf.md)
  bundles a whole analysis into a compilable Overleaf project.
- [`latex_escape()`](https://m-colley.github.io/colleyRstats/reference/latex_escape.md)
  escapes LaTeX special characters in user-supplied names.
- New vignettes: “Choosing the right test (and mixed models)” and “From
  R to Overleaf: publication-ready output”.

### DEPENDENCIES

- Lowered several minimum version requirements for broader
  compatibility.

## colleyRstats 0.1.1

CRAN release: 2026-06-22

### BUG FIXES

- adjustment of the post-hoc test due to changes in the `ggstatsplot`
  implementation

## colleyRstats 0.1.0

CRAN release: 2026-06-11

### NEW FEATURES

- [`analyze_and_report()`](https://m-colley.github.io/colleyRstats/reference/analyze_and_report.md):
  one-call pipeline per dependent variable – assumption checks with a
  ready-made methods sentence, the matching ggstatsplot figure
  (automatic parametric/non-parametric selection), the omnibus result,
  and post-hoc comparisons.
- [`report_all()`](https://m-colley.github.io/colleyRstats/reference/report_all.md):
  runs
  [`analyze_and_report()`](https://m-colley.github.io/colleyRstats/reference/analyze_and_report.md)
  over many dependent variables (e.g., all questionnaire scales of a
  study), returns a summary table with Holm-adjusted omnibus p-values
  across the DVs, and a combined figure when `patchwork` is installed.
- [`latex_preamble()`](https://m-colley.github.io/colleyRstats/reference/latex_preamble.md):
  prints (or writes to a file) the complete set of LaTeX `\newcommand`
  definitions required by the report functions – no more hunting through
  individual help pages.
- All report functions accept `sink_to` to write their output to a
  `.tex` file, so manuscripts can `\input{}` the results and stay up to
  date when the analysis is re-run. They all also invisibly return their
  text for programmatic use (e.g., inline in Quarto/R Markdown).
- [`save_paper_figure()`](https://m-colley.github.io/colleyRstats/reference/save_paper_figure.md):
  saves plots with publication presets (ACM-style single-column 3.33 in
  / full-width 7 in). PDFs use Cairo for embedded fonts on
  Windows/Linux; on macOS the default pdf device is used because R’s
  cairo there can crash the session (observed as segfaults on GitHub
  Actions macOS runners). A `device` argument allows overriding.
- [`assumption_methods_text()`](https://m-colley.github.io/colleyRstats/reference/assumption_methods_text.md):
  turns the Shapiro-Wilk (and optionally Levene) checks into the
  methods-section justification sentence reviewers expect, including the
  test statistics.
  [`check_normality_by_group()`](https://m-colley.github.io/colleyRstats/reference/check_normality_by_group.md)
  and
  [`check_homogeneity_by_group()`](https://m-colley.github.io/colleyRstats/reference/check_homogeneity_by_group.md)
  now attach their test statistics as attributes.
- [`cite_methods()`](https://m-colley.github.io/colleyRstats/reference/cite_methods.md):
  prints methods boilerplate plus the BibTeX entries for the packages
  behind the analyses (ART, Dunn, nparLD, ggstatsplot, effectsize).
- Consistent snake_case aliases with discoverable prefixes for the whole
  API (e.g.,
  [`report_art()`](https://m-colley.github.io/colleyRstats/reference/reportART.md),
  [`report_dunn_test()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTest.md),
  [`plot_between_stats()`](https://m-colley.github.io/colleyRstats/reference/ggbetweenstatsWithPriorNormalityCheck.md),
  [`check_assumptions_anova()`](https://m-colley.github.io/colleyRstats/reference/checkAssumptionsForAnova.md)).
  The original names remain fully supported.
- New option `options(colleyRstats.leading_zero = FALSE)` for APA-style
  p-values and effect sizes without the leading zero (e.g., `p=.033`).
- Significance brackets in the asterisk plot helpers are now stacked
  relative to the data range, so the layout works for any
  dependent-variable scale (1-7 Likert and 0-100 TLX alike).

### BUG FIXES

- [`reportggstatsplot()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplot.md)
  now recognizes the unpaired non-parametric test (“Wilcoxon rank sum
  test”, reported with its W statistic); previously such results fell
  through to a generic fallback format. The signed-rank (paired) variant
  keeps the V statistic. The p-value is also compared before rounding,
  so e.g. p = 0.0009 is reported as “p \< 0.001” again.
- [`reportNPAV()`](https://m-colley.github.io/colleyRstats/reference/reportNPAV.md),
  [`reportART()`](https://m-colley.github.io/colleyRstats/reference/reportART.md),
  and
  [`reportNparLD()`](https://m-colley.github.io/colleyRstats/reference/reportNparLD.md)
  with `write_to_clipboard = TRUE` now write all significant effects to
  the clipboard at once; previously each effect overwrote the previous
  one and only the last sentence survived. These functions now also
  invisibly return the reported sentences.
- The asterisk plot helpers
  ([`ggbetweenstatsWithPriorNormalityCheckAsterisk()`](https://m-colley.github.io/colleyRstats/reference/ggbetweenstatsWithPriorNormalityCheckAsterisk.md),
  [`ggwithinstatsWithPriorNormalityCheckAsterisk()`](https://m-colley.github.io/colleyRstats/reference/ggwithinstatsWithPriorNormalityCheckAsterisk.md))
  no longer drop significant comparisons whose adjusted p-value is
  exactly 0.01 or 0.001.
- [`replace_values()`](https://m-colley.github.io/colleyRstats/reference/replace_values.md)
  no longer round-trips untouched numeric columns through
  [`as.character()`](https://rdrr.io/r/base/character.html), which
  silently truncated values to 15 significant digits.
- [`reportggstatsplotPostHoc()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplotPostHoc.md)
  handles missing values in the dependent variable (`na.rm = TRUE`) and
  falls back to the raw level name when a `label_mappings` entry is
  missing instead of producing malformed text.
- [`reportNparLD()`](https://m-colley.github.io/colleyRstats/reference/reportNparLD.md)
  output now correctly says “nparLD analysis” instead of “NPAV”, and the
  required `\df` LaTeX command is documented.
- [`reportDunnTestTable()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTestTable.md)
  and
  [`reportArtConTable()`](https://m-colley.github.io/colleyRstats/reference/reportArtConTable.md):
  `orderByP = TRUE` now takes precedence over the default alphabetical
  ordering instead of being silently undone by it.
- Partial eta squared in
  [`reportART()`](https://m-colley.github.io/colleyRstats/reference/reportART.md)/[`reportNPAV()`](https://m-colley.github.io/colleyRstats/reference/reportNPAV.md)
  is now computed from the unrounded F statistic.
- [`rFromWilcoxAdjusted()`](https://m-colley.github.io/colleyRstats/reference/rFromWilcoxAdjusted.md)
  caps the adjusted p-value at 1, avoiding `NaN` results.
- [`generateMoboPlot2()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot2.md)
  stops with a clear error when the phase column lacks
  “sampling”/“optimization” rows instead of producing `-Inf` positions.
- [`normalize()`](https://m-colley.github.io/colleyRstats/reference/normalize.md)
  rejects a zero-width input range instead of returning `Inf`/`NaN`.
- [`remove_outliers_REI()`](https://m-colley.github.io/colleyRstats/reference/remove_outliers_REI.md)
  now actually uses its `range` argument (validation plus an
  out-of-range warning) and ignores `NA` responses when tallying instead
  of poisoning row counts.
- [`reshape_data()`](https://m-colley.github.io/colleyRstats/reference/reshape_data.md)
  reports a clear error when marker-delimited sections have unequal
  column counts.
- [`checkAssumptionsForAnova()`](https://m-colley.github.io/colleyRstats/reference/checkAssumptionsForAnova.md)
  distinguishes “normality could not be assessed” from “normality
  violated” and uses a consistent p \< 0.05 boundary.
- Effect-size failures in the Dunn/ART post-hoc reporters now emit a
  warning instead of being silently swallowed.
- The four `gg*WithPriorNormalityCheck*()` wrappers now pass the palette
  in the `"pals::glasbey"` format required by current ggstatsplot; the
  deprecated `package=`/`palette=` pair was being ignored with a
  warning, so plots silently used the default palette instead of
  glasbey.

### PERFORMANCE

- [`add_pareto_emoa_column()`](https://m-colley.github.io/colleyRstats/reference/add_pareto_emoa_column.md)
  uses
  [`emoa::is_dominated()`](https://rdrr.io/pkg/emoa/man/dom_op.html)
  directly instead of matching rows against the Pareto front with
  floating-point equality (was O(front size x rows)).
- The mobo plots draw their annotation segments once via
  [`annotate()`](https://ggplot2.tidyverse.org/reference/annotate.html)
  instead of once per data row.
- [`ggwithinstatsWithPriorNormalityCheckAsterisk()`](https://m-colley.github.io/colleyRstats/reference/ggwithinstatsWithPriorNormalityCheckAsterisk.md)
  no longer runs an unused Levene test.

### DEPENDENCIES

- Reduced hard dependencies: ARTool, car, clipr, conflicted, FSA,
  ggtext, readxl, report, rstatix, writexl, and xtable moved from
  Imports to Suggests (functions that need them check at runtime and
  degrade gracefully or stop with an informative message). `car` is no
  longer used by the package code at all.
- ggplot2 moved from Imports to Depends: the ggproto stats of ggpmisc
  0.7.0/ggpp 0.6.0 resolve their parent classes via the search path, so
  [`generateMoboPlot()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot.md)/[`generateMoboPlot2()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot2.md)
  fail with “object ‘Stat’ not found” whenever ggplot2 is not attached.
  Attaching colleyRstats now attaches ggplot2 as well.

### MISC

- Removed the duplicate `inst/WORDLIST.txt` and the redundant
  `tests.yml` CI workflow (R-CMD-check already runs the tests).

## colleyRstats 0.0.5

### MINOR CHANGES

- new function
  [`add_pareto_moocore_column()`](https://m-colley.github.io/colleyRstats/reference/add_pareto_moocore_column.md).
  Should be less buggy than the one from `emoa`

## colleyRstats 0.0.4

CRAN release: 2026-05-03

### MINOR CHANGES

- exposed new parameters for
  [`generateMoboPlot2()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot2.md).

## colleyRstats 0.0.3

CRAN release: 2026-04-24

### MINOR CHANGES

- Fixed documentation defaults for
  [`colleyRstats_setup()`](https://m-colley.github.io/colleyRstats/reference/colleyRstats_setup.md)
  and
  [`generateMoboPlot2()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot2.md).
- Made
  [`generateMoboPlot2()`](https://m-colley.github.io/colleyRstats/reference/generateMoboPlot2.md)
  default to `fillColourGroup = "ConditionID"` so the documented default
  works out of the box.
- Simplified the GitHub Actions test workflow to install dependencies
  from package metadata.
- Expanded tests for plotting and reporting behavior.
- Added a getting-started vignette and linked it from the README.

## colleyRstats 0.0.2

CRAN release: 2026-01-08

### MINOR CHANGES

- Updated all links, added GitHub reference.
