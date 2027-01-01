# Compare independent groups with *ggbetweenstats*

For independent groups: one row per participant. By default
(`selection = "prespecified"`) the figure shows Welch's t-test (two
groups) or Welch's one-way ANOVA with Games-Howell post-hoc tests, and
labels the means; none of these assume equal variances, which is why no
Levene test is run. Omega squared of Welch's ANOVA has the value of
[`reportggstatsplot()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplot.md),
which is smaller than the one of 'ggstatsplot'. With
`selection = "pretest"` a group-wise normality check
([`check_normality_by_group()`](https://m-colley.github.io/colleyRstats/reference/check_normality_by_group.md))
decides: if it passes, the same tests are used, otherwise a Wilcoxon
rank-sum (Mann-Whitney) or Kruskal-Wallis test with Dunn post-hoc tests,
and the medians are labelled. The Games-Howell test adjusts its p-values
for all pairs by itself. Those of Dunn's test are Holm-adjusted. `x` and
`y` are column names given as strings, e.g. `"ConditionID"`. Rows
without a group or an outcome are dropped, and the grouping column is
treated as a factor, so numeric condition codes are categories.

## Usage

``` r
ggbetweenstatsWithPriorNormalityCheck(
  data,
  x,
  y,
  ylab,
  xlabels = NULL,
  showPairwiseComp = TRUE,
  plotType = "boxviolin",
  selection = c("prespecified", "pretest")
)

plot_between_stats(
  data,
  x,
  y,
  ylab,
  xlabels = NULL,
  showPairwiseComp = TRUE,
  plotType = "boxviolin",
  selection = c("prespecified", "pretest")
)
```

## Arguments

- data:

  the data frame

- x:

  the independent variable, most likely "ConditionID"

- y:

  the dependent variable under investigation. A time difference keeps
  its unit, which a message names.

- ylab:

  label to be shown for the dependent variable

- xlabels:

  labels to be used for the x-axis: one per level of `x`, in the order
  of the levels, or named by level, e.g. `c(a = "Baseline")`

- showPairwiseComp:

  whether to show the significant pairwise comparisons (`TRUE`, default)
  or none (`FALSE`). With `FALSE` no pairwise table is computed either,
  so
  [`reportggstatsplotPostHoc()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplotPostHoc.md)
  has nothing to report from the plot.

- plotType:

  either "box", "violin", or "boxviolin" (default)

- selection:

  `"prespecified"` (default) always uses the parametric test (Welch's
  for independent groups; a paired t-test or a
  Greenhouse-Geisser-corrected repeated-measures ANOVA within subjects)
  and labels the means; the test is chosen from the design, not from a
  normality check. `"pretest"` reproduces colleyRstats 0.3.2: a
  Shapiro-Wilk check chooses between the parametric and the rank-based
  test (known problem: a non-significant Shapiro-Wilk test is not
  evidence of normality).

## Value

A `ggplot` object produced by
[`ggstatsplot::ggbetweenstats`](https://www.indrapatil.com/ggstatsplot/reference/ggbetweenstats.html),
which can be printed or further modified with `+`.

## Groups without variation

Welch's ANOVA is not defined when all values of a group are equal, e.g.
because nobody made an error there. This group gets a tiny variance, as
in
[`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md),
and a message says so. Without a defined test, the figure shows the data
only, and a warning gives the reason, e.g. that a group has a single
value, or that several groups are constant with different values.

## Naming

`plot_between_stats()` is the spelling used throughout the documentation
and the one to prefer in new code: the `report_*` / `plot_*` / `check_*`
prefixes make the API discoverable through autocomplete.

`ggbetweenstatsWithPriorNormalityCheck()` **\[superseded\]** is the
original name. Both names refer to the same function object, so they are
entirely interchangeable; the original remains fully supported and is
not scheduled for removal, and existing scripts keep working unchanged.

## Examples

``` r
# \donttest{

set.seed(123)

# Toy between-subject data: each participant sees one condition
main_df <- data.frame(
  CondID      = factor(rep(c("A", "B", "C"), each = 20)),
  tlx_mental  = rnorm(60, mean = 50, sd = 10)
)

# Custom x-axis labels
labels_xlab <- c("Condition A", "Condition B", "Condition C")


ggbetweenstatsWithPriorNormalityCheck(
  data = main_df,
  x = "CondID",
  y = "tlx_mental", ylab = "Mental Demand",
  xlabels = labels_xlab,
  showPairwiseComp = TRUE
)

# }
```
