# Compare independent groups with *ggbetweenstats* and asterisks

As
[`ggbetweenstatsWithPriorNormalityCheck()`](https://m-colley.github.io/colleyRstats/reference/ggbetweenstatsWithPriorNormalityCheck.md),
but the significant comparisons are drawn as asterisk brackets (\*\*\* p
\< .001, \*\* p \< .01,

- p \< .05) instead of p-values. The brackets come from the same test as
  the figure: with two groups, the omnibus test in the subtitle
  (ggstatsplot runs no post-hoc test then, and a second test of the same
  pair could disagree with it); with more, the Games-Howell tests
  (parametric), whose p-values are adjusted for all pairs, or the
  Holm-adjusted Dunn tests (non-parametric).

## Usage

``` r
ggbetweenstatsWithPriorNormalityCheckAsterisk(
  data,
  x,
  y,
  ylab,
  xlabels,
  plotType = "boxviolin",
  selection = c("prespecified", "pretest")
)

plot_between_stats_asterisk(
  data,
  x,
  y,
  ylab,
  xlabels,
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
[`ggstatsplot::ggbetweenstats`](https://www.indrapatil.com/ggstatsplot/reference/ggbetweenstats.html)
with additional significance annotations, which can be printed or
modified.

## Naming

`plot_between_stats_asterisk()` is the spelling used throughout the
documentation and the one to prefer in new code: the `report_*` /
`plot_*` / `check_*` prefixes make the API discoverable through
autocomplete.

`ggbetweenstatsWithPriorNormalityCheckAsterisk()` **\[superseded\]** is
the original name. Both names refer to the same function object, so they
are entirely interchangeable; the original remains fully supported and
is not scheduled for removal, and existing scripts keep working
unchanged.

## Groups without variation

Welch's ANOVA is not defined when all values of a group are equal, e.g.
because nobody made an error there. This group gets a tiny variance, as
in
[`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md),
and a message says so. Without a defined test, the figure shows the data
only, and a warning gives the reason, e.g. that a group has a single
value, or that several groups are constant with different values.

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


ggbetweenstatsWithPriorNormalityCheckAsterisk(
  data = main_df,
  x = "CondID", y = "tlx_mental", ylab = "Mental Demand", xlabels = labels_xlab
)

# }
```
