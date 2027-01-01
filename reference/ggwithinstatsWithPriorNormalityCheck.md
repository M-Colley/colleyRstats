# Compare within-subjects conditions with *ggwithinstats*

By default (`selection = "prespecified"`) the figure shows a paired
t-test (two conditions) or a repeated-measures ANOVA with paired
Student's t post-hoc tests, and labels the means. With
`selection = "pretest"` a normality check decides: if it passes, the
same tests are used, otherwise a Wilcoxon signed-rank or Friedman test
with Durbin-Conover post-hoc tests, and the medians are labelled.
Post-hoc p-values are Holm-adjusted. `x` and `y` are column names given
as strings, e.g. `"ConditionID"`.

## Usage

``` r
ggwithinstatsWithPriorNormalityCheck(
  data,
  x,
  y,
  ylab,
  xlabels = NULL,
  showPairwiseComp = TRUE,
  plotType = "boxviolin",
  subject,
  selection = c("prespecified", "pretest")
)

plot_within_stats(
  data,
  x,
  y,
  ylab,
  xlabels = NULL,
  showPairwiseComp = TRUE,
  plotType = "boxviolin",
  subject,
  selection = c("prespecified", "pretest")
)
```

## Arguments

- data:

  the data frame, in long format (one row per participant and condition)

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

- subject:

  the participant-ID column, as a string (e.g. `"participant"`).
  Required. It is the last argument so that existing positional calls
  keep their meaning.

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
[`ggstatsplot::ggwithinstats`](https://www.indrapatil.com/ggstatsplot/reference/ggwithinstats.html)
with additional significance annotations, which can be printed or
modified.

## Details

Observations are paired by the participant ID in `subject`, never by row
order. Before anything is computed, rows without a condition, outcome or
ID are dropped, participants lacking any condition are left out (with a
message saying how many and which), and more than one row per
participant and condition is an error – aggregate repeated trials first.
The figure, the pairwise tests and the normality check
([`check_normality_by_group()`](https://m-colley.github.io/colleyRstats/reference/check_normality_by_group.md)
with `subject`, i.e. on the paired differences or on the residuals of
the repeated-measures model) all use this same data. The condition
column is treated as a factor, so numeric condition codes are
categories.

## Conditions without variation

The parametric tests are not defined when the difference between two
conditions is the same for all participants. The figure then shows the
data only, and a warning gives the reason. When all participants have
the same value in two of several conditions, only this comparison has no
test, and
[`reportggstatsplotPostHoc()`](https://m-colley.github.io/colleyRstats/reference/reportggstatsplotPostHoc.md)
says so.

'afex' leaves out the Greenhouse-Geisser correction when there are fewer
participants than conditions, or when two conditions have the same value
for every participant. The figure has the corrected test, and a message
says so.

## Naming

`plot_within_stats()` is the spelling used throughout the documentation
and the one to prefer in new code: the `report_*` / `plot_*` / `check_*`
prefixes make the API discoverable through autocomplete.

`ggwithinstatsWithPriorNormalityCheck()` **\[superseded\]** is the
original name. Both names refer to the same function object, so they are
entirely interchangeable; the original remains fully supported and is
not scheduled for removal, and existing scripts keep working unchanged.

## Examples

``` r
# \donttest{

set.seed(123)

# Toy within-subject data: every participant sees every condition
main_df <- data.frame(
  Participant = factor(rep(1:20, each = 3)),
  CondID      = factor(rep(c("A", "B", "C"), times = 20)),
  tlx_mental  = rnorm(60, mean = 50, sd = 10)
)

# Custom x-axis labels
labels_xlab <- c("Condition A", "Condition B", "Condition C")


ggwithinstatsWithPriorNormalityCheck(
  data = main_df,
  x = "CondID", y = "tlx_mental",
  ylab = "Mental Demand",
  xlabels = labels_xlab,
  showPairwiseComp = TRUE,
  subject = "Participant"
)

# }
```
