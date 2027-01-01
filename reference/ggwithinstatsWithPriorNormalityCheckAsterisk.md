# Compare within-subjects conditions with *ggwithinstats* and asterisks

As
[`ggwithinstatsWithPriorNormalityCheck()`](https://m-colley.github.io/colleyRstats/reference/ggwithinstatsWithPriorNormalityCheck.md)
– including pairing by `subject` and dropping participants who lack a
condition – but the significant comparisons are drawn as asterisk
brackets (\*\*\* p \< .001, \*\* p \< .01, \* p \< .05) instead of
p-values. The brackets come from the same test as the figure: with two
conditions, the omnibus paired test in the subtitle; with more, the
Holm-adjusted paired Student's t (parametric) or Durbin-Conover
(non-parametric) tests ggstatsplot itself would compute, paired by
participant.

## Usage

``` r
ggwithinstatsWithPriorNormalityCheckAsterisk(
  data,
  x,
  y,
  ylab,
  xlabels,
  plotType = "boxviolin",
  subject,
  selection = c("prespecified", "pretest")
)

plot_within_stats_asterisk(
  data,
  x,
  y,
  ylab,
  xlabels,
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

## Naming

`plot_within_stats_asterisk()` is the spelling used throughout the
documentation and the one to prefer in new code: the `report_*` /
`plot_*` / `check_*` prefixes make the API discoverable through
autocomplete.

`ggwithinstatsWithPriorNormalityCheckAsterisk()` **\[superseded\]** is
the original name. Both names refer to the same function object, so they
are entirely interchangeable; the original remains fully supported and
is not scheduled for removal, and existing scripts keep working
unchanged.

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


ggwithinstatsWithPriorNormalityCheckAsterisk(
  data = main_df,
  x = "CondID", y = "tlx_mental",
  ylab = "Mental Demand", xlabels = labels_xlab,
  subject = "Participant"
)

# }
```
