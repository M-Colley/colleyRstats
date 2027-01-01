# Report statistical details for ggstatsplot.

Writes the omnibus test of a `ggbetweenstats()`/`ggwithinstats()` plot
as a sentence, naming the test statsExpressions ran and the effect size
it produced. Rank-based tests are reported with their \\\chi^2\\, *V* or
*W* statistic, t tests (including Yuen's trimmed-means test) as *t(df)*,
and ANOVA-type tests as *F(df1, df2)*. A plot made with `type = "bayes"`
carries a Bayes factor instead of a p-value; it is reported as
\\BF\_{10}\\ together with the evidence category of Jeffreys (1961), as
classified by
[`effectsize::interpret_bf()`](https://easystats.github.io/effectsize/reference/interpret_bf.html).

## Usage

``` r
reportggstatsplot(
  p,
  iv = "independent",
  dv = "Testdependentvariable",
  write_to_clipboard = FALSE,
  sink_to = NULL
)

report_ggstatsplot(
  p,
  iv = "independent",
  dv = "Testdependentvariable",
  write_to_clipboard = FALSE,
  sink_to = NULL
)
```

## Arguments

- p:

  the object returned by ggwithinstats or ggbetweenstats

- iv:

  the independent variable

- dv:

  the dependent variable

- write_to_clipboard:

  whether to write to the clipboard

- sink_to:

  optional path of a `.tex` file to write the sentence to, so a
  manuscript can `\input{}` it

## Value

Invisibly returns the reported sentence(s) as a character vector; the
text is also emitted via
[`message()`](https://rdrr.io/r/base/message.html).

## Details

The effect size is followed by its confidence interval. statsExpressions
returns one-sided intervals (upper bound 1) for eta, omega and epsilon
squared and Kendall's W; these are never printed as two-sided intervals.
For an F-based eta or omega squared the two-sided interval is recomputed
from the noncentral F distribution when
[`effectsize::F_to_eta2()`](https://easystats.github.io/effectsize/reference/F_to_eta2.html)
or
[`effectsize::F_to_omega2()`](https://easystats.github.io/effectsize/reference/F_to_eta2.html)
reproduces the reported estimate; otherwise the one-sided lower bound is
printed and labelled as such. The interval of omega squared is wider
than the one of
[`effectsize::F_to_omega2()`](https://easystats.github.io/effectsize/reference/F_to_eta2.html),
which covers the true value less often than its confidence level says.
For Welch's ANOVA, omega squared is computed from the number of
observations. The value in a figure of 'ggstatsplot' is too large,
because
[`effectsize::F_to_omega2()`](https://easystats.github.io/effectsize/reference/F_to_eta2.html)
uses the degrees of freedom of Welch's test instead. A message names
both values. The plot functions of this package show the correct value.
Bootstrap intervals (rank-based tests) are not seeded: call
[`set.seed()`](https://rdrr.io/r/base/Random.html) (or fix the seed when
making the plot) for reproducibility.

## Naming

`report_ggstatsplot()` is the spelling used throughout the documentation
and the one to prefer in new code: the `report_*` / `plot_*` / `check_*`
prefixes make the API discoverable through autocomplete.

`reportggstatsplot()` **\[superseded\]** is the original name. Both
names refer to the same function object, so they are entirely
interchangeable; the original remains fully supported and is not
scheduled for removal, and existing scripts keep working unchanged.

## Examples

``` r
# \donttest{
library(ggstatsplot)
#> You can cite this package as:
#>      Patil, I. (2021). Visualizations with statistical details: The 'ggstatsplot' approach.
#>      Journal of Open Source Software, 6(61), 3167, doi:10.21105/joss.03167
library(dplyr)
#> 
#> Attaching package: ‘dplyr’
#> The following object is masked from ‘package:colleyRstats’:
#> 
#>     replace_values
#> The following objects are masked from ‘package:stats’:
#> 
#>     filter, lag
#> The following objects are masked from ‘package:base’:
#> 
#>     intersect, setdiff, setequal, union

# Generate a plot
plt <- ggbetweenstats(mtcars, am, mpg)

reportggstatsplot(plt, iv = "am", dv = "mpg")
#> A Welch Two Sample t-test found a significant effect of \am{} on mpg (t(18.33)=-3.77, \p{.001}, $g_{Hedges}$ = -1.35, 95\% CI: [-2.17, -0.51]). 
# }
```
