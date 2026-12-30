# report Dunn test as a table. Customizable with sensible defaults.

The table lists the comparisons with their \\Z\\, p-value, rank-biserial
correlation and its 95% confidence interval; significance is marked in
the `Sig.` column (unless `only_significant = TRUE`, which lists
significant comparisons only). FSA's \\Z\\ for "A - B" is positive when
A has the higher mean rank, which the caption states. The p-value column
is headed "p-adjusted" and the caption names the correction read from
the test object; a test run with `method = "none"` gets the header "p"
and a caption saying the p-values are not adjusted. P-values are never
rounded across .05 or .01.

## Usage

``` r
reportDunnTestTable(
  d = NULL,
  data,
  iv = "testiv",
  dv = "testdv",
  orderByP = FALSE,
  numberDigitsForPValue = 4,
  latexSize = "small",
  orderText = TRUE,
  style = c("hline", "booktabs"),
  sink_to = NULL,
  only_significant = FALSE,
  subject = NULL
)

report_dunn_test_table(
  d = NULL,
  data,
  iv = "testiv",
  dv = "testdv",
  orderByP = FALSE,
  numberDigitsForPValue = 4,
  latexSize = "small",
  orderText = TRUE,
  style = c("hline", "booktabs"),
  sink_to = NULL,
  only_significant = FALSE,
  subject = NULL
)
```

## Arguments

- d:

  the dunn test object

- data:

  the data frame

- iv:

  independent variable

- dv:

  dependent variable

- orderByP:

  whether to order by the p value

- numberDigitsForPValue:

  the number of digits to show

- latexSize:

  which size for the text

- orderText:

  whether to order the comparisons alphabetically; ignored when
  `orderByP = TRUE`

- style:

  table rule style: `"hline"` (default, classic `\hline` rules) or
  `"booktabs"` (journal-standard `\toprule`/`\midrule`/`\bottomrule`;
  needs `\usepackage{booktabs}`).

- sink_to:

  optional path of a `.tex` file to write the table to, so a manuscript
  can `\input{}` it

- only_significant:

  if `FALSE` (default) all comparisons are listed and the `Sig.` column
  marks the significant ones; `TRUE` lists significant comparisons only.

- subject:

  optional name of the participant column; the function stops if a
  subject occurs in more than one level of `iv` (see
  [`reportDunnTest()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTest.md)).

## Value

Invisibly returns the rendered LaTeX table as a string (or `NULL` when
xtable is unavailable); the table is also printed.

## Naming

`report_dunn_test_table()` is the spelling used throughout the
documentation and the one to prefer in new code: the `report_*` /
`plot_*` / `check_*` prefixes make the API discoverable through
autocomplete.

`reportDunnTestTable()` **\[superseded\]** is the original name. Both
names refer to the same function object, so they are entirely
interchangeable; the original remains fully supported and is not
scheduled for removal, and existing scripts keep working unchanged.

## Examples

``` r
# \donttest{
if (requireNamespace("FSA", quietly = TRUE)) {
  # Use built-in iris data
  data(iris)

  # Dunn test on Sepal.Length by Species
  d <- FSA::dunnTest(Sepal.Length ~ Species,
    data   = iris,
    method = "holm"
  )

  # Report the Dunn test
  reportDunnTestTable(d,
    data = iris,
    iv   = "Species",
    dv   = "Sepal.Length"
  )
}
#>   Kruskal-Wallis rank sum test
#> 
#> data: x and g
#> Kruskal-Wallis chi-squared = 96.9374, df = 2, p-value = 0
#> 
#>                       Dunn's Pairwise Comparison of x by g                      
#>                                      (Holm)                                     
#> 
#> Col Mean-│
#> Row Mean │     setosa   versicol
#> ─────────┼──────────────────────
#> versicol │  -6.106326
#>          │     0.0000*
#>          │
#> virginic │  -9.741784  -3.635458
#>          │     0.0000*    0.0003*
#> 
#> FWER = 0.05
#> Reject Ho if adjusted p ≤ FWER with stopping rule, where (unadjusted) p = Pr(|Z| ≥ |z|)
#> % latex table generated in R 4.6.2 by xtable 1.8-8 package
#> % Wed Dec 30 17:28:56 2026
#> \begin{table}[ht]
#> \centering
#> \caption{Dunn post-hoc comparisons for independent variable \Species{} and dependent variable Sepal.Length. Positive Z-values mean that the first-named level has the higher mean rank; for negative Z-values, the second-named level does. p-values are Holm-adjusted. Effect size reported as rank-biserial correlation (r) with a two-sided 95\% confidence interval.} 
#> \label{tab:posthoc-Species-Sepal.Length}
#> \begingroup\small
#> \begin{tabular}{lrllll}
#>   \hline
#> Comparison & Z & p-adjusted & r & 95\% CI & Sig. \\ 
#>   \hline
#> setosa - versicolor & -6.1063 & $<$.001 & .87 & [.80, .91] & yes \\ 
#>   setosa - virginica & -9.7418 & $<$.001 & .97 & [.95, .98] & yes \\ 
#>   versicolor - virginica & -3.6355 & $<$.001 & .58 & [.41, .71] & yes \\ 
#>    \hline
#> \end{tabular}
#> \endgroup
#> \end{table}
# }
```
