# Report ART contrasts (art.con) as a LaTeX table. Customizable with sensible defaults. Companion to [`reportDunnTestTable()`](https://m-colley.github.io/colleyRstats/reference/reportDunnTestTable.md).

The table lists the contrasts (all of them unless
`only_significant = TRUE`; the `Sig.` column marks significance) with
their test statistic – a column headed *t*, or *z* when emmeans reports
z ratios – its degrees of freedom (fractional Kenward-Roger or
Satterthwaite dfs are shown to two decimals, not rounded to integers;
the column is omitted for z ratios), the p-value and the rank-biserial
correlation. The p-value column is headed "p-adjusted" and the caption
names the correction read from the contrast summary; with
`adjust = "none"` the header is "p" and the caption says the p-values
are not adjusted. A positive statistic means the first-named level is
higher on the aligned-rank scale.

## Usage

``` r
reportArtConTable(
  ac,
  data,
  iv = "testiv",
  dv = "testdv",
  paired = NULL,
  id = NULL,
  orderByP = FALSE,
  numberDigitsForPValue = 4,
  latexSize = "small",
  orderText = TRUE,
  style = c("hline", "booktabs"),
  sink_to = NULL,
  only_significant = FALSE
)

report_art_con_table(
  ac,
  data,
  iv = "testiv",
  dv = "testdv",
  paired = NULL,
  id = NULL,
  orderByP = FALSE,
  numberDigitsForPValue = 4,
  latexSize = "small",
  orderText = TRUE,
  style = c("hline", "booktabs"),
  sink_to = NULL,
  only_significant = FALSE
)
```

## Arguments

- ac:

  the contrast object returned by
  [`ARTool::art.con()`](https://rdrr.io/pkg/ARTool/man/art.con.html) (or
  its [`summary()`](https://rdrr.io/r/base/summary.html))

- data:

  the raw data frame used to fit the model

- iv:

  independent variable (the contrasted factor)

- dv:

  dependent variable

- paired:

  whether to compute the rank-biserial effect size for paired
  (within-subjects) data. `NULL` (default) decides from the data: the
  matched-pairs rank-biserial correlation
  (`effectsize::rank_biserial(Pair(x, y) ~ 1)`) is used when `id` is
  given and subjects occur in both conditions of a contrast. If `id` is
  missing and the ART model has a participant term (an `(1 | id)` or
  `Error()` term), the function stops and asks for `id`. `TRUE` requires
  `id`; `FALSE` forces the independent-samples version (the default up
  to version 0.3.2, which understates the effect size for
  within-subjects data).

- id:

  the subject/pairing column. Replicate trials per subject and condition
  are averaged before pairing.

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

  table rule style: `"hline"` (default) or `"booktabs"`
  (`\toprule`/`\midrule`/`\bottomrule`; needs `\usepackage{booktabs}`).

- sink_to:

  optional path of a `.tex` file to write the table to, so a manuscript
  can `\input{}` it

- only_significant:

  if `FALSE` (default) every contrast is reported, non-significant ones
  in a sentence (or table row) of their own with the statistics; `TRUE`
  restores the earlier behaviour of reporting significant contrasts
  only. Tables mark significance in a `Sig.` column.

## Value

Invisibly returns the rendered LaTeX table as a string (or `NULL` when
xtable is unavailable); the table is also printed.

## Naming

`report_art_con_table()` is the spelling used throughout the
documentation and the one to prefer in new code: the `report_*` /
`plot_*` / `check_*` prefixes make the API discoverable through
autocomplete.

`reportArtConTable()` **\[superseded\]** is the original name. Both
names refer to the same function object, so they are entirely
interchangeable; the original remains fully supported and is not
scheduled for removal, and existing scripts keep working unchanged.

## Examples

``` r
# \donttest{
if (requireNamespace("ARTool", quietly = TRUE) &&
  requireNamespace("emmeans", quietly = TRUE)) {
  set.seed(123)
  n <- 20
  df <- data.frame(
    UserID = factor(rep(seq_len(n), times = 3)),
    mode   = factor(rep(c("Hand", "Eye", "Both"), each = n)),
    prime  = factor(rep(rep(c("A", "B"), each = n / 2), times = 3))
  )
  df$score <- as.numeric(df$mode) * 2 + stats::rnorm(nrow(df))

  m  <- ARTool::art(score ~ mode * prime + Error(UserID / mode), data = df)
  ac <- ARTool::art.con(m, ~ mode, adjust = "holm")
  reportArtConTable(ac, data = df, iv = "mode", dv = "score", id = "UserID")
}
#> NOTE: Results may be misleading due to involvement in interactions
#> % latex table generated in R 4.6.2 by xtable 1.8-8 package
#> % Wed Dec 30 17:28:55 2026
#> \begin{table}[ht]
#> \centering
#> \caption{Post-hoc ART-C contrasts for independent variable \mode{} and dependent variable \score{}. Positive t-values mean that the first-named level is higher than the second-named on the aligned-rank scale; for negative t-values, the second-named level is. p-values are Holm-adjusted. Effect size reported as rank-biserial correlation (r) with a two-sided 95\% confidence interval.} 
#> \label{tab:artcon-mode-score}
#> \begingroup\small
#> \begin{tabular}{lrlllll}
#>   \hline
#> Comparison & t & df & p-adjusted & r & 95\% CI & Sig. \\ 
#>   \hline
#> Both - Eye & -6.64 & 36 & $<$.001 & .97 & [.92, .99] & yes \\ 
#>   Both - Hand & -13.95 & 36 & $<$.001 & 1.00 & [1.00, 1.00] & yes \\ 
#>   Eye - Hand & -7.31 & 36 & $<$.001 & 1.00 & [1.00, 1.00] & yes \\ 
#>    \hline
#> \end{tabular}
#> \endgroup
#> \end{table}
# }
```
