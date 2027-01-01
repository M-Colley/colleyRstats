# Generate the Latex-text based on the ARTool (see <https://github.com/mjskay/ARTool>). The ART result must be piped into an anova(). Every main and interaction effect is reported, one sentence per term with F, df and p (see `only_significant`). P-values are rounded for the third digit. Each effect is accompanied by its partial eta squared, derived from the F statistic and its degrees of freedom with [`effectsize::F_to_eta2()`](https://easystats.github.io/effectsize/reference/F_to_eta2.html), and a two-sided 95% confidence interval. The effect size is labelled "computed on aligned ranks": the F test of an ART model is a test on aligned ranks, so the value does not describe the raw scores. A term is reported as an interaction when its name contains `":"`; each factor name is rendered as a `\Name` macro only when that is a safe new LaTeX command, and as escaped text otherwise. Attention: the independent variables of the formula and the term specifying the participant must be factors (i.e., use as.factor()).

To easily copy and paste the results to your manuscript, the following
commands must be defined in Latex:
`\newcommand{\F}[3]{$F({#1},{#2})={#3}$}` `\newcommand{\p}{\textit{p=}}`
`\newcommand{\pminor}{\textit{p$<$}}`

## Usage

``` r
reportART(
  model,
  dv = "Testdependentvariable",
  write_to_clipboard = FALSE,
  sink_to = NULL,
  only_significant = FALSE
)

report_art(
  model,
  dv = "Testdependentvariable",
  write_to_clipboard = FALSE,
  sink_to = NULL,
  only_significant = FALSE
)
```

## Arguments

- model:

  the model of the art

- dv:

  the name of the dependent variable that should be reported

- write_to_clipboard:

  whether to write to the clipboard

- sink_to:

  optional path of a `.tex` file to write the sentences to, so a
  manuscript can `\input{}` them

- only_significant:

  if `FALSE` (default) non-significant terms are reported too ("found no
  significant main effect of ..." with F, df, p and partial eta
  squared); `TRUE` reports significant terms only (the behaviour up to
  version 0.3.2).

## Value

Invisibly returns the reported sentence(s) as a character vector; the
text is also emitted via
[`message()`](https://rdrr.io/r/base/message.html).

## Naming

`report_art()` is the spelling used throughout the documentation and the
one to prefer in new code: the `report_*` / `plot_*` / `check_*`
prefixes make the API discoverable through autocomplete.

`reportART()` **\[superseded\]** is the original name. Both names refer
to the same function object, so they are entirely interchangeable; the
original remains fully supported and is not scheduled for removal, and
existing scripts keep working unchanged.

## Examples

``` r
# \donttest{
if (requireNamespace("ARTool", quietly = TRUE)) {
  set.seed(123)

  main_df <- data.frame(
    tlx_mental = stats::rnorm(80),
    Video      = factor(rep(c("A", "B"), each = 40)),
    gesture    = factor(rep(c("G1", "G2"), times = 40)),
    eHMI       = factor(rep(c("On", "Off"), each = 2, times = 20)),
    UserID     = factor(rep(1:20, each = 4))
  )

  art_model <- ARTool::art(
    tlx_mental ~ Video * gesture * eHMI +
      Error(UserID / (gesture * eHMI)),
    data = main_df
  )

  model_anova <- stats::anova(art_model)
  reportART(model_anova, dv = "mental demand")
}
#> The ART found no significant main effect of \Video{} on mental demand (\F{1}{18}{0.09}, \p{.762}, $\eta_{p}^{2}$ = .01, 95\% CI: [.00, .21], computed on aligned ranks). 
#> The ART found no significant main effect of \gesture{} on mental demand (\F{1}{18}{0.10}, \p{.758}, $\eta_{p}^{2}$ = .01, 95\% CI: [.00, .21], computed on aligned ranks). 
#> The ART found no significant main effect of \eHMI{} on mental demand (\F{1}{18}{0.15}, \p{.705}, $\eta_{p}^{2}$ = .01, 95\% CI: [.00, .22], computed on aligned ranks). 
#> The ART found no significant interaction effect of \Video{} $\times$ \gesture{} on mental demand (\F{1}{18}{0.45}, \p{.510}, $\eta_{p}^{2}$ = .02, 95\% CI: [.00, .28], computed on aligned ranks). 
#> The ART found no significant interaction effect of \Video{} $\times$ \eHMI{} on mental demand (\F{1}{18}{0.67}, \p{.424}, $\eta_{p}^{2}$ = .04, 95\% CI: [.00, .30], computed on aligned ranks). 
#> The ART found no significant interaction effect of \gesture{} $\times$ \eHMI{} on mental demand (\F{1}{18}{0.05}, \p{.824}, $\eta_{p}^{2}$ = .00, 95\% CI: [.00, .18], computed on aligned ranks). 
#> The ART found no significant interaction effect of \Video{} $\times$ \gesture{} $\times$ \eHMI{} on mental demand (\F{1}{18}{1.37}, \p{.258}, $\eta_{p}^{2}$ = .07, 95\% CI: [.00, .36], computed on aligned ranks). 
# }
```
