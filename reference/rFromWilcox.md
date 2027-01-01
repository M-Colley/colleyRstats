# Calculation based on Rosenthal's formula (1994). N stands for the *number of observations*.

The conversion \\r = \|z\| / \sqrt{N}\\ is the convention of Rosenthal
(1994) and Field, Miles and Field (2012). It is superseded by
[`effectsize::rank_biserial()`](https://easystats.github.io/effectsize/reference/rank_biserial.html),
which also returns a confidence interval; `rFromWilcox()` is
soft-deprecated.

## Usage

``` r
rFromWilcox(wilcoxModel, N)
```

## Arguments

- wilcoxModel:

  the Wilcox model (an `htest` object from
  [`stats::wilcox.test()`](https://rdrr.io/r/stats/wilcox.test.html));
  its `alternative` is taken into account.

- N:

  number of observations (see Details: for paired tests the convention
  of Field et al. (2012) is N = 2n, which is not comparable to the
  matched-pairs rank-biserial correlation)

## Value

Invisibly returns a list with components:

- `r`: effect size as a numeric scalar.

- `z`: corresponding z-statistic.

- `text`: character string that is also sent to the console.

## Details

**What N is.** For an independent-samples test (Mann-Whitney) N is the
total number of observations. For a paired test (Wilcoxon signed-rank)
the convention of Field et al. (2012) is N = 2n, the number of
*measurements* (n pairs, two conditions); this treats the dependent
observations as independent units. The resulting r is therefore **not
comparable** to the matched-pairs rank-biserial correlation
(`effectsize::rank_biserial(x, y, paired = TRUE)`), which the other
reporters of this package print for the same comparison, and it is
smaller than r computed with N = n. For a paired comparison report
[`effectsize::rank_biserial()`](https://easystats.github.io/effectsize/reference/rank_biserial.html)
instead.

Computes \\r = \|z\| / \sqrt{N}\\, recovering \\z\\ from the test's
p-value. A two-sided p-value splits its probability over both tails, so
\\z = \Phi^{-1}(p/2)\\; a one-sided test (`alternative = "less"` or
`"greater"`, read from the test object) has it all in one tail, so \\z =
\Phi^{-1}(p)\\. Halving a one-sided p-value, as this function did before
0.3.0, overstates \\\|z\|\\ and therefore \\r\\.

\\r\\ is returned as a magnitude (non-negative); read the direction of
the effect from the data. With an exact p-value (small samples without
ties) the recovered \\z\\ is the normal deviate matching that p-value
rather than the test's normal-approximation statistic, and \\r\\ can be
above 1. Use `exact = FALSE` in
[`stats::wilcox.test()`](https://rdrr.io/r/stats/wilcox.test.html).

## References

Rosenthal, R. (1994). Parametric measures of effect size. In H. Cooper &
L. V. Hedges (Eds.), *The handbook of research synthesis* (pp. 231–244).
Russell Sage Foundation.

Field, A., Miles, J., & Field, Z. (2012). *Discovering statistics using
R*. Sage.

## Examples

``` r
set.seed(1)
d <- data.frame(
  group = rep(c("A", "B"), each = 10),
  value = rnorm(20)
)
w <- stats::wilcox.test(value ~ group, data = d, exact = FALSE)
rFromWilcox(w, N = nrow(d))
#> Warning: `rFromWilcox()` was deprecated in colleyRstats 0.4.0.
#> ℹ Please use `effectsize::rank_biserial()` instead.
#> value by group Effect Size, r = .177, z = -0.794
```
