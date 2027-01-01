# Classify the measurement scale of an outcome variable

Decides how a dependent variable should be modelled by inspecting its
type and distribution of values. The measurement scale is the first
branch of a principled model choice: it dictates the *family* (Gaussian,
binomial, Poisson, cumulative-link) before any distributional assumption
is checked.

## Usage

``` r
classify_outcome(y, ordinal_max_levels = 11L)
```

## Arguments

- y:

  The outcome vector.

- ordinal_max_levels:

  Integer. Integer-valued numerics with at most this many distinct
  values are treated as ordinal (Likert-like). Default 11 (covers 0-10
  and 1-11 scales).

## Value

A single string, one of `"continuous"`, `"ordinal"`, `"binary"`,
`"count"`, or `"nominal"`.

## Details

The rules are deliberately simple and transparent:

- ordered factor \\\rightarrow\\ `"ordinal"`;

- logical, a factor with two observed levels, a character vector with
  two distinct values, or a numeric coded `0`/`1` \\\rightarrow\\
  `"binary"`;

- unordered factor/character with more than two levels \\\rightarrow\\
  `"nominal"`;

- a numeric with at most two distinct values that are *not* `0`/`1` – a
  1–7 item on which only 6 and 7 were ticked, or a yes/no item coded 1/2
  – is *not* taken for binary: it is classified as `"ordinal"` (whole
  numbers) or `"continuous"`, with a warning;

- integer-valued numeric with at most `ordinal_max_levels` distinct
  values (a Likert-type item) \\\rightarrow\\ `"ordinal"`;

- non-negative whole numbers that are all multiples of 5 within \\\[0,
  100\]\\ (the shape of a raw NASA-TLX subscale or a 0–100 slider in
  steps of 5) \\\rightarrow\\ `"continuous"`, with a message;

- whole numbers within \\\[0, 100\]\\ with zeros and more than 20
  distinct values (the shape of a 0–100 slider or visual analogue scale)
  \\\rightarrow\\ `"continuous"`, with a message;

- other non-negative whole numbers containing zeros (more than
  `ordinal_max_levels` distinct values) \\\rightarrow\\ `"count"`,
  announced with a message that says how to override it;

- other whole numbers without zeros (a summed questionnaire score)
  \\\rightarrow\\ `"continuous"`, with a message. Integer values alone
  never imply a count; pass `outcome_type = "count"` for counts without
  zeros;

- any other numeric, a time difference or a date \\\rightarrow\\
  `"continuous"`.

The heuristics can never be perfect (a 1–7 Likert item and a small count
are genuinely ambiguous); pass an explicit `outcome_type` to
[`recommend_test()`](https://m-colley.github.io/colleyRstats/reference/recommend_test.md)
or
[`fit_recommended()`](https://m-colley.github.io/colleyRstats/reference/fit_recommended.md)
when you want to override them.

## Examples

``` r
classify_outcome(rnorm(50)) # "continuous"
#> [1] "continuous"
classify_outcome(factor(sample(1:5, 50, TRUE), ordered = TRUE)) # "ordinal"
#> [1] "ordinal"
classify_outcome(sample(0:1, 50, TRUE)) # "binary"
#> [1] "binary"
classify_outcome(rpois(50, 3)) # "count", with a message
#> [1] "ordinal"
```
