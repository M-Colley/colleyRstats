# The methods paragraph of fit_recommended() goes into the manuscript, so it has
# to read as a report of what was done.

quiet_fit <- function(...) suppressWarnings(suppressMessages(fit_recommended(..., verbose = FALSE)))
phrase <- function(...) colleyRstats:::.test_phrase(...)

test_that("the methods sentence of a fitted analysis reports and does not advise", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  set.seed(9)
  d <- expand.grid(id = factor(1:12), trial = 1:3, a = c("a1", "a2"))
  d$y <- stats::rnorm(12)[d$id] + stats::rnorm(nrow(d))
  rec <- suppressMessages(recommend_test(d, "y", "a", "id", rm_method = "lmm"))
  expect_match(rec$methods_text, "is therefore recommended; report it with `reportGLMM()`.", fixed = TRUE)
  sink <- withr::local_tempfile(fileext = ".tex")
  f <- quiet_fit(d, "y", "a", "id", rm_method = "lmm", sink_to = sink)
  expect_match(f$methods, "A Linear Mixed Model (LMM; `lmerTest::lmer`) was fitted.", fixed = TRUE)
  expect_false(any(grepl("report it with", c(f$methods, f$sentences, readLines(sink)), fixed = TRUE)))
})

test_that("each recommendation reads as the subject of a sentence", {
  expect_identical(phrase("Welch's ANOVA", "f"), "Welch's ANOVA (`f`)")
  expect_identical(phrase("Mann-Whitney U test", "f"), "A Mann-Whitney U test (`f`)")
  expect_identical(
    phrase("Repeated-measures ANOVA (Greenhouse-Geisser corrected)", "f"),
    "A repeated-measures ANOVA (Greenhouse-Geisser corrected; `f`)"
  )
  expect_identical(phrase("Intercept-only linear model (no predictors)", "f"),
                   "An intercept-only linear model (no predictors; `f`)")
  expect_identical(phrase("One-way ANOVA (parametric)", "f"), "A one-way ANOVA (parametric; `f`)")
  expect_identical(phrase("Kruskal-Wallis + Dunn's test", "f"),
                   "A Kruskal-Wallis test with Dunn's post hoc test (`f`)")
  expect_identical(phrase("Generalized Linear Mixed Model (GLMM), negative binomial", "f"),
                   "A Generalized Linear Mixed Model (GLMM) with a negative binomial distribution (`f`)")
  expect_identical(phrase("Aligned Rank Transform (ART), repeated measures", "f"),
                   "An Aligned Rank Transform (ART) analysis of repeated measures (`f`)")
  expect_identical(phrase("Rank-based repeated measures (nparLD)", "f"),
                   "A rank-based ANOVA-type test for repeated measures (nparLD; `f`)")
})

test_that("a classical test was used, a model was fitted", {
  set.seed(1)
  d <- data.frame(g = rep(c("A", "B", "C"), each = 12), y = stats::rnorm(36))
  expect_match(quiet_fit(d, "y", "g")$methods, "Welch's ANOVA (`stats::oneway.test`) was used.", fixed = TRUE)
  expect_match(quiet_fit(d, "y", "g", selection = "pretest")$methods, "A one-way ANOVA (parametric; `stats::aov`) was fitted.",
    fixed = TRUE
  )
})

# Slope variance in `a` and none in `b`: the reduction removes the slope of b
# and keeps the one of a.
partly_singular <- function() {
  set.seed(21)
  d <- expand.grid(id = factor(1:20), trial = 1:4, a = c("a1", "a2"), b = c("b1", "b2"))
  slope <- stats::rnorm(20, 0, 2)
  noise <- stats::rnorm(nrow(d), 0, 0.5)
  # no by-participant variation in the effect of b
  key <- interaction(d$id, d$b)
  noise <- noise - stats::ave(noise, key) + stats::ave(noise, d$id)
  d$y <- stats::rnorm(20)[d$id] + slope[d$id] * (d$a == "a2") + noise
  d
}

test_that("the recorded random slopes are those of the fitted model", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("afex")
  f <- quiet_fit(partly_singular(), "y", c("a", "b"), "id", rm_method = "lmm")
  rnd <- f$recommendation$random
  expect_identical(rnd$slopes, "a")
  expect_false(rnd$slope_interaction)
  expect_identical(rnd$dropped$slopes, c("a", "b"))
  expect_match(f$methods, "random slopes for `a` and `b` and their interaction were included in the initial model", fixed = TRUE)
  expect_match(f$methods, "simplified to `(1 + a", fixed = TRUE)
})

test_that("uncorrelated random slopes do not depend on the order of two levels", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("afex")
  set.seed(11)
  d <- expand.grid(id = factor(1:18), trial = 1:4, a = c("a1", "a2"))
  int <- stats::rnorm(18)
  # The slopes are proportional to the intercepts, so their correlation is 1.
  d$y <- int[d$id] + (0.4 + int[d$id]) * (d$a == "a2") + stats::rnorm(nrow(d))
  rev <- transform(d, a = factor(a, levels = c("a2", "a1")))
  fits <- lapply(list(d, rev), quiet_fit, "y", "a", "id", rm_method = "lmm")
  expect_identical(fits[[1]]$random, "(1 + a || id)")
  expect_equal(fits[[1]]$anova$p, fits[[2]]$anova$p, tolerance = 1e-4)
  expect_match(fits[[1]]$methods, "random slopes of the fitted model refer to sum-to-zero contrasts", fixed = TRUE)
})

test_that("the order of two levels does not decide whether a fit is singular", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("afex")
  # The correlation of the full model is 1 in both orders. The smallest component
  # is 0 in one order and just above the default tolerance of lme4 in the other.
  set.seed(31)
  d <- expand.grid(trial = 1:3, a = factor(c("a1", "a2")), id = factor(1:14))
  d$y <- stats::rnorm(14)[d$id] + stats::rnorm(14, 0.5, 0.5)[d$id] * (d$a == "a2") + stats::rnorm(84)
  rev <- transform(d, a = factor(a, levels = c("a2", "a1")))
  fits <- lapply(list(d, rev), quiet_fit, "y", "a", "id", rm_method = "lmm")
  expect_identical(fits[[2]]$random, fits[[1]]$random)
  expect_equal(fits[[2]]$anova$p, fits[[1]]$anova$p, tolerance = 1e-4)
  expect_match(fits[[1]]$methods, "singular: `lme4::isSingular(tol = 0.01)`", fixed = TRUE)
})

test_that("random effects of an expanded model are named after the predictor", {
  skip_if_not_installed("afex")
  skip_if_not_installed("performance")
  skip_if_not_installed("parameters")
  set.seed(5)
  d <- expand.grid(id = factor(1:16), trial = 1:3, a = c("a1", "a2"), b = c("b1", "b2"))
  d$y <- stats::rnorm(16)[d$id] + stats::rnorm(16)[d$id] * (d$a == "a2") * (d$b == "b2") + stats::rnorm(nrow(d))
  # do.call() puts the data into the call: afex evaluates it in its own frames.
  m <- suppressWarnings(suppressMessages(
    do.call(afex::lmer_alt, list(y ~ a * b + (a * b || id), data = d, expand_re = TRUE, check_contrasts = TRUE))
  ))
  txt <- grep("^The random effects had", suppressMessages(reportGLMM(m, dv = "y", coefficients = FALSE)), value = TRUE)
  expect_match(txt, "SD a1 (id) = ", fixed = TRUE)
  expect_match(txt, "SD a1:b1 (id) = ", fixed = TRUE)
  expect_false(grepl("re1|by", txt))
})

test_that("statistics are formatted in one way", {
  fmt <- function(name) getFromNamespace(name, "colleyRstats")
  expect_identical(fmt(".fmt_num")(c(-0.001, -0.004, -0.006, 0, NA)), c("0.00", "0.00", "-0.01", "0.00", "NA"))
  expect_identical(fmt(".fmt_bounded")(-0.001), ".00")
  expect_identical(fmt(".fmt_stat")("t", 3.2, 100000), "$t(100000) = 3.20$")
  expect_identical(fmt(".fmt_alpha")(0.05), ".05")
  expect_identical(fmt(".fmt_alpha")(0.005), ".005")
  expect_match(suppressMessages(suppressWarnings(rFromNPAV(0.02, N = 180)))$text, "\\effectsize{.173}, Z=-2.33", fixed = TRUE)
})

test_that("plot_fit() writes small and larger p-values alike", {
  tests <- data.frame(term = c("a", "b"), df1 = 1, df2 = 20, statistic = 5, stat_name = "F", p = c(0.0001, 0.012))
  txt <- colleyRstats:::.fit_plot_tests(tests)
  expect_match(txt[[1]], "p < .001", fixed = TRUE)
  expect_match(txt[[2]], "p = .012", fixed = TRUE)
})
