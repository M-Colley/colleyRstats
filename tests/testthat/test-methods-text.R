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
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("afex")
  f <- quiet_fit(partly_singular(), "y", c("a", "b"), "id", rm_method = "lmm")
  rnd <- f$recommendation$random
  expect_identical(rnd$slopes, "a")
  expect_false(rnd$slope_interaction)
  expect_identical(rnd$dropped$slopes, c("a", "b"))
  expect_match(f$methods, "random slopes for `a` and `b` and their interaction were included in the initial model", fixed = TRUE)
  expect_match(f$methods, "simplified to `(1 | id) + (1 | id:a)`", fixed = TRUE)
})

test_that("the normality check belongs to the fitted model, or names the model it belongs to", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("car")
  skip_if_not_installed("afex")
  shapiro <- function(m) stats::shapiro.test(stats::residuals(m))$p.value
  check <- function(f) f$recommendation$assumptions$normality
  # a random-effects structure that was reduced
  f <- quiet_fit(partly_singular(), "y", c("a", "b"), "id", rm_method = "lmm", contrasts = FALSE)
  expect_identical(check(f)$p, shapiro(f$model))
  expect_identical(check(f)$formula, "y ~ a * b + (1 | id) + (1 | id:a)")
  expect_match(f$methods, "on the residuals of the linear mixed model indicated", fixed = TRUE)
  # an additive model of data with a large interaction
  set.seed(1)
  d <- expand.grid(r = 1:20, a = c("a1", "a2"), b = c("b1", "b2"))
  d$y <- stats::rnorm(80) + 6 * (as.integer(d$a) == as.integer(d$b))
  f <- quiet_fit(d, "y", c("a", "b"), interaction = FALSE, contrasts = FALSE)
  expect_identical(check(f)$p, shapiro(f$model))
  expect_lt(check(f)$p, 0.001)
  expect_false(f$recommendation$assumptions$normal)
  # Where the check chose the test, or the test has no such residuals
  f <- quiet_fit(d, "y", c("a", "b"), selection = "pretest", contrasts = FALSE)
  expect_match(f$methods, "residuals of the linear model `y ~ a * b` indicated", fixed = TRUE)
  f <- quiet_fit(d, "y", "a", contrasts = FALSE)
  expect_match(f$methods, "residuals of the linear model `y ~ a` indicated", fixed = TRUE)
})

test_that("a design with within and between factors is called mixed throughout", {
  skip_if_not_installed("afex")
  set.seed(3)
  d <- expand.grid(id = 1:16, w = c("a", "b", "c"))
  d$g <- ifelse(d$id > 8, "g2", "g1")
  d$y <- stats::rnorm(48) + stats::rnorm(16)[d$id]
  f <- quiet_fit(d, "y", c("w", "g"), "id", contrasts = FALSE)
  expect_match(f$methods, "A mixed-design ANOVA (Greenhouse-Geisser corrected; `afex::aov_car`) was fitted", fixed = TRUE)
  expect_match(f$text[[1]], "^A mixed-design ANOVA")
  expect_false(grepl("repeated-measures ANOVA", f$recommendation$rationale))
})

test_that("the printed call of a Type III ANOVA runs on the user's data", {
  skip_if_not_installed("afex")
  skip_if_not_installed("car")
  set.seed(1)
  your_data <- expand.grid(r = 1:12, a = c("a1", "a2"), b = c("b1", "b2"))
  your_data$y <- stats::rnorm(48)
  f <- quiet_fit(your_data, "y", c("a", "b"), selection = "pretest", contrasts = FALSE)
  expect_identical(f$engine, "afex")
  rec <- suppressMessages(recommend_test(your_data, "y", c("a", "b"), selection = "pretest"))
  for (call in c(f$recommendation$fit_call, rec$fit_call)) {
    again <- suppressWarnings(suppressMessages(eval(str2lang(call))))
    expect_equal(again$anova_table[["Pr(>F)"]], f$anova$p)
  }
})

test_that("contrasts stored with a factor do not change the omnibus tests", {
  skip_if_not_installed("ARTool")
  skip_if_not_installed("car")
  skip_if_not_installed("afex")
  set.seed(9)
  d <- data.frame(g = gl(3, 12), h = factor(rep(c("u", "v"), 18)))
  d$y <- exp(stats::rnorm(36, 0.5 * (d$g == 2) + 0.9 * (d$g == 3) * (d$h == "v")))
  coded <- d
  stats::contrasts(coded$g) <- stats::contr.treatment(3, base = 2)
  stats::contrasts(coded$h) <- stats::contr.treatment(2)
  for (route in c("prespecified", "pretest")) {
    fits <- lapply(list(d, coded), quiet_fit, "y", c("g", "h"), outcome_type = "continuous",
      selection = route, contrasts = FALSE)
    expect_equal(fits[[2]]$anova, fits[[1]]$anova)
  }
  expect_identical(fits[[1]]$engine, "art")
})

test_that("the order of the levels does not change the reported test", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  # Both data sets are singular in the full model. The order of the levels used to
  # decide which slopes were kept (three levels: p = .14 or p = .35).
  set.seed(31)
  two <- expand.grid(trial = 1:3, a = factor(c("a1", "a2")), id = factor(1:14))
  two$y <- stats::rnorm(14)[two$id] + stats::rnorm(14, 0.5, 0.5)[two$id] * (two$a == "a2") + stats::rnorm(84)
  set.seed(62)
  three <- expand.grid(trial = 1:3, a = factor(c("a1", "a2", "a3")), id = factor(1:14))
  three$y <- stats::rnorm(14)[three$id] + matrix(stats::rnorm(42, 0, 0.5), 14)[cbind(three$id, three$a)] + stats::rnorm(126)
  for (d in list(two, three)) {
    lv <- levels(d$a)
    fits <- lapply(list(lv, rev(lv), c(lv[-1], lv[1])), function(o) {
      quiet_fit(transform(d, a = factor(a, levels = o)), "y", "a", "id", rm_method = "lmm", contrasts = FALSE)
    })
    expect_length(unique(vapply(fits, `[[`, "", "random")), 1L)
    p <- vapply(fits, function(f) f$anova$p, numeric(1))
    expect_equal(p, rep(p[[1]], 3), tolerance = 1e-3)
  }
})

test_that("random effects are named as in the data", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("performance")
  skip_if_not_installed("parameters")
  set.seed(1)
  d <- expand.grid(r = 1:4, a = c("a 1", "a2", "a3"), id = 1:14)
  d$time_by_task <- stats::runif(nrow(d), 1, 150)
  d$y <- stats::rnorm(14)[d$id] + stats::rnorm(42, 0, 0.6)[interaction(d$id, d$a)] +
    stats::rnorm(14, 0, 0.01)[d$id] * d$time_by_task + stats::rnorm(nrow(d))
  names(d)[2:3] <- c("Display Type", "P id")
  m <- suppressMessages(lme4::lmer(
    y ~ `Display Type` + time_by_task + (1 | `P id`) + (1 | `P id`:`Display Type`) + (0 + scale(time_by_task) | `P id`), d
  ))
  txt <- expect_no_warning(suppressMessages(reportGLMM(m, dv = "y", coefficients = FALSE)))
  expect_match(txt, "from 42 levels of \\textit{P id:Display Type} and 14 levels of \\textit{P id}", fixed = TRUE, all = FALSE)
  expect_match(txt, "SD Intercept (P id:Display Type) = ", fixed = TRUE, all = FALSE)
  expect_match(txt, "SD scale(time\\_by\\_task) (P id) = ", fixed = TRUE, all = FALSE)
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
