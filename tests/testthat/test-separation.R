# A condition with only the lowest or only the highest outcome value makes a
# coefficient infinite. Wald tests are then not significant, however large the effect.

quiet <- function(expr) suppressWarnings(suppressMessages(expr))

# Twice the difference in log-likelihood between two models of the same data
lr <- function(null, full) 2 * (as.numeric(stats::logLik(full)) - as.numeric(stats::logLik(null)))

# Three conditions with 7, 9 and 0 successes in 15 observations
successes <- function() {
  data.frame(
    g = factor(rep(c("a", "b", "c"), each = 15)),
    y = rep(rep(1:0, 3), c(7, 8, 9, 6, 0, 15)),
    x = (7 * rep(1:15, 3)) %% 15
  )
}


test_that("a condition without events gets likelihood-ratio tests", {
  skip_if_not_installed("emmeans")
  d <- successes()
  expect_no_warning(f <- fit_recommended(d, "y", "g", outcome_type = "binary", verbose = FALSE))
  full <- quiet(stats::glm(y ~ g, stats::binomial(), d))
  expect_identical(f$separation, "`g` = c")
  expect_true(f$converged)
  expect_identical(f$anova$method, "LRT")
  expect_equal(f$anova$statistic, lr(stats::glm(y ~ 1, stats::binomial(), d), full), tolerance = 1e-6)
  expect_lt(f$anova$p, 0.001) # the Wald test gives .766

  # Each comparison is the test against the model in which both conditions are one.
  merged <- function(a, b) {
    d$m <- factor(ifelse(d$g == b, a, as.character(d$g)))
    lr(quiet(stats::glm(y ~ m, stats::binomial(), d)), full)
  }
  chisq <- c(merged("a", "b"), merged("a", "c"), merged("b", "c"))
  expect_equal(f$contrasts$statistic, chisq, tolerance = 1e-6)
  expect_equal(f$contrasts$p.value, stats::p.adjust(stats::pchisq(chisq, 1, lower.tail = FALSE), "holm"), tolerance = 1e-6)
  expect_equal(f$contrasts$estimate, c((7 / 8) / (9 / 6), Inf, Inf), tolerance = 1e-6)
  expect_identical(is.na(f$contrasts$SE), c(FALSE, TRUE, TRUE))
  expect_identical(is.na(f$contrasts$upper.CL), c(FALSE, TRUE, TRUE))

  expect_match(f$methods, "With `g` = c, `y` has only one value, so a coefficient of the model is infinite (separation).", fixed = TRUE)
  expect_match(f$text[1], "Type III likelihood-ratio $\\chi^2$ tests", fixed = TRUE)
  expect_match(f$text[4], "was significant ($OR = \\infty$, $\\chi^2(1) = 11.87$, \\padj{.001}, Holm-adjusted).", fixed = TRUE)
  expect_match(paste(utils::capture.output(print(f)), collapse = "\n"), "Tests       : likelihood-ratio tests", fixed = TRUE)
  expect_match(plot_fit(f)$labels$subtitle, "g: chi-squared(2) = ", fixed = TRUE)

  # Another adjustment than those of p.adjust() is not possible.
  expect_message(
    expect_message(
      tukey <- fit_recommended(d, "y", "g", outcome_type = "binary", adjust = "tukey"), "Holm's method"
    ), "Wald tests are not valid then"
  )
  expect_equal(tukey$contrasts$p.value, f$contrasts$p.value)
  none <- quiet(fit_recommended(d, "y", "g", outcome_type = "binary", adjust = "none", verbose = FALSE))
  expect_equal(none$contrasts$p.value, stats::pchisq(chisq, 1, lower.tail = FALSE), tolerance = 1e-6)
})


test_that("the texts say when a binary outcome has few events", {
  skip_if_not_installed("emmeans")
  # 0 and 4 successes in 15 trials: the likelihood-ratio test gives p = .013, and Fisher's
  # exact test p = .10.
  d <- data.frame(ui = rep(c("a", "b"), each = 15), hit = rep(c(0, 1, 0), c(15, 4, 11)))
  few <- "The rarer value of `hit` occurs only 4 times. With fewer than 10 such values, likelihood-ratio tests can find effects too often."
  run <- function(...) fit_recommended(d, "hit", "ui", ...)
  said <- testthat::capture_messages(fit <- run())
  expect_match(said, few, fixed = TRUE, all = FALSE)
  expect_match(fit$methods, few, fixed = TRUE)
  expect_equal(fit$anova$p, 0.013, tolerance = 0.05)
  sentences <- quiet(reportGLMM(stats::glm(hit ~ ui, stats::binomial, d), dv = "hit"))
  expect_match(sentences, "occurs only 4 times", fixed = TRUE, all = FALSE)

  text <- colleyRstats:::.few_events_text
  counts <- data.frame(ui = c("a", "b"), hit = c(0, 1), miss = c(15, 14), n = 15)
  one <- "occurs only once"
  expect_match(text(quiet(stats::glm(cbind(hit, miss) ~ ui, stats::binomial, counts)), "hit"), one, fixed = TRUE)
  expect_match(text(quiet(stats::glm(hit / n ~ ui, stats::binomial, counts, weights = n)), "hit"), one, fixed = TRUE)
  d$hit <- factor(ifelse(d$hit == 1, "no", "yes")) # "no" is the first level and the rarer one
  expect_match(text(quiet(stats::glm(hit ~ ui, stats::binomial, d)), "hit"), "only 4 times", fixed = TRUE)
  expect_null(text(stats::glm(I(ui == "a") ~ 1, stats::binomial, d), "ui"))
  expect_null(text(stats::glm(c(0, 1) ~ 1, stats::poisson), "n"))
})


test_that("several conditions with one outcome value are compared correctly", {
  skip_if_not_installed("emmeans")
  d <- successes()
  d$y[d$g == "b"] <- 1
  f <- fit_recommended(d, "y", "g", outcome_type = "binary", verbose = FALSE)
  expect_identical(f$separation, c("`g` = b", "`g` = c"))
  expect_equal(f$contrasts$estimate, c(0, Inf, Inf))
  expect_true(all(f$contrasts$p.value < 0.01))
  # Two conditions without events do not differ. Their ratio is 0 / 0.
  d$y[d$g == "b"] <- 0
  f <- fit_recommended(d, "y", "g", outcome_type = "binary", verbose = FALSE)
  expect_equal(f$contrasts$estimate, c(Inf, Inf, NA))
  expect_equal(f$contrasts$p.value[3], 1)
  expect_match(f$text[5], "was not significant \\(\\$\\\\chi\\^2\\(1\\) = 0.00\\$, ")

  skip_if_not_installed("ordinal")
  # The same rating in a and b
  d$rating <- ifelse(d$g == "c", 1 + d$x %% 5, 1)
  f <- fit_recommended(d, "rating", "g", outcome_type = "ordinal", verbose = FALSE)
  expect_equal(f$contrasts$estimate, c(NA, -Inf, -Inf))
  expect_match(f$text[3], "was not significant \\(\\$\\\\chi\\^2\\(1\\) = 0.00\\$, ")
})


test_that("one empty cell of events in a factorial design is found", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("car")
  d <- expand.grid(r = 1:12, a = factor(c("a1", "a2")), b = factor(c("b1", "b2")))
  d$y <- as.integer(d$r <= c(6, 5, 8, 0)[interaction(d$a, d$b)])
  f <- fit_recommended(d, "y", c("a", "b"), outcome_type = "binary", verbose = FALSE)
  expect_identical(f$separation, "`a` = a2 and `b` = b2")
  sum_coded <- quiet(stats::glm(y ~ a * b, stats::binomial(), d, contrasts = list(a = "contr.sum", b = "contr.sum")))
  ref <- quiet(car::Anova(sum_coded, type = 3, test.statistic = "LR"))
  expect_equal(f$anova$statistic, ref[["LR Chisq"]], tolerance = 1e-4)
  # Without the interaction, no coefficient is infinite.
  f <- fit_recommended(d, "y", c("a", "b"), outcome_type = "binary", interaction = FALSE, verbose = FALSE)
  expect_null(f$separation)
  expect_identical(unique(f$anova$method), "Wald")
})


test_that("an effect that is averaged over a condition without events has no test", {
  skip_if_not_installed("emmeans")
  # 4 and 15 successes of 20 for p and q in a and b, and none in c
  d <- expand.grid(r = 1:20, g = c("a", "b", "c"), h = c("p", "q"))
  d$y <- as.integer(d$r <= ifelse(d$h == "p", 4, 15) & d$g != "c")
  d$y[d$g == "b" & d$r == 5] <- 1
  warnings <- testthat::capture_warnings(f <- fit_recommended(d, "y", c("g", "h"), outcome_type = "binary", verbose = FALSE))
  expect_length(warnings, 1L)
  expect_match(warnings, "All values are equal with `g` = c and `h` = p, and also with `g` = c and `h` = q, so the effects", fixed = TRUE)
  expect_identical(f$warnings, warnings)
  expect_identical(is.na(f$anova$p), c(FALSE, TRUE, FALSE))
  expect_match(f$text, "The main effect of \\textit{h} on y could not be assessed ($p$ = NA).", fixed = TRUE, all = FALSE)
  expect_identical(is.na(f$contrasts$p.value), f$contrasts$term == "h")
  # The interaction and the additive model have the tests of the other conditions.
  rest <- droplevels(d[d$g != "c", ])
  fit <- function(formula) stats::glm(formula, stats::binomial(), rest)
  expect_equal(f$anova$statistic[3], lr(fit(y ~ g + h), fit(y ~ g * h)), tolerance = 1e-6)
  expect_equal(f$anova$df1, c(2, 1, 1))
  f <- fit_recommended(d, "y", c("g", "h"), outcome_type = "binary", interaction = FALSE, verbose = FALSE)
  expect_equal(f$anova$statistic[2], lr(fit(y ~ g), fit(y ~ g + h)), tolerance = 1e-6)
})


test_that("a slope that is averaged over a condition with one value has no test", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("ordinal")
  set.seed(1)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), each = 30)), x = stats::rnorm(90))
  eta <- ifelse(d$g == "a", 1, -0.5) * d$x
  d$hit <- stats::rbinom(90, 1, stats::plogis(eta))
  d$errors <- stats::rpois(90, exp(0.5 + eta / 2))
  d$rating <- as.integer(cut(eta + stats::rlogis(90), c(-Inf, -1, 0, 1, Inf)))
  d[d$g == "c", c("hit", "errors", "rating")] <- rep(c(1, 0, 4), each = 30)
  rest <- droplevels(d[d$g != "c", ])
  check <- function(y, type, fit) {
    expect_warning(f <- fit_recommended(d, y, c("g", "x"), outcome_type = type, verbose = FALSE), "All values are equal with `g` = c, so the effects", fixed = TRUE)
    expect_identical(f$anova$term, c("g", "x", "g:x"))
    expect_identical(is.na(f$anova$p), c(FALSE, TRUE, FALSE), label = y)
    # The interaction has the test of the other conditions.
    expect_equal(f$anova$statistic[3], lr(fit("g + x"), fit("g * x")), tolerance = 1e-4, label = y)
    expect_equal(f$anova$df1, c(2, 1, 1), label = y)
    f$model
  }
  model <- check("hit", "binary", function(rhs) stats::glm(paste("hit ~", rhs), stats::binomial(), rest))
  check("errors", "count", function(rhs) stats::glm(paste("errors ~", rhs), stats::poisson(), rest))
  check("rating", "ordinal", function(rhs) ordinal::clm(stats::as.formula(paste("factor(rating) ~", rhs)), data = rest))
  # The coefficients of a model: the slope in c cannot be compared with the one in a.
  none <- grep("could not be assessed", quiet(reportGLMM(model, dv = "hit")), fixed = TRUE, value = TRUE)
  expect_length(none, 2L)
  expect_match(none[1], "main effect of \\textit{x}", fixed = TRUE)
  expect_match(none[2], "(\\textit{c} vs.\\ \\textit{a}) $\\times$ \\textit{x}", fixed = TRUE)
})


test_that("all models of counts, ratings and binary outcomes handle such conditions", {
  skip_on_cran() # slow
  for (p in c("lme4", "glmmTMB", "ordinal", "MASS", "emmeans")) skip_if_not_installed(p)
  set.seed(1)
  d <- expand.grid(trial = 1:4, g = factor(c("a", "b", "c")), id = factor(1:16))
  u <- stats::rnorm(16, sd = 0.8)[d$id]
  d$hit <- stats::rbinom(nrow(d), 1, stats::plogis(u))
  d$errors <- stats::rpois(nrow(d), exp(0.5 + u))
  d$tasks <- stats::rnbinom(nrow(d), mu = exp(0.8 + u), size = 1)
  d$rating <- pmin(5, pmax(1, round(3 + u + stats::rnorm(nrow(d)))))
  d[d$g == "c", c("hit", "errors", "tasks")] <- 0
  d$rating[d$g == "c"] <- 5
  d$stage <- factor(d$rating, ordered = TRUE)
  binomial <- stats::binomial()
  poisson <- stats::poisson()
  nbinom2 <- glmmTMB::nbinom2()
  one <- d[d$trial == 1, ]
  one[one$g == "b", "tasks"] <- one[one$g == "b", "tasks"] * 4

  check <- function(data, y, type, engine, fit, cluster = NULL) {
    f <- quiet(fit_recommended(data, y, "g", cluster, outcome_type = type, random_slopes = if (!is.null(cluster)) character(0), verbose = FALSE))
    expect_identical(f$engine, engine)
    expect_identical(f$separation, "`g` = c", label = engine)
    expect_true(f$converged, label = engine)
    expect_length(grep("converge", f$warnings), 0L)
    expect_equal(f$anova$statistic, lr(quiet(fit("1")), quiet(fit("g"))), tolerance = 1e-3, label = engine)
    expect_lt(f$anova$p, 0.001)
    expect_identical(is.finite(f$contrasts$estimate), c(TRUE, FALSE, FALSE), label = engine)
    expect_true(all(f$contrasts$p.value[2:3] < 0.01), label = engine)
    expect_length(grep("\\infty$, $\\chi^2(1) = ", f$text, fixed = TRUE), if (identical(type, "ordinal")) 0L else 2L)
    expect_length(grep("R\\^2", f$text), 0L)
    f
  }
  form <- function(y, rhs, re = "") stats::as.formula(paste(y, "~", rhs, re))
  re <- "+ (1 | id)"
  check(one, "tasks", "count", "glmnb", function(x) MASS::glm.nb(form("tasks", x), one))
  check(one, "rating", "ordinal", "clm", function(x) ordinal::clm(form("stage", x), data = one))
  check(d, "hit", "binary", "glmer", function(x) lme4::glmer(form("hit", x, re), d, binomial, nAGQ = 20), "id")
  check(d, "errors", "count", "glmer", function(x) lme4::glmer(form("errors", x, re), d, poisson, nAGQ = 20), "id")
  check(d, "tasks", "count", "glmmtmb", function(x) glmmTMB::glmmTMB(form("tasks", x, re), d, nbinom2), "id")
  f <- check(d, "rating", "ordinal", "clmm", function(x) ordinal::clmm(form("stage", x, re), data = d, nAGQ = 20), "id")
  expect_equal(f$contrasts$estimate[2:3], c(-Inf, -Inf))
  expect_match(f$text[length(f$text)], " = -\\infty$ ($OR = 0$), $\\chi^2(1) = ", fixed = TRUE)

  # A condition with one outcome value has no information on its own random slope.
  f <- quiet(fit_recommended(d, "hit", "g", cluster = "id", verbose = FALSE))
  expect_true(f$random_effects_steps$singular[1])
  expect_false(grepl("1 + g", f$random, fixed = TRUE))
  expect_match(f$methods, "not identified (a condition has only one outcome value)", fixed = TRUE)
})


test_that("the tests are right when the model does not converge", {
  skip_on_cran() # slow
  for (p in c("lme4", "ordinal", "emmeans")) skip_if_not_installed(p)
  # The Hessian of clmm() is wrong here, with a standard error below 0.1 for the infinite
  # coefficient. The expected values come from nested models.
  d <- data.frame(
    id = factor(rep(1:12, 3)), g = rep(c("a", "b", "c"), each = 12),
    y = c(4, 3, 2, 3, 5, 1, 1, 5, 2, 3, 4, 2, rep(5, 12), 2, 4, 2, 3, 5, 1, 1, 3, 2, 5, 4, 1)
  )
  f <- fit_recommended(d, "y", "g", "id", outcome_type = "ordinal", verbose = FALSE)
  expect_identical(f$separation, "`g` = b")
  # Condition b has the probability one, so the maximum is that of the other conditions.
  rest <- d[d$g != "b", ]
  loglik <- function(formula, data) {
    as.numeric(stats::logLik(ordinal::clmm(stats::update(formula, ordered(y) ~ . + (1 | id)), data, nAGQ = 20)))
  }
  chisq <- 2 * (loglik(~g, rest) - c(loglik(~1, d), loglik(~ I(g == "c"), d), loglik(~1, rest), loglik(~ I(g == "a"), d)))
  expect_equal(f$anova$statistic, chisq[1], tolerance = 1e-4)
  expect_equal(f$contrasts$statistic, chisq[2:4], tolerance = 1e-4)
  # Everything that is finite is the same as without condition b.
  m <- summary(ordinal::clmm(ordered(y) ~ g + (1 | id), data = rest, nAGQ = 20))$coefficients
  expect_equal(f$contrasts$estimate, c(-Inf, -m["gc", "Estimate"], Inf), tolerance = 1e-3)
  expect_equal(f$contrasts$SE[2], m["gc", "Std. Error"], tolerance = 1e-3)
  expect_match(f$text[length(f$text)], "= \\infty$ ($OR = \\infty$), ", fixed = TRUE)

  # glmer() stops with an error for the null model in which b and c are equal.
  d <- data.frame(id = factor(rep(1:12, 4)), g = rep(c("a", "b", "c", "d"), each = 12), y = 0L)
  d$y[c(18, 25, 28, 30, 32, 34:36, (37:48)[-c(6, 10)])] <- 1L
  f <- fit_recommended(d, "y", "g", "id", verbose = FALSE)
  chisq <- c(1.4298, 12.674, 21.788, 7.3680, 15.407, 1.8605)
  expect_equal(f$contrasts$statistic, chisq, tolerance = 1e-4)
  expect_equal(f$contrasts$p.value, stats::p.adjust(stats::pchisq(chisq, 1, lower.tail = FALSE), "holm"), tolerance = 1e-3)
  expect_length(f$warnings, 0L)
})


test_that("the conditions that are infinite under a null hypothesis are found", {
  expect_identical(.can_cancel(diag(1), matrix(c(1, -2, 0), 1)), c(TRUE, TRUE, TRUE))
  expect_identical(.can_cancel(diag(1), matrix(c(1, 2, 0), 1)), c(FALSE, FALSE, TRUE))
  expect_identical(.can_cancel(diag(2), cbind(c(1, 0), c(0, 1), c(-1, -1), c(1, 1))), rep(TRUE, 4))
  expect_identical(.can_cancel(diag(2), cbind(c(1, 0), c(0, 1), c(-1, 0))), c(TRUE, FALSE, TRUE))
  expect_identical(.can_cancel(diag(1), matrix(0, 1, 0)), logical(0))
  # 39 conditions: all but the first one have a partner with the opposite sign.
  expect_identical(.can_cancel(diag(20), cbind(diag(20), -diag(20)[, -1L])), c(FALSE, rep(TRUE, 38)))
  # Rounding errors are no coefficients.
  expect_identical(.can_cancel(t(c(0, 1)), cbind(c(5, 1e-15), c(3, 2e-15))), c(TRUE, TRUE))
})


test_that("the reports do not need the data of the fit", {
  skip_on_cran() # slow
  for (p in c("parameters", "emmeans", "lme4", "glmmTMB")) skip_if_not_installed(p)
  d <- successes()
  d$id <- factor(rep(1:15, 3))
  binomial <- stats::binomial()
  report <- function(m) quiet(reportGLMM(m, dv = "y"))
  m <- quiet(stats::glm(y ~ g + x, binomial, d))
  before <- report(m)
  d <- d[order(d$y), ][1:20, ]
  expect_identical(report(m), before)

  d <- successes()
  d$id <- factor(rep(1:15, 3))
  form <- y ~ g + (1 | id)
  m <- quiet(lme4::glmer(form, d, binomial))
  inside <- function(f, dat, ...) quiet(f(form, data = dat, family = binomial, ...))
  expect_identical(report(inside(lme4::glmer, d)), report(m))
  # A REML fit has no likelihood ratio, so the model is refitted.
  expect_identical(report(inside(glmmTMB::glmmTMB, d, REML = TRUE))[2:4], report(m)[2:4])
})


test_that("infinite coefficients are not tested without a likelihood", {
  skip_if_not_installed("parameters")
  skip_if_not_installed("emmeans")
  d <- successes()
  m <- quiet(stats::glm(y ~ g, stats::quasipoisson(), d))
  text <- testthat::capture_messages(s <- reportGLMM(m, dv = "y"))
  expect_match(text, "could not be computed (likelihood-ratio tests need a maximum likelihood fit of", fixed = TRUE, all = FALSE)
  expect_match(s[1], "Such coefficients are not tested.", fixed = TRUE)
  expect_match(s[2], "$IRR = 1.29$, 95\\% CI $[", fixed = TRUE)
  expect_match(s[3], "on y could not be assessed ($IRR = 0$, $p$ = NA).", fixed = TRUE)

  skip_if_not_installed("ordinal")
  d$rating <- factor(ifelse(d$g == "c", 5, 1 + d$x %% 5), ordered = TRUE)
  d$id <- factor(rep(1:15, 3))
  # The functions of 'ordinal' find each other only when the package is attached.
  suppressPackageStartupMessages(withr::local_package("ordinal"))
  m <- quiet(ordinal::clmm2(rating ~ g, random = id, data = d, Hess = TRUE))
  s <- quiet(reportCLMM(m, dv = "rating"))
  expect_match(s[2], "The contrast \\textit{b} vs.\\ \\textit{a} of \\textit{g} on rating was not significant ($OR = ", fixed = TRUE)
  expect_match(s[3], "on rating could not be assessed ($OR = \\infty$, $p$ = NA).", fixed = TRUE)
})


test_that("the reporters use likelihood-ratio tests for such conditions", {
  skip_if_not_installed("parameters")
  skip_if_not_installed("emmeans")
  d <- successes()
  m <- quiet(stats::glm(y ~ g + x, stats::binomial(), d))
  s <- quiet(reportGLMM(m, dv = "y"))
  ref <- quiet(stats::drop1(m, test = "LRT"))
  expect_match(s[1], "With \\texttt{g} = c, \\texttt{y} has only one value", fixed = TRUE)
  expect_match(s[1], "All tests are likelihood-ratio tests.", fixed = TRUE)
  expect_match(s[2], sprintf("$\\chi^2(2) = %.2f$", ref["g", "LRT"]), fixed = TRUE)
  expect_match(s[3], sprintf("$\\chi^2(1) = %.2f$", ref["x", "LRT"]), fixed = TRUE)
  expect_match(s[5], "of \\textit{g} on y was significant ($OR = 0$, $\\chi^2(1) = ", fixed = TRUE)
  expect_match(s[6], sprintf("The slope of .* 95.* CI .*2\\(1\\) = %.2f", ref["x", "LRT"]))

  # A numeric predictor that separates the outcome
  d$high <- as.integer(d$x > 9)
  s <- quiet(reportGLMM(quiet(stats::glm(high ~ x, stats::binomial(), d)), dv = "high"))
  expect_match(s[1], "A coefficient of the model is infinite or almost infinite (separation).", fixed = TRUE)
  expect_match(s[3], "The slope of \\textit{x} on high was significant ($OR = \\infty$, $\\chi^2(1) = ", fixed = TRUE)

  skip_if_not_installed("ordinal")
  d$rating <- factor(ifelse(d$g == "c", 5, 1 + d$x %% 5), ordered = TRUE)
  m <- quiet(ordinal::clm(rating ~ g, data = d))
  s <- quiet(reportCLMM(m, dv = "rating"))
  chisq <- lr(ordinal::clm(rating ~ 1, data = d), m)
  expect_match(s[2], sprintf("was significant ($\\chi^2(2) = %.2f$", chisq), fixed = TRUE)
  expect_match(s[3], "95\\% CI $[", fixed = TRUE)
  expect_match(s[4], "$OR = \\infty$", fixed = TRUE)
})


test_that("the null models keep offsets, weights, random effects and rows", {
  skip_if_not_installed("lme4")
  set.seed(3)
  d <- successes()
  d$id <- factor(rep(1:15, 3))
  d$n <- 6
  d$s <- ifelse(d$g == "c", 0, stats::rbinom(45, 6, 0.4))
  d$time <- stats::runif(45, 1, 5)
  d$count <- ifelse(d$g == "c", 0, stats::rpois(45, d$time))
  d$gap <- replace(d$g, 5, NA)
  complete <- d[!is.na(d$gap), ]
  binomial <- stats::binomial()
  poisson <- stats::poisson()
  check <- function(model, null, full = model) {
    model <- quiet(model)
    b <- colnames(.fixed_matrix(model))
    L <- diag(length(b))[grepl("^g", b), , drop = FALSE]
    colnames(L) <- b
    expect_equal(.lrt(model, list(L))$chisq, lr(quiet(null), quiet(full)), tolerance = 1e-6)
    expect_length(.separation(model), 1L)
  }
  check(stats::glm(count ~ g + offset(log(time)), poisson, d), stats::glm(count ~ offset(log(time)), poisson, d))
  check(stats::glm(count ~ g, poisson, d, offset = log(time)), stats::glm(count ~ 1, poisson, d, offset = log(time)))
  check(stats::glm(s / n ~ g, binomial, d, weights = n), stats::glm(s / n ~ 1, binomial, d, weights = n))
  check(stats::glm(cbind(s, n - s) ~ g, binomial, d), stats::glm(cbind(s, n - s) ~ 1, binomial, d))
  check(stats::glm(y ~ g, binomial, d, subset = time > 2), stats::glm(y ~ 1, binomial, d, subset = time > 2))
  check(stats::glm(y ~ gap, binomial, d), stats::glm(y ~ 1, binomial, complete))
  check(stats::glm(y ~ 0 + x + g, binomial, d), stats::glm(y ~ 0 + x, binomial, d))
  null <- lme4::glmer(count ~ offset(log(time)) + (1 | id), complete, poisson, nAGQ = 20)
  full <- quiet(lme4::glmer(count ~ gap + offset(log(time)) + (1 | id), d, poisson, nAGQ = 20))
  check(full, null)
  check(lme4::glmer(count ~ gap + offset(log(time)) + (1 | id), d, poisson), null, full)
  skip_if_not_installed("glmmTMB")
  check(glmmTMB::glmmTMB(count ~ gap + (1 | id), d, poisson, offset = log(time)), null, full)
  check(
    glmmTMB::glmmTMB(count ~ g + (1 | id) + (1 | x), d, poisson, offset = log(time)),
    glmmTMB::glmmTMB(count ~ (1 | id) + (1 | x), d, poisson, offset = log(time))
  )
})


test_that("binary and count models with one random intercept use quadrature", {
  skip_on_cran() # slow
  for (p in c("lme4", "emmeans")) skip_if_not_installed(p)
  # The log-likelihood of a model with one row per participant and group
  exact <- function(m, density) {
    b <- lme4::fixef(m)
    sd <- lme4::getME(m, "theta")
    d <- lme4::getME(m, "X") %*% b
    y <- lme4::getME(m, "y")
    sum(vapply(split(seq_along(y), lme4::getME(m, "flist")[[1L]]), function(i) {
      log(stats::integrate(Vectorize(function(u) stats::dnorm(u) * prod(density(y[i], d[i] + sd * u))), -9, 9,
        subdivisions = 1000, rel.tol = 1e-8
      )$value)
    }, numeric(1)))
  }
  # Successes in three trials of 12 participants per group
  s <- c(2, 0, 3, 3, 0, 1, 0, 2, 0, 0, 3, 0, 1, 0, 1, 0, 3, 0, 0, 3, 3, 0, 3, 0)
  d <- data.frame(id = factor(rep(1:36, each = 3)), g = rep(c("a", "b", "c"), each = 36))
  d$y <- as.integer(rep(1:3, 36) <= rep(c(s, rep(0, 12)), each = 3))
  fit <- function(data) fit_recommended(data, "y", "g", "id", verbose = FALSE)
  f <- quiet(fit(d[d$g != "c", ]))
  expect_match(f$recommendation$fit_call, "family = binomial, nAGQ = 50", fixed = TRUE)
  expect_equal(as.numeric(stats::logLik(f$model)), exact(f$model, function(y, eta) stats::plogis(ifelse(y > 0, eta, -eta))), tolerance = 1e-4)
  # Without successes in c, the test is 12.51 with the likelihood from a fine grid. The
  # default of glmer() gives 2.09. A model of the user is refitted.
  f <- quiet(fit(d))
  expect_equal(f$anova$statistic, 12.51, tolerance = 5e-3)
  m <- quiet(lme4::glmer(y ~ g + (1 | id), d, stats::binomial()))
  expect_equal(.omnibus_table(m)$statistic, f$anova$statistic, tolerance = 1e-3)

  d$n <- rep(c(0, 2, 1), 36)
  rec <- quiet(recommend_test(d, "n", "g", "id", outcome_type = "count"))
  expect_match(rec$fit_call, "family = poisson, nAGQ = 20", fixed = TRUE)
})


test_that("the null models keep the arguments that change the likelihood", {
  for (p in c("ordinal", "glmmTMB", "emmeans")) skip_if_not_installed(p)
  d <- successes()
  tests <- function(m) quiet(.omnibus_table(m))$statistic
  # Arguments of a function that has ended
  d$rating <- factor(ifelse(d$g == "c", 5, 1 + d$x %% 5), ordered = TRUE)
  fit <- function(formula, type, vary) quiet(ordinal::clm(formula, data = d, threshold = type, nominal = vary))
  for (thresholds in c("flexible", "equidistant")) {
    full <- fit(rating ~ g, thresholds, ~x)
    expect_equal(tests(full), lr(fit(rating ~ 1, thresholds, ~x), full), tolerance = 1e-5)
  }

  # "~ ." means the conditional formula of the model, with the tested term.
  set.seed(5)
  d <- expand.grid(trial = 1:4, id = factor(1:12), g = c("a", "b", "c"))
  d$y <- stats::rpois(nrow(d), exp(1.2 + 0.3 * (d$g == "b"))) * stats::rbinom(nrow(d), 1, 0.7) * (d$g != "c")
  zip <- function(formula, zi) quiet(glmmTMB::glmmTMB(formula, d, stats::poisson(), ziformula = zi))
  expected <- 2 * (zip(y ~ 1, ~g)$fit$objective - zip(y ~ g, ~g)$fit$objective)
  expect_equal(tests(zip(y ~ g, ~.)), expected, tolerance = 1e-3)
})


test_that("a term after a minus sign is left out of the null models", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  set.seed(21)
  d <- expand.grid(trial = 1:3, id = factor(1:16), g = c("a", "b", "c"))
  d$h <- factor(ifelse(as.integer(d$id) %% 2, "p", "q"))
  d$y <- stats::rpois(nrow(d), exp(1 + stats::rnorm(16, sd = 0.5)[d$id])) * (d$g != "c")
  check <- function(fun) {
    expected <- quiet(.omnibus_table(fun(y ~ g + h + (1 | id), d, stats::poisson())))
    expect_identical(expected$method, c("LRT", "LRT"))
    expect_equal(quiet(.omnibus_table(fun(y ~ g * h + (1 | id) - g:h, d, stats::poisson()))), expected, tolerance = 1e-4)
  }
  check(lme4::glmer)
  skip_if_not_installed("glmmTMB")
  check(glmmTMB::glmmTMB)
})


test_that("a 'glmmTMB' model with a flat likelihood still gets its tests", {
  skip_on_cran() # slow
  skip_if_not_installed("glmmTMB")
  d <- successes()
  d$id <- factor(rep(1:15, 3))
  m <- quiet(glmmTMB::glmmTMB(x ~ g + (1 | id), d, stats::poisson()))
  L <- matrix(c(1, 0), 1, dimnames = list(NULL, c("gb", "gc")))
  expected <- quiet(.lrt(m, list(L)))
  # logLik() is NA for such a model, for example when a variance is zero.
  m$sdr$pdHess <- FALSE
  expect_true(is.na(stats::logLik(m)))
  expect_equal(quiet(.lrt(m, list(L))), expected)
  expect_false(is.na(expected$p))
})


test_that("counts without zeros are constant when all of them are one", {
  skip_on_cran() # slow
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("emmeans")
  set.seed(12)
  d <- expand.grid(trial = 1:3, id = factor(1:12), g = factor(c("a", "b", "c")))
  d$y <- ifelse(d$g == "c", 1, 1 + stats::rpois(nrow(d), exp(0.8 + stats::rnorm(12, sd = 0.4)[d$id])))
  # With zeros, which have a part of their own in a hurdle model
  d$z <- d$y * (d$trial > 1)
  for (family in c("truncated_poisson", "truncated_nbinom2")) for (zi in c(~0, ~1)) {
    d$count <- if (identical(zi, ~0)) d$y else d$z
    fit <- function(formula) quiet(glmmTMB::glmmTMB(formula, d, get(family, asNamespace("glmmTMB"))(), ziformula = zi))
    m <- fit(count ~ g + (1 | id))
    expect_identical(quiet(.separation(m)), if (identical(zi, ~0)) "`g` = c" else character(0), label = family)
    test <- quiet(.omnibus_table(m))
    expected <- 2 * (fit(count ~ 1 + (1 | id))$fit$objective - m$fit$objective)
    expect_equal(test$statistic, expected, tolerance = 1e-3, label = family)
    expect_lt(test$p, 1e-6)
  }
})


test_that("a 'glmmTMB' model without over-dispersion gets the tests of the plain model", {
  skip_on_cran() # slow
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("emmeans")
  # The same successes in a and b, and none in c. The successes vary less than binomial
  # ones, so the optimizer of the beta-binomial model fails.
  d <- expand.grid(item = 1:3, g = factor(c("a", "b", "c")), id = factor(1:16))
  d$s <- (c(3, 4, 5)[d$item] + (as.integer(d$id) %% 4 - 2)) * (d$g != "c")
  m <- quiet(glmmTMB::glmmTMB(cbind(s, 8 - s) ~ g + (1 | id), d, glmmTMB::betabinomial()))
  rest <- droplevels(d[d$g != "c", ])
  fit <- function(formula) glmmTMB::glmmTMB(formula, rest, stats::binomial())
  L <- matrix(c(1, 0), 1, dimnames = list(NULL, c("gb", "gc")))
  expect_equal(quiet(.lrt(m, list(L)))$chisq, 0, tolerance = 1e-4)
  rest$s[rest$g == "b"] <- rest$s[rest$g == "b"] + 1
  d$s[d$g == "b"] <- d$s[d$g == "b"] + 1
  m <- quiet(glmmTMB::glmmTMB(cbind(s, 8 - s) ~ g + (1 | id), d, glmmTMB::betabinomial()))
  expected <- lr(fit(cbind(s, 8 - s) ~ (1 | id)), fit(cbind(s, 8 - s) ~ g + (1 | id)))
  expect_equal(quiet(.lrt(m, list(L)))$chisq, expected, tolerance = 1e-3)
})


test_that("a 'glmmTMB' model with over-dispersion keeps its family in the null models", {
  skip_on_cran() # slow
  skip_if_not_installed("glmmTMB")
  # The optimizer of 'glmmTMB' reports a failure when the random slope has no variance.
  tmb <- function(f, d, ...) quiet(glmmTMB::glmmTMB(f, d, family = glmmTMB::nbinom2(), ...))
  bfgs <- glmmTMB::glmmTMBControl(optimizer = stats::optim, optArgs = list(method = "BFGS"))
  best <- function(f, d) max(vapply(list(tmb(f, d), tmb(f, d, control = bfgs)), function(m) -m$fit$objective, numeric(1)))
  for (seed in c(2, 5, 34)) {
    set.seed(seed)
    d <- expand.grid(trial = 1:5, ui = c("a", "b"), id = factor(1:12))
    d$z <- stats::rnorm(120)
    d$n <- stats::rnbinom(120, mu = exp(1 + 0.5 * stats::rnorm(12)[d$id]), size = 2)
    m <- tmb(n ~ ui + z + (z | id), d)
    chisq <- colleyRstats:::.lrt(m, list(cbind("(Intercept)" = 0, uib = 1, z = 0)))$chisq
    expect_equal(chisq, 2 * (best(n ~ ui + z + (z | id), d) - best(n ~ z + (z | id), d)), tolerance = 0.02)
  }
})

test_that("mixed nominal models get likelihood-ratio tests", {
  skip_on_cran() # slow
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("nnet")
  # All participants make the same choices. So the variance of their intercepts is zero,
  # and the tests are those of a model without random effects.
  d <- expand.grid(trial = 1:6, `my g` = c("a", "b", "c"), id = factor(1:12))
  d$pick <- strsplit("bus bus car car bike bike bus bus bus car bike bike bus car car car bus car", " ")[[1]]
  run <- function(d, x = "my g", ...) {
    quiet(fit_recommended(d, "pick", x, cluster = "id", random_slopes = character(0), verbose = FALSE, ...))
  }
  expected <- function(d) {
    deviance <- function(f) nnet::multinom(f, d, trace = FALSE, maxit = 1000, reltol = 1e-12)$deviance
    deviance(pick ~ 1) - deviance(pick ~ `my g`)
  }

  # "bike" never occurs with c.
  f <- run(d)
  expect_identical(f$separation, "`pick` = bike and `my g` = c")
  expect_equal(f$anova$statistic, expected(d), tolerance = 1e-3)
  expect_equal(f$anova$df1, 4)
  expect_true(f$converged)
  expect_match(f$methods, "Poisson model of the counts (Chen & Kuo, 2001) with maximum likelihood.", fixed = TRUE)
  expect_match(f$methods, "There is no observation with `pick` = bike and `my g` = c, so a coefficient of the model is infinite", fixed = TRUE)
  rare <- "The value `bike` of `pick` occurs only 14 times. With fewer than 15 such values, likelihood-ratio tests can find effects too often."
  expect_no_match(f$methods, "can find effects too often", fixed = TRUE)
  expect_match(run(d[seq_len(nrow(d))[-which(d$pick == "bike")[-(1:14)]], ])$methods, rare, fixed = TRUE)

  # "bike" only occurs with a large value of `size`. The likelihood is flat in the SD of its
  # random effects. If the optimizer stops above 20, there is no test.
  d$size <- seq_len(nrow(d)) + 100 * (d$pick == "bike")
  f <- run(d, "size")
  expect_identical(f$separation, character(0))
  expect_identical(f$anova$method, "LRT")
  expect_true(is.na(f$anova$p) || f$anova$p < 1e-6)

  # On request
  d$pick[d$trial == 1] <- "bike"
  expect_null(run(d)$separation)
  expect_equal(run(d, omnibus_test = "LRT")$anova$statistic, expected(d), tolerance = 1e-3)
})


test_that("multinomial regression has converged tests with the right degrees of freedom", {
  skip_if_not_installed("nnet")
  # With car::Anova(), the p-values depended on the order of the categories (difference of
  # .019), because it stops the null models after 100 iterations.
  set.seed(101)
  d <- expand.grid(i = 1:12, a = c("a1", "a2", "a3"), b = c("b1", "b2"))
  d$x <- round(stats::rnorm(nrow(d), 30, 8))
  d$pick <- factor(sample(c("bike", "bus", "car", "walk"), nrow(d), TRUE))
  run <- function(d) quiet(fit_recommended(d, "pick", c("a", "b", "x"), verbose = FALSE))
  f <- run(d)
  expect_equal(run(transform(d, pick = factor(pick, rev(levels(pick)))))$anova$p, f$anova$p, tolerance = 1e-4)

  # The equivalent Poisson model with one parameter per observation has the same tests.
  X <- stats::model.matrix(~ a * b * scale(x), d, contrasts.arg = list(a = "contr.sum", b = "contr.sum"))
  term <- attr(X, "assign")
  deviance <- function(use) {
    x <- cbind(kronecker(rep(1, 4), diag(72)), kronecker(stats::contr.sum(4), X[, use]))
    y <- as.numeric(outer(d$pick, levels(d$pick), `==`))
    quiet(stats::glm.fit(x, y, family = stats::poisson(), control = list(epsilon = 1e-12, maxit = 100)))$deviance
  }
  expected <- vapply(1:7, function(t) deviance(term != t), numeric(1)) - deviance(TRUE)
  expect_equal(f$anova$statistic, expected, tolerance = 1e-4)

  # "bus" never occurs with a3 and b1, so it has no slope of x there. Each effect of x loses
  # one of its two or six degrees of freedom.
  cell <- "`pick` = bus and `a` = a3 and `b` = b1"
  expect_identical(f$anova$term, c("a", "b", "x", "a:b", "a:x", "b:x", "a:b:x"))
  expect_equal(f$anova$df1, c(6, 3, 2, 6, 5, 2, 5))
  expect_equal(f$anova$p, stats::pchisq(expected, c(6, 3, 2, 6, 5, 2, 5), lower.tail = FALSE), tolerance = 1e-4)
  expect_identical(f$separation, cell)
  expect_match(f$methods, paste0("There is no observation with ", cell, ", so a coefficient of the model is infinite"), fixed = TRUE)
  expect_match(f$methods, "The value `bus` of `pick` occurs only 12 times. With fewer than 60 such values, ", fixed = TRUE)

  # All answers with b are "bus", so there are no slopes of x with b.
  d <- data.frame(ui = rep(c("a", "b"), c(18, 12)), pick = c(rep(c("bus", "car", "bike"), 6), rep("bus", 12)), x = (1:30 * 7) %% 31)
  expect_warning(
    f <- fit_recommended(d, "pick", c("ui", "x"), verbose = FALSE),
    "There is no observation with `pick` = bike and `ui` = b, and none with `pick` = car and `ui` = b, so the effects of other variables",
    fixed = TRUE
  )
  expect_identical(is.na(f$anova$p), c(FALSE, TRUE, TRUE))
  expect_match(f$text, "The main effect of \\textit{x} on pick could not be assessed", fixed = TRUE, all = FALSE)
})


test_that("the texts name five conditions at most", {
  cells <- paste("`g` =", letters[1:6])
  separation <- colleyRstats:::.separation_text
  expect_match(separation(cells[1:5], "y"), "^With `g` = a, and also with .* with `g` = e, `y` has only one value")
  expect_match(separation(cells, "y"), "and also with `g` = d, and also with 2 other combinations, `y` has only one value", fixed = TRUE)
  expect_match(
    colleyRstats:::.undefined_text(cells, nominal = TRUE),
    "and none with `g` = d, and none with 2 other combinations, so the effects", fixed = TRUE
  )
})
