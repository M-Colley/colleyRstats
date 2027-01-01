# Tests for the principled model-selection helper and the mixed-model reporters.

make_mixed_df <- function(seed = 42, n_id = 20) {
  set.seed(seed)
  data.frame(
    id     = factor(rep(seq_len(n_id), each = 3)),
    cond   = factor(rep(c("A", "B", "C"), times = n_id)),
    score  = rnorm(n_id * 3),
    rating = factor(sample(1:5, n_id * 3, replace = TRUE), ordered = TRUE),
    bin    = rbinom(n_id * 3, 1, 0.5),
    cnt    = rpois(n_id * 3, 4),
    age    = round(runif(n_id * 3, 20, 60))
  )
}

# APA 7 format of a bounded statistic: two decimals, no leading zero.
apa2 <- function(x) sub("^(-?)0\\.", "\\1.", sprintf("%.2f", x))

# ---- classify_outcome ----------------------------------------------------

test_that("classify_outcome maps common variable shapes to the right scale", {
  set.seed(1)
  expect_identical(classify_outcome(rnorm(50)), "continuous")
  expect_identical(classify_outcome(factor(sample(1:5, 50, TRUE), ordered = TRUE)), "ordinal")
  expect_identical(classify_outcome(sample(1:5, 50, TRUE)), "ordinal") # Likert integers
  expect_identical(classify_outcome(sample(0:1, 50, TRUE)), "binary")
  expect_identical(classify_outcome(c(TRUE, FALSE, NA, TRUE)), "binary")
  expect_identical(classify_outcome(factor(c("a", "b", "c", "a"))), "nominal")
  # Integers without zeros and many levels are not counts.
  expect_identical(suppressMessages(classify_outcome(rpois(50, 5) + 3L + 0:49)), "continuous")
})

test_that("classify_outcome respects ordinal_max_levels", {
  x <- rep(0:10, 10) # 11 levels, zeros present
  expect_identical(classify_outcome(x), "ordinal") # 0-10 scale
  expect_identical(classify_outcome(rep(1:11, 10)), "ordinal") # 1-11 scale
  expect_message(
    expect_identical(classify_outcome(x, ordinal_max_levels = 7L), "count"),
    "classified as a count"
  )
})

test_that("classify_outcome errors on an unclassifiable input", {
  expect_error(classify_outcome(as.complex(1:5)), "Cannot classify")
  expect_error(classify_outcome(NULL), "must not be empty")
})

test_that("bounded rating scores are not silently classified as counts", {
  # Raw NASA-TLX: 0-100 in steps of 5. Classified as a count it went into a
  # Poisson GLMM without a word.
  set.seed(1)
  tlx <- sample(seq(0, 100, by = 5), 60, replace = TRUE)
  expect_message(
    expect_identical(classify_outcome(tlx), "continuous"),
    "NASA-TLX"
  )

  # Whole-number 0-100 scores and summed Likert scales (no zeros) are
  # continuous, with a message naming the change.
  tlx_whole <- pmin(100, pmax(1, round(50 + rnorm(60, sd = 15))))
  expect_message(
    expect_identical(classify_outcome(tlx_whole), "continuous"),
    "no longer imply a count"
  )
  summed <- rowSums(matrix(sample(1:7, 4 * 60, TRUE), ncol = 4)) # 4 items, 4-28
  expect_identical(suppressMessages(classify_outcome(summed)), "continuous")

  # A 0-100 slider with zeros is continuous, not a count.
  slider <- c(0, 100, sample(0:100, 58, replace = TRUE))
  expect_message(
    expect_identical(classify_outcome(slider), "continuous"),
    "0-100 slider"
  )

  # A genuine count (zeros present) is still announced, as a message.
  expect_message(
    expect_identical(classify_outcome(c(0:12, rpois(40, 3))), "count"),
    "classified as a count"
  )
})

test_that("two-valued numerics are binary only when coded 0/1", {
  # A 1-7 item on which only 6 and 7 were ticked is a restricted range, not a
  # binary outcome; it used to become a logistic regression.
  set.seed(2)
  expect_warning(
    expect_identical(classify_outcome(sample(6:7, 40, TRUE)), "ordinal"),
    "not coded 0/1"
  )
  expect_warning(classify_outcome(sample(1:2, 40, TRUE)), "not coded 0/1")
  expect_silent(expect_identical(classify_outcome(sample(0:1, 40, TRUE)), "binary"))
})

# ---- recommend_test decision tree ---------------------------------------

test_that("recommend_test routes an ordinal clustered outcome to a CLMM", {
  d <- make_mixed_df()
  r <- recommend_test(d, outcome = "rating", predictors = "cond", cluster = "id")
  expect_s3_class(r, "colley_recommendation")
  expect_identical(r$outcome_type, "ordinal")
  expect_true(r$clustered)
  expect_identical(r$model_function, "ordinal::clmm")
  expect_identical(r$reporter, "reportCLMM")
  expect_match(r$methods_text, "cumulative link", ignore.case = TRUE)
})

test_that("recommend_test routes an ordinal independent outcome to a CLM", {
  d <- make_mixed_df()
  r <- recommend_test(d, outcome = "rating", predictors = "cond")
  expect_false(r$clustered)
  expect_identical(r$model_function, "ordinal::clm")
})

test_that("recommend_test routes binary and count clustered outcomes to a GLMM", {
  skip_if_not_installed("lme4")
  d <- make_mixed_df()
  rb <- recommend_test(d, outcome = "bin", predictors = "cond", cluster = "id")
  expect_identical(rb$outcome_type, "binary")
  expect_identical(rb$model_function, "lme4::glmer")
  expect_identical(rb$reporter, "reportGLMM")
  expect_match(rb$family, "binomial")

  rc <- suppressMessages(recommend_test(d, outcome = "cnt", predictors = "cond", cluster = "id", outcome_type = "count"))
  expect_identical(rc$outcome_type, "count")
  # With 11 or fewer levels, integers alone are never inferred as counts.
  expect_identical(suppressMessages(recommend_test(d, outcome = "cnt", predictors = "cond", cluster = "id"))$outcome_type, "ordinal")
  expect_identical(rc$model_function, "lme4::glmer")
  expect_match(rc$family, "poisson")
  expect_false(rc$dispersion$overdispersed)
})

test_that("recommend_test routes a continuous clustered outcome to an LMM", {
  d <- make_mixed_df()
  r <- recommend_test(d, outcome = "score", predictors = "cond", cluster = "id", rm_method = "lmm")
  expect_identical(r$outcome_type, "continuous")
  expect_true(r$clustered)
  expect_identical(r$model_function, "lme4::lmer")
  # one value per participant and condition, three levels: repeated-measures ANOVA by default (C3)
  r2 <- recommend_test(d, outcome = "score", predictors = "cond", cluster = "id")
  expect_identical(r2$model_function, "afex::aov_car")
  expect_true(r2$rm_design$complete)
  expect_true(r2$rm_design$needs_strata)
})

test_that("recommend_test picks a parametric test when normality holds and rank-based when it does not", {
  set.seed(7)
  d_norm <- data.frame(
    cond = factor(rep(c("A", "B", "C"), each = 30)),
    y = rnorm(90)
  )
  r_norm <- recommend_test(d_norm, outcome = "y", predictors = "cond")
  expect_true(isTRUE(r_norm$assumptions$normal))
  expect_match(r_norm$recommendation, "ANOVA")

  set.seed(7)
  d_skew <- data.frame(
    cond = factor(rep(c("A", "B", "C"), each = 30)),
    y = rexp(90, rate = 0.5) # strongly right-skewed
  )
  r_skew <- recommend_test(d_skew, outcome = "y", predictors = "cond", selection = "pretest")
  expect_false(isTRUE(r_skew$assumptions$normal))
  expect_match(r_skew$model_function, "kruskal|wilcox|art", ignore.case = TRUE)
})

test_that("recommend_test honours an explicit outcome_type override", {
  d <- make_mixed_df()
  # 'cnt' would auto-classify as ordinal; force it to be treated as continuous
  r <- recommend_test(d, outcome = "cnt", predictors = "cond", outcome_type = "continuous")
  expect_identical(r$outcome_type, "continuous")
})

test_that("recommend_test validates its inputs", {
  d <- make_mixed_df()
  expect_error(recommend_test(d, outcome = "nope"), "'nope' not found")
  expect_error(recommend_test(d, outcome = "score", predictors = "nope"), "'nope' not found")
  expect_error(recommend_test(d, outcome = "score", cluster = "nope"), "'nope' not found")
  expect_error(
    recommend_test(d, outcome = "score", predictors = "cond", factors = "age"),
    "not among `predictors`"
  )
})

test_that("print.colley_recommendation returns its input invisibly", {
  d <- make_mixed_df()
  r <- recommend_test(d, outcome = "rating", predictors = "cond", cluster = "id")
  expect_output(print(r), "analysis recommendation")
  expect_invisible(print(r))
})

test_that("over-dispersed counts are recommended a negative-binomial model", {
  skip_if_not_installed("MASS")
  # NB data fitted as Poisson gave p = .037 where glm.nb gives p = .43
  # (Pearson dispersion 6.2), with nothing to say the model was wrong.
  set.seed(6)
  oc <- data.frame(g = factor(rep(c("x", "y"), each = 40)))
  oc$errors <- MASS::rnegbin(80, mu = ifelse(oc$g == "x", 4, 5.5), theta = 0.8)

  r <- suppressMessages(recommend_test(oc, "errors", "g"))
  expect_true(r$dispersion$overdispersed)
  expect_gt(r$dispersion$ratio, 3)
  expect_identical(r$model_function, "MASS::glm.nb")
  expect_match(r$methods_text, "over-dispersed (dispersion ratio = ", fixed = TRUE)
  expect_output(print(r), "Dispersion     : over-dispersed (dispersion ratio = ", fixed = TRUE)

  skip_if_not_installed("lme4")
  set.seed(6)
  oc_cl <- data.frame(id = factor(rep(1:20, each = 4)), g = factor(rep(c("x", "y"), 40)))
  oc_cl$errors <- MASS::rnegbin(80, mu = ifelse(oc_cl$g == "x", 4, 5.5), theta = 0.8)
  r_cl <- suppressMessages(recommend_test(oc_cl, "errors", "g", cluster = "id"))
  expect_identical(r_cl$model_function, "glmmTMB::glmmTMB")
  expect_match(r_cl$fit_call, "nbinom2")
})

test_that("over-dispersion of clustered counts is found with few rows per cluster", {
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  # The Pearson statistic of the Poisson model gave p = .249, because its degrees of
  # freedom ignore the random intercepts.
  set.seed(5)
  d <- data.frame(id = factor(rep(1:20, each = 2)), g = factor(rep(c("a", "b"), 20)))
  d$y <- MASS::rnegbin(40, exp(1.1 + rep(rnorm(20, 0, 0.4), each = 2)), theta = 1.5)
  r <- quiet(recommend_test(d, "y", "g", "id", outcome_type = "count"))
  expect_identical(r$model_function, "glmmTMB::glmmTMB")
  poisson <- quiet(glmmTMB::glmmTMB(y ~ g + (1 | id), d, stats::poisson()))
  nb <- quiet(glmmTMB::glmmTMB(y ~ g + (1 | id), d, glmmTMB::nbinom2()))
  chisq <- 2 * as.numeric(stats::logLik(nb) - stats::logLik(poisson))
  expect_equal(r$dispersion$chisq, chisq, tolerance = 1e-4)
  expect_equal(r$dispersion$p, stats::pchisq(chisq, 1, lower.tail = FALSE) / 2, tolerance = 1e-3)
  expect_match(r$methods_text, "over-dispersed (likelihood-ratio test against a negative-binomial model: chi", fixed = TRUE)
})


test_that("differences between participants in the effect are not over-dispersion", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  # Poisson counts. With random intercepts only, the test gave chi-squared(1) = 22.6.
  set.seed(1)
  d <- expand.grid(trial = 1:4, ui = c("a", "b", "c"), id = factor(1:16))
  rate <- exp(1.5 + rnorm(16, 0, 0.5)[d$id] + rnorm(48, 0, 0.5)[interaction(d$id, d$ui)])
  d$errors <- stats::rpois(192, rate)
  r <- suppressMessages(recommend_test(d, "errors", "ui", "id", outcome_type = "count"))
  expect_false(r$dispersion$overdispersed)
  expect_identical(r$model_function, "lme4::glmer")

  d$errors <- MASS::rnegbin(192, rate, theta = 2)
  r <- suppressMessages(recommend_test(d, "errors", "ui", "id", outcome_type = "count"))
  expect_identical(r$model_function, "glmmTMB::glmmTMB")
})


test_that("a condition with zeros only does not hide the over-dispersion of the others", {
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  set.seed(4)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), each = 15)))
  d$y <- c(MASS::rnegbin(30, 3, theta = 2), rep(0, 15))
  r <- quiet(recommend_test(d, "y", "g", outcome_type = "count"))
  expect_identical(r$model_function, "MASS::glm.nb")
  rest <- droplevels(d[d$g != "c", ])
  expect_equal(r$dispersion, quiet(recommend_test(rest, "y", "g", outcome_type = "count"))$dispersion)
  # Only one condition with counts is left.
  one <- droplevels(d[d$g != "b", ])
  expect_false(is.na(quiet(recommend_test(one, "y", "g", outcome_type = "count"))$dispersion$p))
})


test_that("the omnibus test of a numeric predictor covers its curved effect", {
  skip_if_not_installed("emmeans")
  set.seed(3)
  d <- data.frame(g = rep(c("a", "b", "c"), 40), `my x` = stats::rlnorm(120), check.names = FALSE)
  d$z <- as.numeric(scale(d$`my x`))
  d$y <- 0.2 * d$z^2 + stats::rnorm(120)
  d$rating <- cut(d$y, c(-Inf, 0, 1, Inf), ordered_result = TRUE)
  f_test <- function(formula) {
    null <- stats::anova(stats::lm(y ~ g, d), stats::lm(formula, d))
    r <- .omnibus_table(stats::lm(formula, d))[2, ]
    expect_equal(c(r$df1, r$statistic, r$p), c(null$Df[2], null$F[2], null$`Pr(>F)`[2]), tolerance = 1e-6)
  }
  f_test(y ~ g + poly(z, 2))
  f_test(y ~ g + `my x` + I(`my x`^2))
  f_test(y ~ g + splines::ns(z, 6))
  # The mean minus one SD is negative.
  f_test(y ~ g + log(`my x`))
  f_test(y ~ g + scale(z))
  # A predictor with as few values as possible
  d$z <- rep(c(1, 2, 5), each = 40)
  f_test(y ~ g + poly(z, 2))

  skip_if_not_installed("ordinal")
  m <- ordinal::clm(rating ~ g + poly(z, 2), data = d)
  r <- .omnibus_table(m, lrt = TRUE)
  expect_equal(r$df1, c(2, 2))
  expect_equal(r$statistic[2], stats::anova(ordinal::clm(rating ~ g, data = d), m)$LR.stat[2], tolerance = 1e-4)
})


test_that("a clustered nominal outcome is recommended a permutation test or a multinomial mixed model", {
  set.seed(8)
  nm <- data.frame(id = factor(rep(1:20, each = 6)), cond = factor(rep(c("A", "B"), 60)))
  nm$choice <- factor(sample(c("p", "q", "r"), 120, TRUE))
  expect_identical(recommend_test(nm, "choice", "cond", cluster = "id")$model_function, "coin::independence_test")
  r <- recommend_test(nm, "choice", "cond", cluster = "id", random_slopes = "cond")
  expect_identical(r$model_function, "glmmTMB::glmmTMB")
  expect_match(r$fit_call, ".n ~ choice * cond + (1 | id:cond) + diag(0 + choice | id) + diag(0 + choice | id:cond)", fixed = TRUE)
  expect_match(r$methods_text, "It has the random effects `(1 | id) + (1 | id:cond)` for each category of the outcome.", fixed = TRUE)
  names(nm)[1] <- "P ID"
  r <- recommend_test(nm, "choice", "cond", cluster = "P ID", random_slopes = "cond")
  expect_match(r$fit_call, "P_ID_ = factor(`P ID`)", fixed = TRUE)
  expect_match(r$fit_call, "diag(0 + choice | P_ID_)", fixed = TRUE)
  expect_identical(recommend_test(nm, "choice", "cond")$model_function, "nnet::multinom")
})

test_that("normality is judged on the model residuals, not on one marginal", {
  skip_if_not_installed("lme4")
  # A strong effect of b makes the raw outcome bimodal within each level of a,
  # so the old Shapiro-Wilk on y split by the first predictor rejected
  # normality and sent a perfectly normal 2 x 2 within design to ART.
  set.seed(1)
  d <- expand.grid(a = factor(c("a1", "a2")), b = factor(c("b1", "b2")), id = factor(1:20))
  d$y <- 6 * (d$b == "b2") + rnorm(20, sd = 0.5)[as.integer(d$id)] + rnorm(nrow(d), sd = 0.7)
  expect_true(any(tapply(d$y, d$a, function(v) stats::shapiro.test(v)$p.value) < 0.05))

  r <- recommend_test(d, "y", c("a", "b"), cluster = "id", rm_method = "lmm")
  expect_identical(r$model_function, "lme4::lmer")
  expect_true(r$assumptions$normal)
  expect_identical(r$assumptions$normality$model, "linear mixed model")
  expect_match(r$methods_text, "residuals of the linear mixed model")
})

test_that("homogeneity of variance is tested across all design cells", {
  skip_if_not_installed("car")
  # The variance differs between the levels of the SECOND predictor only; the
  # old check tested the first predictor alone and found nothing.
  set.seed(9)
  d <- expand.grid(a = factor(c("a1", "a2")), b = factor(c("p", "q")), rep = 1:25)
  d$v <- rnorm(nrow(d), sd = ifelse(d$b == "q", 3, 1))
  r <- suppressWarnings(recommend_test(d, "v", c("a", "b")))
  expect_identical(r$assumptions$homogeneity$cells, 4L)
  expect_false(r$assumptions$homogeneous)
})

test_that("the routing never claims homogeneity it did not test, and offers a factorial robust ANOVA", {
  base <- list(
    outcome = "v", outcome_type = "continuous", predictors = c("g", "h"),
    cluster = NULL, clustered = FALSE, categorical = c(g = TRUE, h = TRUE),
    within = c(g = FALSE, h = FALSE), trial_replicates = FALSE, random = NULL,
    normal = TRUE, dispersion = NULL, n_groups = NA_integer_, selection = "pretest"
  )
  untested <- colleyRstats:::.build_recommendation(c(base, list(homogeneous = NA)))
  expect_false(grepl("variances are homogeneous", untested$rationale))
  expect_match(untested$rationale, "could not be tested")
  expect_identical(untested$model_function, "afex::aov_car")

  # Heterogeneous factorial: not a Welch one-way test on collapsed cells.
  hetero <- colleyRstats:::.build_recommendation(c(base, list(homogeneous = FALSE)))
  expect_identical(hetero$model_function, "car::Anova")
  expect_match(hetero$fit_call, "white.adjust = \"hc3\"", fixed = TRUE)
  expect_match(hetero$fit_call, "g * h", fixed = TRUE)
})

test_that("recommend_test only recommends models that can be fitted to the design", {
  # Continuous covariate + factor, non-normal: ART cannot take covariates.
  set.seed(11)
  cv <- data.frame(id = factor(rep(1:20, each = 3)), cond = factor(rep(c("A", "B", "C"), 20)))
  cv$age <- rep(round(runif(20, 18, 65), 1), each = 3)
  cv$y <- rexp(60)
  r_cv <- recommend_test(cv, "y", c("cond", "age"), cluster = "id")
  expect_identical(r_cv$model_function, "lme4::lmer")
  expect_false(r_cv$categorical[["age"]])

  # A between-subjects factor with repeated rows per participant: nparLD has
  # no subplot factor to work with; the cluster must still be modelled.
  set.seed(3)
  nb <- data.frame(id = factor(rep(1:20, each = 3)))
  nb$grp <- factor(ifelse(as.integer(nb$id) <= 10, "ctrl", "trt"))
  nb$y <- rexp(60) * ifelse(nb$grp == "trt", 2.5, 1)
  r_nb <- recommend_test(nb, "y", "grp", cluster = "id", selection = "pretest")
  expect_identical(r_nb$model_function, "ARTool::art")
  expect_true(r_nb$clustered)
  expect_false(r_nb$within[["grp"]])
  # design = "between" with a cluster used to land on nparLD as well.
  r_bt <- recommend_test(nb, "y", "grp", cluster = "id", design = "between", selection = "pretest")
  expect_false(identical(r_bt$model_function, "nparLD::nparLD"))

  # One within-subject factor, one row per participant and level: nparLD.
  set.seed(3)
  np <- data.frame(id = factor(rep(1:20, each = 3)), cond = factor(rep(c("A", "B", "C"), 20)))
  np$y <- rexp(60) * c(1, 1.5, 3)[as.integer(np$cond)]
  expect_identical(
    recommend_test(np, "y", "cond", cluster = "id", selection = "pretest")$model_function,
    "nparLD::nparLD"
  )
})

test_that("a cluster column with one row per cluster does not make the design clustered", {
  set.seed(2)
  oc <- data.frame(pid = factor(1:40), g = factor(rep(c("a", "b"), 20)))
  oc$y <- rnorm(40)
  r <- recommend_test(oc, "y", "g", cluster = "pid")
  expect_false(r$clustered)
  expect_false(grepl("lmer", r$model_function))
})

test_that("observation counts in the methods text exclude incomplete rows", {
  d <- make_mixed_df()
  d$score[1:6] <- NA
  r <- recommend_test(d, "score", "cond", cluster = "id")
  expect_identical(r$n_obs, 54L)
  expect_match(r$methods_text, "54 observations")
})

test_that("non-syntactic column names produce a parseable fit_call", {
  set.seed(4)
  sc <- data.frame(
    id = factor(rep(1:20, each = 3)), `Condition ID` = factor(rep(c("A", "B", "C"), 20)),
    `tlx-mental` = rnorm(60), check.names = FALSE
  )
  r <- recommend_test(sc, "tlx-mental", "Condition ID", cluster = "id")
  # afex::aov_car() stops at such names, so its call renames the columns.
  expect_match(r$fit_call, "tlx_mental_ ~ Condition_ID_", fixed = TRUE)
  expect_match(r$fit_call, "dplyr::rename(your_data, tlx_mental_ = `tlx-mental`, Condition_ID_ = `Condition ID`)", fixed = TRUE)
  expect_no_error(str2lang(r$fit_call))
  r <- recommend_test(sc, "tlx-mental", "Condition ID")
  expect_match(r$fit_call, "`tlx-mental` ~ `Condition ID`", fixed = TRUE)
})

test_that("repeated trials per participant and condition earn random slopes", {
  set.seed(17)
  sl <- expand.grid(trial = 1:6, cond = factor(c("A", "B")), id = factor(1:20))
  r <- recommend_test(within(sl, y <- rnorm(nrow(sl))), "y", "cond", cluster = "id")
  expect_identical(r$random$term, "(1 + cond | id)")
  expect_match(r$fit_call, "(1 + cond | id)", fixed = TRUE)
  expect_match(r$methods_text, "random slopes")
  # One row per participant and level: a slope is not identifiable.
  d <- make_mixed_df()
  expect_identical(recommend_test(d, "score", "cond", cluster = "id")$random$term, "(1 | id)")
})


test_that("repeated rows in a single condition lead to a random slope", {
  # The conditions have no effect. Their differences vary between participants. With random
  # intercepts only, p was < .001.
  set.seed(57)
  d <- expand.grid(id = factor(1:16), ui = c("a", "b", "c"))
  d <- d[rep(1:48, c(1, 1, 6)[d$ui]), ]
  d$time <- rnorm(16)[d$id] + rnorm(48, 0, 2)[interaction(d$id, d$ui)] + rnorm(nrow(d))
  expect_identical(recommend_test(d, "time", "ui", cluster = "id")$random$term, "(1 + ui | id)")
  if (requireNamespace("lmerTest", quietly = TRUE)) {
    expect_gt(fit_recommended(d, "time", "ui", cluster = "id", verbose = FALSE)$anova$p, 0.05)
  }

  # One additional row per two participants is enough, and one per two cells for yes/no answers.
  random <- function(extra, type) {
    d <- expand.grid(id = factor(1:16), ui = c("a", "b", "c"))
    d <- rbind(d, d[seq_len(extra), ])
    d$y <- if (type == "binary") as.integer(seq_len(nrow(d)) %% 3 == 0) else seq_len(nrow(d)) %% 5 + 1
    recommend_test(d, "y", "ui", cluster = "id", outcome_type = type)$random$term
  }
  expect_identical(random(7, "ordinal"), "(1 | id)")
  expect_identical(random(8, "ordinal"), "(1 + ui | id)")
  expect_identical(random(23, "binary"), "(1 | id)")
  expect_identical(random(24, "binary"), "(1 + ui | id)")
})


test_that("a slope for a binary or nominal outcome with one answer per cell needs three answers per level", {
  set.seed(1)
  random <- function(levels, trials = 1, type = "binary", ...) {
    d <- expand.grid(trial = seq_len(trials), g = c("a", "b"), h = letters[seq_len(levels)], id = factor(1:20))
    d$y <- switch(type, binary = stats::rbinom(nrow(d), 1, 0.5), nominal = sample(letters[1:3], nrow(d), TRUE), sample(1:5, nrow(d), TRUE))
    recommend_test(d, "y", c("g", "h"), cluster = "id", outcome_type = type, ...)$random$term
  }
  expect_identical(random(2), "(1 | id)")
  expect_identical(random(3), "(1 + g | id)")
  expect_identical(random(2, trials = 2), "(1 + g * h | id)")
  expect_identical(random(2, type = "nominal"), "(1 | id)")
  expect_identical(random(3, type = "nominal"), "(1 | id) + (1 | id:g)")
  expect_identical(random(2, type = "ordinal"), "(1 + g + h | id)")
  expect_identical(random(2, random_slopes = "h"), "(1 + h | id)")
})


test_that("numeric within-cluster covariates earn slopes with an explicit override", {
  set.seed(42)
  d <- expand.grid(time = seq(-2, 2, length.out = 7), id = factor(1:12))
  d$y <- rnorm(nrow(d))
  d$age <- rep(seq(20, 42, length.out = 12), each = 7)
  rec <- recommend_test(d, "y", c("time", "age"), cluster = "id", outcome_type = "continuous")
  expect_true(rec$within[["time"]])
  expect_false(rec$within[["age"]])
  expect_identical(rec$random$term, "(1 + scale(time) | id)")
  intercept <- recommend_test(d, "y", "time", cluster = "id",
    outcome_type = "continuous", random_slopes = character(0))
  expect_identical(intercept$random$term, "(1 | id)")
  expect_error(recommend_test(d, "y", "time", cluster = "id", random_slopes = "missing"),
    "predictor names")
  expect_error(recommend_test(d, "y", c("time", "age"), cluster = "id", random_slopes = "age"),
    "must vary within")
})

test_that("the LaTeX methods text escapes names and typesets them as code", {
  d <- make_mixed_df()
  d$tlx_mental <- d$score
  d$participant_id <- d$id
  r <- recommend_test(d, "tlx_mental", "cond", cluster = "participant_id")
  expect_match(r$methods_text, "`tlx_mental`", fixed = TRUE) # console stays readable
  expect_match(r$methods_tex, "\\texttt{tlx\\_mental}", fixed = TRUE)
  expect_false(grepl("`", r$methods_tex, fixed = TRUE))
  expect_false(grepl("(?<!\\\\)_", r$methods_tex, perl = TRUE))
})

# ---- reportGLMM ----------------------------------------------------------

test_that("reportGLMM reports a linear mixed model with b and t(df)", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("parameters")
  d <- make_mixed_df()
  m <- lme4::lmer(score ~ cond + (1 | id), data = d)
  expect_message(out <- reportGLMM(m, dv = "workload"), "linear mixed model")
  txt <- paste(out, collapse = " ")
  expect_match(txt, "\\$b = ") # raw coefficient, not exponentiated
  expect_match(txt, "\\$t\\(") # t statistic with df
  expect_false(grepl("\\(Intercept\\)", txt)) # intercept omitted by default
})

test_that("reportGLMM reports Satterthwaite df and p for linear mixed models", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("parameters")
  # A between-subjects effect with 12 subjects x 10 trials: the residual df
  # (116) made p = .030 where Satterthwaite (df = 10) gives p = .053.
  set.seed(2)
  d <- data.frame(id = factor(rep(1:12, each = 10)))
  d$grp <- factor(ifelse(as.integer(d$id) <= 6, "a", "b"))
  d$y <- rnorm(120) + rnorm(12, sd = 2)[as.integer(d$id)] + (d$grp == "b") * 1.2
  ref <- summary(lmerTest::lmer(y ~ grp + (1 | id), data = d))$coefficients["grpb", ]
  df_txt <- if (abs(ref[["df"]] - round(ref[["df"]])) < 1e-6) {
    format(round(ref[["df"]]))
  } else {
    sprintf("%.1f", ref[["df"]])
  }
  expected <- paste0(
    "$t(", df_txt, ") = ", sprintf("%.2f", ref[["t value"]]), "$, ",
    colleyRstats:::.fmt_p_macro(ref[["Pr(>|t|)"]])
  )
  for (m in list(lme4::lmer(y ~ grp + (1 | id), data = d), lmerTest::lmer(y ~ grp + (1 | id), data = d))) {
    txt <- paste(suppressMessages(reportGLMM(m, dv = "y")), collapse = " ")
    expect_true(grepl(expected, txt, fixed = TRUE), info = txt)
    expect_false(grepl("t(118)", txt, fixed = TRUE))
    expect_match(txt, "Satterthwaite")
  }
})

test_that("reportGLMM tests model terms with Type III omnibus tests and labels contrasts honestly", {
  skip_on_cran() # slow
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("parameters")
  # Crossover 2 x 2: aa2 is the a2 - a1 difference at b = b1 (large), while
  # the main effect of a is null. It used to be reported as "the effect of
  # aa2 ... significant, p < .001".
  set.seed(10)
  w <- expand.grid(a = factor(c("a1", "a2")), b = factor(c("b1", "b2")), id = factor(1:24))
  w$y <- rnorm(nrow(w), sd = 0.7) + rnorm(24)[as.integer(w$id)] +
    ifelse(w$a == "a2" & w$b == "b1", 1, 0) + ifelse(w$a == "a2" & w$b == "b2", -1, 0)
  m <- lmerTest::lmer(y ~ a * b + (1 | id), data = w)
  txt <- paste(suppressMessages(reportGLMM(m, dv = "y")), collapse = " ")
  a3 <- stats::anova(m, type = 3)
  expected_a <- paste0(
    "The main effect of \\textit{a} on y was not significant (\\F{",
    colleyRstats:::.fmt_df(a3["a", "NumDF"]), "}{", colleyRstats:::.fmt_df(a3["a", "DenDF"]),
    "}{", sprintf("%.2f", a3["a", "F value"]), "}, ", colleyRstats:::.fmt_p_macro(a3["a", "Pr(>F)"]), ", approximate $\\eta_{p}^{2}$"
  )
  expect_true(grepl(expected_a, txt, fixed = TRUE), info = txt)
  expect_match(txt, "interaction effect of \\textit{a} $\\times$ \\textit{b}", fixed = TRUE)
  expect_match(txt, "\\textit{a2} vs.\\ \\textit{a1} of \\textit{a} (at \\textit{b} = \\textit{b1})", fixed = TRUE)
  expect_false(grepl("The effect of", txt, fixed = TRUE))

  # A three-level factor gets its 2-df omnibus test.
  d <- make_mixed_df()
  txt3 <- paste(suppressMessages(reportGLMM(lmerTest::lmer(score ~ cond + (1 | id), data = d), dv = "s")), collapse = " ")
  expect_match(txt3, "main effect of \\textit{cond} on s was not significant (\\F{2}{", fixed = TRUE)
})

test_that("reportGLMM exponentiates a binomial GLMM to odds ratios", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("parameters")
  skip_if_not_installed("emmeans")
  d <- make_mixed_df()
  m <- lme4::glmer(bin ~ cond + (1 | id), data = d, family = binomial)
  out <- suppressMessages(reportGLMM(m, dv = "accuracy"))
  txt <- paste(out, collapse = " ")
  expect_match(txt, "generalized linear mixed model")
  expect_match(txt, "\\$OR = ")
  expect_match(txt, "\\$z = ")
  expect_match(txt, "\\chi^2(2)", fixed = TRUE) # Wald omnibus test of cond
})

test_that("reportGLMM also handles plain glm and lm (recommend_test routes them here)", {
  skip_if_not_installed("parameters")
  d <- make_mixed_df()
  # logistic GLM -> odds ratios, z
  m_glm <- stats::glm(bin ~ cond, data = d, family = binomial)
  txt_glm <- paste(suppressMessages(reportGLMM(m_glm, dv = "accuracy")), collapse = " ")
  expect_match(txt_glm, "generalized linear model")
  expect_match(txt_glm, "\\$OR = ")
  # linear model -> raw b, t(df)
  m_lm <- stats::lm(score ~ cond, data = d)
  txt_lm <- paste(suppressMessages(reportGLMM(m_lm, dv = "score")), collapse = " ")
  expect_match(txt_lm, "linear model")
  expect_match(txt_lm, "\\$b = ")
  expect_match(txt_lm, "\\$t\\(")
})

test_that("odds-ratio and IRR labels follow the link function", {
  skip_if_not_installed("parameters")
  skip_if_not_installed("ordinal")
  # exp() of a probit coefficient is not an odds ratio; it was printed as
  # "OR = 1.45" (glm) and "OR = 3.94" (clm).
  set.seed(3)
  g <- data.frame(x = rnorm(200))
  g$yb <- rbinom(200, 1, stats::pnorm(0.5 * g$x))
  txt_p <- paste(suppressMessages(reportGLMM(
    stats::glm(yb ~ x, data = g, family = binomial(link = "probit")),
    dv = "hit"
  )), collapse = " ")
  expect_false(grepl("OR =", txt_p, fixed = TRUE))
  expect_match(txt_p, "probit")
  expect_match(txt_p, "$b = ", fixed = TRUE)

  txt_c <- paste(suppressMessages(reportCLMM(
    ordinal::clm(rating ~ temp, data = ordinal::wine, link = "probit"),
    dv = "rating"
  )), collapse = " ")
  expect_false(grepl("OR =", txt_c, fixed = TRUE))
  expect_match(txt_c, "probit")

  # Forcing exponentiation on a probit fit must not invent an odds ratio.
  txt_f <- paste(suppressMessages(reportGLMM(
    stats::glm(yb ~ x, data = g, family = binomial(link = "probit")),
    dv = "hit", exponentiate = TRUE
  )), collapse = " ")
  expect_false(grepl("OR =", txt_f, fixed = TRUE))

  # Logit and log links keep their ratios.
  g$cnt <- stats::rpois(200, exp(0.3 * g$x))
  expect_match(paste(suppressMessages(reportGLMM(
    stats::glm(cnt ~ x, data = g, family = poisson), dv = "n"
  )), collapse = " "), "$IRR = ", fixed = TRUE)
})

test_that("only location / conditional-mean coefficients are reported", {
  skip_on_cran() # slow
  skip_if_not_installed("parameters")
  skip_if_not_installed("ordinal")
  # Equidistant thresholds were reported as "the effect of threshold.1 ...
  # OR = 0.20" and "spacing ... OR = 6.89".
  me <- ordinal::clm(rating ~ temp, data = ordinal::wine, threshold = "equidistant")
  out_e <- suppressMessages(reportCLMM(me, dv = "rating"))
  expect_false(any(grepl("threshold|spacing", out_e)))
  expect_identical(sum(grepl("vs.", out_e, fixed = TRUE)), 1L)

  # A scale effect is not a location odds ratio.
  ms <- ordinal::clm(rating ~ temp, scale = ~contact, data = ordinal::wine)
  expect_false(any(grepl("contact", suppressMessages(reportCLMM(ms, dv = "rating"))[-1])))

  # Zero-inflated glmmTMB: condB/condC were reported twice, the second copy
  # being the zero-inflation logit exponentiated and labelled IRR.
  skip_if_not_installed("glmmTMB")
  set.seed(4)
  z <- data.frame(id = factor(rep(1:20, each = 6)), cond = factor(rep(c("A", "B", "C"), 40)))
  z$cnt <- ifelse(stats::runif(120) < 0.3, 0, stats::rpois(120, 3))
  mz <- suppressWarnings(glmmTMB::glmmTMB(cnt ~ cond + (1 | id), ziformula = ~cond, family = poisson, data = z))
  out_z <- suppressMessages(reportGLMM(mz, dv = "count"))
  expect_identical(sum(grepl("vs.", out_z, fixed = TRUE)), 2L)
  expect_true(all(grepl("IRR", out_z[grepl("vs.", out_z, fixed = TRUE)])))
})

test_that("a level with the sign | in its name keeps its contrast", {
  skip_on_cran() # slow
  # Such a coefficient was taken for a threshold ("1|2") and disappeared without a message.
  skip_if_not_installed("ordinal")
  set.seed(1)
  d <- data.frame(id = gl(12, 6), cond = factor(rep(c("base", "tap|swipe", "zoom"), 24)), y = stats::rnorm(72))
  d$r <- factor(sample(4, 72, TRUE), ordered = TRUE)
  contrasts <- function(text) sum(grepl("vs.", text, fixed = TRUE))
  expect_identical(contrasts(suppressMessages(reportGLMM(stats::lm(y ~ cond, d), dv = "y"))), 2L)
  expect_identical(contrasts(suppressMessages(reportCLMM(ordinal::clm(r ~ cond, data = d), dv = "r"))), 2L)
  # Nominal effects are thresholds that differ between the conditions.
  nominal <- ordinal::clm(r ~ 1, nominal = ~cond, data = d)
  expect_identical(contrasts(suppressMessages(reportCLMM(nominal, dv = "r"))), 0L)
})

test_that("reportGLMM can write to a .tex sink", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("parameters")
  d <- make_mixed_df()
  m <- lme4::lmer(score ~ cond + (1 | id), data = d)
  f <- tempfile(fileext = ".tex")
  suppressMessages(reportGLMM(m, dv = "workload", sink_to = f))
  expect_true(file.exists(f))
  expect_true(any(grepl("mixed model", readLines(f))))
})

# ---- reportCLMM ----------------------------------------------------------

test_that("reportCLMM reports odds ratios and omits the thresholds", {
  skip_if_not_installed("ordinal")
  skip_if_not_installed("parameters")
  d <- make_mixed_df()
  m <- ordinal::clmm(rating ~ cond + (1 | id), data = d)
  out <- suppressMessages(reportCLMM(m, dv = "rating"))
  txt <- paste(out, collapse = " ")
  expect_match(txt, "cumulative link mixed model")
  expect_match(txt, "\\$OR = ")
  # threshold parameters like "1|2" must never appear
  expect_false(grepl("\\|", txt))
})

test_that("ordinal mixed models have the right standard errors", {
  skip_on_cran() # slow
  for (p in c("ordinal", "emmeans")) skip_if_not_installed(p)
  ratings <- function(seed) {
    set.seed(seed)
    d <- expand.grid(g = factor(c("a", "b", "c")), id = factor(1:24))
    d$y <- findInterval(c(0, 0.5, 0.8)[d$g] + stats::rlogis(72), c(-2, -0.7, 0.7, 2)) + 1
    d$y <- factor(d$y, ordered = TRUE)
    d
  }
  # The participants hardly differ in these data, so the tests are those of clm(). With the
  # default of clmm(), there was no test for seed 7, and p was 0 for seed 8.
  for (seed in 7:8) {
    d <- ratings(seed)
    fit <- fit_recommended(d, "y", "g", cluster = "id", verbose = FALSE)
    wald <- summary(ordinal::clm(y ~ g, data = d))$coefficients
    expect_equal(fit$anova$p, stats::anova(ordinal::clm(y ~ 1, data = d), ordinal::clm(y ~ g, data = d))[2, "Pr(>Chisq)"], tolerance = 0.01)
    expect_equal(fit$contrasts$SE[1:2], unname(wald[c("gb", "gc"), "Std. Error"]), tolerance = 0.01)
    expect_match(fit$recommendation$fit_call, "ordinal::clmm(y ~ g + (1 | id), nAGQ = 20, data", fixed = TRUE)
  }
  expect_identical(recommend_test(d, "y", "g", cluster = "id")$fit_call, fit$recommendation$fit_call)

  # Participants who differ extremely need more quadrature points and likelihood-ratio
  # tests. There is no effect in these data, and the Wald test had p = 0.
  set.seed(20007)
  d$y <- stats::rnorm(24, 0, 16)[d$id] + stats::rlogis(72)
  d$y <- factor(findInterval(d$y, stats::qnorm(1:4 / 5) * sqrt(16^2 + pi^2 / 3)) + 1, ordered = TRUE)
  fit <- fit_recommended(d, "y", "g", cluster = "id", verbose = FALSE)
  expect_match(fit$recommendation$fit_call, "nAGQ = 50", fixed = TRUE)
  expect_match(attr(fit$separation, "why"), "The random intercepts of `id` have SD = 9.1.", fixed = TRUE)
  loglik <- function(f) as.numeric(stats::logLik(ordinal::clmm(f, data = d, nAGQ = 50)))
  expect_equal(fit$anova$statistic, 2 * (loglik(y ~ g + (1 | id)) - loglik(y ~ 1 + (1 | id))), tolerance = 0.01)
  expect_gt(fit$anova$p, 0.1)
  expect_true(all(is.na(fit$contrasts$SE)))
  expect_match(fit$methods, "The standard errors of `ordinal::clmm()` are not reliable for such large differences", fixed = TRUE)

  # A model with wrong standard errors is not reported.
  report <- function(m) suppressMessages(reportCLMM(m, dv = "rating"))
  d <- ratings(1)
  m <- ordinal::clmm(y ~ g + (1 | id), data = d)
  expect_match(report(m), "main effect of \\textit{g} on rating was not significant", fixed = TRUE, all = FALSE)
  m$Hessian["gb", "gb"] <- 1e5
  expect_error(report(m), "standard errors of this `clmm()` model are wrong", fixed = TRUE)
})

test_that("a warning says when the outcome hardly varies within participants", {
  skip_if_not_installed("lme4")
  # Successes of 20 participants in four trials. The Laplace approximation gives p < .001
  # for the two groups, and quadrature gives p = .15.
  hits <- as.integer(strsplit("03043404044040000444", "")[[1]])
  d <- expand.grid(trial = 1:4, id = factor(1:20))
  d$group <- c("a", "b")[as.integer(d$id) %% 2 + 1]
  d$hit <- as.integer(d$trial <= rep(hits, each = 4))
  run <- function(...) suppressWarnings(lme4::glmer(hit ~ group + (1 | id), d, stats::binomial(), ...))
  expect_warning(suppressMessages(reportGLMM(run(), dv = "hit")), "is 22 on .* Fit it with `lme4::glmer[(][.]{3}, nAGQ = 50[)]`")
  m <- run(nAGQ = 50)
  expect_no_warning(suppressMessages(reportGLMM(m, dv = "hit")))

  # Without quadrature, the limit is 10 for a logit link and 3 for a probit link.
  sum <- 45
  local_mocked_bindings(.re_sds = function(...) c(smallest = 1, sum = sum))
  expect_warning(suppressMessages(reportGLMM(m, dv = "hit")), "is 45 on .* Compare one value per participant and condition")
  sum <- 4
  expect_no_warning(suppressMessages(reportGLMM(run(), dv = "hit")))
  m <- suppressWarnings(lme4::glmer(hit ~ group + (1 | id), d, stats::binomial("probit")))
  expect_warning(suppressMessages(reportGLMM(m, dv = "hit")), "is 4.0 on .* Fit it with `lme4::glmer[(][.]{3}, nAGQ = 50[)]`")
})

test_that("a mixed model of response times has right standard errors", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  set.seed(1)
  d <- expand.grid(trial = 1:2, ui = c("a", "b", "c"), id = factor(1:12))
  d$time <- round(stats::rgamma(72, 8, 8 / (700 + 140 * stats::rnorm(12)[d$id])))
  d$other <- round(stats::rgamma(72, 8, 8 / 700))
  fit <- function(...) suppressWarnings(suppressMessages(lme4::glmer(...)))
  z <- function(text) as.numeric(sub(".*[$]z = (-?[0-9.]+)[$].*", "\\1", grep("vs.", text, fixed = TRUE, value = TRUE)))

  # The participants have no variance. lme4 2.1-0 uses the dispersion twice then, and both
  # contrasts have p < .001.
  m <- fit(other ~ ui + (1 | id), d, stats::Gamma("log"))
  reference <- suppressWarnings(glmmTMB::glmmTMB(other ~ ui + (1 | id), d, family = stats::Gamma("log")))
  right <- summary(reference)$coefficients$cond[-1, "z value"]
  expect_equal(z(suppressWarnings(suppressMessages(reportGLMM(m, "time")))), right, tolerance = 0.15, ignore_attr = TRUE)
  # The standard errors of lme4 are right when the participants have a variance.
  d$id_time <- d$time * exp(as.numeric(d$id) / 10)
  expect_no_warning(text <- suppressMessages(reportGLMM(fit(id_time ~ ui + (1 | id), d, stats::Gamma("log")), "time")))
  expect_no_match(text, "known variances", fixed = TRUE)
  expect_match(text, "conditional $R^2$", fixed = TRUE, all = FALSE)

  # With an identity link, rounding errors make the second derivatives too large.
  m <- fit(time ~ ui + (1 | id), d, stats::Gamma("identity"))
  m@optinfo$derivs$Hessian <- 4 * m@optinfo$derivs$Hessian
  reference <- suppressWarnings(glmmTMB::glmmTMB(time ~ ui + (1 | id), d, family = stats::Gamma("identity")))
  right <- summary(reference)$coefficients$cond[-1, "z value"]
  expect_warning(text <- suppressMessages(reportGLMM(m, "time")), "'lme4' returns wrong standard errors for this `glmer()` model, for example", fixed = TRUE)
  expect_equal(z(text), right, tolerance = 0.15, ignore_attr = TRUE)
  expect_match(text[[1]], "The standard errors are those for known variances of the random effects.", fixed = TRUE)
  # 'insight' returns a conditional R squared of 1 for times in milliseconds.
  expect_no_match(text, "R^2", fixed = TRUE)
  # The steps for the second derivatives are too long for minutes in milliseconds.
  d$order <- rep(sample(6), each = 2)
  d$ms <- 60000 * d$order
  m <- fit(id_time ~ ms + (1 | id), d, stats::Gamma("log"))
  m@optinfo$derivs$Hessian <- 4 * m@optinfo$derivs$Hessian
  reference <- suppressMessages(reportGLMM(fit(id_time ~ order + (1 | id), d, stats::Gamma("log")), "time"))
  expect_warning(text <- suppressMessages(reportGLMM(m, "time")), "'lme4' returns wrong standard errors", fixed = TRUE)
  chisq <- function(text) as.numeric(sub(".*chi\\^2\\(1\\) = ([0-9.]+)[$].*", "\\1", text[[2]]))
  expect_equal(chisq(text), chisq(reference), tolerance = 0.15)
  # The correction is not possible when the units of the predictors differ very much.
  d$start <- 1e9 * d$trial
  m <- fit(time ~ ui + start + (1 | id), d, stats::Gamma("identity"))
  m@optinfo$derivs$Hessian <- NULL
  expect_error(reportGLMM(m, "time"), "Standardize numeric predictors with `scale()`", fixed = TRUE)

  # A Gaussian family with a log link is no linear mixed model.
  m <- fit(time ~ ui + (1 | id), d, stats::gaussian("log"))
  expect_match(suppressMessages(reportGLMM(m, "time"))[[1]], "A generalized linear mixed model (gaussian family, log link) was", fixed = TRUE)
})

test_that("wrong results because of the values of a predictor are found", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  set.seed(1)
  d <- expand.grid(trial = 1:10, id = factor(1:20))
  d$x <- as.numeric(scale(d$trial - stats::runif(200)))
  eta <- stats::rnorm(20)[d$id] + 0.3 * d$x
  d$hit <- stats::rbinom(200, 1, stats::plogis(eta))
  d$year <- 2020 + 3 * d$x
  d$ms <- 1e5 * d$x
  d$income <- 5000 + 2000 * d$x
  glmer <- function(f) suppressWarnings(lme4::glmer(f, d, stats::binomial(), control = lme4::glmerControl(optimizer = "bobyqa", tolPwrss = 1e-10)))
  tmb <- function(f, ...) suppressWarnings(glmmTMB::glmmTMB(f, d, family = stats::binomial(), ...))
  report <- function(m) suppressMessages(reportGLMM(m, "success"))
  z <- function(text) sub(".*([$]z = [^$]+[$]).*", "\\1", grep("The slope of", text, value = TRUE))

  expect_error(report(glmer(hit ~ year + (1 | id))), "standard errors of this `glmer[(][)]` model are wrong, for example 0[.]0\\d+ instead of 0[.]0\\d+ for `year`")
  expect_error(report(tmb(hit ~ ms + (1 | id))), "standard errors of this `glmmTMB[(][)]` model are wrong, .* for `ms`.* Standardize the predictors with `scale[(][)]`, and fit the model again[.]$")
  # The other parts of the model have such errors, too. A warning says so when the estimates of
  # the predictors are right.
  says <- function(m) tryCatch(report(m), warning = conditionMessage, error = conditionMessage)
  d$n <- stats::rnbinom(200, mu = exp(1 + eta / 2), size = 3) * stats::rbinom(200, 1, 0.7)
  zero <- suppressWarnings(glmmTMB::glmmTMB(n ~ x + (1 | id), d, family = glmmTMB::nbinom2(), ziformula = ~year))
  expect_match(says(zero), "wrong.* of 'glmmTMB' can occur with very large or very small values")
  # These results are right.
  right <- z(report(glmer(hit ~ x + (1 | id))))
  expect_match(right, "^[$]z = -?[0-9.]+[$]$")
  expect_no_warning(text <- report(glmer(hit ~ income + (1 | id))))
  expect_identical(z(text), right)
  expect_identical(z(report(glmer(hit ~ scale(year) + (1 | id)))), right)

  skip_if_not_installed("ordinal")
  d$rating <- cut(eta + stats::rlogis(200), c(-Inf, -1, 0, 1, Inf), ordered_result = TRUE)
  m <- suppressWarnings(ordinal::clmm(rating ~ year + (1 | id), data = d, nAGQ = 20))
  expect_error(suppressMessages(reportCLMM(m, "rating")), "of this `clmm[(][)]` model are wrong, .* for `year`.* Standardize the predictors")
})

test_that("models of clmm2() are refused", {
  skip_if_not_installed("ordinal")
  # Both ratings have the same distribution. On Linux, the report was "significant" with z = -557.76
  # for a similar model.
  d <- data.frame(id = gl(15, 1, 30), g = gl(2, 15, labels = c("a", "b")), rating = ordered(rep(1:5, 6)))
  # The functions of 'ordinal' find each other only when the package is attached.
  suppressPackageStartupMessages(withr::local_package("ordinal"))
  m <- suppressWarnings(clmm2(rating ~ g, random = id, data = d, Hess = TRUE))
  for (report in list(reportCLMM, reportGLMM)) {
    expect_error(report(m, "rating"), "standard errors of `ordinal::clmm2()` can be far too small", fixed = TRUE)
  }
})

test_that("coefficients of an ordinal model with scale effects are no odds ratios", {
  skip_if_not_installed("ordinal")
  skip_if_not_installed("parameters")
  set.seed(3)
  d <- data.frame(g = gl(3, 80, labels = c("a", "b", "c")), `x 1` = stats::rnorm(240), check.names = FALSE)
  d$rating <- cut(stats::rlogis(240) * c(1, 1, 3)[d$g], c(-Inf, -2, -0.7, 0.7, 2, Inf), ordered_result = TRUE)
  report <- function(...) suppressMessages(reportCLMM(ordinal::clm(..., data = d), "rating"))
  text <- report(rating ~ g, scale = ~g)
  expect_match(text[1], "The model has scale effects of \\textit{g}, which are not reported.", fixed = TRUE)
  expect_match(text[1], "Coefficients are on the logit scale", fixed = TRUE)
  expect_match(text[length(text)], "was (not )?significant \\([$]b = ")
  expect_no_match(text, "odds ratio|OR =")
  text <- report(rating ~ 1, nominal = ~g)
  expect_identical(text, paste(
    "A cumulative link model was fitted for rating. The model has nominal effects of \\textit{g}, which are not",
    "reported. No fixed-effect terms were available to report."
  ))
  for (text in list(report(rating ~ g), report(rating ~ g, scale = ~1))) {
    expect_match(text[1], "Coefficients are reported as odds ratios", fixed = TRUE)
    expect_no_match(text[1], "The model has")
  }
})

test_that("right results with an age as a predictor are reported", {
  skip_on_cran() # slow
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("ordinal")
  set.seed(3)
  d <- expand.grid(trial = 1:8, id = factor(1:16))
  d$ui <- c("a", "b", "c", "a")[d$trial %% 4 + 1]
  d$age <- round(65 + 5 * stats::rnorm(16))[d$id]
  eta <- stats::rnorm(16)[d$id]
  d$hit <- stats::rbinom(128, 1, stats::plogis(eta))
  d$n <- stats::rnbinom(128, mu = exp(1 + eta / 2), size = 1)
  tmb <- function(f, ...) suppressWarnings(glmmTMB::glmmTMB(f, d, family = stats::binomial(), ...))
  reported <- function(m, report = reportGLMM) {
    expect_no_warning(text <- suppressMessages(report(m, "outcome")), message = "can be wrong")
    expect_match(text, "slope of \\textit{age} on outcome was", fixed = TRUE, all = FALSE)
  }

  reported(tmb(hit ~ age + (1 | id), REML = TRUE))
  reported(tmb(hit ~ ui + age + (1 | id), map = list(theta = factor(NA)), start = list(theta = 0)))
  # Nobody succeeds in condition c.
  d$hit[d$ui == "c"] <- 0
  reported(tmb(hit ~ ui + age + (1 | id)))
  # The offset of a clmm() is a part of its formula.
  d$shift <- d$trial / 10
  d$rating <- cut(eta + d$shift + stats::rlogis(128), c(-Inf, -1, 0, 1, Inf), ordered_result = TRUE)
  reported(suppressWarnings(ordinal::clmm(rating ~ age + offset(shift) + (1 | id), data = d, nAGQ = 20)), reportCLMM)
  # The dispersion is given.
  skip_if_not_installed("MASS")
  skip_if_not_installed("lme4")
  reported(suppressWarnings(lme4::glmer(n ~ age + (1 | id), d, MASS::negative.binomial(1))))
})

test_that("glmmTMB() models of times in milliseconds that stopped too early are found", {
  skip_on_cran() # slow
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  times <- function(seed) {
    set.seed(seed)
    d <- expand.grid(trial = 1:6, id = factor(1:12))
    d$ui <- c("a", "b")[as.integer(d$id) %% 2 + 1]
    d$ms <- 800 + 150 * stats::rnorm(12)[d$id] + 250 * stats::rnorm(72)
    d$s <- d$ms / 1000
    d
  }
  fit <- function(f, d, ...) suppressWarnings(glmmTMB::glmmTMB(f, d, ...))
  report <- function(m) suppressMessages(reportGLMM(m, "time"))
  # 'lme4' finds the maximum. Where 'glmmTMB' stops can depend on the platform.
  missing <- function(m, d, reml = FALSE) as.numeric(stats::logLik(lme4::lmer(ms ~ ui + (1 | id), d, REML = reml))) + m$fit$objective
  for (reml in c(FALSE, TRUE)) {
    for (seed in c(5, 11, 12, 1:4)) {
      d <- times(seed)
      m <- fit(ms ~ ui + (1 | id), d, REML = reml)
      low <- missing(m, d, reml)
      if (low > 1) break
    }
    expect_gt(low, 1)
    expect_error(report(m), paste("Its log-likelihood is", signif(low, 2), "too low"), fixed = TRUE)
    expect_no_error(report(fit(s ~ ui + (1 | id), d, REML = reml)))
  }
  # The model of a hypothesis has the same problem.
  for (seed in 8:30) {
    d <- times(seed)
    m <- fit(ms ~ ui + (1 | id), d)
    if (missing(m, d) < 1e-4) break
  }
  expect_no_error(report(m))
  chisq <- function(m) colleyRstats:::.lrt(m, list(cbind("(Intercept)" = 0, uib = 1)))$chisq
  expect_equal(chisq(m), chisq(fit(s ~ ui + (1 | id), d)), tolerance = 1e-4)
})

test_that("almost singular random slopes with wrong results are found", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  counts <- function(seed) {
    set.seed(seed)
    d <- expand.grid(trial = 1:5, ui = c("a", "b"), id = factor(1:12))
    d$z <- stats::rnorm(120)
    d$n <- stats::rpois(120, exp(1 + 0.5 * stats::rnorm(12)[d$id]))
    d
  }
  glmer <- function(f, d) suppressWarnings(suppressMessages(lme4::glmer(f, d, stats::poisson())))
  tmb <- function(f, d) suppressWarnings(glmmTMB::glmmTMB(f, d, family = stats::poisson()))
  report <- function(m) suppressMessages(reportGLMM(m, "errors"))
  exact <- function(m) unname(colleyRstats:::.exact_estimates(m)[, c("b", "se")])
  estimates <- function(m) unname(cbind(glmmTMB::fixef(m)$cond, sqrt(diag(stats::vcov(m)$cond))))

  # Where the optimizers stop can depend on the platform.
  # 'lme4' returns the standard errors for known variances.
  d <- counts(49)
  m <- glmer(n ~ z + (1 + z | id), d)
  right <- tmb(n ~ z + (1 + z | id), d)
  expect_equal(exact(m), estimates(right), tolerance = 0.01)
  expect_no_error(report(right))
  expect_no_error(report(glmer(n ~ z + (1 | id), d)))
  if (stats::coef(summary(m))["z", "Std. Error"] < 0.05) {
    expect_error(report(m), "standard errors of this `glmer[(][)]` model are wrong, for example 0.047 instead of 0.068 for `z`.* Simplify the random effects")
  }

  # Its optimizer stops at a local maximum with a variance of zero.
  d <- counts(6)
  m <- glmer(n ~ ui + (1 + ui | id), d)
  right <- tmb(n ~ ui + (1 + ui | id), d)
  skip_if(-right$fit$objective - as.numeric(stats::logLik(m)) < 1, "'lme4' found the maximum")
  expect_error(report(m), "estimates of this `glmer()` model are wrong, for example 0.068 instead of 0.1 for `uib`", fixed = TRUE)
  expect_equal(exact(m), estimates(right), tolerance = 0.01)
})

test_that("random slopes of raw predictors with wrong results are found", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  ratings <- function(seed) {
    set.seed(seed)
    d <- expand.grid(trial = 1:10, id = factor(1:20))
    d$year <- 2015 + d$trial
    d$x <- as.numeric(scale(d$year))
    d$y <- 5 + 0.7 * stats::rnorm(20)[d$id] + 0.4 * stats::rnorm(20)[d$id] * d$x + stats::rnorm(200)
    d
  }
  fits <- list(
    lmer = function(f, d, reml = TRUE) suppressWarnings(suppressMessages(lme4::lmer(f, d, REML = reml))),
    glmmTMB = function(f, d, reml = TRUE) suppressWarnings(glmmTMB::glmmTMB(f, d, REML = reml))
  )
  t_value <- function(m) colleyRstats:::.fixed_coef(m)[[2]] / sqrt(diag(colleyRstats:::.fixed_vcov(m)))[[2]]
  slope <- function(text) sub(".*([$][tz](\\([0-9.]+\\))? = .*)", "\\1", grep("The slope of", text, value = TRUE))
  report <- function(m) suppressMessages(reportGLMM(m, "rating"))
  # Where the optimizers stop can depend on the platform.
  for (fun in names(fits)) {
    for (seed in 1:30) {
      d <- ratings(seed)
      m <- fits[[fun]](y ~ year + (year | id), d)
      right <- fits[[fun]](y ~ x + (x | id), d)
      if (!isTRUE(abs(log(abs(t_value(m) / t_value(right)))) < 0.4)) break
    }
    expect_error(report(m), paste0("of this `", fun, "[(][)]` model are wrong, .* with random slopes of numeric predictors that are not standardized"))
    expect_no_warning(report(right))
  }
  # The same model is right when the optimizer finds the maximum.
  for (seed in 1:30) {
    d <- ratings(seed)
    m <- fits$glmmTMB(y ~ year + (year | id), d, FALSE)
    right <- fits$glmmTMB(y ~ x + (x | id), d, FALSE)
    if (isTRUE(abs(log(abs(t_value(m) / t_value(right)))) < 1e-4)) break
  }
  expect_no_warning(text <- report(m))
  expect_identical(slope(text), slope(report(right)))
})

test_that("a second fit with a lower likelihood gives a warning, not an error", {
  skip_if_not_installed("lmerTest")
  m <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
  second <- colleyRstats:::.second_fit(m)
  second$G <- 2 * second$G # other estimates, as at a local maximum
  local_mocked_bindings(.second_fit = function(...) second)
  second$gain <- -6
  expect_warning(suppressMessages(reportGLMM(m, "time")), "The results of this model can be wrong", fixed = TRUE)
  second$gain <- 0.05
  expect_error(suppressMessages(reportGLMM(m, "time")), "model are wrong, for example", fixed = TRUE)
})

test_that("a glmer() with `nAGQ = 0` and wrong results is found", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  set.seed(1)
  answers <- function(trials, sd) {
    d <- expand.grid(trial = seq_len(trials), ui = c("a", "b"), id = factor(1:24))
    d$hit <- stats::rbinom(nrow(d), 1, stats::plogis(sd * stats::rnorm(24)[d$id] + (d$ui == "b")))
    lme4::glmer(hit ~ ui + (1 | id), d, stats::binomial(), nAGQ = 0)
  }
  report <- function(m) suppressMessages(reportGLMM(m, "success"))
  expect_error(report(answers(2, 3)), "can occur with `nAGQ = 0`. Fit the model again with `nAGQ = 20`.", fixed = TRUE)
  expect_no_warning(text <- report(answers(20, 0.5)))
  expect_match(text, "contrast \\textit{b} vs.\\ \\textit{a}", fixed = TRUE, all = FALSE)
})

test_that("a report uses the data of the fit", {
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  study <- function(n) {
    id <- rep(seq_len(n), each = 6)
    data.frame(
      id = factor(id), ui = rep(c("a", "b"), 3 * n), age = round(40 + 9 * stats::rnorm(n))[id],
      time = 1 + 0.3 * stats::rnorm(n)[id] + 0.2 * stats::rnorm(6 * n)
    )
  }
  set.seed(1)
  small <- study(10)
  large <- study(50)
  report <- function(m) suppressMessages(reportGLMM(m, "time"))
  fits <- list(
    function(d) lme4::lmer(time ~ ui * age + (1 | id), data = d),
    if (requireNamespace("glmmTMB", quietly = TRUE)) function(d) glmmTMB::glmmTMB(time ~ ui * age + (1 | id), data = d)
  )
  recommended <- function() suppressMessages(fit_recommended(small, "time", c("ui", "age"), cluster = "id"))$text
  expected <- lapply(Filter(Negate(is.null), fits), function(fit) report(fit(small)))
  expected_recommended <- recommended()

  # The data frame of the model has the name of another one.
  workspace <- list2env(list(d = large, data = large))
  withr::with_environment(workspace, {
    expect_identical(lapply(Filter(Negate(is.null), fits), function(fit) report(fit(small))), expected)
    expect_identical(recommended(), expected_recommended)
  })
  # It changes after the fit.
  d <- small
  m <- lme4::lmer(time ~ ui * age + (1 | id), data = d)
  d$age <- d$age - 40
  d$time <- 1000 * d$time
  expect_identical(report(m), expected[[1]])
  d <- d[sample(60), ]
  expect_identical(report(m), expected[[1]])
  rm(d)
  expect_identical(report(m), expected[[1]])

  # Other packages need the values of `age` for a function of it.
  d <- small
  m <- lme4::lmer(time ~ ui * log(age) + (1 | id), data = d)
  expect_no_error(report(m))
  d$age <- d$age + 5
  expect_error(report(m), "The data of this model changed after the fit, or they are gone. The tests of `log(age)` need them.", fixed = TRUE)
})

test_that("a factor in a model without an intercept is refused", {
  skip_if_not_installed("lmerTest")
  d <- lme4::sleepstudy
  d$late <- ifelse(d$Days > 4, "yes", "no")
  says <- "This model has no intercept, so its tests compare the levels of `late` with zero"
  expect_error(reportGLMM(lme4::lmer(Reaction ~ 0 + late + (1 | Subject), d), "time"), says, fixed = TRUE)
  expect_error(reportGLMM(stats::lm(Reaction ~ late - 1, d), "time"), says, fixed = TRUE)
  expect_no_error(suppressMessages(reportGLMM(stats::lm(Reaction ~ 0 + Days, d), "time")))
  skip_if_not_installed("ordinal")
  m <- suppressWarnings(ordinal::clm(rating ~ 0 + temp, data = ordinal::wine))
  expect_error(reportCLMM(m, "rating"), "has no intercept", fixed = TRUE)
})

test_that("a model with `autoscale = TRUE` is refused", {
  # lme4 2.1-0 returns an estimate for standardized days, but its standard error for days.
  skip_if_not_installed("lme4", "2.0.0")
  for (f in c(Reaction ~ Days + (1 | Subject), Reaction ~ Days + I(Days^2) + (1 | Subject), Reaction ~ 0 + Days + (1 | Subject))) {
    m <- lme4::lmer(f, lme4::sleepstudy, control = lme4::lmerControl(autoscale = TRUE))
    expect_error(reportGLMM(m, "time"), "fitted with `autoscale = TRUE`", fixed = TRUE)
  }
  m <- lme4::lmer(Reaction ~ scale(Days) + (1 | Subject), lme4::sleepstudy, control = lme4::lmerControl(autoscale = TRUE))
  expect_match(suppressMessages(reportGLMM(m, "time")), "based on 180 observations", fixed = TRUE, all = FALSE)
})

test_that("the R squared and the ICC are left out without a valid residual variance", {
  skip_on_cran() # slow
  skip_if_not_installed("glmmTMB")
  set.seed(1)
  d <- expand.grid(trial = 1:6, ui = c("a", "b"), id = factor(1:30))
  d$n <- stats::rnbinom(360, mu = exp(1 + 0.5 * stats::rnorm(30)[d$id]), size = 3)
  has_r2 <- function(family, ...) {
    m <- suppressWarnings(glmmTMB::glmmTMB(n ~ ui + (1 | id), d, family = family, ...))
    text <- suppressWarnings(suppressMessages(reportGLMM(m, "errors")))
    any(grepl("$R^2$", text, fixed = TRUE)) && any(grepl("intraclass correlation", text, fixed = TRUE))
  }

  expect_true(has_r2(stats::poisson()))
  expect_true(has_r2(glmmTMB::nbinom2()))
  expect_true(has_r2(stats::poisson(), ziformula = ~1))
  # 'insight' 1.8.0 returns an ICC of .02 for nbinom1 and .00 for the square-root link, and
  # ignores the formula for the dispersion.
  expect_false(has_r2(glmmTMB::nbinom1()))
  expect_false(has_r2(glmmTMB::nbinom2("sqrt")))
  expect_false(has_r2(glmmTMB::nbinom2(), dispformula = ~ui))
  # It ignores the zeros of a continuous outcome.
  d$n <- d$n * stats::rgamma(360, 5, 5)
  expect_false(has_r2(glmmTMB::ziGamma("log"), ziformula = ~1))
  # Its variance of a beta-binomial model is that of all trials of a row.
  hits <- stats::rbinom(360, 10, stats::rbeta(360, 2, 2))
  d$n <- cbind(hits, 10 - hits)
  expect_false(has_r2(glmmTMB::betabinomial()))
})

test_that("the R squared and the ICC cover all random effects and the variance of one answer", {
  skip_if_not_installed("lmerTest")
  set.seed(1)
  d <- expand.grid(trial = 1:6, ui = c("a", "b"), id = factor(1:30))
  d$n <- 10
  d$hit <- stats::rbinom(360, 10, stats::plogis(stats::rnorm(30)[d$id]))
  d$y <- stats::rnorm(30)[d$id] + 0.5 * stats::rnorm(360)
  shares <- function(m) grep("$R^2$", suppressWarnings(suppressMessages(reportGLMM(m, "y"))), value = TRUE, fixed = TRUE)
  percent <- function(x) apa2(x / sum(x))

  # The results of 'insight' 1.8.0 depend on how the formula gives the number of trials.
  single <- shares(lme4::glmer(hit / n ~ ui + (1 | id), d, stats::binomial(), weights = n))
  expect_match(single, "intraclass correlation of .2", fixed = TRUE)
  expect_identical(shares(lme4::glmer(cbind(hit, n - hit) ~ ui + (1 | id), d, stats::binomial())), single)
  # It leaves out random effects without a fixed effect.
  m <- lme4::lmer(y ~ ui + (0 + ui | id), d)
  v <- lme4::VarCorr(m)
  expect_match(shares(m), paste("intraclass correlation of", percent(c(mean(diag(v$id)), stats::sigma(m)^2))[[1]]), fixed = TRUE)
  # Weights change the residual variance, and their unit changes its estimate.
  text <- suppressMessages(reportGLMM(lme4::lmer(y ~ ui + (1 | id), d, weights = trial), "y"))
  expect_no_match(text, "R^2|intraclass|SD of the residuals")

  skip_if_not_installed("glmmTMB")
  d$time <- factor(d$trial)
  d$y <- as.vector(replicate(60, stats::arima.sim(list(ar = 0.6), 6))) + 0.7 * stats::rnorm(360)
  m <- glmmTMB::glmmTMB(y ~ ui + ar1(0 + time | id:ui), d)
  v <- glmmTMB::VarCorr(m)$cond[[1]][[1]]
  expect_match(shares(m), paste("intraclass correlation of", percent(c(v, stats::sigma(m)^2))[[1]]), fixed = TRUE)
})

test_that("small units and high confidence levels keep their decimals", {
  skip_if_not_installed("lmerTest")
  d <- lme4::sleepstudy
  d$y <- d$Reaction / 10000
  text <- suppressMessages(reportGLMM(lme4::lmer(y ~ Days + (1 | Subject), d), "y", conf_level = 0.995))
  expect_match(text, "SD Intercept (Subject) = 0.0037; SD of the residuals = 0.0031.", fixed = TRUE, all = FALSE)
  expect_match(text, "99.5\\% CI $[", fixed = TRUE, all = FALSE)
  # Correlations have no zero before the decimal point.
  text <- suppressMessages(reportGLMM(lme4::lmer(Reaction ~ Days + (Days | Subject), d), "time"))
  expect_match(text, "correlation Intercept and Days (Subject) = .07;", fixed = TRUE, all = FALSE)
  # A variance of zero is often a small number.
  d$group <- factor(rep(1:3, 60))
  m <- suppressMessages(lme4::lmer(Reaction ~ Days + (1 | Subject) + (1 | group), d))
  m@theta[[2]] <- 1e-6
  expect_match(suppressMessages(reportGLMM(m, "time")), "SD Intercept (group) = 0.00;", fixed = TRUE, all = FALSE)
})

test_that("names of families and links are valid LaTeX", {
  expect_identical(
    colleyRstats:::.family_tex("inverse.gaussian family, 1/mu^2 link"),
    "inverse.gaussian family, $1/\\mu^{2}$ link"
  )
  expect_identical(colleyRstats:::.family_tex("truncated_nbinom2 family, log link"), "truncated\\_nbinom2 family, log link")
})

test_that(".fmt_p_macro tolerates NA without erroring", {
  # Regression: an un-estimable fixed effect yields p = NA; formatting it used
  # to abort with "missing value where TRUE/FALSE needed".
  expect_identical(colleyRstats:::.fmt_p_macro(NA_real_), "\\p{NA}")
  expect_identical(
    colleyRstats:::.fmt_p_macro(NA_real_, macro = "padj", minor_macro = "padjminor"),
    "\\padj{NA}"
  )
})

test_that("reportGLMM does not crash on a rank-deficient model", {
  skip_if_not_installed("parameters")
  set.seed(1)
  d <- data.frame(y = rnorm(30), g = factor(rep(c("a", "b", "c"), 10)))
  d$g_copy <- d$g # perfectly collinear -> aliased / un-estimable terms
  m <- stats::lm(y ~ g + g_copy, data = d)
  expect_error(suppressWarnings(suppressMessages(reportGLMM(m, dv = "y"))), NA)
})

test_that("reportGLMM accepts aov() and warns about an unknown class", {
  d <- data.frame(ui = factor(rep(c("a", "b", "c"), 10)), y = as.numeric(datasets::women$height[rep(1:15, 2)]))
  report <- function(m) suppressMessages(reportGLMM(m, "y"))
  expect_identical(report(stats::aov(y ~ ui, d)), report(stats::lm(y ~ ui, d)))
  d$id <- factor(rep(1:10, each = 3))
  expect_error(report(stats::aov(y ~ ui + Error(id / ui), d)), "cannot report a model of `aov()` with `Error()`", fixed = TRUE)

  skip_if_not_installed("MASS")
  d$rating <- factor(rep(1:3, c(8, 10, 12)), ordered = TRUE)
  expect_warning(text <- report(MASS::polr(rating ~ ui, d, Hess = TRUE)), "does not know the class \"polr\"", fixed = TRUE)
  expect_match(text[[1]], "^A model of class polr was fitted")
})

test_that("reportCLMM accepts the loglog link", {
  skip_if_not_installed("ordinal")
  # 'insight' stops for this link. It is the cloglog link for ratings in the reverse order.
  wine <- ordinal::wine
  text <- suppressMessages(reportCLMM(ordinal::clm(rating ~ temp, data = wine, link = "loglog"), "rating"))
  wine$rating <- factor(wine$rating, levels = rev(levels(wine$rating)), ordered = TRUE)
  mirror <- suppressMessages(reportCLMM(ordinal::clm(rating ~ temp, data = wine, link = "cloglog"), "rating"))
  z <- function(text) sub(".*[$]z = (-?[0-9.]+)[$].*", "\\1", grep("vs.", text, fixed = TRUE, value = TRUE))
  expect_match(text[[1]], "(loglog link)", fixed = TRUE)
  expect_identical(paste0("-", z(text)), z(mirror))
})

test_that("reportCLMM accepts a clm() with an empty cell", {
  skip_if_not_installed("ordinal")
  skip_if_not_installed("emmeans")
  d <- subset(ordinal::wine, !(temp == "warm" & contact == "yes"))
  m <- ordinal::clm(rating ~ temp * contact, data = d)
  expect_warning(text <- suppressMessages(reportCLMM(m, "rating")), "`tempwarm:contactyes` follows from the other columns", fixed = TRUE)
  expect_match(text, "contrast \\textit{warm} vs.\\ \\textit{cold}", fixed = TRUE, all = FALSE)
})

test_that("the reporters refuse an unknown value of `omnibus`", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("ordinal")
  # The tests were missing without a message.
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  expect_error(reportGLMM(m, "time", omnibus = "LRT"), "`omnibus` must be TRUE or FALSE", fixed = TRUE)
  m <- ordinal::clm(rating ~ temp, data = ordinal::wine)
  expect_error(reportCLMM(m, "rating", omnibus = NA), "`omnibus` must be TRUE or FALSE", fixed = TRUE)
})

test_that("the reporters accept models that were read from a file", {
  skip_on_cran() # slow
  skip_if_not_installed("ordinal")
  skip_if_not_installed("glmmTMB")
  # The methods of a package are missing in a new session.
  models <- list(
    reportCLMM = ordinal::clmm(rating ~ temp + (1 | judge), data = ordinal::wine, nAGQ = 20),
    reportGLMM = suppressWarnings(glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), lme4::sleepstudy))
  )
  for (reporter in names(models)) {
    file <- withr::local_tempfile(fileext = ".rds")
    saveRDS(models[[reporter]], file)
    res <- run_in_fresh_r(c(
      sprintf("m <- readRDS(%s)", deparse(normalizePath(file, "/"))),
      sprintf("cat(suppressMessages(colleyRstats::%s(m, 'rating')))", reporter)
    ))
    skip_unless_subprocess(res)
    expect_identical(res$status, 0L)
    expect_match(res$output, "on rating was significant", fixed = TRUE)
  }
})

test_that("reportCLMM rejects a non-ordinal model", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("ordinal")
  d <- make_mixed_df()
  m <- lme4::lmer(score ~ cond + (1 | id), data = d)
  expect_error(reportCLMM(m), "clmm")
})


test_that("the repeated-trials rationale respects an intercept-only override", {
  set.seed(17)
  d <- expand.grid(trial = 1:6, cond = factor(c("A", "B")), id = factor(1:20))
  d$y <- rexp(nrow(d))
  rec <- recommend_test(d, "y", "cond", cluster = "id",
    outcome_type = "continuous", random_slopes = character(0), selection = "pretest")
  expect_false(rec$assumptions$normal)
  expect_identical(rec$model_function, "lme4::lmer")
  expect_identical(rec$random$term, "(1 | id)")
  reason <- "combinations of `id` and condition have more than one observation"
  expect_match(rec$rationale, reason, fixed = TRUE)
  expect_no_match(rec$rationale, "random slopes", fixed = TRUE)
  expect_no_match(rec$methods_text, "random slopes", fixed = TRUE)

  # The rank-based methods need exactly one value, so three repeated rows matter as well.
  rec <- recommend_test(d[c(which(d$trial == 1), 2:4), ], "y", "cond", cluster = "id", selection = "pretest")
  expect_false(rec$assumptions$normal)
  expect_identical(rec$model_function, "lme4::lmer")
  expect_match(rec$rationale, reason, fixed = TRUE)
})


test_that("a single two-level within factor is checked on the paired differences", {
  # The LMM residuals of one two-level within factor come in near mirror-image
  # pairs, which hides skew; the differences are what a paired analysis assumes.
  skip_if_not_installed("lme4")
  set.seed(2)
  n <- 30
  d <- data.frame(id = factor(rep(1:n, 2)), cond = factor(rep(c("A", "B"), each = n)))
  base <- rnorm(n)
  d$y <- c(base, base + rexp(n))
  r <- suppressMessages(recommend_test(d, "y", "cond", cluster = "id"))
  expect_identical(r$assumptions$normality$model, "paired differences")
  expect_false(isTRUE(r$assumptions$normal))
  expect_match(r$methods_text, "per-participant differences between the levels of `cond`", fixed = TRUE)
})

test_that("a factor's omnibus test in a model with a covariate is taken at the covariate's mean", {
  # lmerTest's Type III test of `cond` in y ~ cond * age is the cond effect at
  # age = 0; the reported main effect is the one at the mean age, i.e. the
  # Type III test of the model with age centred.
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  set.seed(3)
  n <- 30
  d <- data.frame(id = factor(rep(1:n, each = 4)), cond = factor(rep(c("A", "B"), 2 * n)))
  d$age <- rep(runif(n, 20, 60), each = 4)
  d$y <- 0.74 * (d$cond == "B") + 0.01 * d$age + rnorm(n)[d$id] + rnorm(4 * n)
  tab <- .omnibus_table(lmerTest::lmer(y ~ cond * age + (1 | id), data = d))
  d$age_c <- d$age - mean(d$age)
  ref <- as.data.frame(stats::anova(lmerTest::lmer(y ~ cond * age_c + (1 | id), data = d), type = 3))
  expect_equal(tab$statistic[tab$term == "cond"], ref["cond", "F value"], tolerance = 1e-6)
  expect_equal(tab$p[tab$term == "cond"], ref["cond", "Pr(>F)"], tolerance = 1e-6)
  expect_equal(tab$statistic[tab$term == "cond:age"], ref["cond:age_c", "F value"], tolerance = 1e-6)
  # the uncentred Type III test is a different, much weaker hypothesis here
  old <- as.data.frame(stats::anova(lmerTest::lmer(y ~ cond * age + (1 | id), data = d), type = 3))
  expect_gt(abs(tab$statistic[tab$term == "cond"] - old["cond", "F value"]), 10)
})

test_that("the report of a linear mixed model computes no Kenward-Roger matrices", {
  # They take 20 seconds for 2000 rows.
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  skip_if_not_installed("pbkrtest")
  used <- FALSE
  local_mocked_bindings(.package = "pbkrtest", vcovAdj.lmerMod = function(...) {
    used <<- TRUE
    stop("This matrix is not needed.")
  })
  suppressMessages(reportGLMM(lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy), "time"))
  expect_false(used)
})

test_that("an intercept-only model has an empty omnibus table, not an error", {
  skip_if_not_installed("lmerTest")
  set.seed(1)
  d <- data.frame(id = factor(rep(1:10, each = 3)), y = rnorm(30))
  tab <- .omnibus_table(lmerTest::lmer(y ~ 1 + (1 | id), data = d))
  expect_identical(nrow(tab), 0L)
  expect_named(tab, c("term", "df1", "df2", "statistic", "stat_name", "p", "method"))
})

test_that("joint-test chi-squares are recovered exactly, not from rounded F ratios", {
  skip_if_not_installed("emmeans")
  set.seed(3)
  d <- data.frame(cond = factor(rep(c("A", "B", "C"), 40)), x = rnorm(120))
  d$y <- rbinom(120, 1, plogis(0.6 * (d$cond == "C")))
  tab <- .omnibus_table(glm(y ~ cond, data = d, family = binomial))
  expect_equal(tab$statistic, stats::qchisq(tab$p, tab$df1, lower.tail = FALSE))
})

# ---- reporting additions (B4, C9, D5, D6, D9) ----------------------------

test_that("mixed-model reports include R2, ICC, random effects and N (C9)", {
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("parameters")
  skip_if_not_installed("performance")
  m <- lmerTest::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  txt <- paste(suppressMessages(reportGLMM(m, dv = "RT")), collapse = " ")
  r2 <- performance::r2_nakagawa(m)
  expect_match(txt, sprintf("marginal $R^2$ = %s and conditional $R^2$ = %s", apa2(r2$R2_marginal), apa2(r2$R2_conditional)), fixed = TRUE)
  expect_match(txt, sprintf("intraclass correlation of %s", apa2(performance::icc(m)$ICC_adjusted)), fixed = TRUE)
  expect_match(txt, "180 observations from 18 levels of \\textit{Subject}", fixed = TRUE)
  sd_subject <- attr(lme4::VarCorr(m)$Subject, "stddev")[[1]]
  expect_match(txt, sprintf("SD Intercept (Subject) = %.2f", sd_subject), fixed = TRUE)
  expect_match(txt, "SD of the residuals", fixed = TRUE)
})

test_that("random effects are reported with their names, SDs and correlations", {
  skip_if_not_installed("lme4")
  table_of <- getFromNamespace(".re_table", "colleyRstats")
  set.seed(4)
  d <- expand.grid(r = 1:6, a = factor(c("a1", "a2")), id = factor(1:14))
  d$x <- stats::rnorm(nrow(d))
  d$y <- stats::rnorm(14)[d$id] + stats::rnorm(14)[d$id] * d$x + stats::rnorm(14)[d$id] * (d$a == "a2") + stats::rnorm(nrow(d))

  m <- lme4::lmer(y ~ a + x + (1 + a + x | id), d)
  v <- as.data.frame(lme4::VarCorr(m))
  tab <- table_of(m)
  expect_identical(tab$name, c("Intercept", "aa2", "x", "Intercept and aa2", "Intercept and x", "aa2 and x"))
  expect_equal(tab$value, v$sdcor[v$grp == "id"])
  expect_true(all(is.na(tab$low)))

  skip_on_cran()
  if (requireNamespace("ordinal", quietly = TRUE)) {
    d$r5 <- cut(d$y, c(-Inf, -1, 0, 1, Inf), ordered_result = TRUE)
    m <- ordinal::clmm(r5 ~ a + x + (1 + a + x | id), d)
    r <- attr(ordinal::VarCorr(m)$id, "correlation")
    txt <- suppressMessages(reportCLMM(m, "r5"))
    expect_match(txt, sprintf("correlation aa2 and x (id) = %s", apa2(r["aa2", "x"])), fixed = TRUE, all = FALSE)
  }
  skip_if_not_installed("glmmTMB")
  # version warnings of the binary package
  suppressWarnings(m <- glmmTMB::glmmTMB(y ~ a + x + (1 | id) + (1 | id:a) + (0 + x | id), d))
  tab <- table_of(m)
  ci <- stats::confint(m, parm = "theta_")
  expect_identical(tab$group, c("id", "id:a", "id"))
  expect_equal(cbind(tab$low, tab$high, tab$value), unname(ci))
  # glmmTMB::confint() gives wrong limits for the correlations of three effects
  suppressWarnings(m <- glmmTMB::glmmTMB(y ~ a + x + (1 + a + x | id), d))
  tab <- table_of(m)
  expect_identical(is.na(tab$low), tab$kind == "correlation")
})

test_that("reportGLMM(coefficients = FALSE) drops factor coefficients and labels the rest honestly (B4, D6)", {
  skip_on_cran() # slow
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("parameters")
  d <- lme4::sleepstudy
  d$g <- factor(rep(c("x", "y", "z"), length.out = nrow(d)))
  m <- lmerTest::lmer(Reaction ~ Days + g + (1 | Subject), data = d)
  full <- paste(suppressMessages(reportGLMM(m, dv = "RT")), collapse = " ")
  expect_match(full, "unadjusted treatment contrasts against each factor's reference level", fixed = TRUE)
  expect_match(full, "The contrast \\textit{y} vs.\\ \\textit{x}", fixed = TRUE)
  omni <- paste(suppressMessages(reportGLMM(m, dv = "RT", coefficients = FALSE)), collapse = " ")
  expect_false(grepl("The contrast", omni, fixed = TRUE))
  expect_false(grepl("treatment contrasts", omni, fixed = TRUE))
  expect_match(omni, "The slope of \\textit{Days}", fixed = TRUE)

  # D6: no factor predictor, no claim about treatment contrasts.
  m2 <- lmerTest::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  expect_false(grepl("treatment contrasts", paste(suppressMessages(reportGLMM(m2, dv = "RT")), collapse = " ")))
})

test_that("alpha is exposed in reportGLMM and reportCLMM (D9)", {
  skip_on_cran() # slow
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("parameters")
  m <- lmerTest::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  p <- stats::anova(m, type = 3)["Days", "Pr(>F)"]
  expect_match(paste(suppressMessages(reportGLMM(m, dv = "RT", alpha = p / 10)), collapse = " "), "was not significant")
  expect_match(paste(suppressMessages(reportGLMM(m, dv = "RT")), collapse = " "), "was significant")
  expect_error(reportGLMM(m, dv = "RT", alpha = 0), "between 0 and 1")
})

test_that("reportCLMM states the direction of odds ratios (D5)", {
  skip_if_not_installed("ordinal")
  skip_if_not_installed("parameters")
  skip_if_not_installed("emmeans")
  m <- suppressMessages(ordinal::clmm(rating ~ temp + (1 | judge), data = ordinal::wine))
  txt <- paste(suppressMessages(reportCLMM(m, dv = "wine rating")), collapse = " ")
  expect_match(txt, "Odds ratios above 1 indicate higher odds of a higher rating", fixed = TRUE)
})

test_that("probe-fit status is stored in $assumptions (D8)", {
  skip_if_not_installed("lme4")
  d <- make_mixed_df()
  r <- suppressMessages(recommend_test(d, outcome = "score", predictors = "cond", cluster = "id"))
  pr <- r$assumptions$probe$normality
  expect_named(pr, c("converged", "singular", "warnings", "formula"), ignore.order = TRUE)
  expect_true(is.logical(pr$converged) && is.logical(pr$singular))
  # A degenerate cluster structure (no between-cluster variance) is flagged singular.
  set.seed(2)
  d0 <- data.frame(id = factor(rep(1:30, each = 2)), cond = factor(rep(c("A", "B"), 30)), y = rnorm(60))
  r0 <- suppressMessages(recommend_test(d0, outcome = "y", predictors = "cond", cluster = "id"))
  if (!is.null(r0$assumptions$probe$normality)) {
    expect_identical(r0$assumptions$probe$normality$singular,
      lme4::isSingular(suppressMessages(lme4::lmer(y ~ cond + (1 | id), d0)), tol = 1e-4))
  }
  rc <- suppressMessages(recommend_test(d, outcome = "cnt", predictors = "cond", cluster = "id",
    outcome_type = "count"))
  expect_named(rc$assumptions$probe$dispersion, c("converged", "singular", "warnings"), ignore.order = TRUE)
})


test_that("reportGLMM() reports no wrong result for a column name that a package cannot handle", {
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  set.seed(5)
  d <- expand.grid(id = factor(1:12), ui = c("a", "b"), trial = 1:4)
  d$`log(t)` <- stats::runif(nrow(d), 1, 9)
  d$y <- stats::rnorm(12)[d$id] + stats::rnorm(nrow(d))
  d$n <- stats::rpois(nrow(d), exp(0.5 + 0.3 * d$y))
  d$`P ID` <- d$id
  # The test of `ui` was the one at log(t) = 0.
  m <- suppressMessages(lmerTest::lmer(y ~ ui * `log(t)` + (1 | id), data = d))
  suppressMessages(expect_message(s <- reportGLMM(m), "omnibus tests could not be computed", fixed = TRUE))
  expect_false(any(grepl("main effect", s, fixed = TRUE)))
  # insight sets the residual variance to zero when it cannot refit the model.
  m <- lme4::glmer(n ~ ui + (1 | `P ID`), data = d, family = stats::poisson())
  s <- suppressMessages(reportGLMM(m))
  expect_false(any(grepl("= 1.00", s, fixed = TRUE)))
  expect_match(s, "from 12 levels of \\textit{P ID}", fixed = TRUE, all = FALSE)
})

test_that("models with an estimated dispersion are tested with the residual degrees of freedom", {
  # The sentences showed t(27), but p and the interval came from the normal distribution.
  skip_if_not_installed("emmeans")
  skip_if_not_installed("parameters")
  set.seed(3)
  d <- data.frame(ui = factor(rep(c("base", "gaze", "touch"), each = 10)))
  d$errors <- rpois(30, c(2, 2.5, 5)[d$ui] * rgamma(30, 1.2, 1.2))
  d$time <- rgamma(30, 3, 3 / c(2, 2.5, 4)[d$ui])
  d$hits <- rbinom(30, 10, plogis(c(0, .5, 1)[d$ui] + rnorm(30)))
  models <- list(
    stats::glm(errors ~ ui, stats::quasipoisson(), d),
    stats::glm(cbind(hits, 10 - hits) ~ ui, stats::quasibinomial(), d),
    stats::glm(time ~ ui, stats::Gamma("log"), d),
    stats::glm(time ~ ui, stats::gaussian(), d)
  )
  for (m in models) {
    info <- .mixed_model_info(m)
    eff <- .mixed_fixed_effects(m, ci_method = .coef_ci_method(m, info))
    s <- stats::coef(summary(m))[-1L, ]
    expect_equal(eff$p, unname(s[, "Pr(>|t|)"]), tolerance = 1e-6, info = info$family)
    expect_equal(eff$CI_low, unname(s[, "Estimate"] - stats::qt(.975, 27) * s[, "Std. Error"]), tolerance = 1e-6)
    omni <- .omnibus_table(m, info)
    f <- drop(stats::coef(m)[2:3] %*% solve(stats::vcov(m)[2:3, 2:3], stats::coef(m)[2:3])) / 2
    expect_equal(omni$statistic, f, tolerance = 1e-4)
    expect_equal(omni$p, stats::pf(f, 2, 27, lower.tail = FALSE), tolerance = 1e-4)
  }
  text <- suppressMessages(reportGLMM(models[[2L]], "Hits"))
  expect_match(text[[1L]], "coefficients with $t$-tests, using the residual degrees of freedom", fixed = TRUE)
  expect_match(text[[4L]], "$t(27) = 2.48$, \\p{.020}", fixed = TRUE)

  poisson <- stats::glm(errors ~ ui, stats::poisson(), d)
  expect_null(.coef_ci_method(poisson, .mixed_model_info(poisson)))
  expect_identical(.omnibus_table(poisson)$df2, Inf)
})

test_that("a numeric predictor with two values is not a factor", {
  skip_on_cran() # slow
  # 'emmeans' treats it as one, so the main effect of `cond` was tested where `disp` is zero,
  # and the contrasts belonged to the midpoint of the two values.
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  set.seed(3)
  d <- expand.grid(trial = 1:3, disp = c(2, 4), cond = factor(c("a", "b", "c")), id = factor(1:16))
  d <- d[!(d$disp == 4 & d$trial == 1), ]
  d$y <- 1 + c(0, 0.6, 1.2)[d$cond] + 0.2 * d$disp + stats::rnorm(16)[d$id] + stats::rnorm(nrow(d))
  d$centred <- d$disp - mean(d$disp)
  m <- suppressMessages(lmerTest::lmer(y ~ cond * disp + (1 | id), d))
  reference <- as.data.frame(stats::anova(suppressMessages(lmerTest::lmer(y ~ cond * centred + (1 | id), d))))
  omni <- .omnibus_table(m)
  expect_equal(omni$statistic, reference$`F value`, tolerance = 1e-3)
  expect_equal(omni$p, reference$`Pr(>F)`, tolerance = 1e-3)

  fit <- fit_recommended(d, "y", c("cond", "disp"), "id", factors = "cond", random_slopes = character(0), verbose = FALSE)
  expect_equal(fit$anova$statistic, reference$`F value`, tolerance = 1e-3)
  at_mean <- as.data.frame(summary(suppressMessages(graphics::pairs(
    emmeans::emmeans(m, "cond", at = list(disp = mean(d$disp)), lmer.df = "satterthwaite")
  ))))
  expect_equal(fit$contrasts$estimate, at_mean$estimate, tolerance = 1e-6)
})

test_that("the reporters warn about effects that the model dropped", {
  skip_on_cran() # slow
  # `ui` has three levels. Next to `code`, its test covers only one of two degrees of freedom.
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  skip_if_not_installed("parameters")
  skip_if_not_installed("ordinal")
  set.seed(12)
  d <- expand.grid(rep = 1:2, ui = factor(c("a", "b", "c")), id = factor(1:12))
  d$code <- as.integer(d$ui)^2
  d$y <- stats::rnorm(12, 0, 0.5)[d$id] + stats::rnorm(nrow(d))
  d$rating <- cut(d$y, c(-Inf, -0.5, 0.5, Inf), ordered_result = TRUE)
  report <- function(model, fun = reportGLMM) invisible(utils::capture.output(suppressMessages(fun(model, dv = "y"))))
  dropped <- "`code` follows from the other columns of the model matrix and has no coefficient"
  expect_warning(report(stats::lm(y ~ ui + code, d)), dropped, fixed = TRUE)
  expect_warning(report(suppressMessages(lmerTest::lmer(y ~ ui + code + (1 | id), d))), dropped, fixed = TRUE)
  expect_warning(report(suppressMessages(ordinal::clmm(rating ~ ui + code + (1 | id), d)), reportCLMM), dropped, fixed = TRUE)
  expect_no_warning(report(stats::lm(y ~ ui, d)))
})
