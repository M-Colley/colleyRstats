# A within-subjects study of three conditions whose continuous outcome passes
# the residual normality check, so the recommendation lands on a linear mixed
# model rather than its rank-based fallback. The seed is part of the fixture:
# with another one these tests would assert the wrong branch.
make_study <- function(seed = 1) {
  set.seed(seed)
  d <- data.frame(
    id = factor(rep(1:24, each = 3)),
    cond = factor(rep(c("A", "B", "C"), times = 24))
  )
  person <- stats::rnorm(24)
  d$score <- stats::rnorm(72, sd = 0.8) + person[as.integer(d$id)] +
    rep(c(0, 0.5, 1.1), times = 24)
  d$rating <- factor(
    pmin(pmax(round(3 + (as.integer(d$cond) - 2) * 0.9 + stats::rnorm(72, sd = 0.6)), 1), 5),
    ordered = TRUE
  )
  d$hit <- stats::rbinom(72, 1, 0.4)
  d
}


test_that("a clustered continuous outcome is fitted as a linear mixed model", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("parameters")
  d <- make_study()

  fit <- fit_recommended(d, "score", "cond", cluster = "id", verbose = FALSE, rm_method = "lmm")

  expect_s3_class(fit, "colley_fit")
  expect_equal(fit$engine, "lmer")
  expect_s4_class(fit$model, "merMod")
  expect_true(any(grepl("linear mixed model", fit$text, ignore.case = TRUE)))
  # The methods sentence and the fitted model come from the same call, which is
  # the whole point: they cannot describe different analyses.
  expect_match(fit$methods, "clustered")
})


test_that("an ordinal outcome is fitted as a cumulative link mixed model", {
  skip_if_not_installed("ordinal")
  skip_if_not_installed("parameters")
  d <- make_study()

  fit <- fit_recommended(d, "rating", "cond", cluster = "id", verbose = FALSE)

  expect_equal(fit$engine, "clmm")
  expect_s3_class(fit$model, "clmm")
  # A cumulative link model reports odds ratios, not raw coefficients.
  expect_true(any(grepl("OR", fit$text, fixed = TRUE)))
})


test_that("a numeric Likert outcome is coerced to an ordered factor, and says so", {
  skip_if_not_installed("ordinal")
  d <- make_study()
  d$rating <- as.integer(as.character(d$rating))

  expect_message(
    fit <- fit_recommended(d, "rating", "cond", cluster = "id"),
    "Coerced `rating` to an ordered factor"
  )
  expect_equal(fit$engine, "clmm")
})


test_that("a binary outcome is fitted as a binomial GLMM", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("parameters")
  d <- make_study()

  fit <- fit_recommended(d, "hit", "cond", cluster = "id", verbose = FALSE)

  expect_equal(fit$engine, "glmer")
  expect_equal(stats::family(fit$model)$family, "binomial")
})


test_that("outcome_type overrides the automatic classification", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  d <- make_study()
  # Whole numbers on 0-100 without zeros: integer values alone no longer imply
  # a count, so the automatic choice is continuous (with a message); a count
  # model needs outcome_type = "count".
  d$subscale <- round(50 + 10 * d$score)

  expect_message(
    auto <- fit_recommended(d, "subscale", "cond", cluster = "id", verbose = FALSE),
    "no longer imply a count"
  )
  told <- suppressWarnings(fit_recommended(d, "subscale", "cond",
    cluster = "id",
    outcome_type = "count", verbose = FALSE
  ))

  expect_equal(auto$recommendation$outcome_type, "continuous")
  expect_equal(told$recommendation$outcome_type, "count")
  expect_equal(told$engine, "glmer")
})

test_that("post-hoc contrasts come back adjusted", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  d <- make_study()

  fit <- fit_recommended(d, "score", "cond", cluster = "id", adjust = "holm", verbose = FALSE)
  con <- as.data.frame(fit$contrasts)

  expect_equal(nrow(con), 3L) # A-B, A-C, B-C
  expect_true(all(con$p.value >= 0 & con$p.value <= 1))
  expect_true(all(con$adjust == "holm"))
  expect_false(is.null(fit$emmeans))
  expect_match(fit$methods, "Holm-adjusted")
})


test_that("contrasts can be switched off", {
  skip_if_not_installed("lme4")
  d <- make_study()

  fit <- fit_recommended(d, "score", "cond", cluster = "id", contrasts = FALSE, verbose = FALSE)

  expect_null(fit$contrasts)
})


test_that("a between-subjects continuous outcome takes the classical route", {
  set.seed(5)
  d <- data.frame(
    g = factor(rep(c("x", "y", "z"), each = 20)),
    y = c(stats::rnorm(20), stats::rnorm(20, 1), stats::rnorm(20, 2))
  )

  fit <- fit_recommended(d, "y", "g", verbose = FALSE, selection = "pretest")

  expect_equal(fit$engine, "aov")
  expect_s3_class(fit$model, "aov")
  expect_match(paste(fit$text, collapse = " "), "one-way ANOVA")
})


test_that("sink_to writes the sentences for the manuscript to \\input{}", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("parameters")
  d <- make_study()
  path <- withr::local_tempfile(fileext = ".tex")

  suppressMessages(
    fit <- fit_recommended(d, "score", "cond", cluster = "id", sink_to = path, verbose = FALSE)
  )

  expect_true(file.exists(path))
  expect_equal(readLines(path), fit$sentences)
})


test_that("fit_recommended validates before it fits", {
  d <- make_study()

  expect_error(fit_recommended(d, "nope", "cond"), "not found in `data`")
  expect_error(fit_recommended(d, "score", "nope"), "not found in `data`")
})


test_that("the formula builder places the random effect and the interaction", {
  expect_equal(
    deparse(colleyRstats:::.fit_formula("y", c("a", "b"), "id")),
    "y ~ a * b + (1 | id)"
  )
  expect_equal(
    deparse(colleyRstats:::.fit_formula("y", c("a", "b"), "id", interaction = FALSE)),
    "y ~ a + b + (1 | id)"
  )
  expect_equal(deparse(colleyRstats:::.fit_formula("y", NULL, NULL)), "y ~ 1")
  # Non-syntactic names are backtick-quoted rather than breaking the formula.
  expect_equal(
    deparse(colleyRstats:::.fit_formula("tlx-mental", "Condition ID", "Participant ID")),
    "`tlx-mental` ~ `Condition ID` + (1 | `Participant ID`)"
  )
})


test_that("print.colley_fit summarises the analysis", {
  skip_if_not_installed("lme4")
  d <- make_study()
  fit <- fit_recommended(d, "score", "cond", cluster = "id", verbose = FALSE, rm_method = "lmm")

  out <- utils::capture.output(print(fit))

  expect_true(any(grepl("colleyRstats fitted analysis", out)))
  expect_true(any(grepl("Linear Mixed Model", out)))
})


# -------------------------------------------------------------------------
# Regressions
# -------------------------------------------------------------------------

test_that("the stored recommendation describes the model actually fitted", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  # recommend_test() writes a main-effects fit_call ("y ~ a + b"), but a
  # factorial design is fitted with the interaction. Left unreconciled, the
  # object would carry a fit_call describing a different model from $model --
  # in the one object whose purpose is that they cannot drift apart.
  set.seed(1)
  d <- expand.grid(a = c("a1", "a2"), b = c("b1", "b2"), id = 1:20)
  d$id <- factor(d$id); d$a <- factor(d$a); d$b <- factor(d$b)
  d$y <- stats::rnorm(nrow(d)) + stats::rnorm(20)[as.integer(d$id)]

  # rm_method = "lmm": this test is about the mixed-model formula.
  fit <- fit_recommended(d, "y", c("a", "b"), cluster = "id", verbose = FALSE, rm_method = "lmm")

  expect_equal(deparse(fit$formula), deparse(stats::formula(fit$model)))
  expect_match(fit$recommendation$fit_call, "a * b", fixed = TRUE)

  main_only <- fit_recommended(d, "y", c("a", "b"),
    cluster = "id", interaction = FALSE, verbose = FALSE
  )
  expect_match(main_only$recommendation$fit_call, "a + b", fixed = TRUE)
})


test_that("the recorded call names the real function and keeps the family", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  d <- make_study()
  # An lmerTest fit used to be recorded as lme4::lmer, and a logistic GLM as
  # "stats::glm(hit ~ cond, data = your_data)" -- a Gaussian model if re-run.
  fit <- fit_recommended(d, "score", "cond", cluster = "id", verbose = FALSE, rm_method = "lmm")
  expect_match(fit$recommendation$fit_call, "^lmerTest::lmer\\(")
  expect_identical(fit$model_function, "lmerTest::lmer")
  expect_match(fit$methods, "`lmerTest::lmer`", fixed = TRUE)

  glm_fit <- fit_recommended(d, "hit", "cond", verbose = FALSE)
  expect_match(glm_fit$recommendation$fit_call, "family = binomial", fixed = TRUE)
})


test_that("a one-way test refuses a factorial design instead of collapsing it", {
  # stats::oneway.test() does not reject a multi-term RHS: it silently collapses
  # the predictors with interaction() and analyses the resulting cells, which is
  # a different question from the one the recommendation describes.
  # recommend_test() no longer proposes it for a factorial design (see the HC3
  # test below), so the dispatcher's guard is exercised directly.
  set.seed(11)
  w <- expand.grid(g = factor(c("x", "y", "z")), h = factor(c("p", "q")), rep = 1:15)
  w$v <- stats::rnorm(nrow(w), 0, ifelse(w$g == "x", 0.2, 3))
  rec <- suppressWarnings(recommend_test(w, "v", c("g", "h")))
  rec$model_function <- "stats::oneway.test"
  expect_error(colleyRstats:::.fit_dispatch(rec, w), "one-way test")
})


test_that("a heteroscedastic factorial design gets HC3-robust Type III tests, not a collapsed Welch test", {
  skip_if_not_installed("car")
  # Welch's ANOVA has no factorial form: the old fit_call oneway.test(v ~ g + h)
  # analysed the six collapsed cells as one factor.
  set.seed(2)
  d <- expand.grid(g = factor(c("x", "y", "z")), h = factor(c("p", "q")), rep = 1:20)
  d$v <- stats::rnorm(nrow(d), mean = (d$h == "q") * 0.5, sd = ifelse(d$g == "x", 1, 1.8))

  rec <- recommend_test(d, "v", c("g", "h"))
  expect_identical(rec$model_function, "car::Anova")
  expect_false(rec$assumptions$homogeneous)

  fit <- fit_recommended(d, "v", c("g", "h"), verbose = FALSE)
  expect_identical(fit$engine, "lm_hc3")
  ref <- car::Anova(
    stats::lm(v ~ g * h, data = d, contrasts = list(g = "contr.sum", h = "contr.sum")),
    type = 3, white.adjust = "hc3"
  )
  expect_equal(fit$anova$term, c("g", "h", "g:h"))
  expect_equal(fit$anova$statistic, ref[c("g", "h", "g:h"), "F"], tolerance = 1e-8)
  expect_match(fit$recommendation$fit_call, "white.adjust = \"hc3\"", fixed = TRUE)
  expect_match(paste(fit$text, collapse = " "), "HC3")
})


test_that("an unbalanced between-subjects factorial uses order-independent Type III tests", {
  skip_if_not_installed("afex")
  # stats::aov() gave F = 2.03 / p = .158 or F = 0.14 / p = .709 for the same
  # effect depending on the order of the predictors (sequential sums of squares).
  set.seed(14)
  ub <- data.frame(
    a = factor(sample(c("a1", "a2"), 90, TRUE, prob = c(.75, .25))),
    b = factor(sample(c("b1", "b2"), 90, TRUE))
  )
  ub$b[ub$a == "a2"] <- factor(sample(c("b1", "b2"), sum(ub$a == "a2"), TRUE, prob = c(.85, .15)),
    levels = c("b1", "b2")
  )
  ub$y <- stats::rnorm(90) + 0.6 * (ub$b == "b2")

  f1 <- fit_recommended(ub, "y", c("a", "b"), verbose = FALSE, selection = "pretest")
  f2 <- fit_recommended(ub, "y", c("b", "a"), verbose = FALSE, selection = "pretest")
  expect_identical(f1$engine, "afex")
  expect_equal(f1$anova$statistic[f1$anova$term == "a"], f2$anova$statistic[f2$anova$term == "a"])
  expect_equal(f1$anova$statistic[f1$anova$term == "b"], f2$anova$statistic[f2$anova$term == "b"])
  ref <- car::Anova(
    stats::lm(y ~ a * b, data = ub, contrasts = list(a = "contr.sum", b = "contr.sum")),
    type = 3
  )
  expect_equal(f1$anova$statistic[f1$anova$term == "a"], ref["a", "F value"], tolerance = 1e-8)
})


test_that("fit_recommended refuses shapes it cannot honestly fit", {
  set.seed(3)
  b <- data.frame(g = factor(rep(c("x", "y", "z"), each = 20)))
  b$v <- c(stats::rexp(20), stats::rexp(20, .5), stats::rexp(20, .2))

  # No predictor: there are no groups to compare.
  expect_error(fit_recommended(b, "v", verbose = FALSE), "no predictor was given")

  # design = "within" is the explicit way to say repeated measures, and needs
  # the column saying what the measurements repeat over.
  expect_error(
    fit_recommended(b, "v", "g", design = "within", verbose = FALSE),
    "`cluster` must name"
  )
})


test_that("the aligned rank transform is refused without the full factorial model", {
  skip_if_not_installed("ARTool")
  # ARTool: "Model must include all combinations of interactions".
  set.seed(5)
  d <- expand.grid(a = factor(c("a1", "a2")), b = factor(c("b1", "b2")), id = factor(1:15))
  d$y <- stats::rexp(nrow(d)) + as.integer(d$a)
  skip_if_not(identical(recommend_test(selection = "pretest", d, "y", c("a", "b"), cluster = "id")$model_function, "ARTool::art"))
  expect_error(
    fit_recommended(selection = "pretest", d, "y", c("a", "b"), cluster = "id", interaction = FALSE, verbose = FALSE),
    "full factorial"
  )
})


test_that("recommended rank-based and mixed routes can actually be fitted", {
  skip_on_cran() # slow
  skip_if_not_installed("ARTool")
  skip_if_not_installed("lme4")
  # Between-subjects factor + repeated rows per participant: used to go to
  # nparLD ("There is no subplot factor provided").
  set.seed(3)
  nb <- data.frame(id = factor(rep(1:20, each = 3)))
  nb$grp <- factor(ifelse(as.integer(nb$id) <= 10, "ctrl", "trt"))
  nb$y <- stats::rexp(60) * ifelse(nb$grp == "trt", 2.5, 1)
  f_nb <- fit_recommended(nb, "y", "grp", cluster = "id", verbose = FALSE, selection = "pretest")
  expect_identical(f_nb$engine, "art")
  expect_true(length(f_nb$text) > 0)

  # nparLD is refused for a predictor that does not vary within the cluster.
  rec <- recommend_test(nb, "y", "grp", cluster = "id")
  rec$model_function <- "nparLD::nparLD"
  expect_error(colleyRstats:::.fit_dispatch(rec, nb), "within-subject factor")

  # Factor + continuous covariate, non-normal: used to go to ART ("All fixed
  # effect terms must be factors").
  set.seed(11)
  cv <- data.frame(id = factor(rep(1:20, each = 3)), cond = factor(rep(c("A", "B", "C"), 20)))
  cv$age <- rep(round(stats::runif(20, 18, 65), 1), each = 3)
  cv$y <- stats::rexp(60)
  f_cv <- fit_recommended(cv, "y", c("cond", "age"), cluster = "id", verbose = FALSE)
  expect_identical(f_cv$engine, "lmer")
})


test_that("numeric covariates are not silently turned into factors", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  # Eight participants with eight distinct ages: as an eight-level factor, age
  # was aliased with the participant random effect and lmer failed.
  set.seed(12)
  sm <- data.frame(id = factor(rep(1:8, each = 3)), cond = factor(rep(c("A", "B", "C"), 8)))
  sm$age <- rep(c(21, 23, 24, 27, 30, 31, 35, 42), each = 3)
  sm$y <- stats::rnorm(24)
  expect_message(
    fit <- fit_recommended(sm, "y", c("cond", "age"), cluster = "id"),
    "Kept numeric predictor `age`"
  )
  expect_true(is.numeric(fit$data$age))
  expect_true("scale(age)" %in% names(stats::model.frame(fit$model)))

  # Integer condition codes are treated as categorical -- announced -- unless
  # `factors` says otherwise.
  set.seed(2)
  cd <- data.frame(id = factor(rep(1:12, each = 3)), cond = rep(1:3, 12))
  cd$y <- stats::rnorm(36) + cd$cond
  expect_message(
    f_codes <- fit_recommended(cd, "y", "cond", cluster = "id", rm_method = "lmm"),
    "Treating numeric predictor `cond`"
  )
  expect_true(is.factor(stats::model.frame(f_codes$model)$cond))
  f_num <- fit_recommended(cd, "y", "cond", cluster = "id", factors = character(0), verbose = FALSE,
    rm_method = "lmm")
  expect_true("scale(cond)" %in% names(stats::model.frame(f_num$model)))
})


test_that("column names with spaces and hyphens can be fitted", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  set.seed(4)
  sc <- data.frame(
    `Participant ID` = factor(rep(1:20, each = 3)),
    `Condition ID` = factor(rep(c("A", "B", "C"), 20)),
    check.names = FALSE
  )
  sc$`tlx-mental` <- stats::rnorm(60) + stats::rnorm(20)[as.integer(sc$`Participant ID`)]
  fit <- fit_recommended(selection = "pretest", sc, "tlx-mental", "Condition ID", cluster = "Participant ID", verbose = FALSE,
    rm_method = "lmm")
  expect_identical(fit$engine, "lmer")
  expect_match(paste(fit$text, collapse = " "), "\\textit{Condition ID}", fixed = TRUE)
  expect_equal(nrow(fit$contrasts), 3L)

  # The rank-based engines cannot take backticked names; they are fitted on
  # syntactic copies and reported under the original names.
  skip_if_not_installed("ARTool")
  set.seed(5)
  sa <- expand.grid(a = factor(c("a1", "a2")), b = factor(c("b1", "b2")), p = factor(1:15))
  names(sa) <- c("Fac A", "Fac-b", "Participant ID")
  sa$`tlx-mental` <- stats::rexp(nrow(sa)) + as.integer(sa$`Fac A`)
  fa <- fit_recommended(selection = "pretest", sa, "tlx-mental", c("Fac A", "Fac-b"), cluster = "Participant ID", verbose = FALSE)
  skip_if_not(identical(fa$engine, "art"))
  expect_true(all(c("Fac A", "Fac-b", "Fac A:Fac-b") %in% fa$anova$term))
  expect_true(all(c("Fac A", "Fac-b") %in% fa$contrasts$term))

  skip_if_not_installed("nparLD")
  set.seed(3)
  np <- data.frame(
    `Participant ID` = factor(rep(1:20, each = 3)),
    `Time point` = factor(rep(c("T1", "T2", "T3"), 20)), check.names = FALSE
  )
  np$`tlx-mental` <- stats::rexp(60) * c(1, 1.5, 3)[as.integer(np$`Time point`)]
  fn <- fit_recommended(selection = "pretest", np, "tlx-mental", "Time point", cluster = "Participant ID", verbose = FALSE)
  expect_identical(fn$engine, "nparld")
})


test_that("the results do not depend on the names of the columns", {
  skip_on_cran() # slow
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  # emmeans reads `log(t)` as a function call, so that the main effect of the
  # condition was tested at time = 0 (p = .48 for p < .001). `estimate` is a column of
  # its tables. insight reported an R squared of 1.00 for a cluster such as `P ID`.
  set.seed(5)
  d <- expand.grid(id = paste0("p", 1:12), ui = c("a1", "a2"), size = c("s", "m"), trial = 1:3)
  d$time <- round(stats::runif(nrow(d), 1, 9), 2)
  u <- stats::rnorm(12)[d$id] + (d$ui == "a2") * (d$size == "m") + 0.2 * d$time
  d$y <- u + stats::rnorm(nrow(d))
  d$n <- stats::rpois(nrow(d), exp(0.5 * u))
  odd <- c(id = "P ID", ui = "Condition (UI)", size = "estimate", trial = "trial", time = "log(t)", y = "score %", n = "n $")
  o <- stats::setNames(d, odd[names(d)])
  numbers <- function(x) gsub("[^0-9.]", "", x)
  check <- function(outcome, predictors, ...) {
    run <- function(data, name) {
      suppressWarnings(fit_recommended(data, name(outcome), name(predictors), name("id"), verbose = FALSE, ...))
    }
    a <- run(d, identity)
    b <- run(o, function(x) unname(odd[x]))
    terms <- vapply(strsplit(a$anova$term, ":", fixed = TRUE), function(v) paste(odd[v], collapse = ":"), character(1))
    expect_identical(b$anova$term, terms)
    expect_equal(b$anova[-1], a$anova[-1], tolerance = 1e-6)
    expect_equal(b$contrasts$p.value, a$contrasts$p.value, tolerance = 1e-6)
    p_pairs <- function(em) as.data.frame(graphics::pairs(em))$p.value
    expect_equal(lapply(unname(b$emmeans), p_pairs), lapply(unname(a$emmeans), p_pairs), tolerance = 1e-6)
    expect_identical(numbers(b$text), numbers(a$text))
    expect_identical(numbers(b$methods), numbers(a$methods))
    expect_identical(b$recommendation$outcome, unname(odd[outcome]))
    expect_identical(names(b$recommendation$categorical), unname(odd[predictors]))
    expect_identical(names(b$data), names(o))
    # The names that were used for fitting appear in the model only.
    shown <- unlist(b[c("text", "methods", "methods_tex", "random", "random_effects_steps", "contrasts", "recommendation")])
    expect_false(any(grepl("(UI|ID|estimate|log_t|score|n)\\\\?_( |:|\\)|`|}|$)", shown)))
    expect_true(all(c(all.vars(b$formula), all.vars(str2lang(b$recommendation$fit_call))) %in% c(odd, "your_data", "poisson")))
    invisible(b)
  }
  lmm <- check("y", c("ui", "time"))
  expect_match(lmm$text, "\\textit{log(t)}", fixed = TRUE, all = FALSE)
  both <- check("y", c("ui", "size"))
  expect_true("Condition (UI) | estimate" %in% both$contrasts$term)
  expect_named(as.data.frame(both$emmeans[[1]])[1], "Condition (UI)")
  skip_if_not_installed("performance")
  check("n", "ui", outcome_type = "count")
})


test_that("a factor with the name `scale` or `pi` keeps its tests", {
  skip_on_cran() # slow
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  # Numeric predictors enter the model as `scale(x)`, and emmeans took the function for
  # the factor. It reads `pi` as the number.
  set.seed(5)
  d <- expand.grid(id = paste0("p", 1:12), ui = c("a1", "a2"), trial = 1:3)
  d$time <- stats::runif(nrow(d), 1, 9)
  d$y <- stats::rnorm(12)[d$id] + (d$ui == "a2") + 0.2 * d$time + stats::rnorm(nrow(d))
  run <- function(name) {
    names(d)[2] <- name
    quiet_fit(d, "y", c(name, "time"), "id")
  }
  quiet_fit <- function(...) suppressWarnings(suppressMessages(fit_recommended(..., verbose = FALSE)))
  a <- run("ui")
  for (name in c("scale", "pi")) {
    b <- run(name)
    expect_identical(b$anova$term, c(name, "time", paste0(name, ":time")))
    expect_equal(b$anova[-1], a$anova[-1], tolerance = 1e-6)
    expect_equal(b$contrasts$p.value, a$contrasts$p.value, tolerance = 1e-6)
    expect_named(as.data.frame(b$emmeans[[1]])[1], name)
  }
})


test_that("the unit of a numeric predictor does not change the results", {
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  skip_if_not_installed("ordinal")
  set.seed(2)
  d <- expand.grid(trial = 1:6, ui = c("a1", "a2"), id = 1:12)
  d$time <- round(stats::runif(nrow(d), 0.2, 3), 3)
  z <- d$time - 1.6
  eta <- stats::rnorm(12, 0, 0.7)[d$id] + (0.3 + stats::rnorm(12, 0, 0.4)[d$id]) * z + 0.4 * (d$ui == "a2")
  d$y <- eta + stats::rnorm(nrow(d))
  d$hit <- stats::rbinom(nrow(d), 1, stats::plogis(eta))
  d$rating <- as.integer(cut(d$y, c(-Inf, -1, 0, 1, Inf)))
  d$choice <- cut(d$y, c(-Inf, 0, 1, Inf), labels = c("x", "y", "z"))
  # The slope at `ui` = a1 per unit, in the text and from the model
  expect_slope <- function(f, digits, transform = identity) {
    txt <- grep("The slope of", f$text, value = TRUE)
    per_unit <- lme4::fixef(f$model)[["scale(time)"]] / stats::sd(f$data$time)
    expect_equal(as.numeric(sub("^.* = (-?[0-9.]+)\\$, 95.*$", "\\1", txt)), round(transform(per_unit), digits))
  }
  check <- function(outcome, type, cluster = "id", ...) {
    run <- function(time) {
      d$time <- time
      fit_recommended(d, outcome, c("ui", "time"), cluster, outcome_type = type, verbose = FALSE, ...)
    }
    ref <- run(d$time)
    # milliseconds since another origin
    f <- run(1000 * d$time + 50000)
    expect_equal(f$anova, ref$anova, tolerance = 1e-3)
    expect_equal(f$contrasts, ref$contrasts, tolerance = 1e-3)
    expect_identical(f$random, ref$random)
    expect_identical(f$converged, ref$converged)
    expect_identical(grep("The model had", f$text, value = TRUE), grep("The model had", ref$text, value = TRUE))
    list(ref, f)
  }
  lmm <- check("y", "continuous")
  expect_match(lmm[[1]]$recommendation$fit_call, "y ~ ui * scale(time)", fixed = TRUE)
  expect_match(lmm[[1]]$methods, "The numeric predictor `time` was standardized for the fit (`scale()`). Its slope is reported per unit of the data.", fixed = TRUE)
  expect_slope(lmm[[1]], 2)
  expect_slope(lmm[[2]], 5)
  check("rating", "ordinal", cluster = NULL)
  if (requireNamespace("nnet", quietly = TRUE)) check("choice", "nominal", cluster = NULL)
  skip_on_cran()
  glmm <- check("hit", "binary", omnibus_test = "LRT")
  expect_slope(glmm[[2]], 4, exp)
  check("rating", "ordinal", omnibus_test = "LRT", random_slopes = character(0))
})


test_that("omega squared of Welch's ANOVA uses the number of observations", {
  set.seed(1)
  d <- data.frame(g = factor(rep(letters[1:5], each = 20)))
  d$y <- 0.4 * as.integer(d$g) + stats::rnorm(100)
  f <- fit_recommended(d, "y", "g", verbose = FALSE)
  # Equal group sizes and similar variances: close to the value of the classical
  # ANOVA. The df of Welch's test in place of n would give a value above .3.
  classical <- effectsize::omega_squared(stats::aov(y ~ g, d), ci = NULL, verbose = FALSE)$Omega2
  clause <- regmatches(f$text[1], regexec("omega\\^\\{2\\}\\$ = (\\.[0-9]+), 95.*\\[(\\.[0-9]+), (\\.[0-9]+)\\]", f$text[1]))[[1]]
  expect_equal(as.numeric(clause[2]), classical, tolerance = 0.1)
  # The limits of the noncentrality parameter have F in their 2.5% tails.
  ncp <- as.numeric(clause[3:4]) * 100 / (1 - as.numeric(clause[3:4]))
  tails <- stats::pf(f$anova$statistic, 4, f$anova$df2, ncp = ncp)
  expect_equal(tails, c(0.975, 0.025), tolerance = 0.02)

  p <- suppressWarnings(ggstatsplot::ggbetweenstats(d, g, y, pairwise.display = "none"))
  expect_message(txt <- reportggstatsplot(p, "g", "y"), "The figure shows omega squared = .* too large")
  expect_match(txt, paste0("$\\omega^{2}$ = ", clause[2], ", 95\\% CI: [", clause[3], ", ", clause[4], "]"), fixed = TRUE)

  # The figures of this package show the value of the text.
  own <- ggbetweenstatsWithPriorNormalityCheck(d, "g", "y", "Y", showPairwiseComp = FALSE)
  expect_no_message(own_txt <- reportggstatsplot(own, "g", "y"), message = "too large")
  expect_identical(own_txt, txt)
  st <- ggstatsplot::extract_stats(own)$subtitle_data
  expect_equal(c(st$estimate, st$conf.low, st$conf.high), as.numeric(clause[2:4]), tolerance = 0.03)
  shown <- paste(deparse(ggplot2::get_labs(own)$subtitle), collapse = " ")
  for (value in paste0("0", clause[2:4])) expect_match(shown, value, fixed = TRUE)
})


test_that("a group in which all values are equal can be compared", {
  set.seed(8)
  d <- data.frame(g = factor(rep(c("menu", "voice", "gaze"), each = 14)), y = c(stats::rnorm(28, 1), rep(0, 14)))
  two <- droplevels(d[d$g != "menu", ])
  f <- fit_recommended(two, "y", "g", verbose = FALSE)
  t <- stats::t.test(y ~ g, two)
  expect_equal(f$anova$statistic, t$statistic[[1]]^2, tolerance = 1e-5)
  expect_equal(f$anova$df2, t$parameter[[1]], tolerance = 1e-5)
  expect_match(f$methods, "All values with `g` = gaze are equal. The test is not defined for a variance of zero", fixed = TRUE)
  expect_identical(f$data$y, two$y)

  # Three groups: the weight of the constant group goes to infinity in Welch's formula.
  f <- fit_recommended(d, "y", "g", verbose = FALSE)
  m <- tapply(d$y, d$g, mean)[c("menu", "voice")]
  w <- 14 / tapply(d$y, d$g, stats::var)[c("menu", "voice")]
  tmp <- 2 / 13 / 8
  expect_equal(f$anova$statistic, sum(w * m^2) / (2 * (1 + 2 * tmp)), tolerance = 1e-5)
  expect_equal(f$anova$df2, 1 / (3 * tmp), tolerance = 1e-5)
  # The printed call changes the constant group in the same way.
  again <- eval(str2lang(f$recommendation$fit_call), list(your_data = dplyr::group_by(d, g)))
  expect_equal(again$p.value, f$anova$p)
  d$y[d$g == "voice"] <- 1
  expect_error(fit_recommended(d, "y", "g", verbose = FALSE), "several groups are constant with different values: `g` = gaze and `g` = voice", fixed = TRUE)
  expect_error(fit_recommended(d[1:29, ], "y", "g", verbose = FALSE), "There is only one observation with `g` = gaze.", fixed = TRUE)

  # A factorial: HC3 tests of contrasts between the cell means
  skip_if_not_installed("car")
  d <- expand.grid(r = 1:10, a = factor(c("a1", "a2")), b = factor(c("b1", "b2")))
  d$y <- stats::rnorm(40, as.integer(d$a))
  d$y[1:10] <- 0
  f <- suppressWarnings(fit_recommended(d, "y", c("a", "b"), verbose = FALSE))
  cell <- interaction(d$a, d$b)
  v <- tapply(d$y, cell, function(y) sum(((y - mean(y)) / 0.9)^2) / 100)
  m <- tapply(d$y, cell, mean)
  by_hand <- vapply(list(c(-1, 1, -1, 1), c(-1, -1, 1, 1), c(1, -1, -1, 1)), function(l) sum(l * m)^2 / sum(l^2 * v), numeric(1))
  expect_equal(f$anova$statistic, by_hand, tolerance = 1e-5)
  again <- eval(str2lang(f$recommendation$fit_call), list(your_data = d))
  expect_equal(again[f$anova$term, "Pr(>F)"], f$anova$p)
  expect_error(fit_recommended(d[10:40, ], "y", c("a", "b"), verbose = FALSE), "only one observation with `a` = a1 and `b` = b1", fixed = TRUE)
})


test_that("a continuous outcome without error variance is refused", {
  set.seed(1)
  d <- expand.grid(id = factor(1:12), g = factor(c("a", "b", "c")))
  d$age <- round(stats::rnorm(12, 30, 5), 1)[d$id]
  d$shift <- d$age + as.integer(d$g)
  d$fixed <- c(1, 2.5, 4)[d$g]
  d$x <- stats::rnorm(36)
  d$line <- 2 * d$x + 1
  fit <- function(...) fit_recommended(d, ..., outcome_type = "continuous", verbose = FALSE)
  expect_error(fit("fixed", "g"), "`g` explains every value of `fixed` exactly", fixed = TRUE)
  expect_error(fit("line", "x"), "`x` explains every value of `line` exactly", fixed = TRUE)
  for (y in c("fixed", "shift")) {
    expect_error(fit(y, "g", cluster = "id"), "`g` and the mean of each `id` explain every value", fixed = TRUE)
    expect_error(fit(y, "g", cluster = "id", rm_method = "lmm"), "There is no error variance", fixed = TRUE)
  }
  expect_error(recommend_test(d, "age", "g", cluster = "id"), "`age` has the same value in all rows of each `id`", fixed = TRUE)
  # The cells have one row each, but the main effects leave error variance.
  cells <- expand.grid(a = gl(3, 1), b = gl(3, 1))
  cells$y <- stats::rnorm(9)
  expect_error(fit_recommended(cells, "y", c("a", "b"), verbose = FALSE), "`a` and `b` explain every value", fixed = TRUE)
  f <- fit_recommended(cells, "y", c("a", "b"), interaction = FALSE, verbose = FALSE)
  expect_false(anyNA(f$anova$p))
})


test_that("a column that is constant or infinite is refused by name", {
  d <- data.frame(y = c(2.1, 3.4, 1.9, 4.2, 3.3, 2.8), g = factor(rep(c("a", "b"), 3)), `my x` = 3, check.names = FALSE)
  d$one <- factor("only", levels = c("only", "never"))
  expect_error(fit_recommended(d, "y", c("g", "my x"), verbose = FALSE), "The predictor `my x` has the same value in all 6 analysed rows", fixed = TRUE)
  expect_error(recommend_test(d, "y", c("g", "one")), "Leave it out of `predictors`.", fixed = TRUE)
  d$z <- c(1, 2, 3, Inf, 5, 6)
  expect_error(recommend_test(d, "y", c("g", "z")), "The predictor `z` has infinite values", fixed = TRUE)
  # p = 1 from a model of a constant outcome
  d$hit <- 1
  expect_error(fit_recommended(d, "hit", "g", outcome_type = "count", verbose = FALSE), "The outcome `hit` has the same value in all 6", fixed = TRUE)
})


test_that("estimates and equivalence bounds keep the decimals that they need", {
  est <- getFromNamespace(".fmt_estimate", "colleyRstats")
  expect_identical(est(c(0.256, -0.1, 0.612)), c("0.26", "-0.10", "0.61"))
  expect_identical(est(c(0.00039, 0.00005, 0.00073)), c("0.00039", "0.00005", "0.00073"))
  expect_identical(est(c(NA, NA, NA)), c("NA", "NA", "NA"))
  bounds <- getFromNamespace(".eq_bounds_txt", "colleyRstats")
  expect_identical(bounds(c(-0.005, 0.005)), "+/-0.005")
  expect_identical(bounds(c(-0.5, 0.25)), "[-0.50, 0.25]")
  expect_identical(bounds(c(-100000, 100000)), "+/-100000.00")
})


test_that("columns can have the names that ARTool, emmeans and ANOVA tables use themselves", {
  skip_on_cran() # slow
  skip_if_not_installed("ARTool")
  skip_if_not_installed("emmeans")
  set.seed(4)
  d <- expand.grid(id = factor(1:12), ui = c("a1", "a2"), size = c("s", "m"))
  d$y <- exp(2 * stats::rnorm(nrow(d)) + 3 * (d$ui == "a2") * (d$size == "m"))
  run <- function(names) {
    suppressWarnings(fit_recommended(stats::setNames(d, names), names[[4]], names[2:3], names[[1]],
      selection = "pretest", outcome_type = "continuous", verbose = FALSE))
  }
  ref <- run(c("id", "ui", "size", "y"))
  expect_identical(ref$engine, "art")
  expect_false(anyNA(ref$contrasts$r_rb))
  # "a2" is a level of `ui`: the paired effect size was lost.
  for (names in list(c("a2", "Residuals", ".wgt.", "s"), c("Error", "size", "ui", ".y"))) {
    f <- run(names)
    expect_equal(f$anova[-1], ref$anova[-1])
    keys <- c("estimate", "p.value", "r_rb", "r_rb_low", "r_rb_high")
    expect_equal(f$contrasts[keys], ref$contrasts[keys])
  }
})


test_that("messages, errors and the .tex file have the names of the data", {
  set.seed(1)
  skip_on_cran() # slow
  d <- expand.grid(`P ID` = 1:8, `UI type` = c("a", "b", "c"), size = c("s", "m"))
  d$`time (s)` <- stats::rnorm(nrow(d))
  tex <- tempfile(fileext = ".tex")
  on.exit(unlink(tex))
  skip_if_not_installed("lmerTest")
  suppressMessages(expect_message(
    f <- fit_recommended(d, "time (s)", "UI type", cluster = "P ID", sink_to = tex),
    "lmerTest::lmer(`time (s)` ~ `UI type` + (1 | `P ID`)", fixed = TRUE
  ))
  expect_identical(readLines(tex, encoding = "UTF-8"), f$sentences)
  expect_error(
    fit_recommended(d[!(d$`UI type` == "a" & d$size == "s"), ], "time (s)", c("UI type", "size"), cluster = "P ID", verbose = FALSE),
    "no observations with `UI type` = a and `size` = s", fixed = TRUE
  )
  # Arguments with column names, also without any
  f <- fit_recommended(d, "time (s)", c("UI type", "size"), cluster = "P ID", random_slopes = character(0), verbose = FALSE, rm_method = "lmm")
  expect_identical(f$random, "(1 | `P ID`)")
})


test_that("a clustered nominal outcome is fitted with random effects for its categories", {
  skip_on_cran() # slow
  skip_if_not_installed("glmmTMB")
  # One latent variable that varies between participants decides between the three
  # categories. mclogit::mblogit() estimated a variance of zero for such data, and
  # nnet::multinom() would treat the rows as independent.
  set.seed(8)
  d <- expand.grid(r = 1:8, cond = factor(c("A", "B")), id = 1:20)
  latent <- stats::rnorm(20, 0, 1.2)[d$id] + 0.5 * (d$cond == "B") + stats::rlogis(nrow(d))
  d$`my pick` <- cut(latent, c(-Inf, -0.5, 1, Inf), labels = c("p", "q", "r"))
  run <- function(outcome) {
    fit_recommended(d, outcome, "cond", cluster = "id", outcome_type = "nominal", random_slopes = "cond", verbose = FALSE)
  }
  sds <- function(f) {
    txt <- grep("random intercepts", f$text, value = TRUE)
    found <- regmatches(txt, gregexpr("([0-9.]+) \\(([a-zA-Z]+)\\)", txt))[[1]]
    stats::setNames(as.numeric(sub(" .*", "", found)), gsub(".*\\(|\\)", "", found))
  }
  fit <- run("my pick")
  expect_identical(fit$engine, "multinom_mixed")
  expect_true(fit$converged)
  expect_identical(deparse1(fit$formula), "`my pick` ~ cond + (1 | id) + (1 | id:cond)")
  expect_identical(names(sds(fit)), c("p", "q", "r"))
  expect_gt(max(sds(fit)), 0.5)
  expect_match(fit$text[3], "The random intercepts of \\textit{id} $\\times$ \\textit{cond} had SD = ", fixed = TRUE)

  # The reported call reproduces the model.
  your_data <- d
  again <- eval(str2lang(fit$recommendation$fit_call))
  expect_equal(as.numeric(stats::logLik(again)), as.numeric(stats::logLik(fit$model)), tolerance = 1e-6)

  # The reference category does not matter.
  d$`my pick` <- stats::relevel(d$`my pick`, "r")
  other <- run("my pick")
  expect_equal(other$anova$p, fit$anova$p, tolerance = 1e-3)
  expect_equal(sds(other)[c("p", "q", "r")], sds(fit), tolerance = 0.02)

  # With two categories, it is a logistic mixed model.
  skip_if_not_installed("lme4")
  d$two <- factor(d$`my pick` == "p", labels = c("other", "p"))
  expect_identical(run("two")$engine, "glmer")

  d$two <- c("rare", rep(c("a", "b"), length.out = nrow(d) - 1))
  testthat::local_mocked_bindings(.fit_eval = function(...) stop("no fit"), .package = "colleyRstats")
  expect_error(run("two"), "could not be fitted: no fit. The rarest category of `two` is 'rare' (n = 1).", fixed = TRUE)
})

test_that("the printed calls work with numeric condition codes and missing values", {
  replayed <- function(fit, your_data) eval(str2lang(fit$recommendation$fit_call))
  set.seed(5)
  d <- expand.grid(id = 1:16, `the cond` = 1:3, trial = 1:3)
  d$load <- stats::rnorm(144)
  d$y <- c(0, 1.2, 0)[d$`the cond`] + stats::rnorm(16)[d$id] + stats::rnorm(144)
  d$y[c(3, 50)] <- NA
  hc3 <- fit_recommended(d, "y", "the cond", verbose = FALSE)
  expect_equal(replayed(hc3, d)$p.value, hc3$anova$p)
  expect_match(recommend_test(d, "y", "the cond")$fit_call, "`the cond` = factor(`the cond`)", fixed = TRUE)

  if (requireNamespace("lmerTest", quietly = TRUE)) {
    fit <- fit_recommended(d, "y", c("the cond", "load"), cluster = "id", verbose = FALSE)
    expect_equal(lme4::fixef(replayed(fit, d)), lme4::fixef(fit$model), ignore_attr = TRUE)
  }

  # Ratings and binary outcomes that are numbers or text
  d$rating <- findInterval(d$y, 0:2) + 1
  d$passed <- ifelse(d$load > 0, "yes", "no")
  d$code <- ifelse(d$load > 0, 2, 1)
  for (outcome in c(if (requireNamespace("ordinal", quietly = TRUE)) "rating", "passed", "code")) {
    fit <- fit_recommended(d, outcome, "the cond", outcome_type = if (outcome == "rating") "ordinal" else "binary", verbose = FALSE)
    expect_equal(as.numeric(stats::logLik(replayed(fit, dplyr::group_by(d, id, trial)))), as.numeric(stats::logLik(fit$model)))
  }
  # clmm() needs factors in (1 | id:cond).
  if (requireNamespace("ordinal", quietly = TRUE)) {
    differ <- expand.grid(id = 1:12, cond = c("a", "b", "c"), trial = 1:4, stringsAsFactors = FALSE)
    latent <- stats::rnorm(36, 0, 2)[interaction(differ$id, differ$cond)] + stats::rlogis(144)
    differ$rating <- findInterval(latent, -1:1) + 1
    fit <- fit_recommended(differ, "rating", "cond", cluster = "id", contrasts = FALSE, verbose = FALSE)
    expect_match(fit$recommendation$fit_call, "cond = factor(cond), id = factor(id)", fixed = TRUE)
    expect_equal(as.numeric(stats::logLik(replayed(fit, differ))), as.numeric(stats::logLik(fit$model)), tolerance = 1e-6)
  }
  # art() needs factors for the conditions and the participants.
  if (requireNamespace("ARTool", quietly = TRUE)) {
    text <- expand.grid(id = 1:12, a = c("p", "q"), b = c("u", "v", "w"), stringsAsFactors = FALSE)
    text$y <- exp(2 * stats::rnorm(72))
    fit <- fit_recommended(text, "y", c("a", "b"), cluster = "id", selection = "pretest", contrasts = FALSE, verbose = FALSE)
    expect_identical(fit$engine, "art")
    expect_equal(stats::anova(replayed(fit, text))$`Pr(>F)`, fit$anova$p)
  }
  d$rating <- c("low", "middle", "high", "top")[d$rating]
  expect_match(recommend_test(d, "rating", "the cond", outcome_type = "ordinal")$fit_call, "# outcome must be an ordered factor", fixed = TRUE)

  skip_on_cran() # slow
  skip_if_not_installed("glmmTMB")
  d$pick <- sample(c("left", "right", "none"), 144, TRUE)
  d$pick[c(1, 17, 33, 60)] <- NA
  fit <- fit_recommended(d, "pick", c("the cond", "load"), cluster = "id", verbose = FALSE)
  again <- suppressWarnings(replayed(fit, dplyr::group_by(d, `the cond`)))
  expect_equal(again$fit$objective, fit$model$fit$objective, tolerance = 1e-6)
})

test_that("the printed calls work with column names that a model function refuses", {
  skip_if_not_installed("afex")
  skip_if_not_installed("ARTool")
  skip_if_not_installed("nparLD")
  replayed <- function(fit, your_data) suppressWarnings(eval(str2lang(fit$recommendation$fit_call)))
  run <- function(data, outcome, predictors, ...) {
    suppressWarnings(fit_recommended(data, outcome, predictors, "P ID", contrasts = FALSE, verbose = FALSE, ...))
  }
  set.seed(5)
  d <- expand.grid(`P ID` = 1:12, `UI (type)` = 1:3, size = c("s", "m"))
  d$`score %` <- exp(2 * stats::rnorm(72))

  fit <- run(d, "score %", c("UI (type)", "size"))
  expect_match(fit$recommendation$fit_call, "^afex::aov_car")
  expect_equal(replayed(fit, d)$anova_table$`Pr(>F)`, fit$anova$p)
  fit <- run(d, "score %", c("UI (type)", "size"), selection = "pretest")
  expect_match(fit$recommendation$fit_call, "^ARTool::art")
  expect_equal(stats::anova(replayed(fit, d))$`Pr(>F)`, fit$anova$p)
  # The outcome can be the difference of two times.
  d$`time taken` <- as.difftime(10 + log(d$`score %`), units = "mins")
  fit <- suppressMessages(run(d, "time taken", c("UI (type)", "size")))
  expect_equal(replayed(fit, d)$anova_table$`Pr(>F)`, fit$anova$p)
  rec <- suppressMessages(recommend_test(d, "time taken", c("UI (type)", "size"), "P ID"))
  expect_identical(rec$fit_call, fit$recommendation$fit_call)

  # nparLD() also needs participants with all conditions and levels that occur.
  d <- d[d$size == "s", ][-2, ]
  d$`P ID` <- factor(d$`P ID`)
  d$`UI (type)` <- factor(d$`UI (type)`, levels = 1:4)
  fit <- run(d, "score %", "UI (type)", selection = "pretest")
  expect_match(fit$recommendation$fit_call, "^nparLD::nparLD")
  invisible(utils::capture.output(again <- replayed(fit, d)))
  expect_equal(colleyRstats:::.nparld_anova_table(again), colleyRstats:::.nparld_anova_table(fit$model), ignore_attr = TRUE)
  rec <- suppressMessages(recommend_test(d, "score %", "UI (type)", "P ID", selection = "pretest"))
  expect_identical(rec$fit_call, fit$recommendation$fit_call)

  skip_on_cran() # slow
  skip_if_not_installed("glmmTMB")
  d <- expand.grid(trial = 1:8, `UI (type)` = 1:2, `P ID` = 1:20)
  eta <- 1 + stats::rnorm(20, 0, 0.5)[d$`P ID`] + stats::rnorm(20)[d$`P ID`] * (d$`UI (type)` == 2)
  d$`n %` <- stats::rnbinom(320, mu = exp(eta), size = 2)
  fit <- run(d, "n %", "UI (type)", outcome_type = "count")
  expect_match(fit$recommendation$fit_call, "(1 + UI_type_ | P_ID_), family = glmmTMB::nbinom2", fixed = TRUE)
  expect_equal(as.numeric(stats::logLik(replayed(fit, d))), as.numeric(stats::logLik(fit$model)), tolerance = 1e-6)
})

test_that("nparLD stays the test when the excluded participants made the residuals non-normal", {
  # A linear mixed model of the other 12 participants was fitted, although it could use all.
  skip_if_not_installed("nparLD")
  skip_if_not_installed("lme4")
  set.seed(3)
  d <- expand.grid(id = 1:14, ui = c("a", "b", "c"))
  d$y <- round(stats::rnorm(14)[d$id] + c(0, 1, 0)[d$ui] + stats::rnorm(42), 1)
  d$y[d$id == 13] <- c(NA, 14, 9)
  d$y[d$id == 14] <- c(12, 7, NA)
  f <- suppressMessages(fit_recommended(d, "y", "ui", cluster = "id", selection = "pretest", verbose = FALSE))
  expect_identical(f$engine, "nparld")
  expect_match(f$methods, "(12 clusters, 36 observations)", fixed = TRUE)
  expect_match(f$methods, "so 2 of 14 levels of `id` were excluded. The test of normality includes them.", fixed = TRUE)
})

test_that("participants can differ in the effect of a condition on a nominal outcome", {
  skip_on_cran() # slow
  skip_if_not_installed("glmmTMB")
  # There is no effect in these data, but each participant has other preferences in each
  # condition. mgcv::gam() with s(id, ui, bs = "re") gives chisq(4) = 4.92.
  set.seed(2)
  d <- expand.grid(trial = 1:8, ui = factor(c("a", "b", "c")), id = factor(1:12))
  eta <- cbind(0, matrix(stats::rnorm(24), 12)[d$id, ] + matrix(stats::rnorm(72), 36)[interaction(d$id, d$ui), ])
  d$pick <- apply(exp(eta), 1, function(z) sample(c("red", "green", "blue"), 1, prob = z))
  run <- function(random_slopes = "ui") {
    fit_recommended(d, "pick", "ui", cluster = "id", random_slopes = random_slopes, verbose = FALSE)
  }
  fit <- run()
  expect_equal(fit$anova$statistic, 4.92, tolerance = 0.05)
  expect_match(fit$methods, "It has the random effects `(1 | id) + (1 | id:ui)` for each category", fixed = TRUE)
  # Without these random effects, the test is wrong.
  expect_lt(run(character(0))$anova$p, 0.01)
  # The permutation test needs no model of these differences.
  expect_gt(run(NULL)$anova$p, 0.1)

  # Participants do not differ here. The REML fit has SDs of zero, and mostly no standard errors.
  skip_if_not_installed("nnet")
  for (seed in c(50245, 51880)) {
    set.seed(seed)
    odds <- if (seed == 50245) c(1, 1, 1) else exp(c(0, 0, -3))
    d$pick <- replicate(288, sample(c("blue", "green", "red"), 1, prob = odds))
    fit <- run()
    same <- lapply(c(pick ~ 1, pick ~ ui), function(f) nnet::multinom(f, d, trace = FALSE))
    expect_equal(fit$anova$p, stats::anova(same[[1]], same[[2]])[2, "Pr(Chi)"], tolerance = 0.05)
    expect_identical(grepl("With REML, this model has no standard errors", fit$methods, fixed = TRUE), !fit$model$modelInfo$REML)
  }
})


test_that("over-dispersed counts are fitted as negative binomial and reported as IRRs", {
  skip_on_cran() # slow
  skip_if_not_installed("MASS")
  skip_if_not_installed("emmeans")
  skip_if_not_installed("parameters")
  set.seed(6)
  oc <- data.frame(g = factor(rep(c("x", "y"), each = 40)))
  oc$errors <- MASS::rnegbin(80, mu = ifelse(oc$g == "x", 4, 5.5), theta = 0.8)

  fit <- suppressMessages(fit_recommended(oc, "errors", "g", verbose = FALSE))
  expect_identical(fit$engine, "glmnb")
  ref <- summary(MASS::glm.nb(errors ~ g, data = oc))$coefficients["gy", "Pr(>|z|)"]
  txt <- paste(fit$text, collapse = " ")
  expect_match(txt, "$IRR = ", fixed = TRUE)
  expect_match(txt, colleyRstats:::.fmt_p_macro(ref), fixed = TRUE)
  expect_match(fit$methods, "negative-binomial")

  # Clustered: a negative-binomial GLMM (glmmTMB nbinom2), still reported as IRRs.
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  set.seed(6)
  oc_cl <- data.frame(id = factor(rep(1:20, each = 4)), g = factor(rep(c("x", "y"), 40)))
  oc_cl$errors <- MASS::rnegbin(80, mu = ifelse(oc_cl$g == "x", 4, 5.5), theta = 0.8)
  fit_cl <- suppressWarnings(suppressMessages(
    fit_recommended(oc_cl, "errors", "g", cluster = "id", verbose = FALSE)
  ))
  expect_identical(fit_cl$engine, "glmmtmb")
  expect_match(fit_cl$recommendation$fit_call, "family = glmmTMB::nbinom2", fixed = TRUE)
  expect_match(paste(fit_cl$text, collapse = " "), "$IRR = ", fixed = TRUE)
})


test_that("sink_to writes LaTeX that escapes the methods sentence", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("parameters")
  # The methods sentence carried `tlx_mental` with a bare underscore, which
  # does not compile.
  d <- make_study()
  d$tlx_mental <- d$score
  d$participant_id <- d$id
  path <- withr::local_tempfile(fileext = ".tex")
  fit <- suppressMessages(fit_recommended(d, "tlx_mental", "cond",
    cluster = "participant_id", sink_to = path, verbose = FALSE
  ))
  tex <- readLines(path)
  expect_match(tex[[1]], "\\texttt{tlx\\_mental}", fixed = TRUE)
  expect_false(any(grepl("`", tex, fixed = TRUE)))
  # (underscores inside $...$ math, as in \\eta_{p}, are fine)
  expect_false(any(grepl("(?<!\\\\)_", gsub("\\$[^$]*\\$", "", tex), perl = TRUE)))
  # The console version stays readable.
  expect_match(fit$methods, "`tlx_mental`", fixed = TRUE)
})


test_that("contrast failures are reported instead of silently returning NULL", {
  skip_if_not_installed("emmeans")
  d <- make_study()
  rec <- recommend_test(d, "score", "cond")
  broken <- list(model = "not a model", engine = "lm")
  expect_warning(
    res <- colleyRstats:::.fit_contrasts(broken, rec, d),
    "could not be computed"
  )
  expect_null(res)
})


test_that("a singular fit is flagged and written into the methods", {
  skip_if_not_installed("lme4")
  # No between-participant variance at all: the random intercept is estimated
  # at zero. lme4 says so on the console, but nothing reached the result.
  set.seed(9)
  sg <- data.frame(id = factor(rep(1:10, each = 3)), cond = factor(rep(c("A", "B", "C"), 10)))
  sg$y <- stats::rnorm(30)
  fit <- fit_recommended(sg, "y", "cond", cluster = "id", verbose = FALSE, rm_method = "lmm")
  expect_true(fit$singular)
  expect_match(fit$methods, "singular")
})


test_that("repeated trials are fitted with random slopes, simplified when singular", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  # Several trials per participant and condition: without by-participant
  # slopes the condition effect is tested against the trial-level residual,
  # which is anti-conservative (Barr et al., 2013).
  set.seed(17)
  sl <- expand.grid(trial = 1:6, cond = factor(c("A", "B")), id = factor(1:20))
  u <- stats::rnorm(20)
  s <- stats::rnorm(20, sd = 0.8)
  sl$y <- u[as.integer(sl$id)] + (sl$cond == "B") * (0.3 + s[as.integer(sl$id)]) + stats::rnorm(nrow(sl))
  fit <- fit_recommended(sl, "y", "cond", cluster = "id", verbose = FALSE)
  expect_identical(fit$random, "(1 + cond | id)")
  expect_match(fit$recommendation$fit_call, "(1 + cond | id)", fixed = TRUE)
  # The denominator df reflect the 20 participants, not the 240 trials.
  expect_lt(fit$anova$df2[[1]], 30)

  # No true slope variance in a 2 x 2 within design: the slope model is
  # singular and is simplified, and the methods say so.
  set.seed(2)
  d <- expand.grid(a = factor(c("a1", "a2")), b = factor(c("b1", "b2")), id = factor(1:20))
  d$y <- stats::rnorm(nrow(d)) + stats::rnorm(20)[as.integer(d$id)]
  expect_message(
    f2 <- fit_recommended(d, "y", c("a", "b"), cluster = "id", rm_method = "lmm"),
    "simplified"
  )
  expect_identical(f2$random, "(1 | id)")
  expect_match(f2$methods, "simplified to `(1 | id)`", fixed = TRUE)
})


test_that("post-hoc contrasts are per factor, with simple effects only for a significant interaction", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("afex")
  # emmeans compared every a x b cell: 15 tests for a 2 x 3 design, even with
  # interaction = FALSE or a null interaction.
  set.seed(18)
  ph <- expand.grid(a = factor(c("a1", "a2")), b = factor(c("b1", "b2", "b3")), rep = 1:15)
  ph$y <- stats::rnorm(nrow(ph)) + (ph$b == "b3")
  # Balanced design: the sequential interaction test equals the Type III one.
  skip_if_not(stats::anova(stats::lm(y ~ a * b, data = ph))["a:b", "Pr(>F)"] >= 0.05)
  fit <- fit_recommended(ph, "y", c("a", "b"), verbose = FALSE)
  expect_equal(nrow(fit$contrasts), 4L) # a: 1, b: 3
  expect_setequal(unique(fit$contrasts$term), c("a", "b"))
  main <- fit_recommended(ph, "y", c("a", "b"), interaction = FALSE, verbose = FALSE)
  expect_equal(nrow(main$contrasts), 4L)

  # A significant crossover interaction adds simple effects, adjusted within
  # each level of the other factor.
  set.seed(19)
  cx <- expand.grid(a = factor(c("a1", "a2")), b = factor(c("b1", "b2", "b3")), rep = 1:15)
  cx$y <- stats::rnorm(nrow(cx)) + ifelse(cx$b == "b3", -1, 1) * (cx$a == "a2")
  fx <- fit_recommended(cx, "y", c("a", "b"), verbose = FALSE, selection = "pretest")
  expect_lt(fx$anova$p[fx$anova$term == "a:b"], 0.05)
  simple <- fx$contrasts[fx$contrasts$term == "b | a", ]
  expect_equal(nrow(simple), 6L)
  ref <- as.data.frame(emmeans::contrast(
    emmeans::emmeans(stats::lm(y ~ a * b, data = cx), ~ b | a),
    "pairwise", adjust = "holm"
  ))
  expect_equal(simple$p.value, ref$p.value, tolerance = 1e-8)
  expect_match(fx$methods, "simple effects")
})


test_that("contrasts are computed for a cumulative link mixed model", {
  skip_if_not_installed("ordinal")
  skip_if_not_installed("emmeans")
  # emmeans could not find the data of a model fitted inside fit_recommended(),
  # so CLMM contrasts silently came back NULL.
  d <- make_study()
  fit <- fit_recommended(d, "rating", "cond", cluster = "id", verbose = FALSE)
  expect_equal(nrow(fit$contrasts), 3L)
})


test_that("an ordinal outcome held as labels is refused rather than sorted alphabetically", {
  # sort(c("low","medium","high")) is high < low < medium, which would fit a
  # proportional-odds model on a scrambled scale.
  set.seed(4)
  d <- data.frame(
    id = factor(rep(1:20, each = 3)),
    g = factor(rep(c("x", "y", "z"), 20)),
    stringsAsFactors = FALSE
  )
  # Not perfectly confounded with `g`: a response that varies within each group
  # is what an ordinal model can actually be estimated on.
  d$r <- sample(c("low", "medium", "high"), nrow(d), replace = TRUE)

  expect_error(
    fit_recommended(d, "r", "g", cluster = "id", outcome_type = "ordinal", verbose = FALSE),
    "response order cannot be inferred"
  )

  # Supplied in the right order, it fits.
  skip_if_not_installed("ordinal")
  d$r <- factor(d$r, levels = c("low", "medium", "high"), ordered = TRUE)
  expect_equal(fit_recommended(d, "r", "g", cluster = "id", verbose = FALSE)$engine, "clmm")
})


test_that("the ART engine produces a report sentence", {
  skip_if_not_installed("ARTool")
  # report_art() reports an ANOVA table, not the art object; handing it the
  # latter made $text silently NULL and a significant effect went unreported.
  set.seed(5)
  d <- expand.grid(a = factor(c("a1", "a2")), b = factor(c("b1", "b2")), id = factor(1:15))
  d$y <- stats::rexp(nrow(d)) + as.integer(d$a)

  fit <- suppressWarnings(fit_recommended(selection = "pretest", d, "y", c("a", "b"), cluster = "id", verbose = FALSE))

  skip_if_not(identical(fit$engine, "art"))
  expect_true(length(fit$text) > 0)
  expect_match(paste(fit$text, collapse = " "), "ART")
})


test_that("ART simple effects use ART-C within the levels of the other factor", {
  skip_on_cran() # slow
  skip_if_not_installed("ARTool")
  set.seed(1)
  ad <- expand.grid(a = factor(c("a1", "a2")), b = factor(c("b1", "b2", "b3")), id = factor(1:16))
  ad$y <- stats::rexp(nrow(ad)) * exp(0.9 * (ad$a == "a2") * (ad$b == "b3"))
  fit <- suppressWarnings(fit_recommended(selection = "pretest", ad, "y", c("a", "b"), cluster = "id", verbose = FALSE,
    art_error = "mixed"))
  skip_if_not(identical(fit$engine, "art"))
  art_tab <- suppressMessages(stats::anova(fit$model))
  skip_if_not(art_tab[["Pr(>F)"]][trimws(art_tab$Term) == "a:b"] < 0.05)
  # Not the 15 cell-by-cell comparisons of a:b: 1 (a) + 3 (b) + 3 (a | b) + 6 (b | a).
  expect_equal(nrow(fit$contrasts), 13L)
  simple <- fit$contrasts[fit$contrasts$term == "a | b", ]
  expect_equal(nrow(simple), 3L)
  expect_setequal(simple$by, c("b = b1", "b = b2", "b = b3"))
  expect_match(fit$methods, "ART-C")
})


test_that("a nominal outcome with one answer per condition is compared within participants", {
  skip_if_not_installed("coin")
  # The mixed model gave chisq(4) = 20.14, p < .001 for these data.
  d <- expand.grid(`P ID` = factor(1:16), ui = c("gaze", "touch", "voice"))
  d$choice <- strsplit("wuvvvuvwuuuuvuvuvuvvvuvuuuuuuuvvwuvvuuwwvuuuwvvv", "")[[1]]
  run <- function(data, ..., verbose = FALSE) fit_recommended(data, "choice", "ui", cluster = "P ID", verbose = verbose, ...)
  expect_message(fit <- run(d, verbose = TRUE), "No pairwise post-hoc comparisons", fixed = TRUE)
  expect_identical(fit$recommendation$model_function, "coin::cmh_test")
  expect_equal(unlist(fit$anova[c("statistic", "df1")]), c(statistic = 6.71, df1 = 4), tolerance = 1e-3)
  expect_equal(fit$anova$p, 0.155, tolerance = 0.03)
  expect_identical(run(d)$anova$p, fit$anova$p)
  expect_match(fit$text, "The generalized Cochran--Mantel--Haenszel test of choice across ui was not significant ($\\chi^2(4) = 6.71$, permutation \\p{.15", fixed = TRUE)
  expect_match(fit$methods, "The test uses the answers of 8 of 16 levels of `P ID`. The others have no information on the effect: 8 with the same answer in all rows.", fixed = TRUE)
  expect_match(ggplot2::get_labs(plot_fit(fit))$subtitle, "chi-squared(4) = 6.71, p = .15", fixed = TRUE)
  # The reported call works with the raw data.
  p_of_call <- function(fit, your_data) as.numeric(coin::pvalue(eval(str2lang(fit$recommendation$fit_call))))
  expect_equal(p_of_call(fit, transform(d, ui = ordered(ui), check.names = FALSE)), fit$anova$p)
  expect_equal(p_of_call(fit, dplyr::group_by(d, ui)), fit$anova$p)
  # An ordered outcome that is declared as nominal has no scores.
  ordered_choice <- transform(d, choice = ordered(choice), check.names = FALSE)
  expect_identical(run(ordered_choice, outcome_type = "nominal")$anova, fit$anova)
  missing <- transform(d, choice = replace(choice, c(1, 17, 40), NA), check.names = FALSE)
  fit <- run(missing)
  expect_equal(p_of_call(fit, missing), fit$anova$p)
  expect_match(fit$methods, "1 with a single level of `ui`", fixed = TRUE)

  # Two conditions and three categories: the Stuart-Maxwell test, here from the formula of
  # Fleiss and Everitt (1971).
  two <- droplevels(d[d$ui != "gaze", ])
  n <- table(split(factor(two$choice), two$ui))
  gap <- (rowSums(n) - colSums(n))^2
  m <- (n + t(n)) / 2
  chisq <- (m[2, 3] * gap[[1]] + m[1, 3] * gap[[2]] + m[1, 2] * gap[[3]]) /
    (2 * (m[1, 2] * m[2, 3] + m[1, 2] * m[1, 3] + m[1, 3] * m[2, 3]))
  expect_equal(run(two)$anova$statistic, chisq)

  # Only a participant who never changes the answer chose the third category: McNemar's test,
  # with the exact p-value of the sign test
  two$choice <- ifelse(two$choice == "w", "u", two$choice)
  same <- two$`P ID` == 16
  n <- table(split(two$choice[!same], two$ui[!same]))
  two$choice[same] <- "w"
  expect_no_warning(fit <- run(two))
  expect_equal(fit$anova$statistic, unname(stats::mcnemar.test(n, correct = FALSE)$statistic))
  expect_equal(fit$anova$p, stats::binom.test(n[1, 2], n[1, 2] + n[2, 1])$p.value, tolerance = 0.01)

  # The chi-squared distribution gives p = .062. All 2^12 permutations give 64 / 4096.
  many <- data.frame(`P ID` = rep(1:12, 2), ui = rep(c("x", "y"), each = 12), choice = c(rep("a", 12), rep(letters[2:7], 2)), check.names = FALSE)
  fit <- run(many)
  expect_equal(unlist(fit$anova[c("statistic", "df1", "p")]), c(statistic = 12, df1 = 6, p = 64 / 4096), tolerance = 0.02)

  # Six participants answer a, then b. Six others answer c, then d. The covariance matrix of
  # the test is singular.
  pairs <- data.frame(`P ID` = rep(1:12, 2), ui = rep(c("x", "y"), each = 12), choice = rep(c("a", "c", "b", "d"), each = 6), check.names = FALSE)
  expect_equal(unlist(run(pairs)$anova[c("statistic", "df1")]), c(statistic = 12, df1 = 2))
  few <- pairs[c(1:12, 13, 19), ]
  expect_warning(run(few), "Only 2 of 12 levels of `P ID` have several levels of `ui`", fixed = TRUE)
})

test_that("a nominal outcome with several answers per condition is compared within participants", {
  skip_if_not_installed("coin")
  # The same answer four times in one condition is no additional information.
  set.seed(4)
  d <- expand.grid(ui = c("a", "b", "c"), id = 1:16)
  d$choice <- sample(c("left", "right", "none"), 48, TRUE)
  run <- function(data, ...) fit_recommended(data, "choice", "ui", cluster = "id", verbose = FALSE, ...)
  repeated <- d[rep(1:48, rep(c(1, 1, 4), 16)), ]
  expect_equal(run(repeated)$anova$p, run(d)$anova$p)
  # A column can have the name of the shares in the call.
  names(repeated)[2] <- ".share"
  expect_equal(fit_recommended(repeated, "choice", "ui", cluster = ".share", verbose = FALSE)$anova$p, run(d)$anova$p)
  # Every participant gives each answer once in each condition.
  same <- expand.grid(choice = c("left", "right", "none"), ui = c("a", "b"), id = 1:10)
  expect_error(run(same), "No `id` has different shares of the values of `choice`", fixed = TRUE)

  # With two conditions, a permutation can only change the sign of the difference of a
  # participant. The covariance matrix of the sum is therefore the sum of the squares.
  two <- expand.grid(trial = 1:5, ui = c("a", "b"), id = 1:20)
  two$choice <- sample(c("left", "right", "none"), 200, TRUE)
  fit <- run(two)
  share <- prop.table(table(two$id, two$ui, two$choice), 1:2)
  gap <- share[, "a", 1:2] - share[, "b", 1:2]
  expect_equal(fit$anova$statistic, drop(colSums(gap) %*% solve(crossprod(gap), colSums(gap))))
  expect_match(fit$text, "The permutation test of choice across ui was", fixed = TRUE)
  expect_match(fit$methods, "The p-value comes from 99,999 random permutations within each `id`.", fixed = TRUE)
  your_data <- two
  expect_equal(as.numeric(coin::pvalue(eval(str2lang(fit$recommendation$fit_call)))), fit$anova$p)

  # An explicit choice of the random effects requests the mixed model.
  route <- function(...) recommend_test(two, "choice", "ui", cluster = "id", ...)$model_function
  expect_identical(route(), "coin::independence_test")
  expect_identical(route(random_slopes = character(0)), "glmmTMB::glmmTMB")
  expect_message(run(two, omnibus_test = "LRT"), NA)
  expect_message(
    fit_recommended(two, "choice", "ui", cluster = "id", omnibus_test = "LRT"),
    "The test is unchanged: Permutation test of the shares of the answers", fixed = TRUE
  )
})

test_that("a multinomial mixed model that is not estimable has no tests", {
  skip_on_cran() # slow
  skip_if_not_installed("glmmTMB")
  # Two factors and one answer per cell, without an effect. The random effects have SDs up
  # to 300, and the likelihood-ratio tests gave chisq(2) = 100 for the interaction.
  d <- expand.grid(id = factor(1:20), a = c("a1", "a2"), b = c("b1", "b2"))
  d$choice <- strsplit("uwwvvwuuvuvvuwwuuvwwuwwvuwwvvuvvuuvuuvwwvwuvvwuwuuvvuwvvuvuvuwuvuwuwvuvvuuwuuvwv", "")[[1]]
  run <- function(...) fit_recommended(d, "choice", ..., cluster = "id", verbose = FALSE)
  warned <- testthat::capture_warnings(fit <- run(c("a", "b"), random_slopes = c("a", "b")))
  expect_length(grep("the likelihood of this multinomial mixed model is not reliable", warned), 1L)
  expect_true(all(is.na(fit$anova$p)))
  expect_match(fit$methods, "have no tests, because its random effects are too large", fixed = TRUE)
  expect_match(fit$text, "effect of \\textit{a} on choice could not be assessed", fixed = TRUE, all = FALSE)

  # By default, such a model has only random intercepts. A single factor and the combination
  # of both have a permutation test.
  expect_identical(recommend_test(d, "choice", c("a", "b"), cluster = "id")$random$term, "(1 | id)")
  expect_gt(run("a")$anova$p, 0.05)
  d$both <- interaction(d$a, d$b)
  expect_equal(run("both")$anova$p, 0.647, tolerance = 0.02)
})

test_that("the predictors of a nominal outcome are tested", {
  skip_on_cran() # slow
  skip_if_not_installed("nnet")
  set.seed(3)
  d <- expand.grid(rep = 1:3, "my g" = c("a", "b", "c"), id = factor(1:20))
  d$age <- round(stats::runif(20, 20, 60))[d$id]
  eta <- cbind(0, 0.9 * (d[["my g"]] == "b") + stats::rnorm(20)[d$id], 0.03 * (d$age - 40) + stats::rnorm(20)[d$id])
  d$pick <- apply(eta, 1, function(e) sample(c("car", "bus", "bike"), 1, prob = exp(e)))
  coded <- data.frame(
    pick = factor(d$pick), g = stats::C(factor(d[["my g"]]), stats::contr.sum(3)),
    age = d$age - mean(d$age), id = d$id
  )
  x <- stats::model.matrix(~ g * age, coded)
  term <- attr(x, "assign")

  # Independent rows: twice the difference in log-likelihood without the term
  fit <- fit_recommended(d, "pick", c("my g", "age"), verbose = FALSE)
  loglik <- function(x) {
    m <- nnet::multinom(coded$pick ~ x - 1, trace = FALSE, maxit = 1000)
    as.numeric(stats::logLik(m))
  }
  lr <- vapply(1:3, function(k) 2 * (loglik(x) - loglik(x[, term != k])), numeric(1))
  expect_identical(fit$anova$term, c("my g", "age", "my g:age"))
  expect_equal(fit$anova$statistic, lr, tolerance = 1e-3)
  expect_equal(fit$anova$p, stats::pchisq(lr, c(4, 2, 4), lower.tail = FALSE), tolerance = 1e-3)
  expect_null(fit$separation)
  expect_match(fit$text[1], "Model terms were tested with Type III likelihood-ratio $\\chi^2$ tests.", fixed = TRUE)
  expect_match(fit$text[2], "^The main effect of \\\\textit\\{my g\\} on pick was (not )?significant \\(\\$\\\\chi\\^2\\(4\\)")

  # Clustered rows: Wald tests of contrasts between the cell means and slopes in the same
  # model of 'mgcv'
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("mgcv")
  set.seed(3)
  d <- expand.grid("my g" = c("a", "b", "c"), id = factor(1:40))
  d$age <- round(stats::runif(40, 20, 60))[d$id]
  eta <- cbind(0, 0.9 * (d[["my g"]] == "b") + stats::rnorm(40)[d$id], 0.03 * (d$age - 40) + stats::rnorm(40)[d$id])
  d$pick <- apply(eta, 1, function(e) sample(c("car", "bus", "bike"), 1, prob = exp(e)))
  coded <- data.frame(pick = factor(d$pick), g = factor(d[["my g"]]), age = d$age, id = d$id)
  fit <- fit_recommended(d, "pick", c("my g", "age"), cluster = "id", verbose = FALSE)
  re <- quote(s(id, bs = "re"))
  m <- mgcv::gam(
    eval(bquote(list(as.integer(pick) - 1 ~ 0 + g + g:scale(age) + .(re), ~ 0 + g + g:scale(age) + .(re), 1 + 2 ~ .(re) - 1))),
    data = coded, family = mgcv::multinom(K = 2), method = "REML"
  )
  b <- matrix(grep("^g", names(stats::coef(m))), 6)
  differences <- rbind(c(1, -1, 0), c(0, 1, -1))
  none <- matrix(0, 2, 3)
  tested <- list(cbind(differences, none), t(rep(0:1, each = 3)), cbind(none, differences))
  wald <- vapply(tested, function(l) {
    l <- kronecker(diag(2), l)
    est <- l %*% stats::coef(m)[b]
    drop(t(est) %*% solve(l %*% stats::vcov(m)[b, b] %*% t(l), est))
  }, numeric(1))
  expect_identical(fit$anova$term, c("my g", "age", "my g:age"))
  expect_equal(fit$anova$df1, c(4, 2, 4))
  expect_equal(fit$anova$statistic, wald, tolerance = 0.06)
  expect_match(fit$text[1], "A multinomial logistic mixed model was fitted for pick. Model terms were tested with Type III Wald", fixed = TRUE)
  expect_length(fit$text, 5)
})


test_that("a multinomial fit can be printed", {
  skip_if_not_installed("nnet")
  set.seed(8)
  d <- data.frame(g = factor(rep(c("x", "y"), each = 40)))
  d$out <- factor(sample(c("A", "B", "C"), 80, TRUE))

  fit <- fit_recommended(d, "out", "g", verbose = FALSE)

  expect_equal(fit$engine, "multinom")
  # without the source code of multinom() and the data
  expect_lt(length(utils::capture.output(print(fit))), 40)
})


test_that("the adjust argument actually adjusts", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  # Asserting only that p-values lie in [0, 1] would pass under any adjustment,
  # or none.
  d <- make_study()

  holm <- as.data.frame(fit_recommended(d, "score", "cond",
    cluster = "id", adjust = "holm", verbose = FALSE
  )$contrasts)
  none <- as.data.frame(fit_recommended(d, "score", "cond",
    cluster = "id", adjust = "none", verbose = FALSE
  )$contrasts)

  expect_true(all(holm$p.value >= none$p.value - 1e-12))
  expect_true(any(holm$p.value > none$p.value))
})


test_that("fit_recommended drops incomplete rows once, so ART accepts data with NA", {
  skip_on_cran() # slow
  skip_if_not_installed("ARTool")
  set.seed(4)
  d <- expand.grid(id = factor(1:12), a = factor(c("a1", "a2")), b = factor(c("b1", "b2", "b3")))
  d$y <- rexp(nrow(d)) * (1 + (d$a == "a2"))
  d$y[c(3, 50)] <- NA
  expect_message(
    f <- suppressWarnings(fit_recommended(d, "y", c("a", "b"), cluster = "id",
                                          outcome_type = "continuous", verbose = TRUE)),
    "Dropped 2 rows with a missing value"
  )
  expect_s3_class(f, "colley_fit")
})

test_that("a clustered nominal outcome stored as text is fitted", {
  skip_if_not_installed("glmmTMB")
  set.seed(8)
  d <- data.frame(id = factor(rep(1:20, each = 6)), cond = factor(rep(c("A", "B"), 60)))
  d$choice <- sample(c("p", "q", "r"), 120, TRUE)
  f <- suppressWarnings(fit_recommended(d, "choice", "cond", cluster = "id", random_slopes = "cond", verbose = FALSE))
  expect_identical(f$engine, "multinom_mixed")
})

test_that("a nominal outcome is counted whatever the columns are called", {
  skip_if_not_installed("glmmTMB")
  set.seed(8)
  d <- data.frame(id = rep(1:20, each = 6), cond = rep(c("A", "B"), 60), choice = sample(c("p", "q", "r"), 120, TRUE))
  fit <- function(names) {
    names(d) <- names
    suppressWarnings(fit_recommended(d, names[3], names[2], cluster = names[1], outcome_type = "nominal",
                                     random_slopes = names[2], verbose = FALSE))
  }
  expected <- fit(names(d))$anova[-1]
  # Arguments of dplyr::count(), and the column with the counts
  expect_equal(fit(c("x", "wt", "name"))$anova[-1], expected)
  expect_equal(fit(c("sort", "x", ".n"))$anova[-1], expected)
})

test_that("ART sentences from fit_recommended name the factors as text, so they compile", {
  skip_if_not_installed("ARTool")
  set.seed(5)
  d <- expand.grid(id = factor(1:10), A = factor(c("a1", "a2")), B = factor(c("b1", "b2")))
  d$y <- rexp(nrow(d)) + 2 * (d$A == "a2")
  f <- suppressWarnings(fit_recommended(selection = "pretest", d, "y", c("A", "B"), cluster = "id",
                                        outcome_type = "continuous", verbose = FALSE))
  skip_if_not(identical(f$engine, "art"), "the data did not take the ART route")
  expect_false(any(grepl("\\\\[AB]\\{\\}", f$sentences)))
  expect_true(isTRUE(getOption("colleyRstats.name_macros", TRUE)))   # option restored
})

test_that("ART simple effects work with level names holding ' - ' and ',', and are described only if computed", {
  skip_if_not_installed("ARTool")
  set.seed(1)
  d <- expand.grid(id = factor(1:12), A = factor(c("low - fast", "b,1")), B = factor(c("x", "y")))
  d$y <- rexp(nrow(d)) + 4 * (d$A == "b,1") * (d$B == "y")
  f <- suppressWarnings(fit_recommended(selection = "pretest", d, "y", c("A", "B"), cluster = "id",
                                        outcome_type = "continuous", verbose = FALSE))
  skip_if_not(identical(f$engine, "art"), "the data did not take the ART route")
  simple <- f$contrasts[grepl(" | ", f$contrasts$term, fixed = TRUE), ]
  expect_gt(nrow(simple), 0)
  expect_setequal(unique(simple$by[simple$term == "A | B"]), c("B = x", "B = y"))
  expect_true(all(simple$contrast[simple$term == "A | B"] %in% c("b,1 - low - fast", "low - fast - b,1")))
  expect_match(f$methods, "simple effects", fixed = TRUE)
})

test_that("ART simple effects with a Tukey request are described as Holm-adjusted", {
  skip_if_not_installed("ARTool")
  set.seed(1)
  d <- expand.grid(id = factor(1:12), A = factor(c("a1", "a2")), B = factor(c("x", "y")))
  d$y <- rexp(nrow(d)) + 4 * (d$A == "a2") * (d$B == "y")
  f <- suppressWarnings(fit_recommended(selection = "pretest", d, "y", c("A", "B"), cluster = "id", adjust = "tukey",
                                        outcome_type = "continuous", verbose = FALSE))
  skip_if_not(identical(f$engine, "art") && length(grep(" | ", f$contrasts$term, fixed = TRUE)) > 0,
              "no ART simple effects in this draw")
  expect_match(f$methods, "Holm-adjusted within each level", fixed = TRUE)
  expect_no_match(f$methods, "Tukey-adjusted within each level", fixed = TRUE)
})

test_that("contrasts stored in the data do not change a mixed model", {
  skip_if_not_installed("lmerTest")
  set.seed(1)
  d <- expand.grid(r = 1:4, a = factor(c("a1", "a2", "a3")), id = factor(1:14))
  d$y <- stats::rnorm(14)[d$id] + stats::rnorm(42)[interaction(d$id, d$a)] + stats::rnorm(168)
  d$rating <- as.integer(cut(d$y, c(-Inf, -1, 0.5, Inf)))
  fit <- function(contrasts = NULL, levels = NULL, outcome = "y") {
    if (!is.null(levels)) d$a <- factor(d$a, levels = levels)
    if (!is.null(contrasts)) stats::contrasts(d$a) <- contrasts
    f <- suppressWarnings(fit_recommended(d, outcome, "a", cluster = "id", rm_method = "lmm", contrasts = FALSE, verbose = FALSE))
    c(f$random, format(f$anova$p, digits = 3))
  }
  expected <- fit()
  expect_identical(fit(stats::contr.treatment(3)), expected)
  expect_identical(fit(stats::contr.sum(3)), expected)
  expect_identical(fit(cbind(linear = c(-1, 0, 1), quadratic = c(1, -2, 1))), expected)
  # with a level that has no observations
  expect_identical(fit(levels = c("a0", "a1", "a2", "a3")), expected)
  expect_identical(fit(stats::contr.sum(4), levels = c("a0", "a1", "a2", "a3")), expected)

  skip_on_cran()
  skip_if_not_installed("ordinal")
  expect_identical(fit(stats::contr.sum(3), outcome = "rating"), fit(outcome = "rating"))
})

test_that("a model with interactions needs observations in every cell", {
  skip_if_not_installed("car")
  set.seed(1)
  d <- expand.grid(r = 1:8, a = c("a1", "a2", "a3"), "b b" = c("b1", "b2"))
  d$y <- stats::rnorm(48)
  # the outcome is missing in one cell
  d$y[d$a == "a2" & d[["b b"]] == "b2"] <- NA
  fit <- function(...) fit_recommended(d, "y", c("a", "b b"), verbose = FALSE, ...)
  expect_error(fit(), "no observations with `a` = a2 and `b b` = b2, so", fixed = TRUE)
  expect_error(fit(), "`interaction(a, `b b`, drop = TRUE)`", fixed = TRUE)
  additive <- fit(interaction = FALSE)
  expect_identical(additive$anova$term, c("a", "b b"))
  expect_false(anyNA(additive$anova$p))
  d$y[d$a == "a3" & d[["b b"]] == "b1"] <- NA
  expect_error(fit(), "(and in 1 other combination)", fixed = TRUE)
  # The aligned rank transform has no model without interactions.
  d$y <- stats::rexp(48)^2 * (1 + (d$a == "a2"))
  d$y[1:8] <- NA
  skip_if_not_installed("ARTool")
  expect_identical(recommend_test(d, "y", c("a", "b b"), selection = "pretest")$model_function, "ARTool::art")
  expect_error(fit(selection = "pretest"), "`interaction = FALSE` with `selection = \"prespecified\"`", fixed = TRUE)
  # A numeric predictor has no cells, and an unused level is none of them.
  d <- data.frame(g = factor(rep(c("u", "v"), 15), levels = c("u", "v", "w")), h = rep(c("p", "q", "q"), 10), x = 1:30, y = stats::rnorm(30))
  expect_no_error(colleyRstats:::.check_cells(d, c("g", "h")))
  expect_no_error(suppressWarnings(fit_recommended(d, "y", c("g", "x"), verbose = FALSE)))
})

test_that("nparLD is fitted on the participants observed in every condition", {
  skip_if_not_installed("nparLD")
  set.seed(6)
  d <- data.frame(id = factor(rep(1:15, 3)), cond = factor(rep(c("A", "B", "C"), each = 15)))
  d$y <- rexp(45) + as.integer(d$cond)
  d <- d[!(d$id == "4" & d$cond == "C"), ]
  rec <- suppressWarnings(recommend_test(selection = "pretest", d, "y", "cond", cluster = "id"))
  skip_if_not(identical(rec$model_function, "nparLD::nparLD"), "the data did not take the nparLD route")
  expect_message(
    f <- suppressWarnings(fit_recommended(selection = "pretest", d, "y", "cond", cluster = "id", verbose = TRUE)),
    "dropped 1 of 15 participants"
  )
  expect_identical(f$engine, "nparld")
  expect_equal(nrow(f$data), 42L)
  expect_equal(length(unique(f$data$id)), 14L)
  expect_equal(f$recommendation$n_obs, 42L)
  expect_equal(f$recommendation$n_clusters, 14L)
  expect_match(f$methods, "14 clusters, 42 observations", fixed = TRUE)
  rechecked <- suppressWarnings(recommend_test(selection = "pretest", f$data, "y", "cond", cluster = "id"))
  checks <- c("normal", "homogeneous", "homogeneity", "probe")
  expect_equal(f$recommendation$assumptions[checks], rechecked$assumptions[checks])
  expect_equal(f$recommendation$assumptions$normality[c("W", "p", "n", "formula")],
    rechecked$assumptions$normality[c("W", "p", "n", "formula")])
})

test_that("the Kruskal-Wallis route runs the Dunn follow-up its methods sentence names", {
  skip_if_not_installed("FSA")
  set.seed(7)
  d <- data.frame(g = factor(rep(c("A", "B", "C"), each = 20)))
  d$y <- rexp(60) * c(1, 2, 4)[as.integer(d$g)]
  f <- suppressWarnings(fit_recommended(selection = "pretest", d, "y", "g", outcome_type = "continuous", verbose = FALSE))
  skip_if_not(identical(f$model_function, "stats::kruskal.test"), "the data did not take the Kruskal-Wallis route")
  expect_match(f$methods, "Dunn's test", fixed = TRUE)
  expect_identical(nrow(f$contrasts), 3L)
  expect_identical(unique(f$contrasts$adjust), "holm")
})

test_that("declaring a three-valued outcome binary warns about what the binomial model estimates", {
  d <- data.frame(g = factor(rep(c("A", "B"), 30)), y = rep(1:3, 20))
  expect_warning(
    .fit_coerce(d, "y", "g", NULL, outcome_type = "binary", verbose = FALSE),
    "P(y != 1)", fixed = TRUE
  )
})

test_that("a non-syntactic cluster name is not nested in backticks in the methods text", {
  skip_if_not_installed("lme4")
  set.seed(2)
  d <- data.frame(`P id` = factor(rep(1:12, each = 6)), cond = factor(rep(c("A", "B"), 36)),
                  check.names = FALSE)
  d$y <- rnorm(72) + rnorm(12)[d$`P id`] * 0
  f <- suppressWarnings(fit_recommended(d, "y", "cond", cluster = "P id", verbose = FALSE))
  expect_false(grepl("``", f$methods, fixed = TRUE))
  expect_false(grepl("\\texttt{(1 | }", f$methods_tex, fixed = TRUE))
})


test_that("a numeric time slope is tested across participants rather than trials", {
  skip_on_cran() # slow
  skip_if_not_installed("lmerTest")
  set.seed(42)
  d <- expand.grid(time = seq(-2, 2, length.out = 21), id = factor(1:20))
  b0 <- rnorm(20)
  b1 <- rep(c(-3, 3), 10)
  d$y <- b0[as.integer(d$id)] + (0.5 + b1[as.integer(d$id)]) * d$time +
    rnorm(nrow(d), sd = 0.2)
  f <- fit_recommended(d, "y", "time", cluster = "id", outcome_type = "continuous",
    contrasts = FALSE, verbose = FALSE)
  expect_identical(f$random, "(1 + scale(time) | id)")
  expect_gt(f$anova$p[[1]], 0.4)
  expect_lt(f$anova$df2[[1]], 21)
  expect_equal(f$data, d)
  intercept <- fit_recommended(d, "y", "time", cluster = "id", outcome_type = "continuous",
    random_slopes = character(0), contrasts = FALSE, verbose = FALSE)
  expect_identical(intercept$random, "(1 | id)")
})


test_that("classical tests retain their statistics and manuscript results", {
  skip_if_not_installed("car")
  z <- qnorm((seq_len(20) - 0.5) / 20)
  welch <- data.frame(g = factor(rep(c("A", "B"), each = 20)), y = c(z, 2 * z))
  set.seed(71)
  wilcox <- data.frame(g = factor(rep(c("A", "B"), each = 30)),
    y = c(rnorm(30), rnorm(30, sd = 4)))
  set.seed(7)
  kruskal <- data.frame(g = factor(rep(c("A", "B", "C"), each = 20)))
  kruskal$y <- rexp(60) * c(1, 2, 4)[as.integer(kruskal$g)]
  fixtures <- list(welch, wilcox, kruskal)
  functions <- c("stats::oneway.test", "stats::wilcox.test", "stats::kruskal.test")
  for (i in seq_along(fixtures)) {
    path <- tempfile(fileext = ".tex")
    f <- fit_recommended(fixtures[[i]], "y", "g", outcome_type = "continuous",
      contrasts = FALSE, sink_to = path, verbose = FALSE, selection = "pretest")
    expect_identical(f$model_function, functions[[i]])
    expect_equal(f$anova$p, f$model$p.value)
    expect_equal(f$anova$statistic, unname(f$model$statistic))
    expect_identical(f$anova$stat_name, c("F", "W", "chisq")[[i]])
    expect_length(f$text, 1L)
    expect_true(grepl("significant", f$text, fixed = TRUE))
    expect_true(any(grepl(f$text, readLines(path), fixed = TRUE)))
  }
})


test_that("failed single-engine convergence is reflected in the analysis", {
  d <- data.frame(x = seq(-10, 10, length.out = 200), y = rep(0:1, 100))
  fit_eval <- .fit_eval
  testthat::local_mocked_bindings(.fit_eval = function(...) {
    fit <- fit_eval(...)
    fit$model$converged <- FALSE
    fit
  })
  warnings <- character(0)
  f <- withCallingHandlers(
    fit_recommended(d, "y", "x", outcome_type = "binary", contrasts = FALSE, verbose = FALSE),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("did not converge", warnings, fixed = TRUE)))
  expect_false(f$model$converged)
  expect_false(f$converged)
  expect_match(f$methods, "did not converge cleanly", fixed = TRUE)
})

test_that("ART fits run ARTool's alignment check (C7)", {
  skip_if_not_installed("ARTool")
  set.seed(5)
  d <- expand.grid(a = factor(c("a1", "a2")), b = factor(c("b1", "b2")), id = factor(1:15))
  d$y <- stats::rexp(nrow(d)) + as.integer(d$a)
  skip_if_not(identical(recommend_test(selection = "pretest", d, "y", c("a", "b"), cluster = "id")$model_function, "ARTool::art"))
  f <- fit_recommended(selection = "pretest", d, "y", c("a", "b"), cluster = "id", verbose = FALSE)
  expect_match(f$methods, "alignment check passed")
  expect_length(f$warnings, 0L)

  # A failing check stops, a warning is recorded in $warnings and $methods.
  testthat::local_mocked_bindings(.art_alignment_check = function(model) stop("Aligned responses do not sum to ~0"),
    .package = "colleyRstats")
  expect_error(
    fit_recommended(selection = "pretest", d, "y", c("a", "b"), cluster = "id", verbose = FALSE),
    "alignment check failed"
  )
  testthat::local_mocked_bindings(.art_alignment_check = function(model) warning("F values not ~0"),
    .package = "colleyRstats")
  f2 <- suppressWarnings(fit_recommended(selection = "pretest", d, "y", c("a", "b"), cluster = "id", verbose = FALSE))
  expect_match(f2$methods, "alignment check warned: F values not ~0")
  expect_true("F values not ~0" %in% f2$warnings)
})

test_that("fit_recommended writes pairwise sentences from the adjusted contrasts (B4)", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  skip_if_not_installed("parameters")
  d <- make_study()
  f <- suppressMessages(fit_recommended(d, "score", "cond", cluster = "id", verbose = FALSE, rm_method = "lmm"))
  txt <- paste(f$text, collapse = " ")
  expect_false(grepl("treatment contrasts", txt, fixed = TRUE))
  expect_equal(sum(grepl("^The contrast", f$text)), nrow(f$contrasts))
  expect_match(txt, "Holm-adjusted", fixed = TRUE)
  # Each sentence carries the adjusted p of $contrasts, not the coefficient p.
  p_adj <- vapply(f$contrasts$p.value, colleyRstats:::.fmt_p_macro, character(1),
    macro = "padj", minor_macro = "padjminor"
  )
  for (p in p_adj) expect_true(grepl(p, txt, fixed = TRUE), info = p)

  # Ordinal route: every pairwise comparison appears (B vs. C used to be missing).
  fo <- suppressWarnings(suppressMessages(
    fit_recommended(d, "rating", "cond", cluster = "id", verbose = FALSE)
  ))
  skip_if_not(identical(fo$engine, "clmm"))
  expect_equal(sum(grepl("^The contrast", fo$text)), 3L)
  expect_true(any(grepl("\\textit{B} vs.\\ \\textit{C}", fo$text, fixed = TRUE)))
  expect_equal(unique(fo$contrasts$scale), "log odds (latent)")
})

# APA 7 format of a bounded statistic: two decimals, no leading zero.
apa2 <- function(x) sub("^(-?)0\\.", "\\1.", sprintf("%.2f", x))

test_that("effect sizes with two-sided CIs are reported for omnibus and classical tests (B1)", {
  skip_if_not_installed("effectsize")
  set.seed(3)
  d <- data.frame(g = gl(3, 15), v = rnorm(45) + rep(0:2, each = 15))
  d2 <- d[d$g != "3", ]
  d2$g <- droplevels(d2$g)

  tx <- colleyRstats:::.htest_sentence(stats::wilcox.test(v ~ g, d2), "v", "g", d2)
  rb <- as.data.frame(effectsize::rank_biserial(v ~ g, data = d2))
  expect_match(tx, sprintf("r_{rb}$ = %s, 95\\%% CI: [%s, %s]", apa2(rb$r_rank_biserial), apa2(rb$CI_low), apa2(rb$CI_high)), fixed = TRUE)

  tk <- colleyRstats:::.htest_sentence(stats::kruskal.test(v ~ g, d), "v", "g", d)
  expect_match(tk, "epsilon^{2}_{ordinal}$ = ", fixed = TRUE)
  expect_match(tk, "95\\% CI: [", fixed = TRUE)
  # The seeded bootstrap interval is reproducible.
  expect_identical(tk, colleyRstats:::.htest_sentence(stats::kruskal.test(v ~ g, d), "v", "g", d))

  w <- stats::oneway.test(v ~ g, d)
  tw <- colleyRstats:::.htest_sentence(w, "v", "g", d)
  om <- colleyRstats:::.omega2(w$statistic, 2, 45)
  lim <- colleyRstats:::.omega2_ci(w$statistic, 2, w$parameter[[2]], n = 45)
  expect_match(tw, sprintf("approximate $\\omega^{2}$ = %s, 95\\%% CI: [%s, %s]", apa2(om), apa2(lim[[1]]), apa2(lim[[2]])), fixed = TRUE)

  # Classical one-way ANOVA via fit_recommended: partial eta^2 from F, two-sided CI.
  skip_if_not_installed("lme4")
  fa <- suppressMessages(fit_recommended(d, "v", "g", outcome_type = "continuous", verbose = FALSE))
  if (identical(fa$engine, "aov")) {
    r <- fa$anova
    es <- as.data.frame(effectsize::F_to_eta2(r$statistic, r$df1, r$df2, alternative = "two.sided"))
    expect_match(paste(fa$text, collapse = " "),
      sprintf("$\\eta_{p}^{2}$ = %s, 95\\%% CI: [%s, %s]", apa2(es$Eta2_partial), apa2(es$CI_low), apa2(es$CI_high)),
      fixed = TRUE)
  }
})

test_that("generalized eta squared and its interval do not depend on the names of the factors", {
  skip_if_not_installed("afex")
  # effectsize 1.0.3 takes `ui.type:type` for a term of the error stratum of `type`.
  set.seed(5)
  d <- expand.grid(id = factor(1:14), ui.type = c("a1", "a2"), type = c("b1", "b2", "b3"))
  d$y <- stats::rnorm(14)[d$id] + stats::rnorm(nrow(d))
  f <- suppressWarnings(fit_recommended(d, "y", c("ui.type", "type"), cluster = "id", verbose = FALSE))
  names(d)[2:3] <- c("a", "b")
  a <- suppressMessages(afex::aov_car(y ~ a * b + Error(id / (a * b)), data = d))
  es <- as.data.frame(effectsize::eta_squared(a, generalized = TRUE, alternative = "two.sided"))
  es <- es[match(c("a", "b", "a:b"), es$Parameter), ]
  expect_equal(f$anova$ges, a$anova_table$ges)
  expect_equal(f$anova$ges, es$Eta2_generalized)
  expect_equal(f$anova$ges_low, es$CI_low)
  expect_equal(f$anova$ges_high, es$CI_high)
})

test_that("emmeans contrasts of an LMM use the omnibus (Satterthwaite) df (D4)", {
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  d <- make_study()
  d <- d[d$cond != "C", ]
  d$cond <- droplevels(d$cond)
  f <- suppressMessages(fit_recommended(d, "score", "cond", cluster = "id", verbose = FALSE))
  skip_if_not(identical(f$engine, "lmer"))
  # With two levels the contrast is the omnibus test: same df.
  expect_equal(f$contrasts$df, f$anova$df2, tolerance = 1e-6)
  expect_match(f$methods, "Satterthwaite degrees of freedom")
})

test_that("marginal contrasts of a factor in a significant interaction are flagged (B5)", {
  skip_on_cran() # slow
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  set.seed(4)
  d <- expand.grid(id = factor(1:24), a = factor(c("a1", "a2")), b = factor(c("b1", "b2")))
  d$y <- rnorm(nrow(d)) + rnorm(24)[d$id] +
    ifelse(d$a == "a1", 1, -1) * ifelse(d$b == "b1", 2, -2)
  msgs <- character(0)
  f <- withCallingHandlers(
    fit_recommended(d, "y", c("a", "b"), cluster = "id", verbose = TRUE, rm_method = "lmm"),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_true(any(grepl("misleading due to involvement in interactions", msgs)))
  marg <- f$contrasts[is.na(f$contrasts$by), ]
  expect_true(all(!is.na(marg$note)))
  expect_true(all(is.na(f$contrasts$note[!is.na(f$contrasts$by)])))
  expect_match(f$methods, "flagged in the `note` column", fixed = TRUE)
  # Flagged marginal contrasts are not written out; simple effects are.
  expect_false(any(startsWith(f$text, "The contrast") & grepl(" of \\textit{a} on ", f$text, fixed = TRUE)))
  expect_true(any(grepl("of \\textit{a} (at b = b1)", f$text, fixed = TRUE)))
})

test_that("fit_recommended passes alpha to the sentences (D9)", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("parameters")
  d <- make_study()
  p <- suppressMessages(fit_recommended(d, "score", "cond", cluster = "id", verbose = FALSE))$anova$p[[1]]
  strict <- suppressMessages(fit_recommended(d, "score", "cond", cluster = "id", verbose = FALSE, alpha = p / 2))
  lax <- suppressMessages(fit_recommended(d, "score", "cond", cluster = "id", verbose = FALSE, alpha = min(0.99, p * 2)))
  expect_match(strict$text[[2]], "was not significant")
  expect_match(lax$text[[2]], "was significant")
  expect_error(fit_recommended(d, "score", "cond", cluster = "id", alpha = 2), "between 0 and 1")
})

test_that("CLMM fits check the proportional-odds assumption (C12)", {
  skip_if_not_installed("ordinal")
  skip_if_not_installed("emmeans")
  d <- make_study()
  f <- suppressWarnings(suppressMessages(
    fit_recommended(d, "rating", "cond", cluster = "id", verbose = FALSE)
  ))
  skip_if_not(identical(f$engine, "clmm"))
  expect_match(f$methods, "proportional-odds assumption was checked", fixed = TRUE)
  m <- do.call(ordinal::clm, list(formula = rating ~ cond, data = f$data))
  st <- ordinal::scale_test(m)
  expect_equal(f$proportional_odds$scale[["Pr(>Chi)"]], st[["Pr(>Chi)"]][-1], ignore_attr = TRUE)
  # Independent computation of the nominal test on a dataset where it is defined.
  w <- colleyRstats:::.po_check(ordinal::wine, "rating", c("temp", "contact"), FALSE)
  nt <- ordinal::nominal_test(do.call(ordinal::clm, list(formula = rating ~ temp + contact, data = ordinal::wine)))
  expect_equal(w$nominal[["Pr(>Chi)"]], nt[["Pr(>Chi)"]][-1], ignore_attr = TRUE)

  # A violation is reported with the remedy: ratings whose spread depends on
  # the condition.
  set.seed(8)
  n <- 120
  v <- data.frame(id = factor(rep(1:40, 3)), cond = factor(rep(c("A", "B", "C"), each = 40)))
  v$rating <- ordered(pmin(5, pmax(1, round(3 + c(A = 0, B = 0, C = 0)[as.character(v$cond)] +
    stats::rnorm(n) * c(A = 0.3, B = 1.5, C = 4)[as.character(v$cond)] + rep(stats::rnorm(40, sd = .3), 3)))))
  po <- colleyRstats:::.po_check(v, "rating", "cond", TRUE)
  expect_true(po$violated)
  expect_match(po$note, "There was evidence of scale effects for `cond` (p < .001).", fixed = TRUE)
  expect_match(po$note, "`ordinal::clm\\(\\)` with .*`scale = ~ cond`")
  # 'ordinal' stops for such a name in the formula of nominal or scale effects.
  names(v)[2] <- "my cond"
  po2 <- colleyRstats:::.po_check(v, "rating", "my cond", TRUE, cluster = "id")
  expect_equal(po2$scale, po$scale, ignore_attr = TRUE)
  expect_match(po2$note, "scale effects for `my cond` .*Consider a rank-based analysis \\(nparLD\\)[.]$")
})

test_that("the text says which tests of proportional odds could not be computed", {
  skip_if_not_installed("ordinal")
  # Nobody rated `voice` with 1 or 3.
  d <- data.frame(
    ui = rep(c("menu", "voice"), each = 10),
    rating = c(1, 1, 2, 3, 4, 4, 4, 5, 5, 5, 2, 4, 4, 4, 4, 4, 5, 5, 5, 5)
  )
  f <- suppressWarnings(fit_recommended(d, "rating", "ui", outcome_type = "ordinal", verbose = FALSE))
  expect_identical(f$proportional_odds$violated, NA)
  expect_match(f$methods, paste0(
    "The test of non-proportional odds could not be computed for `ui`, because not every category of ",
    "`rating` occurs in every condition. The test of scale effects was not significant for `ui` (p = .206)."
  ), fixed = TRUE)
  expect_no_match(f$methods, "p = NA", fixed = TRUE)
})


test_that("selection = 'prespecified' (default) uses Welch for heteroscedastic normal data (C1, C11)", {
  set.seed(11)
  d <- data.frame(
    g = factor(rep(c("a", "b", "c"), c(30, 20, 10))),
    y = c(rnorm(30, 0, 1), rnorm(20, 0, 1), rnorm(10, 0, 4))
  )
  ref <- stats::oneway.test(y ~ g, data = d, var.equal = FALSE)
  f <- fit_recommended(d, "y", "g", verbose = FALSE, contrasts = FALSE)
  expect_identical(f$model_function, "stats::oneway.test")
  expect_equal(f$anova$statistic, unname(ref$statistic))
  expect_equal(c(f$anova$df1, f$anova$df2), unname(ref$parameter))
  expect_equal(f$anova$p, ref$p.value)
  expect_identical(f$recommendation$selection, "prespecified")
  # diagnostics are still computed, but do not route
  expect_false(isTRUE(f$recommendation$assumptions$normal))
  expect_false(isTRUE(f$recommendation$assumptions$homogeneous))
  expect_match(f$methods, "chosen a priori", fixed = TRUE)
  expect_match(f$methods, "did not determine the test", fixed = TRUE)

  # 0.3.2 routing stays reachable: the Shapiro-Wilk rejection sends it to Kruskal-Wallis
  f0 <- suppressMessages(fit_recommended(d, "y", "g", verbose = FALSE, contrasts = FALSE, selection = "pretest"))
  expect_identical(f0$model_function, "stats::kruskal.test")
  expect_no_match(f0$methods, "a priori", fixed = TRUE)

  # skewed one-way data: still Welch, never a rank test
  set.seed(7)
  sk <- data.frame(g = factor(rep(c("A", "B", "C"), each = 20)))
  sk$y <- rexp(60) * c(1, 2, 4)[as.integer(sk$g)]
  expect_identical(
    fit_recommended(sk, "y", "g", verbose = FALSE, contrasts = FALSE)$model_function,
    "stats::oneway.test"
  )
})


test_that("prespecified factorial between-subjects data use Type III HC3 tests (C1)", {
  skip_if_not_installed("car")
  set.seed(14)
  ub <- expand.grid(a = factor(c("a1", "a2")), b = factor(c("b1", "b2")), rep = 1:20)
  ub$y <- rnorm(nrow(ub))
  f <- fit_recommended(ub, "y", c("a", "b"), verbose = FALSE, contrasts = FALSE)
  expect_identical(f$model_function, "car::Anova")
  ref <- suppressMessages(car::Anova(
    stats::lm(y ~ a * b, data = ub, contrasts = list(a = "contr.sum", b = "contr.sum")),
    type = 3, white.adjust = "hc3"
  ))
  expect_equal(f$anova$statistic, ref[c("a", "b", "a:b"), "F"])
  expect_equal(f$anova$p, ref[c("a", "b", "a:b"), "Pr(>F)"])
})


test_that("a condition can have the name of the participant column or of a between-subjects factor", {
  skip_on_cran() # slow
  # 'afex' takes the column `ar` for the condition "ar": p was .002 instead of .644.
  skip_if_not_installed("afex")
  set.seed(1)
  d <- data.frame(id = rep(1:12, 3), cond = rep(c("base", "ar", "vr"), each = 12), group = rep(c("a", "b"), 6))
  d$y <- stats::rnorm(36)
  fit <- function(...) {
    data <- stats::setNames(d, c(...))
    suppressMessages(fit_recommended(
      data, "y", names(data)[3:2], names(data)[[1]], outcome_type = "continuous", verbose = FALSE
    ))
  }
  ref <- fit("id", "cond", "group", "y")
  between <- fit("id", "cond", "ar", "y")
  id <- fit("vr", "cond", "group", "y")
  expect_equal(between$anova$p, ref$anova$p)
  expect_equal(id$anova$p, ref$anova$p)
  expect_equal(between$contrasts$p.value, ref$contrasts$p.value)
  expect_identical(id$contrasts$contrast, ref$contrasts$contrast)
  expect_match(between$methods, "levels of cond were renamed for the fit, because 'afex'", fixed = TRUE)
  expect_match(between$recommendation$rationale, "the call renames the levels, because 'afex'", fixed = TRUE)
  your_data <- stats::setNames(d, c("id", "cond", "ar", "y"))
  again <- suppressMessages(eval(str2lang(between$recommendation$fit_call)))
  expect_equal(again$anova_table$`Pr(>F)`, ref$anova$p)
  expect_no_match(ref$methods, "renamed", fixed = TRUE)
})


test_that("the sphericity correction is there with few participants", {
  # 4 x 4 conditions and 8 participants: 'afex' leaves the interaction (9 df) uncorrected.
  skip_if_not_installed("afex")
  set.seed(8)
  d <- expand.grid(id = factor(1:8), task = LETTERS[1:4], ui = letters[1:4])
  d$y <- stats::rnorm(8)[d$id] + stats::rnorm(128, sd = as.integer(d$ui))
  f <- suppressMessages(fit_recommended(d, "y", c("ui", "task"), "id", outcome_type = "continuous", verbose = FALSE))
  y <- matrix(d$y, 8)
  idata <- expand.grid(task = gl(4, 1), ui = gl(4, 1))
  ref <- suppressWarnings(stats::anova(
    stats::lm(y ~ 1), X = ~ task + ui, M = ~ task * ui, idata = idata, test = "Spherical"
  ))
  i <- which(f$anova$term == "ui:task")
  expect_equal(f$anova$p[[i]], ref[["G-G Pr"]][[1]])
  expect_equal(f$anova$df1[[i]], 9 * f$anova$epsilon[[i]])
  expect_gt(abs(f$anova$p[[i]] - ref[["Pr(>F)"]][[1]]), 0.01)
  expect_match(f$text[[4]], "varepsilon_{\\mathrm{GG}}", fixed = TRUE)
  expect_match(f$methods, "'afex' leaves out the correction of ui:task", fixed = TRUE)
  expect_match(f$recommendation$rationale, "with so few participants", fixed = TRUE)

  # The error matrix of a mixed design has fewer df; the between-subjects term needs no correction.
  d <- expand.grid(id = factor(1:6), cond = letters[1:6])
  d$grp <- ifelse(as.integer(d$id) < 4, "g1", "g2")
  d$y <- stats::rnorm(36)
  f <- suppressMessages(fit_recommended(d, "y", c("grp", "cond"), "id", outcome_type = "continuous", verbose = FALSE))
  expect_identical(is.na(f$anova$epsilon), f$anova$term == "grp")
  expect_true(all(f$anova$epsilon <= 4 / 5, na.rm = TRUE))
})


test_that("one value per cell within designs use a Greenhouse-Geisser repeated-measures ANOVA (C3)", {
  skip_on_cran() # slow
  skip_if_not_installed("afex")
  skip_if_not_installed("emmeans")
  set.seed(3)
  N <- 16
  k <- 4
  Sig <- matrix(c(1, .9, .5, .1, .9, 1, .6, .2, .5, .6, 1, .5, .1, .2, .5, 1), 4) * 4
  # MASS::mvrnorm() gives other values on other platforms.
  Y <- matrix(stats::rnorm(N * k), N) %*% chol(Sig) + rep(c(0, .3, .6, .9), each = N)
  d <- data.frame(id = factor(rep(1:N, k)), cond = factor(rep(LETTERS[1:k], each = N)), y = as.vector(Y))

  f <- suppressWarnings(fit_recommended(d, "y", "cond", cluster = "id", verbose = FALSE))
  ref <- suppressMessages(afex::aov_car(y ~ cond + Error(id / cond), data = d,
    anova_table = list(correction = "GG", es = "ges")))
  at <- ref$anova_table
  expect_identical(f$engine, "afex_rm")
  expect_equal(f$anova$statistic, at[["F"]])
  expect_equal(c(f$anova$df1, f$anova$df2), c(at[["num Df"]], at[["den Df"]]))
  expect_equal(f$anova$p, at[["Pr(>F)"]])
  expect_equal(round(f$anova$p, 3), 0.061)
  expect_equal(f$anova$ges, at[["ges"]], tolerance = 1e-6)
  expect_equal(f$anova$epsilon, unname(summary(ref)$pval.adjustments[, "GG eps"]))
  expect_match(f$text[[2]], "\\F{1.77}{26.50}{3.23}", fixed = TRUE)
  expect_match(f$text[[2]], "varepsilon_{\\mathrm{GG}}", fixed = TRUE)
  expect_match(f$text[[2]], "eta_{G}^{2}", fixed = TRUE)

  # contrasts: a separate error term per contrast (multivariate model)
  em <- emmeans::emmeans(ref, ~ cond, model = "multivariate")
  cref <- as.data.frame(emmeans::contrast(em, "pairwise", adjust = "holm"))
  expect_equal(f$contrasts$estimate, cref$estimate)
  expect_equal(f$contrasts$p.value, cref$p.value)
  expect_equal(f$contrasts$df, cref$df)
  expect_match(f$methods, "multivariate", fixed = TRUE)

  # the 0.3.2 model stays reachable
  f0 <- suppressWarnings(fit_recommended(d, "y", "cond", cluster = "id", verbose = FALSE, rm_method = "lmm"))
  expect_identical(f0$engine, "lmer")
  expect_equal(f0$anova$df1, 3)
  expect_equal(f0$anova$df2, 45)

  # a two-level factor and incomplete designs keep the mixed model
  d2 <- d[d$cond %in% c("A", "B"), ]
  expect_identical(fit_recommended(d2, "y", "cond", cluster = "id", verbose = FALSE)$engine, "lmer")
  d3 <- d[-1, ]
  expect_identical(
    suppressWarnings(fit_recommended(d3, "y", "cond", cluster = "id", verbose = FALSE))$engine, "lmer"
  )
})


test_that("a factorial within design and the ART error term follow the design (C3)", {
  skip_on_cran() # slow
  skip_if_not_installed("afex")
  skip_if_not_installed("ARTool")
  set.seed(8)
  d <- expand.grid(id = factor(1:12), A = factor(c("a1", "a2")), B = factor(c("b1", "b2", "b3")))
  d$y <- rexp(nrow(d)) + rnorm(12)[d$id]
  f <- suppressMessages(suppressWarnings(fit_recommended(d, "y", c("A", "B"), cluster = "id", verbose = FALSE)))
  ref <- suppressMessages(afex::aov_car(y ~ A * B + Error(id / (A * B)), data = d,
    anova_table = list(correction = "GG", es = "ges")))
  expect_identical(f$engine, "afex_rm")
  expect_setequal(f$anova$term, c("A", "B", "A:B"))
  expect_equal(f$anova$p, ref$anova_table[["Pr(>F)"]])
  expect_equal(f$anova$statistic, ref$anova_table[["F"]])

  # ART (reached with selection = "pretest") uses Error(id/(A*B)) by default
  art_s <- suppressMessages(suppressWarnings(fit_recommended(d, "y", c("A", "B"), cluster = "id",
    verbose = FALSE, selection = "pretest", contrasts = FALSE)))
  if (identical(art_s$engine, "art")) {
    r <- suppressMessages(ARTool::art(y ~ A * B + Error(id / (A * B)), data = d))
    a <- suppressMessages(stats::anova(r))
    expect_equal(art_s$anova$p, a[["Pr(>F)"]])
    expect_equal(art_s$anova$df2, a[["Df.res"]])
    expect_match(art_s$text[[1]], "Error(id/(A*B))", fixed = TRUE)
    art_m <- suppressMessages(suppressWarnings(fit_recommended(d, "y", c("A", "B"), cluster = "id",
      verbose = FALSE, selection = "pretest", art_error = "mixed", contrasts = FALSE)))
    expect_match(art_m$text[[1]], "random intercept", fixed = TRUE)
    expect_false(isTRUE(all.equal(art_m$anova$df2, art_s$anova$df2)))
  }
})


# Data of the audit simulation (v7): 12 participants, 2 x 3 within, 3 trials per
# cell, a true by-participant slope for B only.
make_slope_study <- function(seed, N = 12) {
  set.seed(seed)
  d <- expand.grid(trial = 1:3, id = factor(1:N), A = factor(c("a1", "a2")), B = factor(c("b1", "b2", "b3")))
  u0 <- stats::rnorm(N)
  uB <- matrix(stats::rnorm(N * 2, 0, 0.8), N)
  d$y <- u0[d$id] + ifelse(d$B == "b2", uB[d$id, 1], 0) + ifelse(d$B == "b3", uB[d$id, 2], 0) +
    stats::rnorm(nrow(d))
  d
}

test_that("the random-effects structures of the stepwise reduction are built from the slopes", {
  st <- getFromNamespace(".re_structures", "colleyRstats")
  expect_identical(st("id", character(0), character(0), FALSE)$full, "(1 | id)")
  two <- st("id", c("a", "b"), character(0), crossed = TRUE)
  expect_identical(two$full, "(1 + a * b | id)")
  expect_identical(two$components, c(a = "(1 | id:a)", b = "(1 | id:b)", `a:b` = "(1 | id:a:b)"))
  num <- st("P id", c("Display Type", "x"), "x", crossed = FALSE)
  expect_identical(num$full, "(1 + `Display Type` + scale(x) | `P id`)")
  expect_identical(unname(num$components), c("(1 | `P id`:`Display Type`)", "(0 + scale(x) | `P id`)"))
})

test_that("stepwise random-effects reduction keeps the slope that legacy drops (C2)", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  d <- make_slope_study(1)
  fit <- function(...) suppressWarnings(suppressMessages(fit_recommended(
    d, "y", c("A", "B"), cluster = "id", verbose = FALSE, ...
  )))
  legacy <- fit(re_reduction = "legacy", contrasts = FALSE)
  step <- fit()
  expect_identical(legacy$random, "(1 | id)")
  expect_null(legacy$random_effects_steps)
  expect_identical(step$random, "(1 | id) + (1 | id:B)")
  expect_identical(step$model_function, "lmerTest::lmer")
  expect_false(step$singular)
  st <- step$random_effects_steps
  expect_named(st, c("step", "formula", "random", "singular", "converged"))
  expect_identical(st$formula[[1]], "y ~ A * B + (1 + A * B | id)")
  expect_true(st$singular[[1]])
  expect_false(st$singular[[nrow(st)]])
  expect_identical(st$random[[2]], "(1 | id) + (1 | id:A) + (1 | id:B) + (1 | id:A:B)")
  expect_true(any(grepl("^removed A:B", st$step)))
  expect_match(step$methods, "reduced stepwise", fixed = TRUE)
  expect_match(step$methods, "`(1 | id) + (1 | id:B)` converged without a singular fit", fixed = TRUE)
  expect_match(step$methods_tex, "below 1\\% of the residual one", fixed = TRUE)
  # same tests as the correctly specified model
  ref <- lmerTest::lmer(y ~ A * B + (1 | id) + (1 | id:B), data = d)
  expect_equal(step$anova$p, stats::anova(ref)[["Pr(>F)"]], tolerance = 1e-6)
  em <- as.data.frame(graphics::pairs(emmeans::emmeans(ref, "B", lmer.df = "satterthwaite"), adjust = "holm"))
  expect_equal(step$contrasts$p.value[step$contrasts$term == "B"], em$p.value, tolerance = 1e-6)
  # the intercept-only model tests B against trial-level residuals
  expect_gt(legacy$anova$df2[legacy$anova$term == "B"], 100)
  expect_lt(step$anova$df2[step$anova$term == "B"], 25)
})

test_that("binary mixed models are fitted at the maximum of the likelihood", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  run <- function(d) {
    suppressMessages(fit_recommended(d, "hit", setdiff(names(d), c("trial", "id", "hit")), cluster = "id", contrasts = FALSE, verbose = FALSE))
  }
  # The default optimizer of 'lme4' stops below the maximum here, at a singular fit. That led
  # to other random effects, and to p = .795 for b.
  set.seed(95)
  d <- expand.grid(a = c("a1", "a2", "a3", "a4"), b = c("b1", "b2"), id = factor(1:12))
  cell <- interaction(d$id, d$a, drop = TRUE)
  d$hit <- stats::rbinom(96, 1, stats::plogis(0.6 + stats::rnorm(12, 0, 1.5)[d$id] + stats::rnorm(48)[cell]))
  f <- run(d)
  best <- lme4::glmer(hit ~ a * b + (1 + b | id), d, stats::binomial(), control = lme4::glmerControl("bobyqa", optCtrl = list(maxfun = 2e5, rhobeg = 0.2)))
  expect_identical(f$random, "(1 + b | id)")
  expect_equal(as.numeric(stats::logLik(f$model)), as.numeric(stats::logLik(best)), tolerance = 1e-8)
  expect_equal(f$anova$p[2], 0.629, tolerance = 1e-3)
  expect_match(
    f$recommendation$fit_call,
    'control = lme4::glmerControl(optimizer = "bobyqa", tolPwrss = 1e-10)',
    fixed = TRUE
  )

  # Here, bobyqa stops at a variance of zero for one order of the rows. The likelihood has a
  # higher maximum, and a second start finds it.
  set.seed(8)
  d <- expand.grid(trial = 1:3, a = c("a1", "a2", "a3"), id = factor(1:14))
  d$x <- round(stats::rnorm(126, 30, 8))
  cell <- interaction(d$id, d$a)
  d$hit <- stats::rbinom(126, 1, stats::plogis(0.5 + stats::rnorm(14)[d$id] + stats::rnorm(42)[cell] + 0.05 * (d$x - 30)))
  f <- run(d)
  reversed <- run(d[126:1, ])
  expect_identical(c(f$random, reversed$random), rep("(1 | id) + (0 + scale(x) | id)", 2))
  expect_equal(reversed$anova$p, f$anova$p, tolerance = 1e-3)
})

test_that("standard errors of 'lme4' that come from numerical noise are found", {
  skip_if_not_installed("lme4")
  m <- lme4::glmer(cbind(incidence, size - incidence) ~ period + (1 | herd), lme4::cbpp, stats::binomial())
  expect_match(suppressMessages(reportGLMM(m, "incidence")), "based on 56 observations", all = FALSE)

  # Noise makes the second derivatives of the likelihood too large.
  m@optinfo$derivs$Hessian <- m@optinfo$derivs$Hessian + diag(1000, 5)
  before <- lme4::getME(m, "Lambdat")@x + 0
  expect_error(reportGLMM(m, "incidence"), "model are wrong, for example 0[.]04\\d* instead of 0[.]4\\d* for `period4`")
  expect_identical(lme4::getME(m, "Lambdat")@x, before)

  # These standard errors are right (the same as in 'glmmTMB'), although they are smaller
  # than those for a known variance (1.60 and 1.91).
  hits <- as.integer(strsplit("440420444444442444044340122342441341", "")[[1]])
  d <- expand.grid(trial = 1:4, ui = c("a", "b", "c"), id = factor(1:12))
  d$hit <- as.integer(d$trial <= rep(hits, each = 4))
  m <- suppressMessages(lme4::glmer(hit ~ ui + (1 | id:ui), d, stats::binomial()))
  expect_match(suppressMessages(reportGLMM(m, "hit")), "based on 144 observations", all = FALSE)
})

test_that("other optimizers compete when the default one fails, and the call names the winner", {
  skip_if_not_installed("lme4")
  # The default optimizer always reports a convergence failure here.
  fails_by_default <- function(formula, data, control = NULL) {
    if (is.null(control)) {
      warning("Model failed to converge with max|grad| = 0.1")
      control <- lme4::lmerControl()
    }
    lme4::lmer(formula, data, control = control)
  }
  internal <- function(name) getFromNamespace(name, "colleyRstats")
  f <- internal(".fit_mixed_stepwise")(
    fails_by_default, "lme4::lmer", "Reaction", "Days", "Subject", lme4::sleepstudy,
    slopes = "Days", slope_interaction = FALSE, scaled = "Days",
    controls = internal(".retry_controls")$lmer
  )
  expect_true(f$converged)
  expect_identical(f$random, "(1 + scale(Days) | Subject)")
  expect_match(f$steps$step, "^full model \\(optimizer (bobyqa|nlminbwrap)\\)$")
  expect_match(f$call_str, "control = lme4::lmerControl(optimizer = ", fixed = TRUE)
})

test_that("a singular fit with the same likelihood decides, wherever the default optimizer stops", {
  skip_if_not_installed("lme4")
  set.seed(20)
  d <- expand.grid(r = 1:3, x = c(-1, 0, 1), id = factor(1:8))
  d$y <- stats::rnorm(8)[d$id] + stats::rnorm(nrow(d))
  # The SD of the slope is 0.02 or 0 (relative to the residuals), without a search.
  at <- function(formula, data, control = NULL) {
    lme4::lmer(formula, data,
      start = c(1, 0, if (is.null(control)) 0.02 else 0), control = lme4::lmerControl(optimizer = NULL)
    )
  }
  same <- function(control) as.numeric(stats::logLik(suppressMessages(at(y ~ x + (1 + x | id), d, control))))
  expect_lt(abs(same(NULL) - same("other")), 1e-4)
  f <- getFromNamespace(".fit_mixed_stepwise", "colleyRstats")(
    at, "lme4::lmer", "y", "x", "id", d,
    slopes = "x", slope_interaction = FALSE, controls = list(other = quote("other"))
  )
  expect_identical(f$steps$step[[1]], "full model (optimizer other)")
  expect_true(f$steps$singular[[1]])
})

test_that("a zero component does not remove the other variation of a multi-level factor", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  # Six levels, a linear trend per participant, no effect of the factor.
  set.seed(4)
  d <- expand.grid(rep = 1:4, a = factor(1:6), id = factor(1:20))
  d$y <- stats::rnorm(20, 0, 0.7)[d$id] + stats::rnorm(20, 0, 0.2)[d$id] * as.integer(d$a) + stats::rnorm(nrow(d))
  f <- suppressWarnings(suppressMessages(fit_recommended(
    d, "y", "a", cluster = "id", factors = "a", contrasts = FALSE, verbose = FALSE
  )))
  expect_identical(f$random, "(1 | id) + (1 | id:a)")
  # 19 x 5 degrees of freedom of the participant x level cells, not 455 of the trials
  expect_lt(f$anova$df2, 120)
})

test_that("the unit of a numeric predictor does not decide which random slope is kept", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  set.seed(3)
  d <- expand.grid(trial = seq(1, 150, 6), id = factor(1:16))
  d$y <- stats::rnorm(16, 0, 0.5)[d$id] + stats::rnorm(16, 0, 0.008)[d$id] * d$trial + stats::rnorm(nrow(d))
  d$block <- d$trial / 150
  fits <- lapply(c("trial", "block"), function(v) suppressWarnings(suppressMessages(fit_recommended(
    d, "y", v, cluster = "id", verbose = FALSE
  ))))
  expect_identical(fits[[1]]$random, "(1 + scale(trial) | id)")
  expect_identical(fits[[2]]$random, "(1 + scale(block) | id)")
  expect_equal(fits[[1]]$anova$p, fits[[2]]$anova$p, tolerance = 1e-4)
})

test_that("a singular generalized mixed model is reduced to uncorrelated components (C2)", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("afex")
  skip_if_not_installed("emmeans")
  # Every participant succeeds in 4 of 8 trials at a1 and in a varying number at
  # a2. The variance at a1 is therefore zero, which makes the correlated model
  # singular whatever the optimizer does.
  hits <- c(1, 7, 2, 8, 0, 6, 3, 5, 7, 1, 8, 2, 6, 4)
  d <- expand.grid(trial = 1:8, id = factor(seq_along(hits)), A = factor(c("a1", "a2")))
  d$z <- as.integer(d$trial <= ifelse(d$A == "a1", 4, hits[d$id]))
  f <- suppressWarnings(suppressMessages(fit_recommended(
    d, "z", "A", cluster = "id", verbose = FALSE, contrasts = FALSE, omnibus_test = "LRT"
  )))
  expect_identical(f$engine, "glmer")
  expect_identical(f$random_effects_steps$random, c("(1 + A | id)", "(1 | id) + (1 | id:A)", "(1 | id:A)"))
  expect_identical(f$random, "(1 | id:A)")
  expect_match(f$recommendation$fit_call, "lme4::glmer(z ~ A + (1 | id:A), family = binomial, nAGQ = 20", fixed = TRUE)
  # The likelihood-ratio test uses the same random effects.
  m1 <- suppressMessages(lme4::glmer(z ~ A + (1 | id:A), data = d, family = stats::binomial(), nAGQ = 20))
  m0 <- suppressMessages(lme4::glmer(z ~ 1 + (1 | id:A), data = d, family = stats::binomial(), nAGQ = 20))
  expect_equal(f$anova$p, stats::anova(m0, m1)[["Pr(>Chisq)"]][[2]], tolerance = 1e-3)
  expect_true(length(f$text) > 0L)
})


test_that("a cluster without a variance of its own gets no random intercept", {
  skip_on_cran() # slow
  # lme4 2.1-0 computes no Hessian when a variance is zero. The test of `a` had p = .053 or
  # .046, depending on the order of the levels; it is .053 with 'glmmTMB'.
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  set.seed(112)
  d <- expand.grid(trial = 1:4, a = c("A", "B", "C"), b = factor(c("s", "t")), id = factor(1:12), stringsAsFactors = FALSE)
  eta <- 0.6 * stats::rnorm(36)[interaction(d$id, d$a)] + 0.45 * (d$b == "t")
  d$y <- as.integer(eta + stats::rlogis(nrow(d)) > 0)
  fit <- function(levels) {
    d$a <- factor(d$a, levels)
    suppressMessages(fit_recommended(d, "y", c("a", "b"), "id", outcome_type = "binary", contrasts = FALSE, verbose = FALSE))
  }
  abc <- fit(c("A", "B", "C"))
  bca <- fit(c("B", "C", "A"))
  expect_identical(abc$random, "(1 | id:a) + (1 | id:a:b)")
  expect_equal(abc$anova$p, bca$anova$p, tolerance = 1e-3)
  expect_equal(abc$anova$p[[1]], 0.0533, tolerance = 1e-3)
  steps <- abc$random_effects_steps
  expect_match(steps$step[[nrow(steps)]], "removed the intercept (SD 0.0", fixed = TRUE)
  expect_match(abc$methods, "`(1 | id:a) + (1 | id:a:b)` converged without a singular fit", fixed = TRUE)
})


test_that("correlated slopes with an extreme SD are replaced by uncorrelated components", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  # 15 and 13 successes in 40 trials (signed-rank test: p = .71). With (1 + ui | id), the
  # slopes had an SD of 26 and the odds ratio was 9260, p = .002.
  hits <- as.integer(strsplit("1220020100210120100022000022000000220001", "")[[1]])
  d <- expand.grid(trial = 1:2, id = factor(1:20), ui = c("a", "b"))
  d$hit <- as.integer(d$trial <= rep(hits, each = 2))
  fit <- suppressWarnings(fit_recommended(d, "hit", "ui", cluster = "id", verbose = FALSE))
  expect_identical(fit$random_effects_steps$random, c("(1 + ui | id)", "(1 | id) + (1 | id:ui)", "(1 | id:ui)"))
  # The likelihood of one random intercept is computed by quadrature (p = .661 with 100 points).
  expect_equal(fit$anova$p, 0.661, tolerance = 1e-3)
  expect_match(fit$methods, "but the fit was not reliable (correlated slopes with a standard deviation above 5", fixed = TRUE)
  expect_match(fit$methods, "or correlated slopes with one above 5): full model, `(1 + ui | id)` was singular;", fixed = TRUE)

  m <- suppressMessages(lme4::glmer(hit ~ ui + (1 + ui | id), d, stats::binomial))
  expect_warning(suppressMessages(reportGLMM(m, dv = "hit")), "SD of the random effects of this model is 18", fixed = TRUE)
})

test_that("one value per participant and condition is compared when a model has an extreme SD", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("afex")
  # 12, 11 and 8 successes in 24 trials. The mixed model has p = .0003.
  hits <- as.integer(strsplit("000202222202202220020000020010220000", "")[[1]])
  d <- expand.grid(trial = 1:2, ui = c("a", "b", "c"), id = factor(1:12))
  d$hit <- factor(ifelse(d$trial <= rep(hits, each = 2), "yes", "no"))
  shares <- data.frame(ui = gl(3, 1, 36, c("a", "b", "c")), id = gl(12, 3), hit = hits / 2)
  expected <- suppressMessages(fit_recommended(shares, "hit", "ui", "id", outcome_type = "continuous", verbose = FALSE))

  tex <- withr::local_tempfile(fileext = ".tex")
  expect_warning(fit <- fit_recommended(d, "hit", "ui", "id", verbose = FALSE, sink_to = tex), "GLMM), binomial (`lme4::glmer`) is not reliable", fixed = TRUE)
  expect_identical(fit$engine, "afex_rm")
  expect_equal(fit$anova, expected$anova)
  expect_equal(fit$contrasts, expected$contrasts)
  expect_identical(fit$recommendation$outcome_type, "continuous")
  expect_output(print(fit), "Outcome     : share of hit = yes [(]continuous[)].*  Warning     : A Generalized Linear Mixed Model")
  expect_output(print(fit$recommendation), "Outcome        : share of hit = yes [(]continuous[)]")
  expect_identical(plot_fit(fit)$labels$y, "share of hit = yes")
  text <- "The analysis uses the share of `hit` = yes for each combination of `id` and `ui` instead."
  expect_match(fit$warnings, text, fixed = TRUE, all = FALSE)
  expect_match(fit$methods, paste("The SD of its random effects is 3[0-9] on .*", text, "This value is continuous, and"), perl = TRUE)
  expect_identical(readLines(tex)[[1]], fit$methods_tex)
  # The data led to this analysis.
  expect_no_match(c(fit$methods, fit$recommendation$methods_text), "a priori", fixed = TRUE)

  # A binomial model takes all values except the first one as successes. The name `.by`
  # has no such analysis, so the model stays.
  codes <- data.frame(d, code = ifelse(d$hit == "no", 0, d$trial), .by = d$hit)
  three <- suppressWarnings(fit_recommended(codes, "code", "ui", "id", outcome_type = "binary", verbose = FALSE))
  expect_equal(three$anova, expected$anova)
  expect_match(three$warnings, "the share of `code` other than 0 for each", fixed = TRUE, all = FALSE)
  expect_identical(suppressWarnings(fit_recommended(codes, ".by", "ui", "id", contrasts = FALSE, verbose = FALSE))$engine, "glmer")
  expect_message(suppressWarnings(fit_recommended(d, "hit", "ui", "id", omnibus_test = "LRT")), "The test is unchanged: Repeated-measures ANOVA", fixed = TRUE)

  # The printed call gives the result with the raw data, also with missing values and an
  # answer that occurs only in an incomplete row.
  raw <- data.frame(`user id` = d$id, ui = d$ui, hit = as.character(d$hit), check.names = FALSE)
  raw$hit[5] <- NA
  raw <- rbind(raw, data.frame(`user id` = 1, ui = NA, hit = "unsure", check.names = FALSE))
  expect_message(fit <- suppressWarnings(fit_recommended(raw, "hit", "ui", "user id")), "summarise(hit = mean(hit == \"yes\")", fixed = TRUE)
  again <- suppressMessages(eval(str2lang(fit$recommendation$fit_call), list(your_data = raw)))
  expect_equal(again$anova_table[["Pr(>F)"]], fit$anova$p)
  # Codes with more than 15 digits. 2 / 3 and 1 - 1 / 3 differ by a rounding error.
  raw <- raw[raw$hit %in% c("yes", "no"), ]
  raw$hit <- ifelse(raw$hit == "yes", ifelse(raw$`user id` %in% 1:6, 2 / 3, 1 - 1 / 3), 1 / 3)
  coded <- suppressWarnings(fit_recommended(raw, "hit", "ui", "user id", outcome_type = "binary", verbose = FALSE))
  expect_equal(coded$anova$p, fit$anova$p)
  again <- suppressMessages(eval(str2lang(coded$recommendation$fit_call), list(your_data = dplyr::group_by(raw, ui))))
  expect_equal(again$anova_table[["Pr(>F)"]], fit$anova$p)
  d$hit[5] <- NA

  # A model of the user has a warning, and the old reduction keeps its model.
  m <- suppressMessages(lme4::glmer(hit ~ ui + (1 | id) + (1 | id:ui), d, stats::binomial))
  expect_warning(suppressMessages(reportGLMM(m, dv = "hit")), "Compare one value per participant and condition instead", fixed = TRUE)
  # Its random slopes converge on some platforms only, and they have the extreme SD.
  local_mocked_bindings(.extreme_sd = function(model, ...) 30)
  expect_warning(fit <- fit_recommended(d, "hit", "ui", "id", verbose = FALSE, re_reduction = "legacy"), "p-values can be far too small", fixed = TRUE)
  expect_identical(fit$engine, "glmer")
  expect_match(fit$methods, "is not reliable for these data", fixed = TRUE)
})

test_that("a random term that cannot be estimated is not simply left out", {
  skip_on_cran() # slow
  skip_if_not_installed("ordinal")
  skip_if_not_installed("afex")
  # clmm() stops with the random intercept for participant and condition. Without it, p = .0008.
  ratings <- "122111111223333111122111111112111111445111111444122445555555112111111555455445222555555233222335111445222555"
  d <- expand.grid(trial = 1:3, ui = c("a", "b", "c"), id = factor(1:12))
  d$y <- as.integer(strsplit(ratings, "")[[1]])
  means <- stats::aggregate(y ~ ui + id, d, mean)
  p <- fit_recommended(means, "y", "ui", "id", outcome_type = "continuous", contrasts = FALSE, verbose = FALSE)$anova$p
  text <- "It could not be estimated with the random effects `(1 | id) + (1 | id:ui)`, and its tests are not valid without them."
  for (y in list(d$y, ordered(d$y), factor(letters[d$y], ordered = TRUE))) {
    d$rating <- y
    expect_warning(fit <- fit_recommended(d, "rating", "ui", "id", outcome_type = "ordinal", contrasts = FALSE, verbose = FALSE), text, fixed = TRUE)
    expect_equal(fit$anova$p, p)
  }
  expect_match(fit$methods, "the mean of `rating` (the categories as numbers from 1) for each combination", fixed = TRUE)
})

test_that("a model with an extreme SD stays when the values per condition have no test", {
  skip_if_not_installed("lme4")
  # Every participant has the same difference, so the shares have no error variance.
  d <- data.frame(id = factor(rep(1:12, 2)), g = rep(c("a", "b"), each = 12), y = rep(0:1, each = 12))
  local_mocked_bindings(.extreme_sd = function(...) 45)
  expect_warning(fit <- suppressMessages(fit_recommended(d, "y", "g", cluster = "id")), "is not possible: .*no error variance")
  expect_identical(fit$engine, "glmer")
  expect_match(fit$methods, "The SD of its random effects is 45 on the scale", fixed = TRUE)
})

test_that("the coding of a factor does not change the SD of the random effects", {
  skip_if_not_installed("lme4")
  hits <- as.integer(strsplit("00232033220023233300332300003333", "")[[1]])
  d <- expand.grid(trial = 1:3, ui = c("a", "b"), id = factor(1:16))
  d$hit <- as.integer(d$trial <= rep(hits, each = 3))
  fit <- function(random, ...) {
    f <- stats::as.formula(paste("hit ~ ui +", random))
    suppressWarnings(suppressMessages(lme4::glmer(f, d, stats::binomial, ...)))
  }
  sum_coding <- fit("(1 + ui | id)", contrasts = list(ui = "contr.sum"))
  expect_equal(.re_sds(sum_coding)[["sum"]], 17, tolerance = 0.01)
  expect_equal(.re_sds(fit("(1 + ui | id)"))[["sum"]], 17, tolerance = 0.01)
  expect_equal(.re_sds(fit("(0 + ui | id)"))[["sum"]], 17, tolerance = 0.01)
  expect_warning(suppressMessages(reportGLMM(sum_coding, dv = "hit")), "is 17 on the scale of the linear predictor", fixed = TRUE)
})

test_that("levels that subset() leaves without data do not change the result", {
  skip_if_not_installed("coin")
  skip_if_not_installed("lme4")
  set.seed(4)
  k <- expand.grid(trial = 1:4, cond = factor(c("a", "b", "c", "d")), id = factor(1:18))
  k$n <- stats::rpois(nrow(k), exp(1 + stats::rnorm(18, 0, 0.5)[k$id] + stats::rnorm(72, 0, 0.7)[interaction(k$id, k$cond)]))
  k$pick <- sample(c("left", "middle", "right"), nrow(k), TRUE)
  # 16 participants are enough for 3 random coefficients, but not for 4.
  part <- subset(k, cond != "d" & as.integer(id) < 17)
  results <- function(data, ...) {
    f <- suppressMessages(fit_recommended(data, predictors = "cond", cluster = "id", contrasts = FALSE, verbose = FALSE, ...))
    f[c("random", "anova", "methods")]
  }
  count <- results(part, outcome = "n", outcome_type = "count")
  expect_identical(count$random, "(1 + cond | id)")
  expect_equal(count, results(droplevels(part), outcome = "n", outcome_type = "count"))
  part$n[5] <- NA
  expect_identical(
    recommend_test(part, "n", "cond", cluster = "id", outcome_type = "count")$random$term, "(1 + cond | id)"
  )
  # table() counted the participants without data: "7 of 20 levels of `id`".
  part <- subset(k, trial == 1 & as.integer(id) < 9)
  choice <- expect_no_warning(results(part, outcome = "pick"))
  expect_equal(choice, results(droplevels(part), outcome = "pick"))
})


test_that("correlated slopes of a count need five clusters per random coefficient", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  counts <- function(n) {
    set.seed(1)
    d <- expand.grid(trial = 1:3, cond = factor(c("a", "b", "c", "d")), `P ID` = seq_len(n))
    slopes <- matrix(stats::rnorm(4 * n, 0, 0.6), n)
    d$k <- stats::rpois(nrow(d), exp(1 + stats::rnorm(n, 0, 0.6)[d$`P ID`] + slopes[cbind(d$`P ID`, as.integer(d$cond))]))
    d$x <- d$k + stats::rnorm(nrow(d))
    d
  }
  recommended <- function(n, ...) recommend_test(counts(n), ..., cluster = "P ID")
  few <- recommended(19, "k", "cond", outcome_type = "count")
  expect_identical(few$random$term, "(1 | `P ID`) + (1 | `P ID`:cond)")
  expect_match(few$fit_call, "k ~ cond + (1 | `P ID`) + (1 | `P ID`:cond)", fixed = TRUE)
  expect_match(few$methods_text, "as uncorrelated variance components, `(1 | P ID) + (1 | P ID:cond)` (Barr et al., 2013; Scandola & Tidoni, 2024)", fixed = TRUE)
  expect_identical(recommended(20, "k", "cond", outcome_type = "count")$random$term, "(1 + cond | `P ID`)")
  # The tests of a linear mixed model have a correction for few clusters.
  expect_identical(recommended(12, "x", "cond", outcome_type = "continuous")$random$term, "(1 + cond | `P ID`)")

  fit <- suppressMessages(fit_recommended(counts(12), "k", "cond", cluster = "P ID", outcome_type = "count", contrasts = FALSE, verbose = FALSE))
  expect_identical(fit$random_effects_steps$step, "uncorrelated components")
  expect_identical(fit$random, "(1 | `P ID`) + (1 | `P ID`:cond)")
  expect_match(fit$methods, "Correlated slopes need at least five levels of `P ID` per random coefficient.", fixed = TRUE)
})

test_that("the legacy reduction checks over-dispersion with random intercepts", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  # Poisson counts. The effect of the condition differs between participants.
  set.seed(3)
  d <- expand.grid(trial = 1:4, cond = factor(c("a", "b", "c")), id = 1:16)
  slopes <- stats::rnorm(16, 0, 0.4) + matrix(stats::rnorm(48, 0, 0.7), 16)
  d$k <- stats::rpois(nrow(d), exp(1 + slopes[cbind(d$id, as.integer(d$cond))]))
  fit <- function(...) suppressWarnings(suppressMessages(fit_recommended(d, "k", "cond", cluster = "id", outcome_type = "count", contrasts = FALSE, verbose = FALSE, ...)))
  expect_identical(fit()[c("engine", "random")], list(engine = "glmer", random = "(1 + cond | id)"))
  # Version 0.3.2 has this result. The random slopes of this model converge on some platforms.
  expect_identical(fit(re_reduction = "legacy")$engine, "glmmtmb")
})

test_that("ordinal and negative-binomial models keep the variation between conditions", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("emmeans")
  skip_if_not_installed("performance")
  # The effect of `a` differs between participants. With correlated slopes, both
  # models fail. The rule of 0.3.2 then ignored the slopes, so that the test of `a`
  # had too small an error term. Three levels need 15 participants for correlated slopes.
  fit <- function(...) suppressWarnings(suppressMessages(fit_recommended(..., cluster = "id", verbose = FALSE)))
  check <- function(d, y, type, steps) {
    legacy <- fit(d, y, "a", outcome_type = type, re_reduction = "legacy", contrasts = FALSE)
    f <- fit(d, y, "a", outcome_type = type)
    expect_identical(legacy$random, "(1 | id)")
    expect_identical(f$random_effects_steps$random, steps)
    expect_identical(f$random, "(1 | id) + (1 | id:a)")
    expect_gt(f$anova$p, 3 * legacy$anova$p)
    if (length(steps) > 1L) expect_match(f$methods, "below 0.01 on the scale of the linear predictor", fixed = TRUE)
    expect_match(f$text, "12 levels of \\textit{id}", fixed = TRUE, all = FALSE)
    expect_no_match(f$text, "levels of \\textit{a}", fixed = TRUE)
    # The contrasts belong to the same model.
    model <- suppressWarnings(eval(str2lang(sub("your_data", "d", f$recommendation$fit_call, fixed = TRUE))))
    ref <- as.data.frame(graphics::pairs(emmeans::emmeans(model, ~a), adjust = "none"))
    expect_equal(abs(f$contrasts$statistic), abs(ref$z.ratio), tolerance = 1e-3)
  }

  if (requireNamespace("ordinal", quietly = TRUE)) {
    set.seed(2)
    d <- expand.grid(trial = 1:5, a = c("a1", "a2"), id = 1:12)
    eta <- stats::rnorm(12)[d$id] + stats::rnorm(24)[interaction(d$id, d$a)]
    d$id <- factor(d$id)
    d$y <- cut(eta + stats::rlogis(120), c(-Inf, -1, 0, 1, Inf), labels = 1:4, ordered_result = TRUE)
    check(d, "y", "ordinal", c("(1 + a | id)", "(1 | id) + (1 | id:a)"))
  }
  if (requireNamespace("glmmTMB", quietly = TRUE)) {
    set.seed(2)
    d <- expand.grid(trial = 1:4, a = c("a1", "a2", "a3"), id = 1:12)
    eta <- stats::rnorm(12)[d$id] + stats::rnorm(36)[interaction(d$id, d$a)]
    d$id <- factor(d$id)
    d$n <- stats::rnbinom(144, mu = exp(1.5 + 0.6 * eta), size = 2)
    check(d, "n", "count", "(1 | id) + (1 | id:a)")
  }
})

test_that("omnibus_test = 'LRT' gives Type III likelihood-ratio tests (C8)", {
  skip_on_cran() # slow
  skip_if_not_installed("lme4")
  skip_if_not_installed("afex")
  skip_if_not_installed("ordinal")
  skip_if_not_installed("emmeans")
  N <- 20
  set.seed(1)
  d <- expand.grid(trial = 1:3, id = factor(1:N), A = factor(c("a1", "a2")), B = factor(c("b1", "b2", "b3")))
  u0 <- stats::rnorm(N)
  d$z <- stats::rbinom(nrow(d), 1, stats::plogis(u0[d$id] + 0.5 * (d$A == "a2")))
  fw <- suppressWarnings(suppressMessages(fit_recommended(d, "z", c("A", "B"), cluster = "id",
    verbose = FALSE, contrasts = FALSE, random_slopes = character(0))))
  fl <- suppressWarnings(suppressMessages(fit_recommended(d, "z", c("A", "B"), cluster = "id",
    verbose = FALSE, contrasts = FALSE, random_slopes = character(0), omnibus_test = "LRT")))
  expect_identical(unique(fw$anova$method), "Wald")
  expect_identical(unique(fl$anova$method), "LRT")
  ref <- suppressMessages(afex::mixed(z ~ A * B + (1 | id), d,
    family = stats::binomial(), method = "LRT", type = 3, progress = FALSE, nAGQ = 20
  ))$anova_table
  expect_equal(fl$anova$statistic, ref$Chisq, tolerance = 1e-4)
  expect_equal(fl$anova$df1, ref[["Chi Df"]])
  expect_equal(fl$anova$p, ref[["Pr(>Chisq)"]], tolerance = 1e-4)
  expect_match(fl$methods, "The omnibus tests are likelihood-ratio tests", fixed = TRUE)
  expect_match(fl$text[1], "Type III likelihood-ratio", fixed = TRUE)
  expect_null(fl$separation)

  # Other models: twice the difference in log-likelihood without the columns of a term
  check <- function(f, loglik) {
    x <- stats::model.matrix(~ A * B, d, contrasts.arg = list(A = "contr.sum", B = "contr.sum"))
    term <- attr(x, "assign")
    ref <- vapply(1:3, function(k) 2 * (loglik(x[, term > 0]) - loglik(x[, term > 0 & term != k])), numeric(1))
    expect_identical(unique(f$anova$method), "LRT")
    expect_equal(f$anova$statistic, ref, tolerance = 1e-3)
    expect_equal(f$anova$df1, c(1, 2, 2))
  }
  set.seed(2)
  d$r <- ordered(sample(1:5, nrow(d), TRUE) + as.integer(d$A == "a2"))
  cl <- suppressWarnings(suppressMessages(fit_recommended(d, "r", c("A", "B"), cluster = "id",
    verbose = FALSE, contrasts = FALSE, outcome_type = "ordinal", random_slopes = character(0),
    omnibus_test = "LRT")))
  check(cl, function(x) as.numeric(stats::logLik(ordinal::clmm(r ~ x + (1 | id), data = d, nAGQ = 20))))
  cl <- fit_recommended(d, "r", c("A", "B"), verbose = FALSE, contrasts = FALSE, outcome_type = "ordinal", omnibus_test = "LRT")
  check(cl, function(x) as.numeric(stats::logLik(ordinal::clm(r ~ x, data = d))))
  d$k <- stats::rpois(nrow(d), 2)
  po <- fit_recommended(d, "k", c("A", "B"), verbose = FALSE, contrasts = FALSE, outcome_type = "count", omnibus_test = "LRT")
  check(po, function(x) as.numeric(stats::logLik(stats::glm(k ~ x, stats::poisson(), d))))
})


test_that("equivalence_bounds add TOST results next to the contrasts (C10)", {
  skip_if_not_installed("TOSTER")
  skip_if_not_installed("emmeans")
  skip_if_not_installed("lme4")
  # two groups, Welch route: TOSTER::t_TOST
  set.seed(4)
  d <- data.frame(g = factor(rep(c("A", "B"), c(30, 20))), y = c(rnorm(30, 0, 1), rnorm(20, 0.05, 2)))
  f <- fit_recommended(d, "y", "g", verbose = FALSE, equivalence_bounds = 1)
  ref <- TOSTER::t_TOST(y ~ g, data = d, eqb = c(-1, 1), var.equal = FALSE, paired = FALSE)
  expect_equal(f$equivalence$p.value, max(ref$TOST$p.value[-1]))
  expect_equal(f$equivalence$estimate, unname(ref$effsize$estimate[[1]]))
  expect_true(any(grepl("equivalence", f$text)))
  expect_match(f$methods, "TOST", fixed = TRUE)
  # asymmetric bounds are fine with TOSTER
  fa <- fit_recommended(d, "y", "g", verbose = FALSE, equivalence_bounds = c(-0.5, 1.5))
  refa <- TOSTER::t_TOST(y ~ g, data = d, eqb = c(-0.5, 1.5), var.equal = FALSE, paired = FALSE)
  expect_equal(fa$equivalence$p.value, max(refa$TOST$p.value[-1]))
  # Wilcoxon route (pretest)
  fw <- suppressWarnings(fit_recommended(d, "y", "g", verbose = FALSE, selection = "pretest",
    equivalence_bounds = 1))
  if (identical(fw$model_function, "stats::wilcox.test")) {
    refw <- TOSTER::wilcox_TOST(y ~ g, data = d, eqb = c(-1, 1))
    expect_equal(fw$equivalence$p.value, max(refw$TOST$p.value[-1]))
  }

  # emmeans contrasts: emmeans::test(side = "equivalence") with the same adjustment
  set.seed(6)
  w <- expand.grid(id = factor(1:15), cond = factor(c("A", "B", "C")))
  w$y <- rnorm(nrow(w)) + rnorm(15)[w$id]
  fe <- suppressWarnings(fit_recommended(w, "y", "cond", cluster = "id", verbose = FALSE,
    equivalence_bounds = 0.8, adjust = "holm"))
  em <- emmeans::emmeans(fe$model, ~ cond, model = "multivariate")
  tt <- as.data.frame(emmeans::test(emmeans::contrast(em, "pairwise", adjust = "holm"),
    delta = 0.8, side = "equivalence", adjust = "holm"))
  expect_equal(fe$equivalence$p.value, tt$p.value)
  expect_equal(fe$equivalence$estimate, tt$estimate)
  expect_error(fit_recommended(w, "y", "cond", cluster = "id", verbose = FALSE,
    equivalence_bounds = c(-0.5, 1)), "symmetric")
  expect_error(fit_recommended(w, "y", "cond", cluster = "id", verbose = FALSE,
    equivalence_bounds = -1), "positive")
})

test_that("mixed designs use a split-plot repeated-measures ANOVA (C3)", {
  skip_on_cran() # slow
  skip_if_not_installed("afex")
  skip_if_not_installed("emmeans")
  set.seed(42)
  n <- 20
  S <- matrix(c(1, .8, .2, .8, 1, .5, .2, .5, 1), 3) * 4
  Y <- matrix(stats::rnorm(n * 3), n) %*% chol(S) + rep(c(0, .5, 1), each = n)
  d <- data.frame(
    id = factor(rep(1:n, 3)), grp = factor(rep(rep(c("ctrl", "trt"), each = n / 2), 3)),
    cond = factor(rep(c("a", "b", "c"), each = n)), y = as.vector(Y)
  )
  d$y <- d$y + ifelse(d$grp == "trt", 1, 0)

  rec <- recommend_test(d, "y", c("grp", "cond"), cluster = "id", outcome_type = "continuous")
  expect_identical(rec$model_function, "afex::aov_car")
  expect_identical(rec$rm_design$within, "cond")
  expect_identical(rec$rm_design$between, "grp")
  expect_match(rec$fit_call, "Error(id/(cond))", fixed = TRUE)

  fr <- suppressMessages(fit_recommended(d, "y", c("grp", "cond"), cluster = "id",
    outcome_type = "continuous", verbose = FALSE))
  expect_identical(fr$engine, "afex_rm")
  ref <- suppressMessages(afex::aov_car(y ~ grp * cond + Error(id / cond), d,
    anova_table = list(correction = "GG", es = "ges")))$anova_table
  expect_equal(fr$anova$statistic, ref$F, ignore_attr = TRUE)
  expect_equal(fr$anova$df1, ref$`num Df`, ignore_attr = TRUE)
  expect_equal(fr$anova$df2, ref$`den Df`, ignore_attr = TRUE)
  expect_equal(fr$anova$p, ref$`Pr(>F)`, ignore_attr = TRUE)
  # The between-subjects term is an ordinary F test: no epsilon, integer df.
  expect_true(is.na(fr$anova$epsilon[fr$anova$term == "grp"]))
  txt <- paste(fr$text, collapse = " ")
  expect_match(txt, "mixed-design ANOVA (between-subjects: \\textit{grp}; within-subjects: \\textit{cond})", fixed = TRUE)
  expect_match(txt, "\\F{1}{18}{", fixed = TRUE)
  expect_false(grepl("grp} on y was [a-z ]*significant \\([^)]*approximate", txt))
  expect_true(all(c("grp", "cond") %in% fr$contrasts$term))
  # Pairwise contrasts are written out (multivariate emmeans, Holm-adjusted).
  expect_match(txt, "The contrast \\textit{a} vs.\\ \\textit{b} of \\textit{cond}", fixed = TRUE)

  # A random intercept is still available.
  fl <- suppressMessages(fit_recommended(d, "y", c("grp", "cond"), cluster = "id",
    outcome_type = "continuous", rm_method = "lmm", verbose = FALSE))
  expect_false(identical(fl$engine, "afex_rm"))
})

test_that("ART in mixed designs uses Error() strata for the within factors only (C3)", {
  skip_if_not_installed("ARTool")
  set.seed(7)
  n <- 20
  d <- expand.grid(id = factor(1:n), cond = factor(c("a", "b", "c")))
  d$grp <- factor(ifelse(as.integer(d$id) <= n / 2, "ctrl", "trt"))
  d$y <- exp(rnorm(nrow(d), as.integer(d$cond) / 2 + (d$grp == "trt"), 1.2))
  fa <- suppressMessages(fit_recommended(d, "y", c("grp", "cond"), cluster = "id",
    outcome_type = "continuous", selection = "pretest", verbose = FALSE))
  skip_if_not(identical(fa$engine, "art"), "pretest routing did not choose ART")
  ref <- as.data.frame(anova(ARTool::art(y ~ grp * cond + Error(id / cond), d)))
  expect_equal(fa$anova$statistic, ref$`F value`, ignore_attr = TRUE)
  expect_equal(fa$anova$df2, ref$Df.res, ignore_attr = TRUE)
  expect_match(fa$text[1], "\\texttt{Error(id/(cond))}", fixed = TRUE)
})

test_that("repeated-measures ANOVA writes simple effects, not flagged marginal contrasts (C3, B5)", {
  skip_if_not_installed("afex")
  skip_if_not_installed("emmeans")
  set.seed(4)
  d <- expand.grid(id = factor(1:24), a = factor(c("a1", "a2")), b = factor(c("b1", "b2")))
  d$y <- rnorm(nrow(d)) + rnorm(24)[d$id] +
    ifelse(d$a == "a1", 1, -1) * ifelse(d$b == "b1", 2, -2)
  f <- suppressMessages(fit_recommended(d, "y", c("a", "b"), cluster = "id", verbose = FALSE))
  expect_identical(f$engine, "afex_rm")
  expect_true(any(!is.na(f$contrasts$note)))
  expect_true(any(grepl("of \\textit{a} (at b = b1)", f$text, fixed = TRUE)))
  expect_false(any(grepl("vs.\\ \\textit{a2} of \\textit{a} on", f$text, fixed = TRUE)))
})

test_that(".rm_design detects complete split-plot designs and when strata matter", {
  rmd <- function(d, preds) {
    recommend_test(d, "y", preds, cluster = "id", outcome_type = "continuous")$rm_design
  }
  set.seed(1)
  d <- expand.grid(id = factor(1:12), w = factor(c("a", "b")), v = factor(c("x", "y")))
  d$g <- factor(ifelse(as.integer(d$id) <= 6, "g1", "g2"))
  d$y <- rnorm(nrow(d))
  # One within factor with two levels: nothing to correct, a random intercept is exact.
  one <- d[d$v == "x", ]
  r1 <- rmd(one, "w")
  expect_true(r1$complete)
  expect_false(r1$needs_strata)
  # Two within factors: a random intercept would pool their error strata.
  expect_true(rmd(d, c("w", "v"))$needs_strata)
  # Mixed design with two two-level within factors.
  r3 <- rmd(d, c("g", "w", "v"))
  expect_true(r3$complete && r3$needs_strata)
  expect_identical(r3$between, "g")
  # A between group with a single participant is not analysable as split-plot.
  d1 <- d
  d1$g <- factor(ifelse(as.integer(d1$id) == 1, "g1", "g2"))
  expect_false(rmd(d1, c("g", "w", "v"))$complete)
  # Replicated trials per cell: not one value per cell.
  expect_false(rmd(rbind(d, d), c("g", "w", "v"))$complete)
})

test_that("ART fits write ART-C contrast sentences with rank-biserial r", {
  skip_if_not_installed("ARTool")
  skip_if_not_installed("effectsize")
  set.seed(7)
  n <- 20
  d <- expand.grid(id = factor(1:n), cond = factor(c("a", "b", "c")))
  d$grp <- factor(ifelse(as.integer(d$id) <= n / 2, "ctrl", "trt"))
  d$y <- exp(rnorm(nrow(d), as.integer(d$cond) / 2 + (d$grp == "trt"), 1.2))
  fa <- suppressMessages(fit_recommended(d, "y", c("grp", "cond"), cluster = "id",
    outcome_type = "continuous", selection = "pretest", verbose = FALSE))
  skip_if_not(identical(fa$engine, "art"), "pretest routing did not choose ART")
  con <- fa$contrasts
  expect_true(all(con$scale == "aligned ranks"))
  # Between-subjects factor: independent groups on per-participant means.
  pm <- stats::aggregate(y ~ id + grp, d, mean)
  ref_b <- as.data.frame(effectsize::rank_biserial(y ~ grp, data = pm))
  rb <- con[con$term == "grp", ]
  expect_equal(rb$r_rb, ref_b$r_rank_biserial, tolerance = 1e-8)
  expect_equal(c(rb$r_rb_low, rb$r_rb_high), c(ref_b$CI_low, ref_b$CI_high), tolerance = 1e-8)
  # Within-subjects factor: matched pairs on per-participant means.
  w <- stats::aggregate(y ~ id + cond, d, mean)
  ref_w <- as.data.frame(effectsize::rank_biserial(w$y[w$cond == "a"], w$y[w$cond == "b"], paired = TRUE))
  rw <- con[con$term == "cond" & con$contrast == "a - b", ]
  expect_equal(abs(rw$r_rb), abs(ref_w$r_rank_biserial), tolerance = 1e-8)
  expect_identical(sign(rw$r_rb), sign(rw$statistic))
  txt <- paste(fa$text, collapse = " ")
  expect_match(txt, "The ART-C contrast \\textit{ctrl} vs.\\ \\textit{trt} of \\textit{grp}", fixed = TRUE)
  expect_match(txt, "$r_{rb}$ = ", fixed = TRUE)
  # No estimate on the aligned-rank scale is printed.
  expect_false(grepl("ART-C contrast[^.]*\\$b = ", txt))
})

test_that("ANOVA fits write emmeans contrast sentences and name the CI adjustment", {
  skip_if_not_installed("emmeans")
  set.seed(3)
  b <- data.frame(g = factor(rep(c("A", "B", "C"), each = 15)))
  b$v <- rnorm(45, rep(c(0, .8, 1.6), each = 15))
  fb <- suppressMessages(fit_recommended(b, "v", "g", outcome_type = "continuous",
    selection = "pretest", verbose = FALSE))
  skip_if_not(identical(fb$engine, "aov"), "pretest routing did not choose aov")
  ref <- as.data.frame(summary(emmeans::contrast(emmeans::emmeans(stats::aov(v ~ g, b), "g"),
    "pairwise", adjust = "holm"), infer = c(TRUE, TRUE)))
  expect_equal(fb$contrasts$estimate, ref$estimate, tolerance = 1e-8)
  expect_identical(unique(fb$contrasts$ci_adjust), "bonferroni")
  txt <- paste(fb$text, collapse = " ")
  expect_match(txt, "The contrast \\textit{A} vs.\\ \\textit{B} of \\textit{g} on v", fixed = TRUE)
  expect_match(txt, "Bonferroni-adjusted 95\\% CI", fixed = TRUE)
  ft <- suppressMessages(fit_recommended(b, "v", "g", outcome_type = "continuous",
    selection = "pretest", adjust = "tukey", verbose = FALSE))
  expect_match(paste(ft$text, collapse = " "), "Tukey-adjusted 95\\% CI", fixed = TRUE)
})

test_that("ART-C simple effects of an Error() strata fit use the random-intercept ART model; main effects keep the strata", {
  skip_on_cran() # slow
  skip_if_not_installed("ARTool")
  set.seed(11)
  d <- expand.grid(id = factor(1:24), a = factor(c("a1", "a2")), b = factor(c("b1", "b2")))
  d$y <- exp(rnorm(nrow(d), ifelse(d$a == "a1", 1, -1) * ifelse(d$b == "b1", 1, -1) + rnorm(24)[d$id], 1))
  f <- suppressMessages(fit_recommended(d, "y", c("a", "b"), cluster = "id",
    outcome_type = "continuous", selection = "pretest", verbose = FALSE))
  skip_if_not(identical(f$engine, "art"), "pretest routing did not choose ART")
  ref <- as.data.frame(summary(ARTool::art.con(ARTool::art(y ~ a * b + (1 | id), d), "a:b", adjust = "none")))
  row <- f$contrasts[f$contrasts$term == "a | b" & f$contrasts$by == "b = b1", ]
  expect_equal(row$statistic, ref$t.ratio[ref$contrast == "a1,b1 - a2,b1"], tolerance = 1e-6)
  # The direction agrees with the raw data (a1 > a2 at b1).
  expect_gt(row$statistic, 0)
  expect_gt(row$r_rb, 0)
  expect_match(f$methods, "simple-effect ART-C contrasts were computed on an aligned rank transform with a random intercept for `id`", fixed = TRUE)
  # Main-effect contrasts use the error strata of the omnibus model.
  ref_main <- as.data.frame(summary(suppressWarnings(ARTool::art.con(
    ARTool::art(y ~ a * b + Error(id / (a * b)), d), "a", adjust = "none"))))
  expect_equal(f$contrasts$statistic[f$contrasts$term == "a"], ref_main$t.ratio, tolerance = 1e-6)

  # 2 x 3: ART-C cell contrasts on the strata model fail with ARTool <= 0.11.2.
  d3 <- expand.grid(id = factor(1:24), a = factor(c("a1", "a2")), b = factor(c("b1", "b2", "b3")))
  d3$y <- exp(rnorm(nrow(d3), ifelse(d3$a == "a1", 1, -1) * (as.integer(d3$b) - 2) + rnorm(24)[d3$id], 1))
  f3 <- suppressMessages(fit_recommended(d3, "y", c("a", "b"), cluster = "id",
    outcome_type = "continuous", selection = "pretest", verbose = FALSE))
  skip_if_not(identical(f3$engine, "art"), "pretest routing did not choose ART")
  expect_true(any(grepl(" | ", f3$contrasts$term, fixed = TRUE)))
  expect_false(any(grepl("could not be computed", f3$warnings)))
})

test_that("predictors whose effects cannot be separated are named", {
  # The fitting functions dropped one of them, so its test was missing without a word.
  set.seed(12)
  d <- expand.grid(rep = 1:2, ui = factor(c("a", "b", "c")), id = factor(1:12))
  d$age <- round(stats::rnorm(12, 28, 5))[d$id]
  d$`birth year` <- 2024 - d$age
  d$code <- as.integer(d$ui)^2
  d$dose <- ifelse(d$ui == "a", 0, seq_len(nrow(d)) %% 9)
  d$y <- stats::rnorm(12, 0, 0.5)[d$id] + stats::rnorm(nrow(d))
  d$hit <- stats::rbinom(nrow(d), 1, 0.5)
  fit <- function(predictors, ..., outcome = "y") {
    fit_recommended(d, outcome, predictors, ..., factors = "ui", random_slopes = character(0), verbose = FALSE)
  }
  pair <- "The effects of `age` and `birth year` cannot be separated"
  expect_error(fit(c("ui", "age", "birth year"), cluster = "id", interaction = FALSE), pair, fixed = TRUE)
  expect_error(fit(c("ui", "age", "birth year"), interaction = FALSE), pair, fixed = TRUE)
  expect_error(fit(c("ui", "age", "birth year"), cluster = "id", interaction = FALSE, outcome = "hit"), pair, fixed = TRUE)
  expect_error(fit(c("ui", "code"), interaction = FALSE), "Leave one of them out of `predictors`", fixed = TRUE)
  # The dose does not vary in one condition, so only the interaction cannot be estimated.
  expect_error(fit(c("ui", "dose")), "`ui`, `dose`, and `ui:dose` cannot be separated.*Use `interaction = FALSE`")
  skip_if_not_installed("emmeans")
  expect_identical(fit(c("ui", "dose"), interaction = FALSE)$anova$term, c("ui", "dose"))
})

test_that("a repeated-measures contrast has no test when the difference does not vary", {
  # A rounding error in place of the standard error gave t(11) = -7800463371553960, p < .001.
  skip_if_not_installed("afex")
  skip_if_not_installed("emmeans")
  set.seed(1)
  d <- data.frame(id = rep(1:12, 3), g = rep(c("a", "b", "c"), each = 12))
  d$y <- c(rep(0:1, each = 12), stats::rnorm(12, 1))
  expect_warning(
    f <- fit_recommended(d, "y", "g", cluster = "id", outcome_type = "continuous", verbose = FALSE),
    "There is no test for a - b: the difference is the same for all participants."
  )
  p <- stats::p.adjust(vapply(c("a", "b"), function(l) {
    stats::t.test(d$y[d$g == l], d$y[d$g == "c"], paired = TRUE)$p.value
  }, numeric(1)), "holm")
  expect_equal(f$contrasts$p.value, c(NA, unname(p)))
  expect_match(f$text, "could not be assessed, because the difference does not vary ($b = -1.00$).", fixed = TRUE, all = FALSE)
})

test_that("comparisons of groups without variance are p = 1 or have no test", {
  # Two groups with the same value: t.test() stops, and Holm's method knew only two comparisons.
  set.seed(1)
  d <- data.frame(g = factor(rep(c("A", "B", "C"), each = 12)), y = c(rep(0, 24), stats::rnorm(12, 2.5, 2)))
  f <- fit_recommended(d, "y", "g", outcome_type = "continuous", verbose = FALSE)
  p <- stats::t.test(d$y[d$g == "C"], d$y[d$g == "A"])$p.value
  expect_equal(f$contrasts$p.value, c(1, 3 * p, 3 * p), tolerance = 1e-4)

  # HC3: the comparison of two constant cells with different values depended on the tiny variance.
  skip_if_not_installed("emmeans")
  d <- expand.grid(rep = 1:12, ui = c("menu", "voice"), grp = c("novice", "expert"))
  d$y <- 5 + stats::rnorm(48)
  voice <- d$ui == "voice"
  d$y[voice] <- c(4, 2)[d$grp[voice]]
  expect_warning(
    f <- fit_recommended(d, "y", c("ui", "grp"), outcome_type = "continuous", verbose = FALSE),
    "There is no test for novice - expert (ui = voice)", fixed = TRUE
  )
  expect_identical(which(is.na(f$contrasts$p.value)), which(f$contrasts$by == "ui = voice"))
  expect_match(f$warnings, "There is no test for novice - expert", all = FALSE)
  expect_match(f$text, "of \\textit{grp} (at ui = voice) on y could not be assessed", fixed = TRUE, all = FALSE)
  expect_false(anyNA(f$anova$p))
  # The whole comparison of two conditions, and with it the main effect
  d$ui <- factor(rep(c("menu", "voice", "gaze"), 16))
  d$y[d$ui == "voice"] <- c(4, 2)[d$grp[d$ui == "voice"]]
  d$y[d$ui == "gaze"] <- c(3, 1.5)[d$grp[d$ui == "gaze"]]
  d$y[d$ui == "menu"] <- 5 + stats::rnorm(16)
  expect_error(fit_recommended(d, "y", c("ui", "grp"), outcome_type = "continuous", verbose = FALSE), "The test of `ui` and `ui:grp` is not defined")
  f <- fit_recommended(d, "y", c("ui", "grp"), interaction = FALSE, outcome_type = "continuous", verbose = FALSE)
  expect_false(anyNA(f$anova$p))
})

test_that("time differences and dates give the results of numbers", {
  skip_on_cran() # slow
  skip_if_not_installed("emmeans")
  skip_if_not_installed("parameters")
  set.seed(3)
  d <- data.frame(g = rep(c("A", "B"), 30), x = round(stats::rnorm(60, 30, 8)))
  d$y <- 20 + 0.3 * d$x + 3 * (d$g == "B") + stats::rnorm(60, sd = 4)
  fit <- function(...) suppressMessages(fit_recommended(transform(d, ...), "y", c("g", "x"), verbose = FALSE))
  ref <- fit()$anova
  start <- as.POSIXct("2026-01-05 10:00", tz = "UTC")
  expect_equal(fit(y = as.difftime(y, units = "secs"))$anova, ref)
  # A time stamp lost its test, and a date gave the warning "NaNs produced".
  expect_no_warning(date <- fit(x = as.Date("2026-01-01") + x))
  expect_equal(date$anova, ref)
  expect_equal(fit(x = start + x)$anova, ref)
  expect_message(
    fit_recommended(transform(d, x = as.Date("2026-01-01") + x - min(x)), "y", c("g", "x")),
    "`x` is used as the number of days since 2026-01-01.", fixed = TRUE
  )
  expect_identical(classify_outcome(as.difftime(c(5, 12, 0, 30), units = "secs")), "continuous")
})

test_that("the options of R and 'afex' do not change the results", {
  skip_on_cran() # slow
  skip_if_not_installed("afex")
  skip_if_not_installed("emmeans")
  set.seed(3)
  d <- expand.grid(id = factor(1:15), cond = factor(c("A", "B", "C")))
  d$g <- factor(ifelse(as.integer(d$id) <= 5, "g1", "g2"))
  d$y <- 20 + 2 * stats::rnorm(15)[d$id] + c(0, 1, 2)[d$cond] * (d$g == "g2") + stats::rnorm(45)
  fit <- function() {
    f <- suppressMessages(fit_recommended(d, "y", c("cond", "g"), "id", outcome_type = "continuous", verbose = FALSE))
    list(f$text, f$anova)
  }
  ref <- fit()
  # The text says Type III, and the tests were those of Type II.
  withr::with_options(list(afex.type = 2, afex.return_aov = "nice"), expect_equal(fit(), ref))
  withr::with_options(list(OutDec = ",", digits = 3), expect_equal(fit(), ref))
})
