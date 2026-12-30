# The post hoc contrasts of fit_recommended(): which levels are compared, how
# they are named, and what is written into the manuscript.

quiet_fit <- function(...) suppressWarnings(suppressMessages(fit_recommended(..., verbose = FALSE)))

# Two within-subject factors with a clear interaction, one value per cell.
within_2x2 <- function(a = c("a1", "a2"), b = c("b1", "b2"), names = c("a", "b")) {
  set.seed(1)
  d <- expand.grid(id = factor(1:16), a = c("a1", "a2"), b = c("b1", "b2"))
  d$y <- stats::rnorm(64) + 1.2 * (d$a == "a2") * (d$b == "b2") + stats::rnorm(16)[d$id]
  levels(d$a) <- a
  levels(d$b) <- b
  stats::setNames(d, c("id", names, "y"))
}

test_that("repeated-measures ANOVA contrasts keep the names of factors and levels", {
  skip_if_not_installed("afex")
  skip_if_not_installed("emmeans")
  plain <- quiet_fit(within_2x2(), "y", c("a", "b"), "id")
  vars <- c("Display Type", "Time-Pressure")
  named <- quiet_fit(within_2x2(c("Head-Up", "3 m"), c("low - slow", "high_fast"), vars), "y", vars, "id")

  expect_identical(named$engine, "afex_rm")
  expect_identical(named$contrasts$term[3:6], rep(paste(vars, "|", rev(vars)), each = 2))
  expect_identical(named$contrasts$by, c(
    NA, NA, "Time-Pressure = low - slow", "Time-Pressure = high_fast",
    "Display Type = Head-Up", "Display Type = 3 m"
  ))
  expect_identical(named$contrasts$contrast[1:2], c("Head-Up - 3 m", "low - slow - high_fast"))
  expect_identical(named$contrasts$level1[c(3, 5)], c("Head-Up", "low - slow"))
  expect_identical(named$contrasts$level2[c(3, 5)], c("3 m", "high_fast"))
  expect_equal(named$contrasts$p.value, plain$contrasts$p.value)
  expect_equal(named$contrasts$estimate, plain$contrasts$estimate)
  expect_match(named$text, "\\textit{Head-Up} vs.\\ \\textit{3 m} of \\textit{Display Type} (at Time-Pressure = low - slow)",
    fixed = TRUE, all = FALSE
  )
  expect_false(any(grepl("Head.Up|X3.m|Display.Type", gsub("Head-Up|Display Type", "", named$text))))
  expect_named(as.data.frame(named$emmeans[[3]])[1:2], vars)
  # The stored grid compares within the levels of the other factor.
  expect_equal(nrow(as.data.frame(graphics::pairs(named$emmeans[[3]]))), 2L)
})

test_that("levels with underscores do not collide in the repeated-measures ANOVA", {
  skip_if_not_installed("afex")
  skip_if_not_installed("emmeans")
  # Joined with "_", both x + y_z and x_y + z are "x_y_z"; afex stopped with
  # "object 'x_y_z.1' not found".
  plain <- quiet_fit(within_2x2(), "y", c("a", "b"), "id")
  clash <- quiet_fit(within_2x2(c("x", "x_y"), c("y_z", "z")), "y", c("a", "b"), "id")
  expect_equal(clash$anova$p, plain$anova$p)
  expect_identical(clash$contrasts$contrast[1:2], c("x - x_y", "y_z - z"))
})

test_that("equivalence tests of a repeated-measures ANOVA name the same contrasts", {
  skip_if_not_installed("afex")
  skip_if_not_installed("emmeans")
  vars <- c("Display Type", "b")
  f <- quiet_fit(within_2x2(names = vars), "y", vars, "id", equivalence_bounds = 0.6)
  key <- c("term", "by", "contrast", "level1", "level2", "estimate")
  expect_equal(f$equivalence[key], f$contrasts[key])
  eq <- grep("equivalence test", f$text, value = TRUE)
  # One sentence per non-significant simple effect; the marginal comparisons are
  # averaged over a significant interaction and are not written out.
  expect_length(eq, sum(is.na(f$contrasts$note) & f$contrasts$p.value >= 0.05))
  expect_match(eq, "(at b = b1)", fixed = TRUE, all = FALSE)
})

test_that("equivalence tests name the adjustment that emmeans applied", {
  skip_if_not_installed("afex")
  skip_if_not_installed("emmeans")
  set.seed(1)
  d <- expand.grid(id = 1:20, g = c("a", "b", "c"))
  d$y <- stats::rnorm(20)[d$id] + stats::rnorm(60)
  f <- quiet_fit(d, "y", "g", "id", adjust = "tukey", equivalence_bounds = 1)
  # emmeans has no Tukey adjustment for one-sided tests and uses Sidak.
  raw <- with(f$equivalence, pmax(
    stats::pt((estimate + 1) / SE, df, lower.tail = FALSE), stats::pt((estimate - 1) / SE, df)
  ))
  expect_equal(f$equivalence$p.value, 1 - (1 - raw)^3)
  expect_identical(unique(f$equivalence$adjust), "sidak")
  expect_identical(unique(f$contrasts$adjust), "tukey")
  expect_match(f$text, "equivalence .*Sidak-adjusted", all = FALSE)
  expect_match(f$methods, "Sidak-adjusted within the same families as the contrasts", fixed = TRUE)
})

test_that("a pair that cannot be tested for equivalence does not stop the analysis", {
  skip_if_not_installed("TOSTER")
  set.seed(1)
  d <- data.frame(g = rep(c("A", "B", "C"), each = 12), y = c(rep(1, 24), stats::rnorm(12, 1)))
  w <- testthat::capture_warnings(
    f <- suppressMessages(fit_recommended(d, "y", "g", equivalence_bounds = 1, verbose = FALSE))
  )
  expect_match(w, "The equivalence of A and B could not be tested", all = FALSE)
  expect_identical(is.na(f$equivalence$p.value), c(TRUE, FALSE, FALSE))
})

test_that("contrasts of a large linear mixed model keep Satterthwaite's degrees of freedom", {
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("emmeans")
  # emmeans uses z-tests beyond these numbers of rows (3000 by default).
  emmeans::emm_options(lmerTest.limit = 50, pbkrtest.limit = 50)
  on.exit(emmeans::emm_options(lmerTest.limit = 3000, pbkrtest.limit = 3000))
  set.seed(6)
  d <- expand.grid(id = factor(1:12), trial = 1:4, a = c("a1", "a2"))
  d$x <- stats::rnorm(nrow(d))
  d$y <- stats::rnorm(12)[d$id] + 0.4 * (d$a == "a2") + stats::rnorm(nrow(d))
  f <- quiet_fit(d, "y", c("a", "x"), "id", random_slopes = character(0))
  expect_identical(unique(f$anova$stat_name), "F")
  expect_true(all(is.finite(c(f$anova$df2, f$contrasts$df))))
  ref <- emmeans::emmeans(f$model, "a", lmer.df = "satterthwaite", lmerTest.limit = nrow(d))
  expect_equal(f$contrasts$p.value, as.data.frame(graphics::pairs(ref))$p.value)
})

test_that("simple effects averaged over a significant three-way interaction are flagged", {
  skip_if_not_installed("afex")
  skip_if_not_installed("emmeans")
  set.seed(6)
  d <- expand.grid(id = 1:20, a = c("a1", "a2"), b = c("b1", "b2"), c = c("c1", "c2"))
  d$y <- stats::rnorm(20)[d$id] + stats::rnorm(160, 0, 0.5) +
    1.5 * ifelse(d$c == "c2", 1, -0.6) * (d$a == "a2") * (d$b == "b2")
  f <- quiet_fit(d, "y", c("a", "b", "c"), "id")
  expect_true(all(f$anova$p[f$anova$term %in% c("a:b", "a:b:c")] < 0.05))
  flagged <- !is.na(f$contrasts$note)
  expect_identical(flagged, !grepl(",", f$contrasts$term, fixed = TRUE))
  expect_match(f$contrasts$note[f$contrasts$term == "a | b"], "a x b x c", fixed = TRUE)
  expect_false(any(grepl("(at b = b2)", f$text, fixed = TRUE)))
  expect_match(f$text, "(at b = b2, c = c2)", fixed = TRUE, all = FALSE)
  expect_match(f$methods, "within the levels of the other factors", fixed = TRUE)
})

test_that("a contrast without a p-value gets no equivalence sentence", {
  con <- data.frame(
    term = "g", by = NA_character_, contrast = c("A - B", "A - C"), level1 = "A", level2 = c("B", "C"),
    p.value = c(NA, 0.6), adjust = "holm", note = NA_character_
  )
  eq <- transform(con, lower = -1, upper = 1, p.value = c(NA, 0.01))
  txt <- colleyRstats:::.equivalence_sentences(eq, con, "y", 0.05, c(-1, 1))
  expect_length(txt, 1L)
  expect_match(txt, "\\textit{A} vs.\\ \\textit{C} showed equivalence", fixed = TRUE)
})

test_that("ART-C contrasts of hyphenated levels keep their names and effect sizes", {
  skip_if_not_installed("ARTool")
  skip_if_not_installed("emmeans")
  d <- within_2x2(c("Head-Up", "Baseline"), c("b, 1", "b = 2"))
  d$y <- exp(1.5 * d$y)
  f <- quiet_fit(d, "y", c("a", "b"), "id", selection = "pretest")
  expect_identical(f$engine, "art")
  # emmeans labels the first row "(Head-Up) - Baseline", which was split into a
  # level "(Head-Up)" that the data do not have.
  expect_identical(f$contrasts$contrast[[1]], "Head-Up - Baseline")
  expect_false(anyNA(f$contrasts$r_rb))
  m <- stats::aggregate(y ~ id + a, d, mean)
  ref <- effectsize::rank_biserial(m$y[m$a == "Head-Up"], m$y[m$a == "Baseline"], paired = TRUE)
  expect_equal(f$contrasts$r_rb[[1]], ref$r_rank_biserial)
})

test_that("ratio contrasts are written as the levels they compare", {
  skip_if_not_installed("emmeans")
  set.seed(4)
  d <- data.frame(g = rep(c("A", "B-1"), each = 40))
  d$n <- stats::rpois(80, ifelse(d$g == "A", 2, 5))
  f <- quiet_fit(d, "n", "g", outcome_type = "count")
  expect_identical(f$contrasts$contrast, "A / B-1")
  expect_match(f$text, "The contrast \\textit{A} vs.\\ \\textit{B-1} of \\textit{g} on n was significant ($IRR",
    fixed = TRUE, all = FALSE
  )
})

test_that("ratio contrasts keep the names of the levels they are conditioned on", {
  skip_if_not_installed("emmeans")
  set.seed(1)
  d <- expand.grid(rep = 1:40, a = c("a1", "a2"), pace = c("low - fast", "high"))
  d$n <- stats::rpois(160, ifelse(d$a == "a2" & d$pace == "high", 9, 3))
  f <- quiet_fit(d, "n", c("a", "pace"), outcome_type = "count")
  expect_identical(
    f$contrasts$by[f$contrasts$term == "a | pace"], c("pace = low - fast", "pace = high")
  )
})

welch_three_groups <- function() {
  set.seed(3)
  data.frame(
    g = rep(c("A", "B", "C"), each = 20),
    y = c(stats::rnorm(20), stats::rnorm(20, 1), stats::rnorm(20, 2, 3))
  )
}

test_that("Welch's ANOVA is followed up with pairwise Welch t-tests", {
  d <- welch_three_groups()
  f <- quiet_fit(d, "y", "g")
  expect_identical(f$model_function, "stats::oneway.test")
  tests <- lapply(list(c("A", "B"), c("A", "C"), c("B", "C")), function(p) {
    stats::t.test(d$y[d$g == p[[1]]], d$y[d$g == p[[2]]], conf.level = 1 - 0.05 / 3)
  })
  expect_identical(f$contrasts$contrast, c("A - B", "A - C", "B - C"))
  expect_equal(f$contrasts$statistic, vapply(tests, function(t) unname(t$statistic), numeric(1)))
  expect_equal(f$contrasts$df, vapply(tests, function(t) unname(t$parameter), numeric(1)))
  expect_equal(f$contrasts$lower.CL, vapply(tests, function(t) t$conf.int[[1]], numeric(1)))
  expect_equal(f$contrasts$p.value, stats::p.adjust(vapply(tests, function(t) t$p.value, numeric(1)), "holm"))
  expect_length(grep("^The contrast ", f$text), 3L)
  expect_match(f$text[[2]], "Bonferroni-adjusted 95\\% CI", fixed = TRUE)
  expect_match(f$methods, "(Welch's t-tests, `stats::t.test`) were Holm-adjusted", fixed = TRUE)

  none <- quiet_fit(d, "y", "g", adjust = "none")
  expect_equal(none$contrasts$lower.CL[[1]], stats::t.test(d$y[1:20], d$y[21:40])$conf.int[[1]])
  expect_match(none$methods, "were not adjusted for multiplicity", fixed = TRUE)
  expect_message(
    tukey <- suppressWarnings(fit_recommended(d, "y", "g", adjust = "tukey")),
    "the comparisons are Holm-adjusted"
  )
  expect_equal(tukey$contrasts, f$contrasts)
})

test_that("a two-group test is its own comparison and suggests no follow-up", {
  d <- subset(welch_three_groups(), g != "C")
  msg <- testthat::capture_messages(f <- suppressWarnings(fit_recommended(d, "y", "g")))
  expect_null(f$contrasts)
  expect_false(any(grepl("dunnTest|No pairwise", msg)))
})

test_that("equivalence bounds cover Welch's ANOVA with three groups", {
  skip_if_not_installed("TOSTER")
  d <- welch_three_groups()
  f <- quiet_fit(d, "y", "g", equivalence_bounds = c(-3, 4))
  raw <- vapply(list(c("A", "B"), c("A", "C"), c("B", "C")), function(p) {
    x <- d$y[d$g == p[[1]]]
    z <- d$y[d$g == p[[2]]]
    max(
      stats::t.test(x, z, mu = -3, alternative = "greater")$p.value,
      stats::t.test(x, z, mu = 4, alternative = "less")$p.value
    )
  }, numeric(1))
  expect_equal(f$equivalence$p.value, stats::p.adjust(raw, "holm"))
  expect_identical(f$equivalence$contrast, f$contrasts$contrast)
  expect_length(grep("equivalence test", f$text), sum(f$contrasts$p.value >= 0.05))
  expect_match(f$methods, "Holm-adjusted within the same families as the contrasts", fixed = TRUE)
})

test_that("Dunn's comparisons are written out and name their correction", {
  skip_if_not_installed("FSA")
  d <- welch_three_groups()
  d$g <- factor(d$g, labels = c("Hand-only", "Both", "None"))
  d$y <- exp(d$y)
  f <- quiet_fit(d, "y", "g", selection = "pretest", adjust = "hs")
  expect_identical(f$model_function, "stats::kruskal.test")
  expect_setequal(c(f$contrasts$level1, f$contrasts$level2), levels(d$g))
  dunn <- grep("^Dunn's test of", f$text, value = TRUE)
  expect_length(dunn, 3L)
  expect_match(dunn, "Holm-Sidak-adjusted", fixed = TRUE)
  expect_match(dunn, "\\textit{Hand-only}", fixed = TRUE, all = FALSE)
})

test_that("print() names the statistic of a Wilcoxon test", {
  set.seed(2)
  d <- data.frame(g = rep(c("A", "B"), each = 25), y = c(stats::rexp(25), stats::rexp(25) + 1.2))
  out <- utils::capture.output(print(quiet_fit(d, "y", "g", selection = "pretest")))
  expect_match(out, "W = ", fixed = TRUE, all = FALSE)
  expect_false(any(grepl("Chisq", out)))
})
