# Tests for the effect-size and reporter changes after 0.3.2
# (paired ART-C effect sizes, CIs, only_significant, Dunn guard, ...).

make_within <- function(n = 16, seed = 2) {
  set.seed(seed)
  long <- data.frame(
    id = factor(rep(seq_len(n), times = 3)),
    cond = factor(rep(c("A", "B", "C"), each = n))
  )
  subj <- stats::rnorm(n, 0, 3)
  long$y <- subj[long$id] + c(A = 0, B = 0.8, C = 1.6)[as.character(long$cond)] +
    stats::rnorm(3 * n, 0, 0.7)
  long
}

test_that("A1: ART-C effect size is matched-pairs when id is given", {
  skip_if_not_installed("ARTool")
  skip_if_not_installed("emmeans")
  skip_if_not_installed("lmerTest")
  long <- make_within()
  m <- suppressMessages(ARTool::art(y ~ cond + (1 | id), data = long))
  ac <- ARTool::art.con(m, "cond", adjust = "holm")

  # independent computation of the paired rank-biserial for C vs A
  wide <- stats::reshape(long, idvar = "id", timevar = "cond", direction = "wide")
  ref <- effectsize::rank_biserial(wide$y.C, wide$y.A, paired = TRUE)

  es <- colleyRstats:::.art_con_effect_size(long, "cond", "y", "C", "A", id = "id")
  expect_true(es$paired)
  expect_equal(es$r, abs(ref$r_rank_biserial), tolerance = 1e-8)
  # the interval refers to the magnitude: it brackets the estimate
  expect_lte(es$low, es$r)
  expect_gte(es$high, es$r)
  expect_equal(c(es$low, es$high), sort(c(ref$CI_low, ref$CI_high) * sign(ref$r_rank_biserial)),
               tolerance = 1e-8)

  es_unp <- colleyRstats:::.art_con_effect_size(long, "cond", "y", "C", "A", paired = FALSE)
  expect_false(es_unp$paired)
  expect_lt(es_unp$r, es$r)

  # repeated-measures model without id: informative error
  expect_error(reportArtCon(ac, long, iv = "cond", dv = "y"), "id")
  expect_error(reportArtConTable(ac, long, iv = "cond", dv = "y"), "id")
  # explicit unpaired choice is allowed
  expect_no_error(suppressMessages(reportArtCon(ac, long, iv = "cond", dv = "y", paired = FALSE)))
  out <- suppressMessages(reportArtCon(ac, long, iv = "cond", dv = "y", id = "id"))
  expect_match(paste(out, collapse = " "), "95\\\\% CI: \\[", fixed = FALSE)
})

test_that("A1: a between-subjects ART model needs no id", {
  skip_if_not_installed("ARTool")
  skip_if_not_installed("emmeans")
  set.seed(4)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), each = 15)))
  d$y <- stats::rnorm(45) + as.numeric(d$g)
  m <- ARTool::art(y ~ g, data = d)
  ac <- ARTool::art.con(m, "g", adjust = "holm")
  expect_no_error(suppressMessages(reportArtCon(ac, d, iv = "g", dv = "y")))
})

test_that("B3: post hoc reporters list non-significant comparisons by default", {
  skip_if_not_installed("FSA")
  d <- FSA::dunnTest(Sepal.Length ~ Species, data = iris, method = "holm")
  iris2 <- iris[iris$Species != "virginica" | iris$Sepal.Length < 6.5, ]
  d2 <- FSA::dunnTest(Sepal.Length ~ Species, data = iris2, method = "holm")
  all_txt <- suppressMessages(reportDunnTest(d, iris, iv = "Species", dv = "Sepal.Length"))
  sig_txt <- suppressMessages(reportDunnTest(d, iris, iv = "Species", dv = "Sepal.Length",
                                             only_significant = TRUE))
  expect_identical(all_txt, sig_txt) # all three comparisons are significant here

  # non-significant pair: setosa vs a shuffled copy
  set.seed(1)
  x <- data.frame(g = factor(rep(c("a", "b", "c"), each = 20)),
                  y = c(stats::rnorm(20), stats::rnorm(20), stats::rnorm(20, 3)))
  dd <- FSA::dunnTest(y ~ g, data = x, method = "holm")
  all_txt <- suppressMessages(reportDunnTest(dd, x, iv = "g", dv = "y"))
  sig_txt <- suppressMessages(reportDunnTest(dd, x, iv = "g", dv = "y", only_significant = TRUE))
  expect_gt(length(all_txt), length(sig_txt))
  expect_true(any(grepl("found no significant difference for y between a", all_txt)))
  expect_true(any(grepl("\\padj", all_txt, fixed = TRUE)))

  tab <- suppressMessages(reportDunnTestTable(dd, x, iv = "g", dv = "y"))
  expect_match(tab, "Sig.", fixed = TRUE)
  expect_match(tab, "no", fixed = TRUE)
  tab2 <- suppressMessages(reportDunnTestTable(dd, x, iv = "g", dv = "y", only_significant = TRUE))
  expect_false(grepl("Sig.", tab2, fixed = TRUE))
})

test_that("C13: Dunn reporters stop when a subject is in several groups", {
  skip_if_not_installed("FSA")
  long <- make_within()
  d <- FSA::dunnTest(y ~ cond, data = long, method = "holm")
  expect_error(reportDunnTest(d, long, iv = "cond", dv = "y", subject = "id"), "Durbin-Conover")
  expect_error(reportDunnTestTable(d, long, iv = "cond", dv = "y", subject = "id"), "independent")
  between <- long
  between$id <- factor(seq_len(nrow(long)))
  expect_no_error(suppressMessages(
    reportDunnTest(d, between, iv = "cond", dv = "y", subject = "id")
  ))
})

test_that("A2: rFromWilcox() and rFromNPAV() are soft-deprecated", {
  withr::local_options(lifecycle_verbosity = "warning")
  w <- stats::wilcox.test(1:10, 4:13, exact = FALSE)
  expect_warning(suppressMessages(rFromWilcox(w, N = 20)), "rank_biserial")
  expect_warning(suppressMessages(rFromNPAV(0.02, N = 20)), "rank_biserial")
  withr::local_options(lifecycle_verbosity = "quiet")
  # the formula is unchanged
  expect_equal(suppressMessages(rFromWilcox(w, N = 20))$r,
               abs(stats::qnorm(w$p.value / 2) / sqrt(20)))
})
