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
  skip_on_cran() # slow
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

test_that("the interval of omega squared comes from the noncentral F distribution", {
  # Limits of the noncentrality parameter by inversion, without 'effectsize'.
  limits <- function(f, df1, df2) {
    ncp <- vapply(c(0.975, 0.025), function(p) {
      gap <- function(ncp) stats::pf(f, df1, df2, ncp) - p
      if (gap(0) < 0) 0 else stats::uniroot(gap, c(0, 500), tol = 1e-9)$root
    }, numeric(1))
    ncp / (ncp + df1 + df2 + 1)
  }
  for (x in list(c(0.26, 2, 37.91), c(6.39, 2, 37.91), c(12.4, 3, 90.2))) {
    expect_equal(colleyRstats:::.omega2_ci(x[[1]], x[[2]], x[[3]]), limits(x[[1]], x[[2]], x[[3]]), tolerance = 1e-3)
  }
  # effectsize::F_to_omega2() gives [0, 0] for the first one.
  expect_gt(colleyRstats:::.omega2_ci(0.26, 2, 37.91)[[2]], 0.1)
})

test_that("B2: one-sided statsExpressions intervals are never printed as two-sided", {
  ci <- colleyRstats:::.effect_ci_text
  # F-based omega squared with a one-sided interval: recomputed two-sided
  est <- effectsize::F_to_omega2(6.385166, 2, 37.90503)$Omega2_partial
  txt <- ci("Omega2", est, 0.031, 1, 0.95, f = 6.385166, df = 2, df_error = 37.90503)
  ref <- colleyRstats:::.fmt_bounded(colleyRstats:::.omega2_ci(6.385166, 2, 37.90503))
  expect_equal(txt, paste0(", 95\\% CI: [", ref[[1]], ", ", ref[[2]], "]"), ignore_attr = TRUE)
  # estimate not reproducible (afex GG-corrected): the one-sided bound is named
  txt <- ci("Omega2 (partial)", 0.147, 0.0007, 1, 0.95, f = 5.86, df = 1.78, df_error = 33.9)
  expect_match(txt, "lower bound of the one-sided 95\\% CI", fixed = TRUE)
  expect_false(grepl("[", txt, fixed = TRUE))
  # rank-based epsilon squared: no data to recompute, bound named
  expect_match(ci("Epsilon2 (rank)", 0.15, 0.05, 1), "one-sided", fixed = TRUE)
  # a genuine two-sided interval passes through
  expect_equal(ci("r (rank biserial)", -0.18, -0.5, 0.18), ", 95\\% CI: [-.50, .18]")
  # Fisher's transformation has no value at 1, where effectsize returns [1, 1].
  expect_equal(ci("r (rank biserial)", -1, -1, -1), "")
  all_agree <- data.frame(id = rep(1:6, 2), cond = rep(c("A", "B"), each = 6), y = c(1:6, 2:7 + (1:6) / 10))
  es <- .art_con_effect_size(all_agree, "cond", "y", "A", "B", paired = TRUE, id = "id")
  expect_equal(es$r, 1)
  expect_true(is.na(es$low) && is.na(es$high))
  expect_equal(ci("Hedges' g", 0.3, -0.2, 0.8), ", 95\\% CI: [-0.20, 0.80]")
})

test_that("B2: reportggstatsplot prints a confidence interval", {
  skip_on_cran() # slow
  skip_if_not_installed("ggstatsplot")
  set.seed(1)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), each = 20)))
  d$y <- stats::rnorm(60) + as.numeric(d$g) * 0.5
  p <- suppressMessages(ggstatsplot::ggbetweenstats(d, g, y, type = "parametric"))
  txt <- suppressMessages(reportggstatsplot(p, iv = "g", dv = "y"))
  expect_match(txt, "95\\% CI: [", fixed = TRUE)
  expect_false(grepl(", 1.00]", txt, fixed = TRUE))
})

test_that("B3/C6: reportART and reportNPAV report every term", {
  tab <- data.frame(
    Term = c("A", "B", "A:B"), Df = c(1, 1, 1), Df.res = c(30, 30, 30),
    `F value` = c(0.18, 7.5, 1.2), `Pr(>F)` = c(0.671, 0.010, 0.28),
    check.names = FALSE
  )
  all_txt <- suppressMessages(reportART(tab, dv = "y"))
  expect_length(all_txt, 3)
  expect_match(all_txt[1], "found no significant main effect of A on y (\\F{1}{30}{0.18}, \\p{.671}", fixed = TRUE)
  expect_match(all_txt[3], "no significant interaction effect", fixed = TRUE)
  # partial eta squared of an ART is labelled
  expect_true(all(grepl("computed on aligned ranks", all_txt, fixed = TRUE)))
  # numeric check of the effect size against effectsize
  es <- effectsize::F_to_eta2(0.18, 1, 30, alternative = "two.sided")
  expect_match(all_txt[1], colleyRstats:::.fmt_bounded(es$Eta2_partial), fixed = TRUE)

  old <- suppressMessages(reportART(tab, dv = "y", only_significant = TRUE))
  expect_length(old, 1)
  none <- tab
  none$`Pr(>F)` <- c(0.5, 0.4, 0.3)
  expect_length(suppressMessages(reportART(none, dv = "y")), 3)
  expect_match(suppressMessages(reportART(none, dv = "y", only_significant = TRUE)),
               "found no significant effects")

  npav <- data.frame(Df = c(1, 1, 10), `F value` = c(6.12, 0.5, NA),
                     `Pr(>F)` = c(0.033, 0.5, NA), check.names = FALSE)
  rownames(npav) <- c("Video", "gesture", "Residuals")
  res <- suppressWarnings(suppressMessages(reportNPAV(npav, dv = "y")))
  expect_length(res, 2)
  expect_match(res[2], "no significant main effect of", fixed = TRUE)
})

test_that("B3/C14: reportNparLD reports every term and the relative treatment effects", {
  skip_if_not_installed("nparLD")
  set.seed(1)
  d <- data.frame(
    Subject = factor(rep(1:10, each = 3)),
    Time = factor(rep(c("T1", "T2", "T3"), 10))
  )
  d$y <- rep(c(45, 52, 61), 10) + stats::rnorm(30, sd = 4)
  m <- nparLD::nparLD(y ~ Time, data = d, subject = "Subject")
  txt <- suppressMessages(reportNparLD(m, dv = "y"))
  expect_match(txt[length(txt)], "relative treatment effects", fixed = TRUE)
  rte <- colleyRstats:::.nparld_rte(m)
  expect_equal(rte$rte, m$effects$RTE)
  # logit Wald interval, computed independently
  z <- stats::qnorm(0.975)
  se <- m$effects$Std.Error
  p <- m$effects$RTE
  expect_equal(rte$low, stats::plogis(stats::qlogis(p) - z * se / (p * (1 - p))), tolerance = 1e-10)
  expect_true(all(rte$low < p & p < rte$high))
  expect_length(suppressMessages(reportNparLD(m, dv = "y", rte = FALSE)), 1)

  # older structure: $RTE and $Conf.Int
  old <- list(
    ANOVA.test = data.frame(Statistic = 3, df = 2, `p-value` = 0.2, check.names = FALSE,
                            row.names = "Time"),
    RTE = data.frame(RTE = c(0.3, 0.7), Std.Error = c(0.05, 0.05), row.names = c("A", "B")),
    Conf.Int = data.frame(Lower = c(0.2, 0.6), Upper = c(0.4, 0.8), row.names = c("A", "B"))
  )
  rte_old <- colleyRstats:::.nparld_rte(old)
  expect_equal(rte_old$low, c(0.2, 0.6))
  txt_old <- suppressMessages(reportNparLD(old, dv = "y"))
  expect_match(txt_old[1], "found no significant main effect of \\Time{}", fixed = TRUE)
  expect_match(txt_old[2], "A: .30, 95\\% CI: [.20, .40]", fixed = TRUE)
})

test_that("B3: reportggstatsplotPostHoc reports non-significant pairs by default", {
  skip_if_not_installed("ggstatsplot")
  set.seed(1)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), each = 20)))
  d$y <- stats::rnorm(60) + c(0, 0, 1.5)[as.integer(d$g)]
  p <- suppressMessages(ggstatsplot::ggbetweenstats(d, g, y, p.adjust.method = "none"))
  all_txt <- suppressMessages(reportggstatsplotPostHoc(d, p, iv = "g", dv = "y"))
  sig_txt <- suppressMessages(reportggstatsplotPostHoc(d, p, iv = "g", dv = "y", only_significant = TRUE))
  expect_gt(length(all_txt), length(sig_txt))
  expect_true(any(grepl("found no significant difference for y between a", all_txt)))
})

test_that("D7: reportMeanAndSD offers median/IQR and trimmed descriptives", {
  d <- data.frame(g = rep(c("A", "B"), each = 10), y = c(1:9, 100, 11:20))
  mean_txt <- suppressMessages(reportMeanAndSD(d, "g", "y"))
  expect_match(mean_txt[1], "A: \\m{", fixed = TRUE)
  med <- suppressMessages(reportMeanAndSD(d, "g", "y", descriptives = "median"))
  expect_equal(
    med[1],
    paste0("A: \\mdn{", colleyRstats:::.fmt_num(stats::median(d$y[1:10])), "}, \\iqr{",
           colleyRstats:::.fmt_num(stats::IQR(d$y[1:10])), "}"),
    ignore_attr = TRUE
  )
  skip_if_not_installed("WRS2")
  tr <- suppressMessages(reportMeanAndSD(d, "g", "y", descriptives = "trimmed"))
  expect_match(tr[1], paste0("$M_{t}$=", colleyRstats:::.fmt_num(mean(d$y[1:10], trim = 0.2))), fixed = TRUE)
})

test_that("D3: the Shapiro-Wilk subset above 5000 values is deterministic", {
  set.seed(1)
  df <- data.frame(group = rep("A", 5200), value = stats::rnorm(5200))
  r1 <- suppressWarnings(check_normality_by_group(df, "group", "value"))
  set.seed(99)
  r2 <- suppressWarnings(check_normality_by_group(df, "group", "value"))
  expect_equal(attr(r1, "tests")$W, attr(r2, "tests")$W)
  # independent computation on the evenly spaced subset
  idx <- unique(round(seq(1, 5200, length.out = 5000L)))
  expect_equal(attr(r1, "tests")$W, unname(stats::shapiro.test(df$value[idx])$statistic))
})

test_that("D3: seeded bootstrap error bars are reproducible and leave the RNG alone", {
  skip_on_cran() # slow
  skip_if_not_installed("Hmisc")
  set.seed(3)
  d <- data.frame(
    s = factor(rep(c("A", "B"), each = 20)),
    e = factor(rep(c("H", "S"), times = 20)),
    y = stats::rnorm(40)
  )
  bars <- function(seed) {
    p <- generateEffectPlot(d, "s", "y", "e", seed = seed)
    b <- ggplot2::ggplot_build(p)
    do.call(rbind, lapply(b$data, function(l) if ("ymin" %in% names(l) && "width" %in% names(l)) l[, c("ymin", "ymax")]))
  }
  set.seed(10); a <- bars(42)
  set.seed(11); b <- bars(42)
  expect_equal(a, b)
  set.seed(5); s1 <- stats::runif(1)
  set.seed(5); invisible(bars(42)); s2 <- stats::runif(1)
  expect_equal(s1, s2)
  expect_error(generateEffectPlot(d, "s", "y", "e", seed = "a") |> ggplot2::ggplot_build(), "seed")
})
