test_that("latex_preamble emits every macro the reporters use", {
  macros <- suppressMessages(latex_preamble())

  required <- c(
    "\\F", "\\p", "\\pminor", "\\padj", "\\padjminor",
    "\\m", "\\sd", "\\df", "\\chisq", "\\rankbiserial", "\\effectsize"
  )
  for (cmd in required) {
    expect_true(
      any(grepl(paste0("\\newcommand{", cmd, "}"), macros, fixed = TRUE)),
      label = paste("definition for", cmd)
    )
  }
})

test_that("latex_preamble writes the macros to a file", {
  path <- file.path(tempdir(), "preamble-test", "macros.tex")
  suppressMessages(latex_preamble(path))

  expect_true(file.exists(path))
  expect_true(any(grepl("\\rankbiserial", readLines(path), fixed = TRUE)))
  unlink(dirname(path), recursive = TRUE)
})

test_that("bounded statistics drop the leading zero by default (APA 7)", {
  withr::local_options(colleyRstats.leading_zero = NULL)
  expect_equal(colleyRstats:::.fmt_bounded(0.033, 3), ".033")
  expect_equal(colleyRstats:::.fmt_p_macro(0.033), "\\p{.033}")
  withr::local_options(colleyRstats.leading_zero = TRUE)
  expect_equal(colleyRstats:::.fmt_bounded(0.033, 3), "0.033")
})

test_that("formatters honor the APA leading-zero option", {
  old <- options(colleyRstats.leading_zero = FALSE)
  on.exit(options(old), add = TRUE)

  expect_equal(colleyRstats:::.fmt_bounded(0.033, 3), ".033")
  expect_equal(colleyRstats:::.fmt_bounded(-0.5), "-.50")
  expect_equal(colleyRstats:::.fmt_p_macro(0.033), "\\p{.033}")
  expect_equal(colleyRstats:::.fmt_p_macro(0.0001), "\\pminor{.001}")
  # Unbounded statistics (means, F values) keep their leading zero
  expect_equal(colleyRstats:::.fmt_num(0.5), "0.50")

  options(colleyRstats.leading_zero = TRUE)
  expect_equal(colleyRstats:::.fmt_bounded(0.033, 3), "0.033")
  expect_equal(colleyRstats:::.fmt_p_macro(0.033), "\\p{0.033}")
})

test_that(".fmt_p_macro supports the adjusted-p macros", {
  # these checks pin the number format; the default (no leading zero) is tested in test-paper.R
  withr::local_options(colleyRstats.leading_zero = TRUE)
  expect_equal(colleyRstats:::.fmt_p_macro(0.02, macro = "padj", minor_macro = "padjminor"), "\\padj{0.020}")
  expect_equal(colleyRstats:::.fmt_p_macro(0.0002, macro = "padj", minor_macro = "padjminor"), "\\padjminor{0.001}")
})

test_that("sink_to writes all reported sentences to a .tex file", {
  model <- data.frame(
    Effect = c("Video", "gesture:eHMI"),
    Df = c(1, 1),
    `F value` = c(6.12, 5.01),
    `Pr(>F)` = c(0.033, 0.045),
    Df.res = c(10, 10),
    check.names = FALSE
  )

  path <- file.path(tempdir(), "sink-test", "results.tex")
  suppressMessages(reportART(model, dv = "mental demand", sink_to = path))

  expect_true(file.exists(path))
  content <- paste(readLines(path), collapse = "\n")
  expect_match(content, "Video")
  expect_match(content, "gesture")
  unlink(dirname(path), recursive = TRUE)
})

test_that("reportDunnTest invisibly returns its sentences", {
  skip_if_not_installed("FSA")

  d <- FSA::dunnTest(Sepal.Length ~ Species, data = iris, method = "holm")
  result <- suppressMessages(reportDunnTest(d, data = iris, iv = "Species", dv = "Sepal.Length"))

  expect_true(is.character(result))
  expect_gt(length(result), 0)
  expect_match(result[1], "post-hoc test")
})

test_that("save_paper_figure writes a file with column presets", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(factor(cyl), mpg)) +
    ggplot2::geom_boxplot()

  path <- file.path(tempdir(), "fig-test", "fig.pdf")
  suppressMessages(save_paper_figure(p, path, columns = 1))
  expect_true(file.exists(path))
  unlink(dirname(path), recursive = TRUE)

  expect_error(save_paper_figure(p, "x.pdf", columns = 3), "must be 1")
})

test_that("save_paper_figure() names the titles that the output cuts", {
  skip_on_cran() # slow
  # The statistics of the plot wrappers were cut at one column without a word.
  before <- grDevices::dev.cur()
  file <- withr::local_tempfile(fileext = ".pdf")
  save <- function(...) suppressMessages(save_paper_figure(..., filename = file))
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(factor(cyl), mpg)) + ggplot2::geom_boxplot()
  # Fonts differ by a fifth in width between systems
  wide <- strrep("long text ", 8)
  high <- strrep("long text ", 5)
  expect_no_warning(save(p + ggplot2::labs(title = "Title", y = "Miles per gallon")))
  expect_warning(save(p + ggplot2::labs(subtitle = wide)), "3.33 x 2.22 in, .*: subtitle. Use `columns = 2`")
  expect_warning(save(p + ggplot2::labs(y = high)), "missing: y-axis title.")
  expect_no_warning(save(p + ggplot2::labs(subtitle = wide, y = high), columns = 2))
  expect_warning(save(p + ggplot2::labs(caption = strrep(wide, 3)), columns = 2), "caption. Use a larger `width`")
  expect_identical(grDevices::dev.cur(), before)

  # The check adds no copy of a warning of the plot, and its own errors do not matter.
  limited <- p + ggplot2::ylim(11, 40)
  expect_length(capture_warnings(save(limited)), 1L)
  local_mocked_bindings(.cut_titles = function(...) stop("invalid font type"))
  expect_no_error(save(p))
})

test_that("the figures of the plot wrappers need two columns", {
  skip_on_cran() # slow
  file <- withr::local_tempfile(fileext = ".pdf")
  save <- function(...) suppressMessages(save_paper_figure(..., filename = file))
  wrapper <- suppressMessages(suppressWarnings(ggbetweenstatsWithPriorNormalityCheck(mtcars, "cyl", "mpg", "MPG")))
  expect_warning(save(wrapper), "subtitle, right axis title")
  expect_no_warning(save(wrapper, columns = 2))
})

test_that("save_paper_figure() saves grid graphics without changing their text", {
  # It stopped in ggsave() and left a blank file.
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(factor(cyl), mpg)) + ggplot2::geom_boxplot()
  grob <- ggplot2::ggplotGrob(p)
  file <- withr::local_tempfile(fileext = ".pdf")
  expect_message(save_paper_figure(grob, file), "(3.33 x 2.22 in).", fixed = TRUE)
  expect_gt(file.size(file), 2000)
  expect_warning(suppressMessages(save_paper_figure(grob, file, base_size = 7)), "`base_size` has no effect")
})

test_that("figure_base_size ties type size to the physical width", {
  # The two widths save_paper_figure() presets must land on paper-legible sizes.
  expect_equal(figure_base_size(3.33), 7)
  expect_equal(figure_base_size(7), 9)

  # Monotone in width, and bounded so extreme widths stay usable.
  expect_lt(figure_base_size(2), figure_base_size(5))
  expect_equal(figure_base_size(0.5), 6)
  expect_equal(figure_base_size(40), 12)

  expect_error(figure_base_size(0), "positive")
  expect_error(figure_base_size(c(3, 7)), "single")
})

test_that("save_paper_figure sizes text from the width, and base_size overrides", {
  skip_if_not_installed("see")

  old <- ggplot2::theme_get()
  on.exit(ggplot2::theme_set(old), add = TRUE)
  ggplot2::theme_set(colley_theme(base_size = 17))

  p <- ggplot2::ggplot(mtcars, ggplot2::aes(factor(cyl), mpg)) +
    ggplot2::geom_boxplot()
  dir <- file.path(tempdir(), "fig-size-test")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)

  # The regression this guards: a 3.33 in figure used to inherit 17 pt axis text
  # from the session theme, which does not fit on that canvas.
  msg <- capture_messages(
    save_paper_figure(p, file.path(dir, "auto.pdf"), columns = 1)
  )
  expect_match(paste(msg, collapse = " "), "base font 7 pt")

  msg2 <- capture_messages(
    save_paper_figure(p, file.path(dir, "wide.pdf"), columns = 2)
  )
  expect_match(paste(msg2, collapse = " "), "base font 9 pt")

  # An explicit value wins over the width-derived one.
  msg3 <- capture_messages(
    save_paper_figure(p, file.path(dir, "explicit.pdf"), columns = 1, base_size = 10)
  )
  expect_match(paste(msg3, collapse = " "), "base font 10 pt")

  expect_true(all(file.exists(file.path(dir, c("auto.pdf", "wide.pdf", "explicit.pdf")))))
})

test_that("resizing scales legend and margin geometry, not only text", {
  # Text-only resizing leaves legend keys and margins at the size the session
  # theme chose, so a small figure gets correct type inside a legend still built
  # for 17 pt -- which then runs off the panel.
  small <- colleyRstats:::.resize_theme(7)
  large <- colleyRstats:::.resize_theme(14)

  expect_lt(
    as.numeric(grid::convertUnit(small$legend.key.size, "pt")),
    as.numeric(grid::convertUnit(large$legend.key.size, "pt"))
  )
  expect_lt(
    as.numeric(grid::convertUnit(small$legend.box.spacing, "pt")),
    as.numeric(grid::convertUnit(large$legend.box.spacing, "pt"))
  )
  expect_lt(sum(as.numeric(small$plot.margin)), sum(as.numeric(large$plot.margin)))
  expect_equal(as.numeric(grid::convertUnit(small$legend.key.size, "pt")), 8.4)
})

test_that("save_paper_figure with base_size = NA leaves the plot's text alone", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(factor(cyl), mpg)) +
    ggplot2::geom_boxplot() +
    ggplot2::theme(axis.text = ggplot2::element_text(size = 31))

  dir <- file.path(tempdir(), "fig-na-test")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)

  msg <- capture_messages(
    save_paper_figure(p, file.path(dir, "untouched.pdf"), columns = 1, base_size = NA)
  )
  expect_false(grepl("base font", paste(msg, collapse = " ")))
  expect_true(file.exists(file.path(dir, "untouched.pdf")))
})

test_that("save_paper_figure does not resurrect blanked legend titles", {
  skip_if_not_installed("see")

  old <- ggplot2::theme_get()
  on.exit(ggplot2::theme_set(old), add = TRUE)
  ggplot2::theme_set(colley_theme(base_size = 17))

  # colley_theme() blanks legend titles; resizing text must not undo that, or
  # every legend gains a title sitting on top of the axis labels.
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(mpg, wt, colour = factor(cyl))) +
    ggplot2::geom_point()
  resized <- p + colleyRstats:::.resize_theme(7)
  expect_null(resized$theme$legend.title)
  expect_s3_class(
    colleyRstats:::.plot_theme_element(resized, "legend.title"), "element_blank"
  )

  # A plot that does ask for a title keeps it.
  titled <- p + ggplot2::theme(legend.title = ggplot2::element_text(size = 20))
  expect_s3_class(
    colleyRstats:::.plot_theme_element(titled, "legend.title"), "element_text"
  )
})

test_that("assumption_methods_text justifies parametric and non-parametric choices", {
  # Deterministically normal data (normal quantiles)
  d_normal <- data.frame(
    g = rep(c("A", "B"), each = 20),
    v = rep(qnorm(seq(0.05, 0.95, length.out = 20)), times = 2)
  )
  expect_message(
    txt <- assumption_methods_text(d_normal, x = "g", y = "v", selection = "pretest"),
    "parametric tests were used"
  )
  expect_match(txt, "Shapiro--Wilk", fixed = TRUE)

  # Deterministically skewed data
  d_skew <- data.frame(
    g = rep(c("A", "B"), each = 20),
    v = rep((1:20)^4, times = 2)
  )
  txt_skew <- suppressMessages(assumption_methods_text(d_skew, x = "g", y = "v", selection = "pretest"))
  expect_match(txt_skew, "non-parametric tests were used")
  expect_match(txt_skew, "W =", fixed = TRUE)
})

test_that("assumption_methods_text can include Levene's test", {
  skip_if_not_installed("rstatix")

  set.seed(7)
  d <- data.frame(
    g = factor(rep(c("A", "B"), each = 20)),
    v = rnorm(40)
  )
  txt <- suppressMessages(assumption_methods_text(d, x = "g", y = "v", include_homogeneity = TRUE))
  expect_match(txt, "Levene")
})

test_that("assumption_methods_text names an untestable group instead of calling it normal", {
  # The regression this guards: a rating item where everyone in one condition
  # ticked the top box (all 7s) cannot be tested, yet the sentence used to read
  # "no significant deviation from normality in any group ... parametric tests
  # were used".
  q <- qnorm(seq(0.05, 0.95, length.out = 10))
  d <- data.frame(g = rep(c("A", "B", "C"), each = 10), v = c(rep(7, 10), q + 4, q + 3))
  txt <- suppressMessages(assumption_methods_text(d, x = "g", y = "v", selection = "pretest"))

  expect_match(txt, "group A (all values identical) could not be tested", fixed = TRUE)
  expect_match(txt, "treated as non-normal", fixed = TRUE)
  expect_match(txt, "non-parametric tests were used", fixed = TRUE)
  expect_false(grepl("in any group", txt, fixed = TRUE))
  expect_false(grepl("significant deviation from normality for", txt, fixed = TRUE))
  # Holm runs over the two groups that could be tested
  expect_match(txt, "Holm-corrected across the 2 testable groups", fixed = TRUE)
})

test_that("assumption_methods_text reports the decisive group with its adjusted p", {
  # these checks pin the number format; the default (no leading zero) is tested in test-paper.R
  withr::local_options(colleyRstats.leading_zero = TRUE)
  q <- qnorm(seq(0.05, 0.95, length.out = 20))
  d <- data.frame(g = rep(c("A", "B", "C"), each = 20), v = c(q, q, (1:20)^4))
  txt <- suppressMessages(assumption_methods_text(d, x = "g", y = "v", selection = "pretest"))

  expect_match(txt, "each of the 3 groups of g (Holm-corrected for 3 tests)", fixed = TRUE)
  # the statistic belongs to the named group and its p is labelled as adjusted;
  # no "minimum W" (the W shown is that of the rejected group, not a minimum)
  expect_match(txt, "for group C ($W = 0.", fixed = TRUE)
  expect_match(txt, "$p_{\\mathrm{Holm}}", fixed = TRUE)
  expect_false(grepl("minimum", txt, fixed = TRUE))

  d_ok <- data.frame(g = rep(c("A", "B"), each = 20), v = c(q, q + 1))
  txt_ok <- suppressMessages(assumption_methods_text(d_ok, x = "g", y = "v", selection = "pretest"))
  expect_match(txt_ok, "smallest $p$: $W = ", fixed = TRUE)
  expect_match(txt_ok, "for group A)", fixed = TRUE)
  expect_match(txt_ok, "did not reject normality", fixed = TRUE)
  expect_match(txt_ok, "; parametric tests were used.", fixed = TRUE)
  expect_no_match(txt_ok, "no significant deviation", fixed = TRUE)
})

test_that("assumption_methods_text tests what a within-subjects analysis assumes", {
  set.seed(3)
  d <- data.frame(id = rep(1:20, 2), cond = rep(c("A", "B"), each = 20), score = rnorm(40))
  d <- d[-1, ] # participant 1 has no value for A
  txt <- suppressMessages(assumption_methods_text(d, x = "cond", y = "score", subject = "id"))
  expect_match(txt, "within-participant differences between the two levels of cond ($n = 19$)", fixed = TRUE)
  expect_match(txt, "($n = 1$) were excluded", fixed = TRUE)
  expect_false(grepl("Holm", txt, fixed = TRUE)) # a single test is not corrected

  d3 <- data.frame(id = rep(1:20, 3), cond = rep(c("A", "B", "C"), each = 20), score = rnorm(60))
  txt3 <- suppressMessages(assumption_methods_text(d3, x = "cond", y = "score", subject = "id"))
  expect_match(txt3, "residuals of the additive model with participant and cond as factors", fixed = TRUE)
})

test_that("assumption_methods_text never rounds a p-value across .05", {
  # these checks pin the number format; the default (no leading zero) is tested in test-paper.R
  withr::local_options(colleyRstats.leading_zero = TRUE)
  fake <- FALSE
  attr(fake, "tests") <- data.frame(
    group = c("A", "B"), n = c(20, 20), W = c(0.9, 0.97),
    p_value = c(0.0248, 0.6), p_adjusted = c(0.0496, 0.6), testable = c(TRUE, TRUE)
  )
  attr(fake, "method") <- "groupwise"
  attr(fake, "p_adjust") <- "holm"
  attr(fake, "untestable") <- character(0)
  local_mocked_bindings(check_normality_by_group = function(...) fake, .package = "colleyRstats")

  txt <- suppressMessages(assumption_methods_text(data.frame(g = 1, v = 1), x = "g", y = "v"))
  # .fmt_bounded(0.0496, 3) would print "0.050" inside a "significant" sentence
  expect_match(txt, "p_{\\mathrm{Holm}} = 0.0496", fixed = TRUE)
  expect_match(txt, "significant deviation from normality for group A", fixed = TRUE)
})

test_that("assumption_methods_text names the variance test that was run", {
  # these checks pin the number format; the default (no leading zero) is tested in test-paper.R
  withr::local_options(colleyRstats.leading_zero = TRUE)
  fake_lev <- function(method = NULL) {
    function(...) {
      res <- FALSE
      attr(res, "test") <- data.frame(df1 = 2, df2 = 27.4999999, statistic = 9.55, p = 0.0007)
      attr(res, "method") <- method
      res
    }
  }
  q <- qnorm(seq(0.05, 0.95, length.out = 20))
  d <- data.frame(g = rep(c("A", "B"), each = 20), v = c(q, 3 * q))

  local_mocked_bindings(check_homogeneity_by_group = fake_lev("Brown--Forsythe test"), .package = "colleyRstats")
  txt <- suppressMessages(assumption_methods_text(d, x = "g", y = "v", include_homogeneity = TRUE))
  expect_match(txt, "Brown--Forsythe test indicated unequal variances ($F(2, 27.50) = 9.55$, $p < 0.001$)", fixed = TRUE)
  # parametric branch: the Welch clause applies
  expect_match(txt, "Welch-corrected", fixed = TRUE)

  local_mocked_bindings(check_homogeneity_by_group = fake_lev(NULL), .package = "colleyRstats")
  txt2 <- suppressMessages(assumption_methods_text(d, x = "g", y = "v", include_homogeneity = TRUE))
  # an unnamed result is described, not given a name it may not deserve
  expect_match(txt2, "A test of homogeneity of variance indicated unequal variances", fixed = TRUE)
  expect_no_match(txt2, "Levene", fixed = TRUE)

  # a rank-based analysis is not Welch-corrected, so the sentence must not say so
  d_skew <- data.frame(g = rep(c("A", "B"), each = 20), v = c((1:20)^4, (1:20)^4))
  txt3 <- suppressMessages(assumption_methods_text(d_skew, x = "g", y = "v", include_homogeneity = TRUE,
                                                   selection = "pretest"))
  expect_false(grepl("Welch", txt3, fixed = TRUE))
})

test_that("cite_methods gives every BibTeX entry its own key", {
  skip_if_not_installed("ARTool")
  skip_if_not_installed("ggstatsplot")

  out <- suppressMessages(cite_methods(c("art", "ggstatsplot")))
  heads <- grep("^@", out, value = TRUE)
  keys <- sub("^@[A-Za-z]+\\{([^,]*),$", "\\1", heads)
  # R's citations carry no key ("@Manual{,"), and BibTeX drops every keyless
  # entry after the first as a "Repeated entry"
  expect_true(all(nzchar(keys)))
  expect_false(anyDuplicated(keys) > 0)
  expect_true("ggstatsplot" %in% keys)
  # the methods phrase cites the keys it wrote
  expect_true(any(grepl("\\cite{ggstatsplot}", out, fixed = TRUE)))
})

test_that("latex_preamble names the package after the .sty file it writes", {
  f <- file.path(tempdir(), "mymacros.sty")
  on.exit(unlink(f), add = TRUE)
  suppressMessages(latex_preamble(f))
  expect_true(any(grepl("\\ProvidesPackage{mymacros}", readLines(f), fixed = TRUE)))
})

test_that("save_paper_figure ignores `columns` when `width` is given", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  path <- file.path(tempdir(), "fig-width-test", "w.pdf")
  on.exit(unlink(dirname(path), recursive = TRUE), add = TRUE)
  expect_no_error(suppressMessages(save_paper_figure(p, path, columns = 3, width = 4)))
  expect_true(file.exists(path))
})

test_that("cite_methods prints boilerplate and BibTeX", {
  skip_if_not_installed("ARTool")

  out <- suppressMessages(cite_methods("art"))
  expect_true(any(grepl("Aligned Rank Transform", out)))
  expect_true(any(grepl("^@", out)))

  out_plain <- suppressMessages(cite_methods("art", bibtex = FALSE))
  expect_false(any(grepl("^@", out_plain)))

  expect_error(cite_methods("nosuchmethod"), "Unknown method")
})

test_that("analyze_and_report runs the full single-dv pipeline", {
  result <- suppressMessages(suppressWarnings(
    analyze_and_report(mtcars, dv = "mpg", iv = "cyl")
  ))

  expect_named(result, c("plot", "methods", "text", "posthoc", "sentences"))
  expect_s3_class(result$plot, "ggplot")
  expect_match(result$methods, "Shapiro--Wilk", fixed = TRUE)
  expect_match(result$text, "found")
  # cyl has 3 levels with strong differences, so post-hocs must be present
  expect_gt(length(result$posthoc), 0)
  expect_gte(length(result$sentences), 3)
})

test_that("analyze_and_report writes the combined sentences via sink_to", {
  path <- file.path(tempdir(), "pipeline-test", "mpg.tex")
  suppressMessages(suppressWarnings(
    analyze_and_report(mtcars, dv = "mpg", iv = "cyl", sink_to = path)
  ))

  expect_true(file.exists(path))
  content <- paste(readLines(path), collapse = "\n")
  expect_match(content, "Shapiro--Wilk", fixed = TRUE)
  expect_match(content, "found")
  unlink(dirname(path), recursive = TRUE)
})

test_that("report_all batches DVs with a Holm-adjusted summary", {
  skip_on_cran() # slow
  out <- suppressMessages(suppressWarnings(
    report_all(mtcars, dvs = c("mpg", "hp"), iv = "cyl")
  ))

  expect_named(out, c("results", "summary", "combined_plot"))
  expect_named(out$results, c("mpg", "hp"))
  expect_equal(nrow(out$summary), 2)
  expect_true(all(c("dv", "method", "statistic", "p.value", "p.holm") %in% names(out$summary)))
  # Holm-adjusted p-values can never be smaller than the raw ones
  expect_true(all(out$summary$p.holm >= out$summary$p.value))

  if (requireNamespace("patchwork", quietly = TRUE)) {
    expect_s3_class(out$combined_plot, "ggplot")
  } else {
    expect_null(out$combined_plot)
  }
})

test_that("snake_case aliases point to the original functions", {
  expect_identical(report_art, reportART)
  expect_identical(report_dunn_test, reportDunnTest)
  expect_identical(report_ggstatsplot, reportggstatsplot)
  expect_identical(check_assumptions_anova, checkAssumptionsForAnova)
  expect_identical(plot_between_stats, ggbetweenstatsWithPriorNormalityCheck)
  expect_identical(plot_within_stats_asterisk, ggwithinstatsWithPriorNormalityCheckAsterisk)
})

test_that("check functions expose their statistics as attributes", {
  set.seed(11)
  d <- data.frame(g = rep(c("A", "B"), each = 20), v = rnorm(40))

  normal <- check_normality_by_group(d, "g", "v")
  tests <- attr(normal, "tests")
  expect_s3_class(tests, "data.frame")
  expect_true(all(c("W", "p_value") %in% names(tests)))
  expect_equal(nrow(tests), 2)

  skip_if_not_installed("rstatix")
  homog <- check_homogeneity_by_group(d, "g", "v")
  lev <- attr(homog, "test")
  expect_s3_class(lev, "data.frame")
  expect_true(all(c("df1", "df2", "statistic", "p") %in% names(lev)))
})

test_that("resizing reaches every panel of a patchwork, not just the last", {
  skip_if_not_installed("patchwork")

  # The regression this guards: save_paper_figure() used `plot + .resize_theme()`,
  # and on a patchwork `+` modifies only the LAST panel. A seven-panel grid came
  # out with six panels at their build size and one at the figure size.
  built_at <- 30
  mk <- function(y) {
    ggplot2::ggplot(mtcars, ggplot2::aes(wt, .data[[y]])) +
      ggplot2::geom_point() +
      ggplot2::theme_gray(base_size = built_at)
  }
  pw <- patchwork::wrap_plots(list(mk("mpg"), mk("hp"), mk("disp")), ncol = 2)

  resized <- colleyRstats:::.resize_figure(pw, 7)

  panel_sizes <- function(x) {
    panels <- c(x$patches$plots, list(x))
    vapply(panels, function(p) {
      s <- p$theme$axis.text$size
      if (is.null(s)) NA_real_ else as.numeric(s)
    }, numeric(1))
  }
  sizes <- panel_sizes(resized)

  expect_length(sizes, 3L)
  expect_false(anyNA(sizes))
  expect_true(all(sizes == 7 * colleyRstats:::.COLLEY_TEXT_RATIOS[["axis.text"]]))
  expect_equal(length(unique(sizes)), 1L)
})

test_that("save_paper_figure writes a patchwork grid", {
  skip_if_not_installed("patchwork")

  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  pw <- patchwork::wrap_plots(list(p, p), ncol = 2)

  dir <- file.path(tempdir(), "fig-patchwork-test")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  path <- file.path(dir, "grid.pdf")

  suppressMessages(save_paper_figure(pw, path, columns = 2))
  expect_true(file.exists(path))
})

test_that("a single plot still resizes through the plain `+` path", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    ggplot2::theme_gray(base_size = 30)

  resized <- colleyRstats:::.resize_figure(p, 7)

  expect_false(inherits(resized, "patchwork"))
  expect_equal(
    as.numeric(resized$theme$axis.text$size),
    7 * colleyRstats:::.COLLEY_TEXT_RATIOS[["axis.text"]]
  )
})

test_that("figure resizing scales our bracket labels and preserves user annotations", {
  old <- ggplot2::theme_get()
  on.exit(ggplot2::theme_set(old), add = TRUE)
  ggplot2::theme_set(colley_theme(base_size = 17))
  d <- data.frame(g = c("A", "B"), y = c(1, 2))
  p <- ggplot2::ggplot(d, ggplot2::aes(g, y)) + ggplot2::geom_point()
  comparisons <- data.frame(asterisk_label = "***")
  comparisons$groups <- list(c("A", "B"))
  p <- colleyRstats:::.add_asterisk_brackets(p, comparisons, d$y) +
    ggsignif::geom_signif(comparisons = list(c("A", "B")), annotations = "custom",
                          y_position = 3, textsize = 8) +
    ggplot2::annotate("text", x = 1, y = 4, label = "custom", size = 6)
  q <- colleyRstats:::.resize_figure(p, 7)
  target <- colleyRstats:::.pt_to_mm(7 * colleyRstats:::.SIGNIF_TEXT_RATIO)
  expect_equal(unique(ggplot2::layer_data(q, 2)$textsize), target)
  expect_equal(unique(ggplot2::layer_data(q, 3)$textsize), 8)
  expect_equal(unique(ggplot2::layer_data(q, 4)$size), 6)
  # ggproto layers are shared environments: resizing must clone the owned
  # layer so a subsequent full-width save still starts from the original.
  expect_equal(unique(ggplot2::layer_data(p, 2)$textsize),
                colleyRstats:::.pt_to_mm(17 * colleyRstats:::.SIGNIF_TEXT_RATIO))
})

test_that("bracket resizing reaches nested patchwork panels", {
  skip_if_not_installed("patchwork")
  d <- data.frame(g = c("A", "B"), y = c(1, 2))
  p <- ggplot2::ggplot(d, ggplot2::aes(g, y)) + ggplot2::geom_point()
  comparisons <- data.frame(asterisk_label = "***")
  comparisons$groups <- list(c("A", "B"))
  p <- colleyRstats:::.add_asterisk_brackets(p, comparisons, d$y)
  pw <- patchwork::wrap_plots(list(p, patchwork::wrap_plots(list(p, p))))
  q <- colleyRstats:::.resize_figure(pw, 7)
  bracket_sizes <- function(plot) {
    own <- vapply(Filter(function(layer) inherits(layer$geom, "GeomSignif"), plot$layers),
                   function(layer) layer$aes_params$textsize, numeric(1))
    nested <- if (inherits(plot, "patchwork")) {
      unlist(lapply(plot$patches$plots, bracket_sizes), use.names = FALSE)
    }
    c(own, nested)
  }
  expect_length(bracket_sizes(q), 3L)
  expect_equal(bracket_sizes(q), rep(colleyRstats:::.pt_to_mm(
    7 * colleyRstats:::.SIGNIF_TEXT_RATIO), 3))
})


test_that("assumption_methods_text skips the variance test for a within design", {
  set.seed(1)
  d <- data.frame(id = rep(1:20, 2), g = rep(c("A", "B"), each = 20), v = rnorm(40))
  expect_message(
    out <- assumption_methods_text(d, x = "g", y = "v", include_homogeneity = TRUE, subject = "id"),
    "`include_homogeneity` is ignored", fixed = TRUE
  )
  expect_no_match(out, "Brown|Levene|variance")
})

test_that("cite_methods cites a method named twice only once", {
  skip_if_not_installed("ggstatsplot")
  once <- suppressMessages(cite_methods("ggstatsplot"))
  twice <- suppressMessages(cite_methods(c("ggstatsplot", "GGSTATSPLOT")))
  expect_identical(twice, once)
})


test_that("assumption_methods_text states an a priori choice by default (C1)", {
  q <- qnorm(seq(0.05, 0.95, length.out = 20))
  d <- data.frame(g = rep(c("A", "B"), each = 20), v = c(q, 3 * q))
  txt <- suppressMessages(assumption_methods_text(d, x = "g", y = "v", include_homogeneity = TRUE))
  expect_match(txt, "chosen a priori", fixed = TRUE)
  expect_match(txt, "Welch", fixed = TRUE)
  expect_match(txt, "did not reject normality", fixed = TRUE)
  expect_match(txt, "this did not determine the test", fixed = TRUE)
  expect_no_match(txt, "therefore", fixed = TRUE)
  d$id <- rep(1:20, 2)
  txt_w <- suppressMessages(assumption_methods_text(d, x = "g", y = "v", subject = "id"))
  expect_match(txt_w, "Greenhouse", fixed = TRUE)
})


test_that("analyze_and_report and report_all warn about ordinal outcomes and leave routing unchanged (C5)", {
  skip_on_cran() # slow
  skip_if_not_installed("ggstatsplot")
  skip_if_not_installed("rstatix")
  set.seed(5)
  d <- data.frame(
    g = factor(rep(c("A", "B"), each = 25)),
    item = rep(1:5, length.out = 50),
    score = rnorm(50)
  )
  expect_warning(
    res <- suppressMessages(analyze_and_report(d, dv = "item", iv = "g")),
    "outcome_type = \"ordinal\"", fixed = TRUE
  )
  expect_s3_class(res$plot, "ggplot")
  # continuous outcomes do not warn
  expect_no_warning(suppressMessages(analyze_and_report(d, dv = "score", iv = "g")))
  # report_all goes through analyze_and_report() for each outcome
  expect_warning(
    suppressMessages(report_all(d, dvs = c("item", "score"), iv = "g")),
    "`item` looks like an ordinal rating"
  )
})


test_that("report_all() writes one file per dependent variable whatever its name", {
  skip_on_cran() # slow
  d <- stats::setNames(mtcars[c("mpg", "hp", "cyl")], c("Speed (km/h)", "speed (km:h)", "cyl"))
  dir <- withr::local_tempdir()
  suppressWarnings(suppressMessages(report_all(d, dvs = names(d)[1:2], iv = "cyl", sink_dir = dir)))
  expect_setequal(list.files(dir), c("Speed (km-h).tex", "speed (km-h)-2.tex"))
})
