test_that("generateEffectPlot returns a ggplot object", {
  set.seed(1)
  # Create dummy data
  df <- data.frame(
    strat = rep(c("A", "B"), each = 10),
    emotion = rep(c("Happy", "Sad"), 10),
    score = rnorm(20)
  )

  # Run function
  p <- generateEffectPlot(
    data = df,
    x = "strat",
    y = "score",
    fillColourGroup = "emotion",
    ytext = "Score",
    xtext = "Strategy"
  )

  # Check if it is a ggplot class
  expect_s3_class(p, "ggplot")
})

test_that("ggstatsplot wrapper bracket labels follow figure resizing", {
  skip_on_cran() # slow
  old <- ggplot2::theme_get()
  on.exit(ggplot2::theme_set(old), add = TRUE)
  ggplot2::theme_set(colley_theme(base_size = 17))
  set.seed(151)
  d <- data.frame(g = factor(rep(c("A", "B", "C"), each = 12)),
                   y = rep(c(0, 5, 10), each = 12) + stats::rnorm(36))
  for (asterisk in c(FALSE, TRUE)) {
    p <- if (asterisk) {
      suppressMessages(ggbetweenstatsWithPriorNormalityCheckAsterisk(
        d, "g", "y", "Score", c("A", "B", "C")))
    } else {
      suppressMessages(ggbetweenstatsWithPriorNormalityCheck(d, "g", "y", "Score"))
    }
    q <- colleyRstats:::.resize_figure(p, 7)
    brackets <- which(vapply(q$layers, function(layer) inherits(layer$geom, "GeomSignif"), logical(1)))
    expect_gt(length(brackets), 0L)
    for (i in brackets) {
      expect_equal(unique(ggplot2::layer_data(q, i)$textsize),
                    colleyRstats:::.pt_to_mm(7 * colleyRstats:::.SIGNIF_TEXT_RATIO))
    }
  }
})

test_that("generateEffectPlot errors on unknown effect type", {
  set.seed(1)
  df <- data.frame(
    strat = rep(c("A", "B"), each = 10),
    emotion = rep(c("Happy", "Sad"), 10),
    score = rnorm(20)
  )

  expect_error(
    generateEffectPlot(
      data = df,
      x = "strat",
      y = "score",
      fillColourGroup = "emotion",
      shownEffect = "unknown"
    ),
    "wrong effect defined"
  )
})

test_that("generateMoboPlot returns a ggplot object", {
  set.seed(1)
  df <- data.frame(
    Iteration = 1:10,
    score = rnorm(10),
    ConditionID = rep(c("A", "B"), each = 5)
  )

  p <- generateMoboPlot(df, x = "Iteration", y = "score")
  expect_s3_class(p, "ggplot")
})

test_that("generateMoboPlot2 returns a ggplot object", {
  set.seed(1)
  df <- data.frame(
    Iteration = 1:10,
    score = rnorm(10),
    ConditionID = rep(c("A", "B"), each = 5),
    Phase = rep(c("sampling", "optimization"), each = 5)
  )

  p <- generateMoboPlot2(
    data = df,
    x = "Iteration",
    y = "score",
    phaseCol = "Phase",
    fillColourGroup = "ConditionID"
  )
  expect_s3_class(p, "ggplot")
})

test_that("generateMoboPlot2 rejects data without both phases", {
  set.seed(1)
  df <- data.frame(
    Iteration = 1:10,
    score = rnorm(10),
    ConditionID = rep(c("A", "B"), each = 5),
    Phase = rep("optimization", 10)
  )

  # Used to silently produce -Inf annotation positions
  expect_error(
    generateMoboPlot2(data = df, x = "Iteration", y = "score"),
    "sampling"
  )
})

test_that("generateMoboPlot2 uses documented default grouping and labels", {
  set.seed(1)
  df <- data.frame(
    Iteration = 1:10,
    score = rnorm(10),
    ConditionID = rep(c("value_only", "llm_only"), each = 5),
    Phase = rep(c("sampling", "optimization"), each = 5)
  )

  p <- generateMoboPlot2(
    data = df,
    x = "Iteration",
    y = "score",
    fillLabels = c(value_only = "Value Only", llm_only = "LLM Only")
  )

  expect_s3_class(p, "ggplot")
  expect_equal(p$labels$x, "Iteration")
  expect_equal(p$labels$y, "Score")
  expect_true(any(vapply(p$scales$scales, inherits, logical(1), what = "ScaleDiscrete")))
})

test_that("a condition that starts later does not change the colours of an animation", {
  skip_on_cran() # slow
  # Until the first iteration of A, B had the colour of A.
  set.seed(1)
  d <- data.frame(Iteration = c(rep(1:8, 2), 5:8), ConditionID = rep(c("B", "A"), c(16, 4)), score = stats::rnorm(20),
                  Phase = c(rep(rep(c("sampling", "optimization"), each = 4), 2), rep("optimization", 4)))
  p <- generateMoboPlot2(d, y = "score")
  point_colours <- function(p) unique(suppressWarnings(ggplot2::layer_data(p, 1L))[c("group", "colour")])
  all <- point_colours(p)
  p$data <- p$data[p$data$Iteration <= 2, ]
  expect_identical(point_colours(p)$colour, all$colour[all$group == 2L])
  legend <- suppressWarnings(ggplot2::get_guide_data(p, "colour"))
  expect_identical(as.character(legend$.label), c("A", "B"))
})

test_that("generateMoboPlot2 warns when the phases overlap", {
  set.seed(1)
  d <- data.frame(Iteration = rep(1:10, 2), ConditionID = rep(c("cold", "warm"), each = 10), score = stats::rnorm(20),
                  Phase = rep(c("sampling", "optimization", "sampling", "optimization"), c(6, 4, 2, 8)))
  expect_warning(
    generateMoboPlot2(d, y = "score"),
    "one boundary between the phases, after iteration 6. The optimization starts earlier in `warm` (iteration 3).", fixed = TRUE
  )
  expect_no_warning(generateMoboPlot2(d[d$ConditionID == "warm", ], y = "score"))
})

test_that("the MOBO plots treat numeric codes as groups and need a numeric objective", {
  set.seed(1)
  d <- data.frame(Iteration = rep(1:10, 2), ConditionID = rep(1:2, each = 10), score = stats::rnorm(20),
                  Phase = rep(c("sampling", "optimization"), each = 5))
  for (p in list(generateMoboPlot(d, "Iteration", "score"), generateMoboPlot2(d, y = "score"))) {
    expect_length(unique(suppressWarnings(ggplot2::layer_data(p, 1L))$colour), 2L)
  }
  d$score <- as.character(d$score)
  expect_error(generateMoboPlot(d, "Iteration", "score"), "`score` must be numeric")
  expect_error(generateMoboPlot2(d, y = "score"), "`score` must be numeric")
})

test_that("animate_mobo2 needs more than one iteration", {
  set.seed(1)
  skip_if_not_installed("av")
  df <- data.frame(
    Iteration = rep(1, 10),
    score = rnorm(10),
    ConditionID = rep(c("A", "B"), each = 5),
    Phase = rep(c("sampling", "optimization"), each = 5)
  )

  expect_error(
    suppressWarnings(animate_mobo2(df, y = "score", filename = tempfile(fileext = ".mp4"))),
    "at least two iterations"
  )
})

test_that("animate_mobo2 writes a video of the run", {
  skip_on_cran()
  skip_if_not_installed("av")
  skip_if_not_installed("Hmisc")

  set.seed(1)
  df <- data.frame(
    Iteration   = rep(1:4, each = 4),
    ConditionID = rep(rep(c("A", "B"), each = 2), 4),
    Phase       = rep(c("sampling", "optimization"), each = 8),
    score       = 0.3 + 0.05 * rep(1:4, each = 4) + rnorm(16, sd = 0.05)
  )
  out <- tempfile(fileext = ".mp4")

  expect_message(
    animate_mobo2(
      df,
      y = "score", filename = out,
      width = 3, height = 2, dpi = 100, end_pause = 0
    ),
    "Saved animation"
  )
  expect_true(file.exists(out))
  expect_gt(file.size(out), 0)
})

# The label that a plot shows for each level of its x-axis
axis_labels <- function(p) {
  ax <- suppressWarnings(ggplot2::ggplot_build(p))$layout$panel_params[[1L]]$x
  stats::setNames(as.character(ax$get_labels()), ax$get_breaks())
}

test_that("axis labels stay with their level when a level has no data", {
  skip_on_cran() # slow
  # The labels were assigned by position: "explicit" got the label of "ambient".
  set.seed(1)
  d <- data.frame(id = rep(1:12, 3), cond = rep(c("a", "b", "c"), each = 12), g = c("f", "m"), y = stats::rnorm(36))
  d$y[d$cond == "b"] <- NA
  labels <- c("Baseline", "Ambient", "Explicit")
  shown <- c(a = "Baseline", c = "Explicit")
  expect_identical(axis_labels(generateEffectPlot(d, "cond", "y", "g", xLabelsOverwrite = labels)), shown)
  expect_identical(axis_labels(generateEffectPlot(d, "cond", "y", "g", xLabelsOverwrite = labels[-2L])), shown)
  expect_identical(axis_labels(ggbetweenstatsWithPriorNormalityCheckAsterisk(d, "cond", "y", "Y", labels)), shown)
  # Also a level of the factor that never occurs, and labels with names
  d$cond <- factor(d$cond, c("a", "b", "c", "d"))
  expect_identical(axis_labels(ggbetweenstatsWithPriorNormalityCheck(d, "cond", "y", "Y", c(labels, "Never"))), shown)
  out <- suppressMessages(analyze_and_report(d, "y", "cond", xlabels = labels))
  expect_identical(axis_labels(out$plot), shown)
  expect_identical(axis_labels(generateEffectPlot(d, "cond", "y", "g", xLabelsOverwrite = c(c = "Explicit"))),
                   c(a = "a", c = "Explicit"))
  expect_warning(
    generateEffectPlot(d, "cond", "y", "g", xLabelsOverwrite = c(A = "Baseline")), "`cond` has no level 'A'"
  )
})

test_that("an outcome that is not numeric is an error", {
  # "7" was drawn at 2, because the text has the levels "1" and "7".
  d <- data.frame(id = 1:12, cond = rep(c("a", "b"), each = 6), g = c("k", "l"), y = as.character(c(1, 7)))
  expect_error(generateEffectPlot(d, "cond", "y", "g"), "`y` must be numeric. It has the class 'character'")
  d$y <- factor(d$y)
  expect_error(ggbetweenstatsWithPriorNormalityCheck(d, "cond", "y", "Y"), "`y` must be numeric. It has the class 'factor'")
  expect_error(ggwithinstatsWithPriorNormalityCheckAsterisk(d, "cond", "y", "Y", c("A", "B"), subject = "id"), "must be numeric")
  expect_error(analyze_and_report(d, "y", "cond"), "`y` must be numeric")
})

test_that("generateEffectPlot treats numeric codes as groups and as labelled conditions", {
  set.seed(1)
  d <- data.frame(cond = rep(1:3, each = 10), g = 1:2, y = stats::rnorm(30))
  p <- generateEffectPlot(d, "cond", "y", "g", xLabelsOverwrite = c("Low", "Mid", "High"))
  expect_identical(axis_labels(p), c(`1` = "Low", `2` = "Mid", `3` = "High"))
  expect_length(unique(ggplot2::layer_data(p, 1L)$colour), 2L)
})

test_that("the legend of the main effect does not cover the colours of the groups", {
  set.seed(1)
  d <- data.frame(cond = rep(c("a", "b"), each = 10), g = c("k", "l"), y = stats::rnorm(20))
  point_colours <- function(effect) {
    p <- generateEffectPlot(d, "cond", "y", "g", effectLegend = TRUE, shownEffect = effect, legendPos = c(0.9, 0.8))
    grobs <- ggplot2::ggplotGrob(p)
    keys <- character(0)
    walk <- function(g) {
      if (inherits(g, "points")) keys <<- c(keys, g$gp$col)
      for (k in c(g$grobs, g$children)) walk(k)
    }
    for (box in grobs$grobs[grepl("guide-box", grobs$layout$name)]) walk(box)
    keys
  }
  # One point per group in its colour, and one black point in the legend of the effect
  for (effect in c("main", "interaction")) {
    keys <- point_colours(effect)
    expect_length(keys, 3L)
    expect_length(unique(keys), 3L)
  }
})

test_that("text with markup follows the size of the figure", {
  skip_if_not_installed("ggtext")
  d <- data.frame(cond = rep(c("a", "b"), each = 10), g = c("k", "l"), y = 1:20)
  p <- .resize_figure(generateEffectPlot(d, "cond", "y", "g", useLatexMarkup = TRUE), 7)
  size <- function(e) ggplot2::calc_element(e, ggplot2::theme_get() + p$theme)$size
  # They stayed at 18 and 17 pt.
  expect_equal(c(size("axis.title.y"), size("axis.text.x"), size("legend.text")), c(8.05, 7, 6.3))
})

test_that("generateEffectPlot names its axes after the columns", {
  # The titles were "testxlab" and "testylab".
  p <- generateEffectPlot(expand.grid(cond = c("a", "b"), group = c("k", "l"), score = 1:3), "cond", "score", "group")
  expect_identical(c(p$labels$x, p$labels$y), c("cond", "score"))
})

test_that("generateEffectPlot applies custom axis and legend labels", {
  set.seed(1)
  df <- data.frame(
    strat = rep(c("A", "B"), each = 10),
    emotion = rep(c("Happy", "Sad"), 10),
    score = rnorm(20)
  )

  p <- generateEffectPlot(
    data = df,
    x = "strat",
    y = "score",
    fillColourGroup = "emotion",
    ytext = "Custom Y",
    xtext = "Custom X",
    legendHeading = "Emotion",
    effectLegend = TRUE,
    effectDescription = "Overall mean"
  )

  expect_equal(p$labels$x, "Custom X")
  expect_equal(p$labels$y, "Custom Y")
  expect_equal(p$labels$colour, "Emotion")
  expect_equal(p$labels$fill, "Emotion")
})

test_that("plot wrappers reject unknown column names with a clear error", {
  set.seed(1)
  main_df <- data.frame(
    CondID = factor(rep(c("A", "B"), each = 15)),
    tlx_mental = rnorm(30)
  )

  expect_error(
    ggbetweenstatsWithPriorNormalityCheck(
      data = main_df, x = "Cond_typo", y = "tlx_mental", ylab = "Mental Demand"
    ),
    "'Cond_typo' not found"
  )
  expect_error(
    generateEffectPlot(
      data = main_df, x = "CondID", y = "missing_dv", fillColourGroup = "CondID"
    ),
    "'missing_dv' not found"
  )
})

test_that("plot wrappers warn when xlabels length does not match the groups", {
  set.seed(1)
  main_df <- data.frame(
    CondID = factor(rep(c("A", "B", "C"), each = 10)),
    tlx_mental = rnorm(30)
  )

  expect_warning(
    ggbetweenstatsWithPriorNormalityCheck(
      data = main_df, x = "CondID", y = "tlx_mental",
      ylab = "Mental Demand", xlabels = c("Only", "Two")
    ),
    "xlabels"
  )
})

test_that("ggwithinstatsWithPriorNormalityCheck returns a ggplot object", {
  set.seed(1)
  skip_on_cran() # slow
  main_df <- data.frame(
    Participant = factor(rep(1:10, each = 3)),
    CondID = factor(rep(c("A", "B", "C"), times = 10)),
    tlx_mental = rnorm(30)
  )

  p <- ggwithinstatsWithPriorNormalityCheck(
    data = main_df,
    x = "CondID",
    y = "tlx_mental",
    ylab = "Mental Demand",
    subject = "Participant"
  )
  expect_s3_class(p, "ggplot")
})

test_that("ggbetweenstatsWithPriorNormalityCheck returns a ggplot object", {
  set.seed(1)
  main_df <- data.frame(
    CondID = factor(rep(c("A", "B"), each = 15)),
    tlx_mental = rnorm(30)
  )

  p <- ggbetweenstatsWithPriorNormalityCheck(
    data = main_df,
    x = "CondID",
    y = "tlx_mental",
    ylab = "Mental Demand",
    xlabels = c("A", "B")
  )
  expect_s3_class(p, "ggplot")
})

test_that("ggbetweenstatsWithPriorNormalityCheckAsterisk returns a ggplot object", {
  set.seed(1)
  main_df <- data.frame(
    CondID = factor(rep(c("A", "B"), each = 15)),
    tlx_mental = rnorm(30)
  )

  p <- ggbetweenstatsWithPriorNormalityCheckAsterisk(
    data = main_df,
    x = "CondID",
    y = "tlx_mental",
    ylab = "Mental Demand",
    xlabels = c("A", "B")
  )
  expect_s3_class(p, "ggplot")
})

test_that("ggwithinstatsWithPriorNormalityCheckAsterisk returns a ggplot object", {
  set.seed(1)
  skip_on_cran() # slow
  main_df <- data.frame(
    Participant = factor(rep(1:10, each = 3)),
    CondID = factor(rep(c("A", "B", "C"), times = 10)),
    tlx_mental = rnorm(30)
  )

  p <- ggwithinstatsWithPriorNormalityCheckAsterisk(
    data = main_df,
    x = "CondID",
    y = "tlx_mental",
    ylab = "Mental Demand",
    xlabels = c("A", "B", "C"),
    subject = "Participant"
  )
  expect_s3_class(p, "ggplot")
})


# ---------------------------------------------------------------------------
# Within-subjects pairing (`subject`)
# ---------------------------------------------------------------------------

# Repeated-measures toy data with a large between-participant spread and a
# small, consistent condition effect: the paired test finds it easily, a test
# that pairs the wrong rows does not.
within_df <- function(n = 20, seed = 1) {
  set.seed(seed)
  d <- data.frame(
    pid = rep(seq_len(n), 3),
    cond = factor(rep(c("A", "B", "C"), each = n))
  )
  d$y <- rnorm(n, 0, 5)[d$pid] + c(0, 1, 2)[as.integer(d$cond)] + rnorm(3 * n, 0, 0.5)
  d
}

omnibus <- function(p) {
  st <- ggstatsplot::extract_stats(p)$subtitle_data
  c(statistic = st$statistic[1], p.value = st$p.value[1])
}

test_that("within wrappers require `subject`", {
  d <- within_df()
  expect_error(
    ggwithinstatsWithPriorNormalityCheck(d, "cond", "y", ylab = "Y"),
    "`subject` is required for a within-subjects"
  )
  expect_error(
    ggwithinstatsWithPriorNormalityCheck(d, "cond", "y", ylab = "Y", subject = NULL),
    "paired by row order"
  )
  expect_error(
    ggwithinstatsWithPriorNormalityCheckAsterisk(d, "cond", "y", ylab = "Y", xlabels = c("A", "B", "C")),
    "`subject` is required"
  )
  expect_error(
    ggwithinstatsWithPriorNormalityCheck(d, "cond", "y", ylab = "Y", subject = "pid_typo"),
    "'pid_typo' not found"
  )
})

test_that("within wrapper pairs by participant, not by row order", {
  skip_on_cran() # slow
  d <- within_df()
  shuffled <- d
  rows_b <- which(shuffled$cond == "B")
  set.seed(99)
  shuffled[rows_b, ] <- shuffled[sample(rows_b), ]

  p_sorted <- ggwithinstatsWithPriorNormalityCheck(d, "cond", "y", ylab = "Y", subject = "pid")
  p_shuffled <- ggwithinstatsWithPriorNormalityCheck(shuffled, "cond", "y", ylab = "Y", subject = "pid")

  # Before the fix, shuffling one condition's rows re-paired the observations
  # and moved p from ~1e-15 to ~0.16.
  expect_equal(omnibus(p_shuffled), omnibus(p_sorted))
  expect_lt(omnibus(p_sorted)[["p.value"]], 1e-6)
  pw_sorted <- ggstatsplot::extract_stats(p_sorted)$pairwise_comparisons_data
  pw_shuffled <- ggstatsplot::extract_stats(p_shuffled)$pairwise_comparisons_data
  expect_equal(pw_shuffled$p.value, pw_sorted$p.value)
})

test_that("asterisk within wrapper pairs by participant, not by row order", {
  set.seed(1)
  skip_on_cran() # slow
  d <- within_df()
  shuffled <- d[sample(nrow(d)), ]

  brackets <- function(p) {
    sig <- Filter(function(l) inherits(l$geom, "GeomSignif"), p$layers)
    expect_length(sig, 1L)
    sig[[1]]$stat_params$annotations
  }
  p_sorted <- suppressMessages(ggwithinstatsWithPriorNormalityCheckAsterisk(
    d, "cond", "y", ylab = "Y", xlabels = c("A", "B", "C"), subject = "pid"
  ))
  p_shuffled <- suppressMessages(ggwithinstatsWithPriorNormalityCheckAsterisk(
    shuffled, "cond", "y", ylab = "Y", xlabels = c("A", "B", "C"), subject = "pid"
  ))
  expect_equal(omnibus(p_shuffled), omnibus(p_sorted))
  expect_identical(brackets(p_shuffled), brackets(p_sorted))

  # The brackets carry the participant-paired, Holm-adjusted post-hoc p-values
  # that ggstatsplot computes for the same data.
  ref <- ggstatsplot::extract_stats(
    ggwithinstatsWithPriorNormalityCheck(d, "cond", "y", ylab = "Y", subject = "pid")
  )$pairwise_comparisons_data
  expected <- .p_to_asterisk(ref$p.value)
  expect_identical(brackets(p_sorted), expected[!is.na(expected)])
})

test_that("the pairwise p-values of independent groups are adjusted once", {
  skip_on_cran() # slow
  # The Games-Howell test adjusts for all pairs. 'ggstatsplot' adds the Holm adjustment.
  k <- 4L
  n <- 12L
  d <- data.frame(g = factor(rep(LETTERS[1:k], each = n)))
  d$y <- c(0, 1.2, 2.1, 0.4)[d$g] + c(1, 1.5, 2, 1)[d$g] * stats::qnorm(stats::ppoints(n))
  m <- tapply(d$y, d$g, mean)
  v <- tapply(d$y, d$g, stats::var) / n
  pairs <- utils::combn(LETTERS[1:k], 2L)
  v1 <- v[pairs[1L, ]]
  v2 <- v[pairs[2L, ]]
  p_ref <- as.numeric(stats::ptukey(
    sqrt(2) * abs(m[pairs[1L, ]] - m[pairs[2L, ]]) / sqrt(v1 + v2), k,
    (v1 + v2)^2 / ((v1^2 + v2^2) / (n - 1)), lower.tail = FALSE
  ))
  annotations <- function(p) {
    unname(unlist(lapply(p$layers, function(l) if (inherits(l$geom, "GeomSignif")) l$stat_params$annotations)))
  }

  p <- suppressMessages(ggbetweenstatsWithPriorNormalityCheck(d, "g", "y", ylab = "Y", showPairwiseComp = TRUE))
  tab <- ggstatsplot::extract_stats(p)$pairwise_comparisons_data
  expect_identical(paste(tab$group1, tab$group2), paste(pairs[1L, ], pairs[2L, ]))
  expect_equal(as.numeric(tab$p.value), p_ref, tolerance = 1e-6)
  expect_length(annotations(p), sum(p_ref < 0.05))
  expect_true(all(grepl("[adj.]", annotations(p), fixed = TRUE)))

  stars <- suppressMessages(ggbetweenstatsWithPriorNormalityCheckAsterisk(
    d, "g", "y", ylab = "Y", xlabels = LETTERS[1:k]
  ))
  expect_identical(annotations(stars), .p_to_asterisk(p_ref)[p_ref < 0.05])
})

test_that("a significance bracket leaves room for the label of the bracket below", {
  skip_on_cran() # slow
  d <- data.frame(g = factor(rep(c("a", "b", "c"), each = 10)), y = c(1:10, 21:30, 41:50))
  p_values <- ggbetweenstatsWithPriorNormalityCheck(d, "g", "y", ylab = "Y", showPairwiseComp = TRUE)
  asterisks <- ggbetweenstatsWithPriorNormalityCheckAsterisk(d, "g", "y", ylab = "Y", xlabels = c("a", "b", "c"))
  for (p in list(p_values, asterisks)) {
    i <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomSignif"), logical(1)))
    brackets <- ggplot2::layer_data(p, i)
    lines <- sort(unique(tapply(brackets$yend, brackets$group, max)))
    expect_length(lines, 3L)
    expect_true(all(diff(lines) >= 0.08 * diff(range(d$y)) - 1e-8))
    # The tips point down, to the labels.
    tips <- with(brackets, abs(y - yend)[x == xend])
    expect_length(tips, 6L)
    expect_true(all(tips <= 0.02 * diff(range(d$y))))
  }
})

test_that("a participant missing a condition is dropped, with a message", {
  skip_on_cran() # slow
  d <- within_df()
  incomplete <- d[!(d$pid == 7 & d$cond == "B"), ]

  expect_message(
    p_dropped <- ggwithinstatsWithPriorNormalityCheck(incomplete, "cond", "y", ylab = "Y", subject = "pid"),
    "dropped 1 of 20 participants.*: 7\\."
  )
  # Identical to analysing the complete participants only. Before the fix the
  # missing cell shifted the pairing of every later participant.
  p_complete <- ggwithinstatsWithPriorNormalityCheck(d[d$pid != 7, ], "cond", "y", ylab = "Y", subject = "pid")
  expect_equal(omnibus(p_dropped), omnibus(p_complete))

  # A missing outcome counts as a missing condition
  na_cell <- d
  na_cell$y[na_cell$pid == 3 & na_cell$cond == "C"] <- NA
  expect_message(
    ggwithinstatsWithPriorNormalityCheck(na_cell, "cond", "y", ylab = "Y", subject = "pid"),
    "dropped 1 of 20 participants.*: 3\\."
  )
})

test_that("more than one row per participant and condition is an error", {
  d <- within_df()
  duplicated_trial <- rbind(d, d[d$pid == 4 & d$cond == "A", ])
  expect_error(
    ggwithinstatsWithPriorNormalityCheck(duplicated_trial, "cond", "y", ylab = "Y", subject = "pid"),
    "More than one row per participant and condition.*participant 4.*aggregate"
  )
  expect_error(
    ggwithinstatsWithPriorNormalityCheckAsterisk(duplicated_trial, "cond", "y", ylab = "Y",
                                                 xlabels = c("A", "B", "C"), subject = "pid"),
    "aggregate repeated trials"
  )
})


# ---------------------------------------------------------------------------
# Arguments that ggstatsplot had silently stopped honouring
# ---------------------------------------------------------------------------

has_signif <- function(p) any(vapply(p$layers, function(l) inherits(l$geom, "GeomSignif"), logical(1)))

test_that("showPairwiseComp = FALSE removes the brackets", {
  set.seed(1)
  skip_on_cran() # slow
  d <- within_df()
  on <- ggwithinstatsWithPriorNormalityCheck(d, "cond", "y", ylab = "Y", subject = "pid",
                                             showPairwiseComp = TRUE)
  off <- ggwithinstatsWithPriorNormalityCheck(d, "cond", "y", ylab = "Y", subject = "pid",
                                              showPairwiseComp = FALSE)
  expect_true(has_signif(on))
  expect_false(has_signif(off))

  between <- data.frame(g = factor(rep(c("A", "B", "C"), each = 15)),
                        y = c(rnorm(15, 0), rnorm(15, 3), rnorm(15, 6)))
  expect_false(has_signif(
    ggbetweenstatsWithPriorNormalityCheck(between, "g", "y", ylab = "Y", showPairwiseComp = FALSE)
  ))
  expect_error(
    ggbetweenstatsWithPriorNormalityCheck(between, "g", "y", ylab = "Y", showPairwiseComp = "yes"),
    "TRUE or FALSE"
  )
})

test_that("plotType hides the violin or the box", {
  set.seed(1)
  skip_on_cran() # slow
  d <- within_df()
  geom_data <- function(p, geom) {
    i <- which(vapply(p$layers, function(l) inherits(l$geom, geom), logical(1)))
    ggplot2::layer_data(p, i)
  }
  hidden <- function(ld) all(ld$xmin == ld$xmax) && all(is.na(ld$colour))

  box <- ggwithinstatsWithPriorNormalityCheck(d, "cond", "y", ylab = "Y", subject = "pid", plotType = "box")
  expect_true(hidden(geom_data(box, "GeomViolin")))
  expect_false(hidden(geom_data(box, "GeomBoxplot")))

  violin <- ggwithinstatsWithPriorNormalityCheck(d, "cond", "y", ylab = "Y", subject = "pid", plotType = "violin")
  expect_true(hidden(geom_data(violin, "GeomBoxplot")))
  expect_false(hidden(geom_data(violin, "GeomViolin")))

  both <- ggwithinstatsWithPriorNormalityCheck(d, "cond", "y", ylab = "Y", subject = "pid")
  expect_false(hidden(geom_data(both, "GeomViolin")))
  expect_false(hidden(geom_data(both, "GeomBoxplot")))

  between <- data.frame(g = factor(rep(c("A", "B"), each = 15)), y = rnorm(30))
  bbox <- ggbetweenstatsWithPriorNormalityCheck(between, "g", "y", ylab = "Y", plotType = "box")
  expect_true(hidden(geom_data(bbox, "GeomViolin")))

  expect_error(
    ggbetweenstatsWithPriorNormalityCheck(between, "g", "y", ylab = "Y", plotType = "bar"),
    "plotType"
  )
})

test_that("between wrappers no longer run an (ignored) Levene test", {
  set.seed(1)
  skip_on_cran() # slow
  local_mocked_bindings(check_homogeneity_by_group = function(...) stop("Levene should not run"))
  between <- data.frame(g = factor(rep(c("A", "B", "C"), each = 15)), y = rnorm(45))
  expect_s3_class(
    ggbetweenstatsWithPriorNormalityCheck(between, "g", "y", ylab = "Y"),
    "ggplot"
  )
  expect_s3_class(
    suppressMessages(ggbetweenstatsWithPriorNormalityCheckAsterisk(between, "g", "y", ylab = "Y",
                                                                   xlabels = c("A", "B", "C"))),
    "ggplot"
  )
})

test_that("a non-parametric test is labelled with medians, a parametric one with means", {
  skip_on_cran() # slow
  centrality_labels <- function(p) {
    i <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomLabelRepel"), logical(1)))
    vapply(ggplot2::layer_data(p, i)$label, function(e) paste(deparse(e), collapse = ""), character(1))
  }
  set.seed(3)
  skewed <- data.frame(pid = rep(1:15, 3), cond = factor(rep(c("A", "B", "C"), each = 15)))
  skewed$y <- rexp(45)^3
  np <- ggwithinstatsWithPriorNormalityCheck(skewed, "cond", "y", ylab = "Y", subject = "pid",
                                             selection = "pretest")
  expect_match(ggstatsplot::extract_stats(np)$subtitle_data$method, "Friedman")
  expect_true(all(grepl("median", centrality_labels(np))))

  par <- ggwithinstatsWithPriorNormalityCheck(within_df(), "cond", "y", ylab = "Y", subject = "pid")
  expect_true(all(grepl("mean", centrality_labels(par))))

  skewed_between <- data.frame(g = factor(rep(c("A", "B", "C"), each = 15)), y = rexp(45)^3)
  npb <- ggbetweenstatsWithPriorNormalityCheck(skewed_between, "g", "y", ylab = "Y", selection = "pretest")
  expect_match(ggstatsplot::extract_stats(npb)$subtitle_data$method, "Kruskal")
  expect_true(all(grepl("median", centrality_labels(npb))))
})


# ---------------------------------------------------------------------------
# Realistic column names and condition codes
# ---------------------------------------------------------------------------

realistic_df <- function() {
  set.seed(5)
  n <- 15
  d <- data.frame(`Participant ID` = rep(seq_len(n), 3), ConditionID = rep(1:3, each = n),
                  check.names = FALSE)
  d$`Mental Demand` <- rnorm(n, 50, 10)[d$`Participant ID`] + 5 * d$ConditionID + rnorm(3 * n, 0, 3)
  d
}

test_that("wrappers accept non-syntactic names and numeric condition codes", {
  skip_on_cran() # slow
  d <- realistic_df()

  # Used to fail with "unexpected symbol" (Mental Demand) and "Levene's test is
  # not appropriate with quantitative explanatory variables" (ConditionID 1:3).
  pb <- ggbetweenstatsWithPriorNormalityCheck(d, "ConditionID", "Mental Demand", ylab = "Mental Demand")
  expect_s3_class(pb, "ggplot")
  expect_true(nrow(ggstatsplot::extract_stats(pb)$pairwise_comparisons_data) == 3L)

  pba <- suppressMessages(ggbetweenstatsWithPriorNormalityCheckAsterisk(
    d, "ConditionID", "Mental Demand", ylab = "Mental Demand", xlabels = c("1", "2", "3")
  ))
  expect_s3_class(pba, "ggplot")

  pw <- ggwithinstatsWithPriorNormalityCheck(d, "ConditionID", "Mental Demand",
                                             ylab = "Mental Demand", subject = "Participant ID")
  expect_equal(ggstatsplot::extract_stats(pw)$pairwise_comparisons_data$group1, c("1", "1", "2"))

  pwa <- suppressMessages(ggwithinstatsWithPriorNormalityCheckAsterisk(
    d, "ConditionID", "Mental Demand", ylab = "Mental Demand",
    xlabels = c("1", "2", "3"), subject = "Participant ID"
  ))
  expect_true(has_signif(pwa))

  # The Bayes-factor caption used to vanish silently for a non-syntactic name
  # (BayesFactor cannot rebuild its model frame from "Mental Demand").
  expect_false(is.null(ggstatsplot::extract_stats(pb)$caption_data))
  expect_false(is.null(ggstatsplot::extract_stats(pw)$caption_data))
})

test_that("analyze_and_report handles non-syntactic names and numeric codes", {
  skip_on_cran() # slow
  d <- realistic_df()
  res_w <- suppressMessages(analyze_and_report(
    d, dv = "Mental Demand", iv = "ConditionID", design = "within", subject = "Participant ID"
  ))
  expect_s3_class(res_w$plot, "ggplot")
  expect_true(length(res_w$posthoc) > 0)

  # The same numbers read as 45 independent participants
  between <- d
  between$`Participant ID` <- seq_len(nrow(between))
  res_b <- suppressMessages(analyze_and_report(between, dv = "Mental Demand", iv = "ConditionID",
                                               subject = "Participant ID"))
  expect_s3_class(res_b$plot, "ggplot")
})


# ---------------------------------------------------------------------------
# Asterisk brackets with two conditions follow the figure's own test
# ---------------------------------------------------------------------------

test_that("two-group asterisk brackets use the omnibus test shown in the subtitle", {
  # Seeds picked so that the post-hoc machinery and the omnibus test disagree
  # about significance: Mann-Whitney p = .053 vs Dunn p = .0496 (between), and
  # Wilcoxon signed-rank p = .031 vs Durbin-Conover p = .082 (within). The old
  # code drew the post-hoc verdict above a subtitle reporting the other test.
  set.seed(108)
  b <- data.frame(g = factor(rep(c("A", "B"), each = 12)), y = c(rexp(12), rexp(12) + 0.6))
  pb <- suppressMessages(ggbetweenstatsWithPriorNormalityCheckAsterisk(b, "g", "y", ylab = "Y",
                                                                       xlabels = c("A", "B"),
                                                                       selection = "pretest"))
  expect_gt(omnibus(pb)[["p.value"]], 0.05)
  expect_false(has_signif(pb))

  set.seed(14)
  n <- 12
  w <- data.frame(pid = rep(1:n, 2), g = factor(rep(c("A", "B"), each = n)))
  w$y <- rnorm(n)[w$pid] + c(rexp(n), rexp(n) + 0.5)
  pw <- suppressMessages(ggwithinstatsWithPriorNormalityCheckAsterisk(w, "g", "y", ylab = "Y",
                                                                      xlabels = c("A", "B"),
                                                                      subject = "pid", selection = "pretest"))
  expect_match(ggstatsplot::extract_stats(pw)$subtitle_data$method, "signed rank")
  sig <- Filter(function(l) inherits(l$geom, "GeomSignif"), pw$layers)
  expect_length(sig, 1L)
  expect_identical(sig[[1]]$stat_params$annotations, .p_to_asterisk(omnibus(pw)[["p.value"]]))
})


# ---------------------------------------------------------------------------
# generateEffectPlot
# ---------------------------------------------------------------------------

test_that("generateEffectPlot's main effect is the unweighted mean of cell means", {
  skip_if_not_installed("Hmisc") # the default error bars bootstrap via Hmisc
  # Unbalanced: at x = A the high group has 9 rows, at x = B only 1. The raw
  # marginal means are 9 and 1; the cell means average to 5 and 5.
  df <- data.frame(
    x = rep(c("A", "A", "B", "B"), times = c(9, 1, 1, 9)),
    g = rep(c("high", "low", "high", "low"), times = c(9, 1, 1, 9)),
    y = rep(c(10, 0, 10, 0), times = c(9, 1, 1, 9))
  )
  for (effect in c("main", "interaction")) {
    p <- suppressWarnings(generateEffectPlot(df, "x", "y", "g", shownEffect = effect))
    big <- which(vapply(p$layers, function(l) isTRUE(l$aes_params$size == 6), logical(1)))
    expect_length(big, 1L)
    expect_equal(ggplot2::layer_data(p, big)$y, c(5, 5))
  }
})

test_that("generateEffectPlot warns about the unused numberColors", {
  set.seed(1)
  df <- data.frame(strat = rep(c("A", "B"), each = 10), emotion = rep(c("Happy", "Sad"), 10),
                   score = rnorm(20))
  lifecycle::expect_deprecated(
    generateEffectPlot(df, "strat", "score", "emotion", numberColors = 6)
  )
})

test_that("generateEffectPlot gives Cousineau-Morey intervals with a subject", {
  skip_if_not_installed("emmeans")
  set.seed(2)
  n <- 12
  d <- expand.grid(pid = factor(1:n), A = c("a1", "a2"), B = c("b1", "b2", "b3"))
  d$y <- rnorm(n, 0, 3)[d$pid] + (d$A == "a2") + as.integer(d$B) * 0.5 + rnorm(nrow(d))

  p <- generateEffectPlot(d, "A", "y", "B", subject = "pid")
  eb <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1)))
  ld <- ggplot2::layer_data(p, eb)

  # By hand: normalise, then t-interval with the Morey correction (M = 6).
  norm <- d$y - ave(d$y, d$pid) + mean(d$y)
  cell <- interaction(d$A, d$B)
  half <- tapply(norm, cell, function(v) stats::qt(0.975, length(v) - 1) * sd(v) / sqrt(length(v))) *
    sqrt(6 / 5)
  means <- tapply(d$y, cell, mean)
  expect_equal(sort(ld$ymax - ld$ymin), sort(as.numeric(2 * half)))
  expect_equal(sort((ld$ymax + ld$ymin) / 2), sort(as.numeric(means)))

  # Much narrower than the between-subject interval, which carries the
  # participant spread (sd 3) the within comparison does not depend on.
  between_half <- tapply(d$y, cell, function(v) stats::qt(0.975, length(v) - 1) * sd(v) / sqrt(length(v)))
  expect_true(all(sort(ld$ymax - ld$ymin) < sort(as.numeric(2 * between_half))))

  # Same numbers as afex's within-subject error bars, incl. a mixed design
  skip_if_not_installed("afex")
  fit <- suppressMessages(afex::aov_ez(id = "pid", dv = "y", data = d, within = c("A", "B")))
  ref <- afex::afex_plot(fit, x = "A", trace = "B", error = "within", return = "data")$means
  expect_equal(sort(ld$ymin), sort(as.numeric(ref$lower)))

  mixed <- d[(as.integer(d$pid) %% 3 + 1) == as.integer(d$B), ]
  pm <- generateEffectPlot(mixed, "A", "y", "B", subject = "pid")
  ldm <- ggplot2::layer_data(pm, which(vapply(pm$layers, function(l) inherits(l$geom, "GeomErrorbar"), logical(1))))
  fitm <- suppressMessages(afex::aov_ez(id = "pid", dv = "y", data = mixed, within = "A", between = "B"))
  refm <- suppressWarnings(suppressMessages(
    afex::afex_plot(fitm, x = "A", trace = "B", error = "within", return = "data")
  ))$means
  expect_equal(sort(ldm$ymin), sort(as.numeric(refm$lower)))
})


# ---------------------------------------------------------------------------
# MOBO plots with a factor iteration column
# ---------------------------------------------------------------------------

test_that("generateMoboPlot2 keeps guides and data aligned for a factor x", {
  skip_on_cran() # slow
  skip_if_not_installed("Hmisc") # building the plot bootstraps its error bars
  set.seed(1)
  df <- data.frame(
    Iteration = factor(rep(c(10, 20, 30, 40, 50, 60), each = 4)),
    score = rnorm(24),
    ConditionID = rep(c("A", "B"), 12),
    Phase = rep(c("sampling", "optimization"), each = 12)
  )
  p <- generateMoboPlot2(df, x = "Iteration", y = "score")
  layer_of <- function(geom) {
    i <- which(vapply(p$layers, function(l) inherits(l$geom, geom), logical(1)))[1]
    suppressWarnings(ggplot2::layer_data(p, i))
  }
  # Data at the iteration values, not at factor positions 1..6, and the phase
  # boundary between the last sampling (30) and first optimisation (40) step.
  expect_equal(sort(unique(layer_of("GeomPoint")$x)), c(10, 20, 30, 40, 50, 60))
  expect_equal(layer_of("GeomVline")$xintercept, 35)
  expect_equal(range(layer_of("GeomSmooth")$x), c(10, 60))

  expect_error(
    generateMoboPlot2(transform(df, Iteration = paste0("it", Iteration)), x = "Iteration", y = "score"),
    "iteration numbers"
  )
})

test_that("generateMoboPlot counts sampling steps from the first iteration", {
  skip_if_not_installed("Hmisc") # building the plot bootstraps its error bars
  set.seed(1)
  df <- data.frame(
    Iteration = factor(rep(0:9, each = 2)),
    score = rnorm(20),
    ConditionID = rep(c("A", "B"), 10)
  )
  p <- generateMoboPlot(df, x = "Iteration", y = "score", numberSamplingSteps = 5)
  vline <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomVline"), logical(1)))
  # Five sampling iterations are 0..4, so the boundary is at 4.5 (it used to be
  # drawn at 5.5 on a factor axis where level "0" sits at position 1).
  expect_equal(suppressWarnings(ggplot2::layer_data(p, vline))$xintercept, 4.5)
  # covering every iteration still plots, with a warning (it used to stop)
  expect_warning(
    generateMoboPlot(df, x = "Iteration", y = "score", numberSamplingSteps = 10),
    "no optimisation phase"
  )
  expect_error(
    generateMoboPlot(df, x = "Iteration", y = "score", numberSamplingSteps = 0),
    "numberSamplingSteps"
  )
})

test_that("a missing iteration does not move the sampling boundary", {
  skip_if_not_installed("Hmisc")
  set.seed(1)
  df <- data.frame(Iteration = rep(setdiff(1:10, 4), each = 2), score = rnorm(18),
                   ConditionID = rep(c("A", "B"), 9))
  p <- generateMoboPlot(df, x = "Iteration", y = "score", numberSamplingSteps = 5)
  vline <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomVline"), logical(1)))
  # sampling is iterations 1..5 whether or not iteration 4 was logged
  expect_equal(suppressWarnings(ggplot2::layer_data(p, vline))$xintercept, 5.5)
})


# ---------------------------------------------------------------------------
# Pipelines
# ---------------------------------------------------------------------------

test_that("analyze_and_report and report_all require `subject` for within designs", {
  d <- within_df()
  expect_error(
    analyze_and_report(d, dv = "y", iv = "cond", design = "within"),
    "`subject` is required"
  )
  expect_error(
    report_all(d, dvs = "y", iv = "cond", design = "within"),
    "`subject` is required"
  )
})

test_that("analyze_and_report pairs by subject and reports on the analysed participants", {
  skip_on_cran() # slow
  d <- within_df()
  incomplete <- d[!(d$pid == 7 & d$cond == "B"), ]
  set.seed(4)
  incomplete <- incomplete[sample(nrow(incomplete)), ]

  expect_message(
    res <- analyze_and_report(incomplete, dv = "y", iv = "cond", design = "within", subject = "pid"),
    "dropped 1 of 20 participants"
  )
  ref <- ggwithinstatsWithPriorNormalityCheck(d[d$pid != 7, ], "cond", "y", ylab = "y", subject = "pid")
  expect_equal(omnibus(res$plot), omnibus(ref))
})

test_that("analyze_and_report rejects repeated rows in a between design", {
  d <- within_df()
  expect_error(
    analyze_and_report(d, dv = "y", iv = "cond", design = "between", subject = "pid"),
    "more than one row.*design = \"within\""
  )
})

test_that("analyze_and_report counts groups on the analysed data", {
  set.seed(6)
  d <- data.frame(g = factor(rep(c("A", "B", "C"), each = 10)), y = rnorm(30))
  d$y[d$g == "C"] <- NA
  # Only two groups are analysed, so there is no post-hoc step. The factor
  # still has three levels, which used to send it down the post-hoc path.
  local_mocked_bindings(reportggstatsplotPostHoc = function(...) stop("no post-hoc for two groups"))
  res <- suppressMessages(analyze_and_report(d, dv = "y", iv = "g"))
  expect_null(res$posthoc)
})


test_that("columns may have the names that 'ggstatsplot' uses itself", {
  skip_on_cran() # slow
  # These names stopped the wrappers with "Names must be unique" or similar errors.
  set.seed(1)
  d <- data.frame(id = rep(1:10, 3), cond = rep(c("a", "b", "c"), each = 10), y = stats::rnorm(30))
  between <- omnibus(ggbetweenstatsWithPriorNormalityCheck(d, "cond", "y", "Y"))
  within <- omnibus(ggwithinstatsWithPriorNormalityCheck(d, "cond", "y", "Y", subject = "id"))
  for (nm in list(c("estimate", "max"), c("min", "expression"), c("n.obs", ".rowid"))) {
    names(d) <- c("id", nm)
    expect_equal(omnibus(ggbetweenstatsWithPriorNormalityCheck(d, nm[1L], nm[2L], "Y")), between)
    expect_equal(omnibus(ggwithinstatsWithPriorNormalityCheck(d, nm[1L], nm[2L], "Y", subject = "id")), within)
  }
})

test_that("a group without variance does not stop the figure or the pipeline", {
  skip_on_cran() # slow
  # Nobody made an error in one condition. Welch's ANOVA was NaN, and report_all() lost all outcomes.
  set.seed(1)
  d <- data.frame(cond = rep(c("a", "b", "c"), each = 12), errors = c(rep(0, 12), stats::rpois(24, 3)),
                  same = 1, time = stats::rnorm(36, 5))
  expect_message(
    p <- ggbetweenstatsWithPriorNormalityCheck(d, "cond", "errors", "Errors"),
    "All values with `cond` = a are equal"
  )
  fit <- fit_recommended(d, "errors", "cond", outcome_type = "continuous", verbose = FALSE)
  expect_equal(ggstatsplot::extract_stats(p)$subtitle_data$p.value, fit$anova$p)

  dir <- withr::local_tempdir()
  expect_warning(
    out <- suppressMessages(withCallingHandlers(
      report_all(d, dvs = c("errors", "same", "time"), iv = "cond", sink_dir = dir),
      warning = function(w) if (grepl("ordinal rating", conditionMessage(w))) invokeRestart("muffleWarning")
    )),
    "`same` could not be analysed: The figure has no test of `same`, because all values are equal.", fixed = TRUE
  )
  expect_named(out$results, c("errors", "time"))
  expect_identical(is.na(out$summary$p.value), c(FALSE, TRUE, FALSE))
  expect_match(out$results$errors$methods, "All values in group a are equal.*computed with a tiny variance")
  expect_match(out$results$errors$posthoc, "compared to a (\\m{0.00}, \\sd{0.00}", fixed = TRUE, all = FALSE)
  # A comment, so that the paper does not keep an old result
  expect_match(readLines(file.path(dir, "same.tex")), "^% `same` could not be analysed")
  expect_error(
    suppressMessages(report_all(d, dvs = "same", iv = "cond")), "`same` could not be analysed: .*all values are equal"
  )
})

test_that("a figure without a defined test shows the data and gives the reason", {
  skip_on_cran() # slow
  set.seed(1)
  between <- function(y) data.frame(g = rep(c("a", "b", "c"), each = 8), y = y)
  no_test <- function(d, reason, ...) {
    f <- if (...length()) ggwithinstatsWithPriorNormalityCheckAsterisk else ggbetweenstatsWithPriorNormalityCheckAsterisk
    expect_warning(p <- f(d, "g", "y", "Y", levels(factor(d$g)), ...), reason, class = "colleyRstats_no_test")
    expect_null(ggstatsplot::extract_stats(p)$subtitle_data)
    expect_no_error(suppressWarnings(ggplot2::ggplot_build(p)))
    expect_error(suppressWarnings(analyze_and_report(
      d, "y", "g", design = if (...length()) "within" else "between", ...
    )), reason)
  }
  no_test(between(c(rep(0:1, each = 8), stats::rnorm(8))), "constant with different values: `g` = a and `g` = b")
  no_test(between(stats::rnorm(24))[1:17, ], "only one value with `g` = c")
  within <- transform(between(0), id = rep(1:8, 3))
  u <- stats::rnorm(8)
  no_test(transform(within, y = c(u, u + 1, stats::rnorm(8))), "between a and b is the same.*fit_recommended", subject = "id")
  no_test(transform(within, y = c(u, u, u)), "every participant has the same value", subject = "id")
  expect_error(
    ggbetweenstatsWithPriorNormalityCheck(between(stats::rnorm(24))[1:8, ], "g", "y", "Y"), "at least two groups of 'g'"
  )
})

test_that("the ANOVA of a figure has the sphericity correction that 'afex' leaves out", {
  skip_on_cran() # slow
  corrected <- function(d) {
    y <- matrix(d$y, length(unique(d$id)))
    suppressWarnings(stats::anova(stats::lm(y ~ 1), X = ~1, test = "Spherical"))
  }
  # Fewer participants than conditions: p was .017 instead of .105.
  set.seed(35)
  few <- data.frame(id = rep(1:4, 5), g = rep(letters[1:5], each = 4))
  few$y <- round(stats::rnorm(20, 5, rep(c(1, 1, 1, 2, 4), each = 4)), 1)
  expect_message(
    p <- ggwithinstatsWithPriorNormalityCheck(few, "g", "y", "Y", subject = "id"), "Greenhouse-Geisser correction for these data"
  )
  st <- ggstatsplot::extract_stats(p)$subtitle_data
  ref <- corrected(few)
  expect_equal(st$p.value, ref[["G-G Pr"]][[1]])
  expect_equal(st$statistic, ref$F[[1]])
  expect_match(paste(deparse(ggplot2::get_labs(p)$subtitle), collapse = " "), "0.11", fixed = TRUE)
  expect_match(suppressMessages(reportggstatsplot(p, iv = "g", dv = "y")), "\\p{.105}", fixed = TRUE)

  # Two conditions in which all participants have the value 0: the test is the one of c against 0.
  set.seed(1)
  zeros <- data.frame(id = rep(1:12, 3), g = rep(c("a", "b", "c"), each = 12), y = c(rep(0, 24), stats::rnorm(12, 1)))
  r <- suppressMessages(analyze_and_report(zeros, "y", "g", design = "within", subject = "id"))
  st <- ggstatsplot::extract_stats(r$plot)$subtitle_data
  expect_equal(st$p.value, stats::t.test(zeros$y[25:36])$p.value)
  f <- suppressMessages(suppressWarnings(
    fit_recommended(zeros, "y", "g", "id", outcome_type = "continuous", verbose = FALSE)
  ))
  expect_equal(f$anova$p, st$p.value)

  # No change and no message for other data
  set.seed(2)
  full <- data.frame(id = rep(1:8, 3), g = rep(c("a", "b", "c"), each = 8), y = stats::rnorm(24))
  expect_no_message(
    p <- ggwithinstatsWithPriorNormalityCheck(full, "g", "y", "Y", subject = "id"), message = "Greenhouse-Geisser"
  )
  expect_equal(ggstatsplot::extract_stats(p)$subtitle_data$p.value, corrected(full)[["G-G Pr"]][[1]])
})

test_that("the post hoc text names the pairs that have no test", {
  skip_on_cran() # slow
  # 'statsExpressions' leaves such pairs out of its table, and they disappeared from the text.
  set.seed(1)
  d <- data.frame(id = rep(1:12, 3), g = rep(c("a", "b", "c"), each = 12), y = c(rep(0, 24), stats::rnorm(12, 1)))
  p <- ggwithinstatsWithPriorNormalityCheck(d, "g", "y", "Y", subject = "id")
  report <- function(...) suppressMessages(reportggstatsplotPostHoc(d, p, iv = "g", dv = "y", subject = "id", ...))
  s <- report()
  expect_length(s, 3L)
  expect_match(
    s[[3L]], "test could not compare a (\\m{0.00}, \\sd{0.00}) and b (\\m{0.00}, \\sd{0.00}) for y, because",
    fixed = TRUE
  )
  expect_length(report(only_significant = TRUE), 2L)
})


test_that("prespecified plot wrappers always use the parametric test (C1)", {
  skip_on_cran() # slow
  set.seed(3)
  skewed_between <- data.frame(g = factor(rep(c("A", "B", "C"), each = 15)), y = rexp(45)^3)
  p <- ggbetweenstatsWithPriorNormalityCheck(skewed_between, "g", "y", ylab = "Y")
  expect_no_match(ggstatsplot::extract_stats(p)$subtitle_data$method, "Kruskal")
  expect_match(ggstatsplot::extract_stats(p)$subtitle_data$method, "not assuming equal variances")
  skewed <- data.frame(pid = rep(1:15, 3), cond = factor(rep(c("A", "B", "C"), each = 15)), y = rexp(45)^3)
  pw <- ggwithinstatsWithPriorNormalityCheck(skewed, "cond", "y", ylab = "Y", subject = "pid")
  expect_no_match(ggstatsplot::extract_stats(pw)$subtitle_data$method, "Friedman")
})

test_that("time differences are analysed as numbers in their unit", {
  skip_on_cran() # slow
  # `end - start` stopped the plots with "missing value where TRUE/FALSE needed".
  skip_if_not_installed("ggstatsplot")
  set.seed(1)
  d <- data.frame(ui = rep(c("A", "B"), each = 12), time = 5 + stats::rnorm(24))
  timed <- transform(d, time = as.difftime(time, units = "mins"))
  plot <- function(data) ggbetweenstatsWithPriorNormalityCheck(data, "ui", "time", "Time")
  expect_message(p <- plot(timed), "used in the unit 'mins'", fixed = TRUE)
  test <- function(p) ggstatsplot::extract_stats(p)$subtitle_data[c("statistic", "p.value", "estimate")]
  expect_equal(test(p), test(suppressMessages(plot(d))))
  dated <- transform(d, time = as.Date("2026-01-01") + round(time))
  expect_error(plot(dated), "must be numeric. It has the class 'Date'", fixed = TRUE)
  skip_if_not_installed("rstatix")
  homogeneity <- function(data) suppressMessages(check_homogeneity_by_group(data, "ui", "time"))
  expect_equal(homogeneity(timed), homogeneity(d))
  # scale() returns a matrix, which stopped with "non-conformable arrays".
  d$time <- scale(d$time)
  expect_equal(homogeneity(d), homogeneity(timed))
})
