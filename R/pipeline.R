#' Analyze one dependent variable and produce everything a paper needs
#'
#' One-call pipeline for a single dependent variable: checks the assumptions
#' (producing a ready-made methods sentence via [assumption_methods_text()]),
#' builds the matching \pkg{ggstatsplot} figure with automatic
#' parametric/non-parametric selection, reports the omnibus test via
#' [reportggstatsplot()], and -- for more than two groups -- reports the
#' post-hoc comparisons via [reportggstatsplotPostHoc()] (non-significant ones included).
#'
#' Every part of the output is computed from one data set: the rows with both
#' \code{dv} and \code{iv} observed and, for \code{design = "within"}, only
#' the participants measured in every condition (the others are dropped with a
#' message naming them; more than one row per participant and condition is an
#' error). The methods sentence, the test, the figure and the means quoted in
#' the post-hoc sentences therefore all describe the same participants.
#'
#' @param data the data frame (long format for \code{design = "within"}: one
#'   row per participant and condition)
#' @param dv the dependent variable (column name as string)
#' @param iv the independent variable (column name as string); treated as a
#'   factor, so numeric condition codes are categories
#' @param design \code{"between"} for between-subjects data (default) or
#'   \code{"within"} for repeated measures
#' @param ylab label for the dependent variable; defaults to \code{dv}
#' @param xlabels optional labels for the x-axis: one per level of \code{iv}, in the
#'   order of the levels, or named by level, e.g. `c(a = "Baseline")`
#' @param plotType either "box", "violin", or "boxviolin" (default)
#' @param sink_to optional path of a \code{.tex} file; the methods sentence,
#'   omnibus result, and post-hoc sentences are written there so a manuscript
#'   can \code{\\input{}} them
#' @param subject the participant-ID column (a string). Required for
#'   \code{design = "within"}, where it pairs the observations; without it they
#'   would be paired by row order. For \code{design = "between"} it is
#'   optional and only used to check that no participant contributes more than
#'   one row, which a between-subjects test would wrongly treat as independent
#'   observations.
#' @param selection \code{"prespecified"} (default): the test follows the
#'   design only (Welch's tests for independent groups, a paired t-test or a
#'   Greenhouse-Geisser-corrected repeated-measures ANOVA within subjects) and
#'   the methods sentence says so; Shapiro-Wilk results are reported as
#'   diagnostics. \code{"pretest"} reproduces colleyRstats 0.3.2, where a
#'   Shapiro-Wilk check chooses between parametric and rank-based tests (known
#'   problem: normal but heteroscedastic data are sent to rank tests). See
#'   [recommend_test()].
#'
#' @section Ordinal outcomes:
#' The outcome is classified with [classify_outcome()]. A single rating item
#' (an ordinal outcome) is still analysed here as a metric or rank-based
#' variable, which can distort effect sizes and error rates (Liddell &
#' Kruschke, 2018); a warning says so and points to
#' \code{fit_recommended(..., outcome_type = "ordinal")}, which fits a cumulative
#' link model. Routing is not changed.
#'
#' @return Invisibly returns a list with components \code{plot} (the ggplot),
#'   \code{methods} (assumption-check sentence), \code{text} (omnibus result),
#'   \code{posthoc} (post-hoc sentences, or \code{NULL} for two groups), and
#'   \code{sentences} (all text combined, in manuscript order).
#' @export
#'
#' @examples
#' \donttest{
#' result <- analyze_and_report(mtcars, dv = "mpg", iv = "cyl")
#' result$plot
#'
#' # Repeated measures: name the participant column
#' set.seed(1)
#' rm_df <- data.frame(
#'   participant = rep(1:15, times = 3),
#'   condition   = rep(c("A", "B", "C"), each = 15)
#' )
#' rm_df$score <- rnorm(45, mean = c(A = 5, B = 6, C = 7)[rm_df$condition])
#' analyze_and_report(rm_df, dv = "score", iv = "condition",
#'                    design = "within", subject = "participant")
#' }
analyze_and_report <- function(data, dv, iv, design = c("between", "within"), ylab = dv, xlabels = NULL, plotType = "boxviolin", sink_to = NULL, subject = NULL,
                              selection = c("prespecified", "pretest")) {
  not_empty(data)
  not_empty(dv)
  not_empty(iv)
  design <- match.arg(design)
  selection <- match.arg(selection)
  if (design == "within") {
    .require_subject(subject)
  }
  .check_columns(data, c(dv, iv, subject))
  .check_numeric_outcome(data, dv)

  # One complete-case data set for every step below (see Details).
  all_rows <- data
  if (design == "within") {
    data <- .prepare_within_data(data, iv, dv, subject)$data
  } else {
    data <- .prepare_between_data(data, iv, dv)
    if (!is.null(subject)) {
      .check_one_row_per_subject(data, subject, dv)
      # A between-subjects analysis has no use for the ID beyond that check.
      subject <- NULL
    }
  }

  xlabels <- .name_xlabels(xlabels, iv, data, all_rows)
  .warn_if_ordinal(data[[dv]], dv)

  methods_note <- assumption_methods_text(
    data,
    x = iv, y = dv,
    include_homogeneity = design == "between",
    subject = subject, selection = selection
  )

  # A figure without a test can be drawn, but there is nothing to report from it.
  plot <- tryCatch(
    if (design == "within") {
      ggwithinstatsWithPriorNormalityCheck(
        data = data, x = iv, y = dv, ylab = ylab,
        xlabels = xlabels, plotType = plotType, subject = subject, selection = selection
      )
    } else {
      ggbetweenstatsWithPriorNormalityCheck(
        data = data, x = iv, y = dv, ylab = ylab,
        xlabels = xlabels, plotType = plotType, selection = selection
      )
    },
    colleyRstats_no_test = function(w) stop(conditionMessage(w), call. = FALSE)
  )

  text <- reportggstatsplot(plot, iv = iv, dv = dv)

  # With two groups ggstatsplot produces no pairwise comparisons (the omnibus
  # test already is the comparison), so post-hocs are only meaningful for 3+.
  # Counted on the analysed data: a level whose every value is missing, or
  # that vanished with the dropped participants, is not a group.
  posthoc <- NULL
  if (nlevels(droplevels(data[[iv]])) > 2) {
    posthoc <- reportggstatsplotPostHoc(data = data, p = plot, iv = iv, dv = dv, subject = subject)
  }

  sentences <- c(methods_note, text, posthoc)
  if (!is.null(sink_to)) {
    .write_tex(sentences, sink_to)
  }

  invisible(list(
    plot = plot,
    methods = methods_note,
    text = text,
    posthoc = posthoc,
    sentences = sentences
  ))
}


# Internal: a single rating item is ordinal. The ggstatsplot pipeline tests it
# as a metric variable (t-test, ANOVA) or by ranks, never as an ordinal
# response (Liddell & Kruschke, 2018); fit_recommended() routes it to a
# cumulative link model. Routing is unchanged here: this only warns.
.warn_if_ordinal <- function(y, dv) {
  type <- tryCatch(suppressMessages(classify_outcome(y)), error = function(e) NA_character_)
  if (identical(type, "ordinal")) {
    warning(
      "`", dv, "` looks like an ordinal rating (few ordered levels). This pipeline tests it as a ",
      "metric or rank-based variable, which can distort effect sizes and error rates ",
      "(Liddell & Kruschke, 2018). For an ordinal model use ",
      "fit_recommended(data, outcome = \"", dv, "\", ..., outcome_type = \"ordinal\") ",
      "(cumulative link model) and plot_fit() for the figure.",
      call. = FALSE
    )
  }
  invisible(type)
}


# Internal: a between-subjects test treats every row as an independent
# participant. If the ID column shows someone contributing several rows, the
# design is (at least partly) within-subjects, and testing it as between would
# inflate the sample size -- pseudo-replication.
.check_one_row_per_subject <- function(data, subject, dv) {
  ids <- data[[subject]][!is.na(data[[subject]])]
  repeated <- unique(ids[duplicated(ids)])
  if (length(repeated) > 0L) {
    stop(
      "Participants contribute more than one row of '", dv, "' (e.g. ",
      .format_ids(repeated, max_shown = 3L), " in '", subject, "'), but design = \"between\" ",
      "treats every row as an independent participant. Use design = \"within\" for repeated ",
      "measures, or aggregate to one row per participant first.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}


#' Analyze and report several dependent variables at once
#'
#' Runs [analyze_and_report()] for each dependent variable (e.g., all
#' questionnaire scales of a study) and additionally returns a summary table
#' of the omnibus tests with Holm-adjusted p-values across the dependent
#' variables, plus -- when \pkg{patchwork} is installed -- a combined figure.
#'
#' @param data the data frame
#' @param dvs character vector of dependent variable column names
#' @param iv the independent variable (column name as string)
#' @param design \code{"between"} (default) or \code{"within"}
#' @param labels optional named character vector mapping a dv name to its
#'   axis label, e.g. \code{c(tlx_mental = "Mental Demand")}
#' @param xlabels optional labels for the x-axis of every plot: one per level of
#'   \code{iv}, in the order of the levels, or named by level
#' @param plotType either "box", "violin", or "boxviolin" (default)
#' @param sink_dir optional directory; each dv's sentences are written to
#'   \code{<sink_dir>/<dv>.tex} so a manuscript can \code{\\input{}} them.
#'   Characters that a file name cannot hold (such as \code{/}, \code{:} or
#'   \code{?}) become \code{-}.
#' @param subject the participant-ID column (a string); required for
#'   \code{design = "within"}. See [analyze_and_report()].
#' @param selection \code{"prespecified"} (default): the test follows the
#'   design only (Welch's tests for independent groups, a paired t-test or a
#'   Greenhouse-Geisser-corrected repeated-measures ANOVA within subjects) and
#'   the methods sentence says so; Shapiro-Wilk results are reported as
#'   diagnostics. \code{"pretest"} reproduces colleyRstats 0.3.2, where a
#'   Shapiro-Wilk check chooses between parametric and rank-based tests (known
#'   problem: normal but heteroscedastic data are sent to rank tests). See
#'   [recommend_test()].
#'
#' @details Each dependent variable is analysed on its own complete cases (see
#'   [analyze_and_report()], which also warns about each ordinal dependent
#'   variable and points to \code{fit_recommended(..., outcome_type = "ordinal")}), so in a within-subjects design a participant
#'   missing one rating is left out of that dependent variable only. The
#'   \code{p.holm} column corrects the omnibus p-values for the number of
#'   dependent variables; the per-dv sentences report the uncorrected ones.
#'
#'   A dependent variable that cannot be analysed, e.g. because all its values are
#'   equal, does not stop the others. A warning names it and the reason, and its
#'   file in \code{sink_dir} contains the reason as a comment.
#'
#' @return Invisibly returns a list with components \code{results} (named list
#'   of [analyze_and_report()] results), \code{summary} (data frame with one
#'   row per dv: method, statistic, p.value, and Holm-adjusted \code{p.holm};
#'   \code{NA} for a dv that could not be analysed),
#'   and \code{combined_plot} (a patchwork figure, or \code{NULL} when
#'   patchwork is not installed).
#' @export
#'
#' @examples
#' \donttest{
#' out <- report_all(mtcars, dvs = c("mpg", "disp"), iv = "cyl")
#' out$summary
#' }
report_all <- function(data, dvs, iv, design = c("between", "within"), labels = NULL, xlabels = NULL, plotType = "boxviolin", sink_dir = NULL, subject = NULL,
                       selection = c("prespecified", "pretest")) {
  not_empty(data)
  not_empty(dvs)
  not_empty(iv)
  design <- match.arg(design)
  selection <- match.arg(selection)
  # Fail before the first dependent variable is analysed, not after.
  if (design == "within") {
    .require_subject(subject)
  }
  .check_columns(data, c(dvs, iv, subject))

  files <- .make_unique_nocase(gsub("[/\\\\:*?\"<>|]+", "-", dvs))
  failed <- character(0)
  results <- lapply(seq_along(dvs), function(i) {
    dv <- dvs[[i]]
    ylab <- if (!is.null(labels) && dv %in% names(labels)) labels[[dv]] else dv
    sink_to <- if (!is.null(sink_dir)) file.path(sink_dir, paste0(files[[i]], ".tex")) else NULL
    tryCatch(
      analyze_and_report(
        data,
        dv = dv, iv = iv, design = design, ylab = ylab,
        xlabels = xlabels, plotType = plotType, sink_to = sink_to,
        subject = subject, selection = selection
      ),
      error = function(e) {
        failed[[dv]] <<- paste0("`", dv, "` could not be analysed: ", conditionMessage(e))
        # The file must not keep the result of an earlier run.
        if (!is.null(sink_to)) .write_tex(paste("%", gsub("\\s+", " ", failed[[dv]])), sink_to)
        NULL
      }
    )
  })
  names(results) <- dvs
  if (all(dvs %in% names(failed))) stop(failed[[1L]], call. = FALSE)
  for (msg in failed) warning(msg, call. = FALSE)

  # Summary of the omnibus tests, with Holm correction *across* the dependent
  # variables (the per-dv p-values are unadjusted in this respect).
  summary_df <- do.call(rbind, lapply(dvs, function(dv) {
    st <- if (dv %in% names(failed)) {
      data.frame(method = NA_character_, statistic = NA_real_, p.value = NA_real_)
    } else {
      ggstatsplot::extract_stats(results[[dv]]$plot)$subtitle_data
    }
    data.frame(
      dv = dv,
      method = as.character(st$method[1]),
      statistic = as.numeric(st$statistic[1]),
      p.value = as.numeric(st$p.value[1]),
      stringsAsFactors = FALSE
    )
  }))
  summary_df$p.holm <- stats::p.adjust(summary_df$p.value, method = "holm")
  rownames(summary_df) <- NULL
  results <- results[!names(results) %in% names(failed)]

  combined_plot <- NULL
  if (requireNamespace("patchwork", quietly = TRUE)) {
    combined_plot <- patchwork::wrap_plots(lapply(results, function(r) r$plot))
  } else {
    message("Install the 'patchwork' package to also receive a combined figure.")
  }

  invisible(list(
    results = results,
    summary = summary_df,
    combined_plot = combined_plot
  ))
}
