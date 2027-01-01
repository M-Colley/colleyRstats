# Mixed-model support: a principled test-selection helper plus LaTeX/APA
# reporters for generalized linear mixed models (GLMM; lme4 / glmmTMB) and
# cumulative link mixed models (CLMM; ordinal). The heavy dependencies
# (lme4, ordinal, glmmTMB, parameters, emmeans, car, performance) live in
# Suggests, so every function here degrades gracefully via requireNamespace()
# rather than importing them.


#' Classify the measurement scale of an outcome variable
#'
#' Decides how a dependent variable should be modelled by inspecting its type
#' and distribution of values. The measurement scale is the first branch of a
#' principled model choice: it dictates the *family* (Gaussian, binomial,
#' Poisson, cumulative-link) before any distributional assumption is checked.
#'
#' The rules are deliberately simple and transparent:
#' \itemize{
#'   \item ordered factor \eqn{\rightarrow} \code{"ordinal"};
#'   \item logical, a factor with two observed levels, a character vector with
#'     two distinct values, or a numeric coded \code{0}/\code{1}
#'     \eqn{\rightarrow} \code{"binary"};
#'   \item unordered factor/character with more than two levels
#'     \eqn{\rightarrow} \code{"nominal"};
#'   \item a numeric with at most two distinct values that are \emph{not}
#'     \code{0}/\code{1} -- a 1--7 item on which only 6 and 7 were ticked, or a
#'     yes/no item coded 1/2 -- is \emph{not} taken for binary: it is classified
#'     as \code{"ordinal"} (whole numbers) or \code{"continuous"}, with a
#'     warning;
#'   \item integer-valued numeric with at most \code{ordinal_max_levels}
#'     distinct values (a Likert-type item) \eqn{\rightarrow} \code{"ordinal"};
#'   \item non-negative whole numbers that are all multiples of 5 within
#'     \eqn{[0, 100]} (the shape of a raw NASA-TLX subscale or a 0--100 slider
#'     in steps of 5) \eqn{\rightarrow} \code{"continuous"}, with a message;
#'   \item whole numbers within \eqn{[0, 100]} with zeros and more than 20
#'     distinct values (the shape of a 0--100 slider or visual analogue scale)
#'     \eqn{\rightarrow} \code{"continuous"}, with a message;
#'   \item other non-negative whole numbers containing zeros (more than
#'     \code{ordinal_max_levels} distinct values) \eqn{\rightarrow}
#'     \code{"count"}, announced with a message that says how to override it;
#'   \item other whole numbers without zeros (a summed questionnaire score)
#'     \eqn{\rightarrow} \code{"continuous"}, with a message. Integer values
#'     alone never imply a count; pass \code{outcome_type = "count"} for
#'     counts without zeros;
#'   \item any other numeric, a time difference or a date \eqn{\rightarrow}
#'     \code{"continuous"}.
#' }
#' The heuristics can never be perfect (a 1--7 Likert item and a small count are
#' genuinely ambiguous); pass an explicit \code{outcome_type} to
#' [recommend_test()] or [fit_recommended()] when you want to override them.
#'
#' @param y The outcome vector.
#' @param ordinal_max_levels Integer. Integer-valued numerics with at most this
#'   many distinct values are treated as ordinal (Likert-like). Default 11 (covers 0-10 and 1-11 scales).
#'
#' @return A single string, one of \code{"continuous"}, \code{"ordinal"},
#'   \code{"binary"}, \code{"count"}, or \code{"nominal"}.
#' @export
#'
#' @examples
#' classify_outcome(rnorm(50)) # "continuous"
#' classify_outcome(factor(sample(1:5, 50, TRUE), ordered = TRUE)) # "ordinal"
#' classify_outcome(sample(0:1, 50, TRUE)) # "binary"
#' classify_outcome(rpois(50, 3)) # "count", with a message
classify_outcome <- function(y, ordinal_max_levels = 11L) {
  not_empty(y)
  .classify_outcome(y, ordinal_max_levels = ordinal_max_levels, name = NULL)
}


# Internal: the classifier behind classify_outcome(). `name` (the column name)
# makes the messages say which outcome they are about when recommend_test()
# classifies a column of a data frame.
.classify_outcome <- function(y, ordinal_max_levels = 11L, name = NULL) {
  what <- if (is.null(name)) "The outcome" else paste0("`", name, "`")

  if (is.ordered(y)) {
    return("ordinal")
  }
  if (is.factor(y)) {
    # Count the levels that occur: an unused level is not a category the model
    # can estimate anything for.
    return(if (length(unique(stats::na.omit(y))) <= 2L) "binary" else "nominal")
  }
  if (.is_time(y)) {
    return("continuous")
  }
  if (is.logical(y)) {
    return("binary")
  }
  if (is.character(y)) {
    return(if (length(unique(stats::na.omit(y))) <= 2L) "binary" else "nominal")
  }
  if (is.numeric(y)) {
    vals <- y[!is.na(y)]
    if (length(vals) == 0L) {
      stop("`y` has no non-missing values to classify.", call. = FALSE)
    }
    uniq <- sort(unique(vals))
    n_uniq <- length(uniq)
    is_integer_valued <- all(abs(vals - round(vals)) < .Machine$double.eps^0.5)

    if (n_uniq <= 2L) {
      # Only a 0/1 coding says "binary". Two observed values on a longer scale
      # (a 1-7 item where everyone ticked 6 or 7) are a restricted range, not a
      # binary outcome, and a logistic model would answer the wrong question.
      if (all(uniq %in% c(0, 1))) {
        return("binary")
      }
      type <- if (is_integer_valued && n_uniq <= ordinal_max_levels) "ordinal" else "continuous"
      warning(
        what, if (n_uniq == 1L) " is constant (every value is " else " has only two distinct values (",
        paste(format(uniq, trim = TRUE), collapse = ", "), "), not coded 0/1, so it is not ",
        "treated as binary but classified as ", type, ". If it is a binary outcome, recode it ",
        "to 0/1 or a two-level factor, or pass outcome_type = \"binary\".",
        call. = FALSE
      )
      return(type)
    }
    if (is_integer_valued && n_uniq <= ordinal_max_levels) {
      return("ordinal")
    }
    if (is_integer_valued && min(vals) >= 0) {
      range_txt <- paste0(format(min(vals), trim = TRUE), "-", format(max(vals), trim = TRUE))
      if (max(vals) <= 100 && all(round(vals) %% 5 == 0)) {
        message(
          what, " holds whole numbers in steps of 5 between 0 and 100 (", n_uniq,
          " distinct values, ", range_txt, "), the shape of a bounded rating score such ",
          "as a raw NASA-TLX subscale, so it is treated as continuous rather than as a ",
          "count. Pass outcome_type = \"count\" if these are counts of events."
        )
        return("continuous")
      }
      if (min(vals) == 0 && max(vals) <= 100 && n_uniq > 20L) {
        # Many distinct whole numbers within [0, 100], zeros included: the shape
        # of a 0-100 slider or visual analogue scale, not of event counts.
        message(
          what, " holds whole numbers between 0 and 100 with many distinct values (",
          n_uniq, " distinct values, ", range_txt, "), the shape of a 0-100 slider or ",
          "visual analogue scale, so it is classified as continuous. Pass ",
          "outcome_type = \"count\" if these are counts of events."
        )
        return("continuous")
      }
      if (min(vals) == 0) {
        # Zeros present and more distinct values than any rating item: no known
        # upper scale limit, so the values are taken for event counts.
        message(
          what, " holds non-negative whole numbers including zeros (", n_uniq,
          " distinct values, ", range_txt, "), so it is classified as a count and ",
          "modelled with a Poisson (or, if over-dispersed, negative-binomial) model. ",
          "If it is a summed questionnaire score or another bounded scale rather than ",
          "a count of events, pass outcome_type = \"continuous\" (or \"ordinal\")."
        )
        return("count")
      }
      message(
        what, " holds whole numbers without zeros (", n_uniq, " distinct values, ",
        range_txt, "). Integer values alone no longer imply a count: it is classified as ",
        "continuous (a summed score or a long rating scale). Pass outcome_type = ",
        "\"count\" if these are counts of events."
      )
      return("continuous")
    }
    return("continuous")
  }

  stop(
    "Cannot classify an outcome of class ",
    paste(class(y), collapse = "/"), ".",
    call. = FALSE
  )
}


# Internal: `factors` must name predictors.
.check_factors_arg <- function(factors, predictors) {
  if (is.null(factors)) {
    return(invisible(TRUE))
  }
  if (!is.character(factors)) {
    stop(
      "`factors` must be a character vector of predictor names, or NULL to ",
      "decide from the data.",
      call. = FALSE
    )
  }
  bad <- setdiff(factors, predictors)
  if (length(bad) > 0) {
    stop(
      "`factors` names ", paste0("'", bad, "'", collapse = ", "), ", which ",
      if (length(bad) > 1) "are" else "is", " not among `predictors`.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}


# Internal: does a numeric predictor look like integer condition codes (1, 2,
# 3 or 0, 1) rather than a measured covariate? Codes are a short run of
# consecutive whole numbers starting at 0 or 1, every level observed at least
# twice and -- with a cluster -- for at least two clusters. Eight participants'
# ages (21, 23, 24, ...) fail every one of these tests, which matters: turned
# into an eight-level factor, they are aliased with the participant random
# effect and the mixed model cannot be fitted.
.looks_like_codes <- function(v, cl = NULL, max_levels = 10L) {
  keep <- !is.na(v)
  vals <- v[keep]
  uniq <- sort(unique(vals))
  k <- length(uniq)
  if (k < 2L || k > max_levels) {
    return(FALSE)
  }
  if (any(abs(uniq - round(uniq)) > .Machine$double.eps^0.5)) {
    return(FALSE)
  }
  if (!(uniq[[1]] %in% c(0, 1)) || any(diff(uniq) != 1)) {
    return(FALSE)
  }
  if (any(table(vals) < 2L)) {
    return(FALSE)
  }
  if (!is.null(cl)) {
    per_level <- tapply(cl[keep], vals, function(x) length(unique(x)))
    if (any(per_level < 2L)) {
      return(FALSE)
    }
  }
  TRUE
}


# Internal: which predictors enter the model as categorical factors? Factors,
# characters and logicals always do. A numeric predictor does only when the
# caller lists it in `factors`, or -- with `factors = NULL` -- when it looks
# like condition codes (.looks_like_codes()). Returns a named logical vector.
.categorical_predictors <- function(data, predictors, cluster = NULL, factors = NULL) {
  out <- vapply(predictors, function(p) {
    v <- data[[p]]
    if (is.factor(v) || is.character(v) || is.logical(v)) {
      return(TRUE)
    }
    if (!is.numeric(v)) {
      return(FALSE)
    }
    if (!is.null(factors)) {
      return(p %in% factors)
    }
    .looks_like_codes(v, if (!is.null(cluster)) data[[cluster]] else NULL)
  }, logical(1))
  names(out) <- predictors
  out
}


# Internal: a multinomial mixed model for glmmTMB::glmmTMB(), for an outcome with `k`
# categories. It is a Poisson model of the number of rows with each category, for each
# combination of the cluster and the predictors. Each combination has an intercept with a
# fixed SD of 1000, so the likelihood is that of the multinomial model (Chen & Kuo, 2001).
#
# As in a random-utility model, each category has its own random effects. So the tests do
# not depend on the choice of a reference category. `slopes` are the predictors whose
# effects vary between the clusters. They get the uncorrelated random effects of
# .re_structures(), e.g. (1 | id:cond) for a condition. Without them, a test of `cond` was
# significant in 17 to 37% of simulated data sets with repeated trials and no effect.
#
# Returns the step that counts the rows (`counts`), the terms of the `fixed` effects, the
# model `formula`, its other arguments `args`, the whole `call` and the `random` effects of
# each category. `zero` marks the SDs that are zero. REML has no value when a coefficient
# is infinite, see .separation().
.nominal_mixed <- function(outcome, predictors, cluster, k, numeric = NULL, interaction = TRUE,
                           slopes = character(0), crossed = FALSE, zero = FALSE, reml = TRUE) {
  y <- .bt(outcome)
  cell <- .bt(c(cluster, predictors))
  columns <- c(cell, y)
  values <- ifelse(c(cluster, predictors, outcome) %in% numeric, "as.numeric(scale(%s))", "factor(%s)")
  # count() gets the columns without names, because `x`, `wt`, `sort` and `name` are its arguments.
  counts <- paste0(
    "dplyr::ungroup(your_data) |> tidyr::drop_na(", paste(columns, collapse = ", "), ") |> ",
    "dplyr::mutate(", paste(columns, "=", sprintf(values, columns), collapse = ", "), ") |> ",
    "dplyr::count(", paste(columns, collapse = ", "), ", name = \".n\") |> ",
    "tidyr::complete(tidyr::nesting(", paste(cell, collapse = ", "), "), ", y, ", fill = list(.n = 0))"
  )

  re <- .re_structures(cluster, slopes, numeric, crossed)
  random <- unname(c(re$intercept, re$components))
  by_category <- ifelse(startsWith(random, "(1 | "),
    sub("(1 | ", paste0("diag(0 + ", y, " | "), random, fixed = TRUE),
    sub("(0 + ", paste0("diag(0 + ", y, ":"), gsub("scale\\((`[^`]*`|[^()]*)\\)", "\\1", random), fixed = TRUE)
  )
  fixed <- paste(.bt(predictors), collapse = if (interaction) " * " else " + ")
  if (length(predictors) > 1L) fixed <- paste0("(", fixed, ")")
  fixed <- paste(".n ~", paste(c(y, if (length(predictors) > 0L) fixed), collapse = " * "))
  formula <- paste(
    fixed, "+ (1 |", paste0(paste(cell, collapse = ":"), ") +"), paste(by_category, collapse = " + ")
  )

  n <- as.numeric(k * length(random))
  log_sd <- bquote(rep(0, .(n)))
  free <- bquote(1:.(n))
  if (any(zero)) {
    log_sd <- ifelse(zero, -10, 0)
    free <- replace(cumsum(!zero), zero, NA)
  }
  factors <- c(outcome, setdiff(predictors, numeric))
  args <- list(
    family = quote(stats::poisson()), REML = reml,
    start = bquote(list(theta = c(log(1000), .(log_sd)))),
    map = bquote(list(theta = factor(c(NA, .(free))))),
    contrasts = as.call(c(list(quote(list)), stats::setNames(as.list(rep("contr.sum", length(factors))), factors)))
  )
  list(
    counts = counts, fixed = stats::terms(stats::as.formula(fixed)),
    formula = stats::as.formula(formula, env = globalenv()), args = args, random = random,
    call = paste0(
      counts, " |> glmmTMB::glmmTMB(", paste(c(formula, .argument_string(args)), collapse = ", "), ", data = _)"
    )
  )
}


# Internal: the test of a nominal outcome when the only predictor is a condition that varies
# within participants. With one answer per participant and condition, it is the generalized
# Cochran-Mantel-Haenszel test with the participants as strata (Agresti, 2013). With several
# answers, the same permutation test (Hothorn et al., 2006) compares the shares of the
# answers. A participant with a single condition has no information, and 'coin' refuses it.
#
# The p-value comes from random permutations with a fixed seed. The chi-squared distribution
# misses effects when there are few participants and many categories: with 12 participants,
# two conditions, five categories and four answers per condition, 4% of 5205 simulated effects
# were significant, and 20% with permutations.
#
# The mixed model is less reliable for this design. With one answer per condition, the
# Laplace approximation of its likelihood is far off. Significant tests in simulated data
# (16 participants, three conditions, three categories; the effect differs between
# participants and is zero on average):
#                                      this test   mixed model   CMH test of all answers
#   1 answer per condition                    5%           16%                        4%
#   1, 1 and 6 answers                        6%            0%                       11%
#   1, 10 and 10 answers                      7%
# Without differences between participants, it is 9% for 1, 10 and 10 answers.
.nominal_within_call <- function(outcome, predictor, cluster, several) {
  y <- .bt(outcome)
  x <- .bt(predictor)
  id <- .bt(cluster)
  by_condition <- paste0(
    " ~ factor(", x, ", ordered = FALSE) | factor(", id, "), data = _, ",
    "distribution = coin::approximate(nresample = 99999)"
  )
  paste0(
    "withr::with_seed(1, dplyr::ungroup(your_data) |> ",
    "tidyr::drop_na(", paste(c(y, x, id), collapse = ", "), ") |> ",
    "dplyr::filter(dplyr::n_distinct(", x, ") > 1, .by = ", id, ") |> ",
    if (several) {
      paste0(
        "dplyr::mutate(", y, " = factor(", y, ")) |> ",
        "dplyr::summarise(.share = rbind(proportions(table(", y, "))), .by = c(", x, ", ", id, ")) |> ",
        "coin::independence_test(.share", by_condition, ", teststat = \"quadratic\"))"
      )
    } else {
      paste0("coin::cmh_test(factor(", y, ", ordered = FALSE)", by_condition, "))")
    }
  )
}


# Internal: a printed call that gives the reported result with the raw `data`. `rec` is the
# recommendation. Rows with a missing value are removed first, because scale() would include
# them. Conditions that are coded as numbers become factors, because a model would take them
# as a linear trend. Ratings and binary outcomes become factors when the model needs them.
# An outcome that is a time becomes a number. ARTool::art() needs factors, and so does
# ordinal::clmm() for a term like (1 | id:a). nparLD::nparLD() needs participants with all
# conditions, and factors without unused levels. afex::aov_car() confuses some names of
# levels, see .afex_levels(). The calls for a clustered nominal outcome do all this themselves.
.raw_data_call <- function(call, data, rec) {
  if (grepl("^(dplyr|withr)::", call)) {
    return(call)
  }
  y <- data[[rec$outcome]]
  labels <- identical(rec$outcome_type, "ordinal") && !is.ordered(y) && !is.numeric(y)
  used <- c(rec$outcome, rec$predictors, rec$cluster)
  rows <- stats::complete.cases(data[used])
  steps <- if (!all(rows)) paste0("tidyr::drop_na(", paste(.bt(used), collapse = ", "), ")")
  nparld <- startsWith(call, "nparLD::nparLD(")
  if (nparld) {
    n <- table(data[[rec$cluster]][rows])
    whole <- data[[rec$cluster]] %in% names(n)[n == max(n)]
    if (any(rows & !whole)) steps <- c(steps, paste0("dplyr::filter(dplyr::n() == ", max(n), ", .by = ", .bt(rec$cluster), ")"))
    rows <- rows & whole
  }
  only_factors <- startsWith(call, "ARTool::art(") ||
    startsWith(call, "ordinal::clmm(") && grepl(":", rec$random$term, fixed = TRUE)
  factors <- Filter(function(v) {
    x <- data[[v]][rows]
    number <- !identical(v, rec$cluster) && (is.numeric(x) || .is_time(x))
    if (is.factor(x)) nlevels(x) > nlevels(droplevels(x)) else only_factors || number
  }, c(names(which(rec$categorical)), if (only_factors || nparld) rec$cluster))
  convert <- c(
    if (.is_time(y)) stats::setNames("as.numeric(%s)", rec$outcome),
    if (identical(rec$outcome_type, "ordinal") && is.numeric(y)) stats::setNames("ordered(%s)", rec$outcome),
    if (identical(rec$outcome_type, "binary") && !is.factor(y) && !is.logical(y) &&
      !(is.numeric(y) && all(y %in% c(0, 1, NA)))) stats::setNames("factor(%s)", rec$outcome),
    vapply(factors, function(v) "factor(%s)", "")
  )
  if (startsWith(call, "afex::aov_car(") && isTRUE(rec$rm_design$ambiguous)) {
    others <- c(rec$cluster, rec$rm_design$between)
    new <- lapply(.afex_levels(data[rows, , drop = FALSE], rec$rm_design$within, others), names)
    convert[names(new)] <- paste0("factor(%s, labels = ", vapply(new, deparse1, ""), ")")
  }
  columns <- .bt(names(convert))
  if (length(convert) > 0L) {
    steps <- c(steps, paste0("dplyr::mutate(", paste(columns, "=", sprintf(convert, columns), collapse = ", "), ")"))
  }
  by <- any(grepl("^dplyr::", steps)) || grepl("= your_data |> dplyr::", call, fixed = TRUE)
  from <- if (by) "dplyr::ungroup(your_data)" else "your_data"
  paste0(
    gsub("your_data", paste(c(from, steps), collapse = " |> "), call, fixed = TRUE),
    if (labels) "  # outcome must be an ordered factor"
  )
}


# Internal: the predictors as terms of a formula, those in `scaled` as scale(x).
# Models that are fitted by numerical optimization get standardized numeric
# predictors in the fixed and in the random part. Otherwise the unit of a predictor
# decides whether the optimizer finds the maximum: with milliseconds instead of
# seconds, tests changed or the model did not converge. scale() keeps its mean and
# SD, so predictions and emmeans take values in the unit of the data.
.scaled_terms <- function(predictors, scaled = NULL) {
  v <- .bt(predictors)
  ifelse(predictors %in% scaled, paste0("scale(", v, ")"), v)
}

# Internal: the variables in such terms: "a:x" for "a:scale(x)".
.unscaled_terms <- function(terms) {
  gsub("scale\\(([^()]*)\\)", "\\1", gsub("`", "", terms, fixed = TRUE))
}


# Internal: random-effect terms, from the maximal justified structure down to
# random intercepts only. Slopes are proposed for within-cluster factors
# whose levels are replicated and numeric covariates with enough repeated
# observations to estimate a slope (Barr et al., 2013); the
# interaction slope only when the full within-cells are replicated (several
# trials per participant and condition) and the fixed part has the interaction.
#
# "Replicated" means at least one additional row per two clusters. The rows of a cluster in
# one condition are correlated, and random intercepts do not account for that. Version 0.3.2
# asked for two rows in half of the cells. Significant tests of a condition with three
# levels in simulated data without an effect (continuous outcome, 16 clusters, 258 to 374
# data sets per value):
#   rows per cell                  1, 1 and 6   0 to 5 (mean 1.2)   19 cells with 2   8 cells with 2
#   random intercepts only                21%                 17%               10%               8%
#   random slopes                          9%                  7%                5%               6%
# For a count with 1, 1 and 6 rows, it was 24% (148 data sets) and 8% (328).
#
# A binary or nominal answer has little information, and the likelihood of a model with
# several random effects is approximated. So with one answer per cell, a slope needs three
# answers per level. Without this rule, 11% of the tests of the interaction were significant
# in 167 simulated designs with a binary outcome (2 x 2 or 2 x 3, no interaction), and 39%
# of those with slopes for both factors. With random intercepts only, it was 6%. For a
# nominal outcome (2 x 2), 76% of 79 models with slopes could not be estimated, and one of
# 798 models with random intercepts. Such an outcome counts as replicated with at least one
# additional row per two cells.
.random_terms <- function(cluster, slopes = character(0), slope_interaction = FALSE,
                          interaction = TRUE, scaled = NULL) {
  cl <- .bt(cluster)
  out <- character(0)
  if (length(slopes) > 0) {
    v <- .scaled_terms(slopes, scaled)
    if (isTRUE(slope_interaction) && isTRUE(interaction) && length(slopes) > 1L) {
      out <- c(out, paste0("(1 + ", paste(v, collapse = " * "), " | ", cl, ")"))
    }
    out <- c(out, paste0("(1 + ", paste(v, collapse = " + "), " | ", cl, ")"))
  }
  c(out, paste0("(1 | ", cl, ")"))
}


# Internal: the repeated-measures structure of the data. A cluster column only
# makes the design clustered when some cluster contributes more than one row --
# a participant id in a between-subjects data set (one row each) is not a
# reason for a random effect, and lme4 refuses one. `design = "between"` with
# repeated rows per cluster still has to model the cluster: ignoring it would
# treat each participant's trials as independent observations.
.design_info <- function(data, predictors, categorical, cluster, design, random_slopes = NULL, few_answers = FALSE) {
  has_cluster <- !is.null(cluster)
  repeated <- has_cluster && anyDuplicated(data[[cluster]]) > 0L
  if (identical(design, "within") && has_cluster && !repeated) {
    warning(
      "`design = \"within\"`, but every level of `", cluster, "` has a single ",
      "row, so there are no repeated measures to model; the observations are ",
      "analysed as independent.",
      call. = FALSE
    )
  }
  clustered <- repeated || (identical(design, "within") && !has_cluster)

  cat_preds <- names(categorical)[categorical]
  within <- stats::setNames(logical(length(predictors)), predictors)
  if (repeated) {
    for (p in predictors) {
      within[[p]] <- any(tapply(
        as.character(data[[p]]), data[[cluster]],
        function(x) length(unique(x)) > 1L
      ), na.rm = TRUE)
    }
    if (identical(design, "between") && any(within)) {
      warning(
        "`design = \"between\"`, but ", paste0("`", names(within)[within], "`", collapse = ", "),
        " varies within `", cluster, "`; it is analysed as a within-cluster predictor.",
        call. = FALSE
      )
    }
  }

  numeric <- setdiff(predictors[vapply(data[predictors], is.numeric, logical(1))], cat_preds)
  w <- names(within)[within]
  replicated <- stats::setNames(logical(length(w)), w)
  trial_replicates <- FALSE
  if (repeated && length(w) > 0) {
    cl <- data[[cluster]]
    rows_per_cell <- function(g) {
      cells <- table(cl, g)
      cells[cells > 0]
    }
    has_replicates <- function(g) {
      cells <- rows_per_cell(g)
      sum(cells - 1) >= (if (few_answers) length(cells) else length(unique(cl))) / 2
    }
    for (p in w) {
      replicated[[p]] <- if (isTRUE(categorical[[p]])) {
        has_replicates(data[[p]])
      } else {
        # A numeric slope needs variation and more observations than its two
        # random coefficients, not repeated observations at identical values.
        enough <- tapply(data[[p]], cl, function(v) length(v) >= 3L && length(unique(v)) >= 2L)
        sum(enough, na.rm = TRUE) >= 2L && mean(enough, na.rm = TRUE) >= 0.5
      }
    }
    wc <- intersect(w, cat_preds)
    trial_replicates <- length(wc) > 0 && has_replicates(interaction(data[wc], drop = TRUE))
  }
  slopes <- names(replicated)[replicated]
  if (few_answers && !trial_replicates) {
    slopes <- Filter(function(p) !categorical[[p]] || mean(rows_per_cell(data[[p]]) >= 3) >= 0.5, slopes)
  }
  if (!is.null(random_slopes)) {
    if (!is.character(random_slopes) || anyNA(random_slopes) ||
        any(!random_slopes %in% predictors)) {
      stop("`random_slopes` must be NULL or a character vector of predictor names.", call. = FALSE)
    }
    if (any(!random_slopes %in% w)) {
      stop("Every predictor in `random_slopes` must vary within `cluster`.", call. = FALSE)
    }
    slopes <- unique(random_slopes)
  }
  slope_interaction <- length(w) >= 2L && all(w %in% cat_preds) &&
    trial_replicates && setequal(slopes, w)

  resolved <- if (!clustered) {
    "between"
  } else if (length(predictors) > 0 && !any(within)) {
    "between (clustered)"
  } else if (any(within) && any(!within)) {
    "mixed"
  } else {
    "within"
  }

  random <- NULL
  if (clustered) {
    cl_name <- if (has_cluster) cluster else "cluster_id"
    cand <- .random_terms(cl_name, slopes, slope_interaction, scaled = numeric)
    random <- list(
      term = cand[[1]], candidates = cand, slopes = slopes,
      slope_interaction = slope_interaction, dropped = NULL
    )
  }

  list(
    clustered = clustered, repeated = repeated, design = resolved,
    within = within, replicated = replicated,
    random = random, numeric = numeric
  )
}


# Internal: is the design a complete repeated-measures design with one value
# per participant and cell? Every participant is observed exactly once in every
# cell of the crossed categorical within factors; between-subjects factors
# (constant within a participant) are allowed if every combination of their
# levels holds at least two participants (a mixed or split-plot design). Such
# designs can be analysed as a repeated-measures ANOVA, with a separate error
# term per within effect, instead of with a single random intercept.
# `few`: the highest-order within term has more df than its error matrix has rank, so that
# 'afex' leaves out its Greenhouse-Geisser correction (see .gg_table()).
# `clash`: the variables with the name of a level, which 'afex' confuses (see .afex_levels()).
# `ambiguous`: there are such variables, or two conditions get the same name in 'afex'.
# `needs_strata`: a within factor has more than two levels (sphericity) or
# there are several within factors (a random intercept would pool their error
# strata). `within`/`between`: the predictor names of each kind.
.rm_design <- function(data, predictors, categorical, cluster, dsg) {
  out <- list(complete = FALSE, needs_strata = FALSE, few = FALSE, clash = character(0),
              ambiguous = FALSE, within = character(0), between = character(0))
  if (is.null(cluster) || !isTRUE(dsg$clustered) || length(predictors) == 0L ||
      !all(vapply(predictors, function(p) isTRUE(categorical[[p]]), logical(1)))) {
    return(out)
  }
  w <- predictors[vapply(predictors, function(p) isTRUE(dsg$within[[p]]), logical(1))]
  b <- setdiff(predictors, w)
  if (length(w) == 0L) {
    return(out)
  }
  ids <- unique(data[c(cluster, b)])
  if (length(b) && anyDuplicated(ids[[cluster]])) {
    return(out)
  }
  cell <- interaction(data[w], drop = TRUE)
  tab <- table(data[[cluster]], cell)
  tab <- tab[rowSums(tab) > 0, , drop = FALSE]
  n_lev <- vapply(w, function(p) length(unique(data[[p]])), integer(1))
  ok <- nrow(tab) >= 2L && all(tab == 1L) && nlevels(cell) == prod(n_lev)
  if (ok && length(b)) {
    grp <- table(interaction(lapply(ids[b], factor), drop = FALSE))
    ok <- all(grp >= 2L)
  }
  out$complete <- isTRUE(ok)
  out$needs_strata <- out$complete && (length(w) >= 2L || any(n_lev > 2L))
  if (out$complete) {
    lev <- lapply(data[w], function(x) make.names(levels(droplevels(as.factor(x))), unique = TRUE))
    out$clash <- .afex_clash(lev, c(cluster, b))
    out$ambiguous <- length(out$clash) > 0L || anyDuplicated(.afex_columns(lev)) > 0L
  }
  out$few <- out$complete && prod(n_lev - 1L) > nrow(tab) - if (length(b)) nrow(unique(ids[b])) else 1L
  out$within <- w
  out$between <- b
  out
}


# Internal: the Error() term of a repeated-measures ANOVA or ART model:
# Error(id/(W1*W2)), with the within factors only.
.rm_error_term <- function(cluster, within) {
  paste0("Error(", .bt(cluster), "/(", paste(.bt(within), collapse = "*"), "))")
}


# Internal: Shapiro-Wilk on a residual vector. NA when it cannot be run (fewer
# than three values or no variance). Beyond shapiro.test()'s limit of 5000 a
# deterministic, evenly spaced subset is tested, so the decision is reproducible
# without a seed.
.shapiro_residuals <- function(r) {
  r <- r[is.finite(r)]
  n <- length(r)
  if (n < 3L || diff(range(r)) < 1e-10) {
    return(list(W = NA_real_, p = NA_real_, n = n))
  }
  if (n > 5000L) {
    r <- r[unique(round(seq(1, n, length.out = 5000L)))]
  }
  tst <- stats::shapiro.test(r)
  list(W = unname(tst$statistic), p = tst$p.value, n = n)
}


# Internal: fit a probe model quietly but keep what the fit said. Returns
# list(model, converged, singular, warnings); model is NULL when the fit failed.
.probe_fit <- function(expr) {
  warns <- character(0)
  model <- tryCatch(
    withCallingHandlers(
      expr,
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      },
      message = function(m) invokeRestart("muffleMessage")
    ),
    error = function(e) NULL
  )
  singular <- !is.null(model) && isTRUE(tryCatch(.is_singular_fit(model), error = function(e) FALSE))
  warns <- .model_warnings(model, warns)
  list(
    model = model,
    converged = !is.null(model) && .fit_converged(model, warns),
    singular = singular,
    warnings = unique(warns)
  )
}

# Internal: the Shapiro-Wilk test of a model's residuals, with the model it
# belongs to. `probe` is the convergence status of that model.
.normality_of <- function(model, description, formula, probe = NULL) {
  sw <- .shapiro_residuals(stats::residuals(model))
  list(
    normal = if (is.na(sw$p)) NA else sw$p >= 0.05,
    W = sw$W, p = sw$p, n = sw$n, model = description,
    tested = paste0("residuals of the ", description),
    formula = paste(deparse(formula, width.cutoff = 500L), collapse = " "), probe = probe
  )
}

# Internal: normality of the quantity the parametric model assumes to be
# normal -- the residuals of the model that would be fitted (all predictors,
# their interactions, and the random-effect structure), not the raw outcome
# split by one predictor. A 2 x 2 design in which every cell is normal can
# have a bimodal marginal distribution over one factor; only the residuals say
# whether the ANOVA/LMM assumption holds.
#
# The exception is a single two-level within-cluster factor with one row per
# participant and condition: there each participant's two residuals are
# mirror images (+e, -e), so the per-participant differences are tested
# instead (.paired_differences(), as check_normality_by_group() does), centred
# within the groups of any between-subject factors.
.residual_normality <- function(data, outcome, predictors, cluster, dsg) {
  w <- names(dsg$within)[dsg$within]
  if (isTRUE(dsg$clustered) && !is.null(cluster) && length(w) == 1L &&
      !isTRUE(dsg$replicated[[w]]) && all(vapply(data[predictors], is.factor, logical(1))) &&
      length(unique(stats::na.omit(as.character(data[[w]])))) == 2L) {
    diffs <- tryCatch(
      .paired_differences(data, outcome, w, cluster, between = setdiff(predictors, w)),
      error = function(e) NULL # e.g. a few repeated rows: fall back to the residuals
    )
    if (!is.null(diffs)) {
      sw <- .shapiro_residuals(diffs)
      return(list(
        normal = if (is.na(sw$p)) NA else sw$p >= 0.05,
        W = sw$W, p = sw$p, n = sw$n, model = "paired differences",
        tested = paste0("per-participant differences between the levels of `", w, "`",
                        if (length(predictors) > 1L) " (centred within the between-subjects groups)" else "")
      ))
    }
  }

  model <- function(rhs) stats::as.formula(paste(.bt(outcome), "~", rhs))
  fixed <- paste(.scaled_terms(predictors, if (isTRUE(dsg$clustered)) dsg$numeric), collapse = " * ")
  if (isTRUE(dsg$clustered) && !is.null(cluster)) {
    if (requireNamespace("lme4", quietly = TRUE)) {
      for (re in unique(c(dsg$random$term, utils::tail(dsg$random$candidates, 1)))) {
        f <- model(paste(fixed, "+", re))
        pr <- .probe_fit(lme4::lmer(f, data = data))
        if (!is.null(pr$model)) {
          res <- .normality_of(pr$model, "linear mixed model", f, pr[c("converged", "singular", "warnings")])
          res$probe$formula <- res$formula
          return(res)
        }
      }
    }
    data[[cluster]] <- factor(data[[cluster]])
    f <- model(paste(fixed, "+", .bt(cluster)))
    description <- paste0("linear model with `", cluster, "` as a fixed effect")
  } else {
    f <- model(fixed)
    description <- "linear model"
  }
  m <- tryCatch(stats::lm(f, data = data), error = function(e) NULL)
  if (is.null(m)) NULL else .normality_of(m, description, f)
}


# Internal: homogeneity of variance across ALL cells of the between-subjects
# design (the interaction of the categorical predictors), by the Brown-Forsythe
# variant of Levene's test (centred on the median, robust to non-normality).
# Testing only the first predictor misses heteroscedasticity in the cells.
.variance_homogeneity <- function(data, outcome, factors) {
  if (!requireNamespace("car", quietly = TRUE)) {
    return(list(homogeneous = NA, p = NA_real_, reason = "the 'car' package is not installed"))
  }
  cells <- interaction(data[factors], drop = TRUE, sep = ":")
  if (nlevels(cells) < 2L || any(table(cells) < 2L)) {
    return(list(homogeneous = NA, p = NA_real_, reason = "a design cell has fewer than two observations"))
  }
  lt <- tryCatch(
    suppressWarnings(car::leveneTest(data[[outcome]], cells, center = stats::median)),
    error = function(e) NULL
  )
  if (is.null(lt)) {
    return(list(homogeneous = NA, p = NA_real_, reason = "the test could not be computed"))
  }
  p <- lt[1, "Pr(>F)"]
  list(
    homogeneous = if (is.na(p)) NA else p >= 0.05,
    F = lt[1, "F value"], df1 = lt[1, "Df"], df2 = lt[2, "Df"], p = p,
    cells = nlevels(cells), factors = factors
  )
}


# Internal: over-dispersion of a fitted Poisson model. Uses
# performance::check_overdispersion() (Pearson chi-squared / residual df; the
# deterministic "normal" residuals for mixed models, so the recommendation does
# not change between runs) and falls back to the same statistic computed
# directly when 'performance' is unavailable. With a negative-binomial model `nb` of
# the same data, the test is the likelihood-ratio test of the two models: the residual
# df of a mixed model ignore the random intercepts, so the Pearson statistic misses
# over-dispersion when a cluster has few rows.
.overdispersion_test <- function(m, nb = NULL) {
  res <- NULL
  if (requireNamespace("performance", quietly = TRUE)) {
    res <- tryCatch(
      {
        od <- if (inherits(m, "glm")) {
          performance::check_overdispersion(m)
        } else {
          performance::check_overdispersion(m, residual_type = "normal")
        }
        if (is.null(od$chisq_statistic)) stop("no Pearson statistic")
        list(
          ratio = od$dispersion_ratio, chisq = od$chisq_statistic,
          df = od$residual_df, p = od$p_value,
          method = "performance::check_overdispersion()"
        )
      },
      error = function(e) NULL
    )
  }
  if (is.null(res)) {
    rp <- stats::residuals(m, type = "pearson")
    rdf <- stats::df.residual(m)
    chisq <- sum(rp^2)
    res <- list(
      ratio = chisq / rdf, chisq = chisq, df = rdf,
      p = stats::pchisq(chisq, df = rdf, lower.tail = FALSE),
      method = "Pearson chi-squared / residual df"
    )
  }
  if (!is.null(nb)) {
    # Poisson is at the boundary of the parameter space, which halves the p-value.
    res$chisq <- max(0, 2 * (.loglik(nb) - .loglik(m)))
    res$df <- 1
    res$p <- stats::pchisq(res$chisq, df = 1, lower.tail = FALSE) / 2
    res$method <- "likelihood-ratio test against a negative-binomial model"
  }
  res$overdispersed <- isTRUE(res$p < 0.05)
  res
}


# Internal: the result of .overdispersion_test() as text.
.dispersion_text <- function(dp) {
  if (startsWith(dp$method, "likelihood-ratio")) {
    paste0(dp$method, ": chi-squared(1) = ", .fmt_num(dp$chisq), ", ", .fmt_p_text(dp$p))
  } else {
    paste0("dispersion ratio = ", .fmt_num(dp$ratio), ", ", .fmt_p_text(dp$p))
  }
}


# Internal: fit the Poisson model the recommendation would otherwise use and
# test it for over-dispersion. NULL when it cannot be assessed (lme4 missing for
# a clustered design, or the fit failed).
.count_dispersion <- function(data, outcome, predictors, cluster, dsg) {
  # A condition with zeros only has no residuals, but it would add its rows to the
  # residual degrees of freedom and hide the over-dispersion of the others.
  factors <- setdiff(predictors, dsg$numeric)
  if (length(factors) > 0L) {
    cell <- interaction(data[factors], drop = TRUE)
    data <- data[stats::ave(data[[outcome]], cell, FUN = max) > 0, , drop = FALSE]
    varies <- vapply(data[predictors], function(x) length(unique(x)) > 1L, logical(1))
    predictors <- predictors[varies]
  }
  fixed <- if (length(predictors) > 0) {
    paste(.scaled_terms(predictors, if (isTRUE(dsg$clustered)) dsg$numeric), collapse = " * ")
  } else {
    "1"
  }
  m <- NULL
  nb <- NULL
  probe <- NULL
  if (isTRUE(dsg$clustered) && !is.null(cluster)) {
    if (!requireNamespace("lme4", quietly = TRUE)) {
      return(NULL)
    }
    # Participants can differ in the effect of a condition. A model with random intercepts
    # only would count these differences as over-dispersion.
    slopes <- intersect(dsg$random$slopes, predictors)
    re <- .re_structures(cluster, slopes, dsg$numeric, crossed = dsg$random$slope_interaction)
    for (random in unique(list(c(re$intercept, re$components), re$intercept))) {
      f <- stats::as.formula(paste(.bt(outcome), "~", paste(c(fixed, random), collapse = " + ")))
      pr <- .probe_fit(lme4::glmer(f, data = data, family = stats::poisson(), control = eval(.glmer_control)))
      m <- pr$model
      probe <- pr[c("converged", "singular", "warnings")]
      if (!is.null(m) && requireNamespace("glmmTMB", quietly = TRUE)) {
        nb <- .probe_fit(glmmTMB::glmmTMB(f, data = data, family = glmmTMB::nbinom2()))$model
      }
      if (!is.null(m)) break
    }
  } else {
    f <- stats::as.formula(paste(.bt(outcome), "~", fixed))
    m <- tryCatch(
      suppressWarnings(stats::glm(f, data = data, family = stats::poisson())),
      error = function(e) NULL
    )
  }
  if (is.null(m)) {
    return(NULL)
  }
  out <- .overdispersion_test(m, nb)
  out$probe <- probe
  out
}


#' Recommend a principled analysis for one outcome
#'
#' Works out, from the data alone, which statistical model is appropriate for a
#' given outcome and set of predictors, and -- crucially -- *why*. The decision
#' follows a transparent three-question tree:
#' \enumerate{
#'   \item \strong{What is the outcome's measurement scale?}
#'     (via [classify_outcome()]: continuous, ordinal, binary, count, nominal.)
#'     This fixes the model family. A count is checked for over-dispersion: with
#'     the Pearson \eqn{\chi^2} statistic for independent observations
#'     (\code{performance::check_overdispersion()}), and with a likelihood-ratio
#'     test of a negative-binomial against a Poisson model for clustered
#'     observations. The Pearson statistic misses the over-dispersion of clustered
#'     counts, because its degrees of freedom ignore the random intercepts. Both
#'     models let the effects of replicated conditions vary between clusters. An
#'     over-dispersed count is modelled as negative
#'     binomial (\code{glmmTMB::glmmTMB(family = nbinom2)} when clustered,
#'     \code{MASS::glm.nb()} otherwise).
#'   \item \strong{Are the observations independent or clustered?}
#'     A \code{cluster} column in which some cluster contributes several rows
#'     makes the design clustered, whatever \code{design} says: the cluster then
#'     needs a random effect, i.e. a *mixed* model. For a categorical predictor
#'     that varies within clusters and whose levels are replicated within a
#'     cluster, or a numeric covariate with enough repeated observations,
#'     by-cluster random slopes are added (Barr et al., 2013). They are uncorrelated for
#'     a binary, count or ordinal outcome with fewer than five clusters per random
#'     coefficient (Scandola & Tidoni, 2024).
#'     [fit_recommended()] simplifies the structure when the fit is singular.
#'     For a binary or nominal outcome with one answer per combination of conditions, a
#'     random slope needs at least three answers per cluster and level.
#'   \item \strong{For a continuous outcome, which test does the design call
#'     for?} By default (\code{selection = "prespecified"}) the design alone
#'     decides: Welch's test for independent groups, Type III HC3 tests for a
#'     between-subjects factorial, and a repeated-measures ANOVA or a linear
#'     mixed model for clustered data. A Shapiro--Wilk test on the residuals of
#'     the model that would be fitted (all predictors, their interactions and
#'     the random effects) and, for between-subjects designs, a Brown--Forsythe
#'     test (Levene's test centred on the median) across all design cells are
#'     stored as diagnostics. With \code{selection = "pretest"} these two tests
#'     decide between a parametric model and a rank-based alternative.
#' }
#'
#' The recommendation ranges over Welch tests, heteroscedasticity-robust (HC3)
#' ANOVA, repeated-measures ANOVA (\pkg{afex}), linear and generalized linear
#' models, cumulative link models, multinomial models, and their mixed-model
#' counterparts: linear mixed models (LMM), generalized linear mixed models
#' (GLMM, \code{lme4}/\code{glmmTMB}), cumulative link mixed models (CLMM,
#' \code{ordinal}) and multinomial mixed models (fitted with \code{glmmTMB} as
#' the equivalent Poisson model; Chen & Kuo, 2001). A nominal outcome with one
#' categorical predictor that varies within clusters gets a permutation test (\pkg{coin}),
#' unless \code{random_slopes} is given.
#' \code{selection = "pretest"} adds ordinary ANOVA (Type III sums of squares
#' for factorial designs) and the rank-based methods (Kruskal--Wallis with
#' Dunn's test, Wilcoxon, the Aligned Rank Transform, nparLD).
#' Only models that can actually be fitted to the design are recommended:
#' continuous covariates take the (mixed) regression route, because ART and
#' nparLD accept only categorical predictors; ART is used only for all-factor
#' full-factorial models; nparLD only for a single within-subject factor.
#'
#' @param data The data frame.
#' @param outcome The dependent variable (column name as string).
#' @param predictors Optional character vector of predictor (independent
#'   variable) column names. A time difference keeps its unit, and dates count
#'   from the first one, in days or seconds.
#' @param cluster Optional column name identifying the subject/cluster for
#'   repeated-measures or otherwise non-independent data (the random-effect
#'   grouping factor).
#' @param design One of \code{"auto"} (default; clustered when some
#'   \code{cluster} has several rows), \code{"between"}, or \code{"within"}.
#'   Repeated rows per cluster are modelled with a random effect even with
#'   \code{"between"} -- ignoring them would be pseudo-replication.
#' @param outcome_type One of \code{"auto"} (default; use [classify_outcome()])
#'   or an explicit \code{"continuous"}, \code{"ordinal"}, \code{"binary"},
#'   \code{"count"}, \code{"nominal"} to override the automatic classification.
#' @param ordinal_max_levels Passed to [classify_outcome()]. Default 11 (covers 0-10 and 1-11 scales).
#' @param factors Optional character vector naming the numeric predictors that
#'   are categorical (condition codes). \code{NULL} (default) decides from the
#'   data: a numeric predictor is categorical only when it looks like codes --
#'   at most 10 consecutive whole numbers starting at 0 or 1, each observed at
#'   least twice (and for at least two clusters). Factor, character and logical
#'   predictors are always categorical; \code{factors = character(0)} keeps
#'   every numeric predictor numeric.
#' @param random_slopes Optional character vector of predictors to include as
#'   by-cluster random slopes. \code{NULL} (default) includes numeric covariates that vary
#'   within clusters with at least three observations in most clusters, and within-cluster
#'   factors with repeated rows per cluster and level. These are at least one additional row
#'   per two clusters, or per two combinations of cluster and level for a binary or nominal
#'   outcome. For such an outcome with one answer per combination of conditions, a factor
#'   needs at least three answers per cluster and level. Every named predictor
#'   must vary within \code{cluster}. \code{character(0)} requests random
#'   intercepts only. Unidentifiable or nonconverged structures may still be
#'   simplified by [fit_recommended()].
#' @param selection How the test for a continuous outcome is chosen.
#'   \code{"prespecified"} (default): from the measurement scale and the design
#'   only. Independent groups are compared with Welch's t-test or Welch's
#'   one-way ANOVA, factorial between-subjects designs with Type III tests
#'   based on heteroscedasticity-consistent (HC3) standard errors, and
#'   clustered data with a linear mixed model. No rank-based test is chosen
#'   for a continuous outcome. The Shapiro-Wilk and Brown-Forsythe results are
#'   still computed and stored in \code{$assumptions}, as descriptive
#'   diagnostics that do not route the analysis. \code{"pretest"} reproduces
#'   the routing of colleyRstats 0.3.2 and earlier, so that published analyses
#'   stay reproducible: a residual Shapiro-Wilk test chooses between a
#'   parametric and a rank-based test. That procedure has a known problem:
#'   unequal variances make the pooled residuals non-normal, so normal but
#'   heteroscedastic data are routed to rank tests, which do not protect
#'   against unequal variances (Zimmerman, 2000; Rochon et al., 2012). Ordinal,
#'   count, binary and nominal outcomes are not affected.
#' @param rm_method \code{"anova"} (default) or \code{"lmm"}. For a complete
#'   repeated-measures design (within factors only, or a mixed design whose
#'   between-subjects factor levels each hold at least two participants) with
#'   a continuous outcome, one value per participant and within cell, and
#'   either a within factor with more than two levels or several within
#'   factors, the default is a repeated-measures ANOVA (\code{afex::aov_car()}
#'   with \code{Error(id/(W1*W2))} over the within factors) with
#'   Greenhouse-Geisser corrected degrees of freedom and generalized eta
#'   squared; post hoc contrasts use a separate error term per contrast
#'   (\code{emmeans} with \code{model = "multivariate"}). A linear mixed model
#'   with a random intercept assumes compound symmetry and gives uncorrected F
#'   tests, which are liberal when sphericity fails (Greenhouse & Geisser,
#'   1959), and pools the error strata of several within factors.
#'   Between-subjects effects of a mixed design are tested against the
#'   between-participant error, without correction. \code{"lmm"} reproduces
#'   the 0.3.2 model,
#'   \code{lmer(y ~ cond + (1 | id))}. Other designs are unaffected.
#' @param art_error For the aligned rank transform (reached with
#'   \code{selection = "pretest"}) in a complete repeated-measures design with
#'   one value per participant and within cell: \code{"strata"} (default) uses
#'   \code{Error(id/(W1*W2))} over the within factors, a separate error term
#'   per within effect; \code{"mixed"}
#'   uses the 0.3.2 random intercept \code{(1 | id)}. With a pooled random
#'   intercept the denominator degrees of freedom and the partial eta squared
#'   differ (the error strata remove the participant-by-effect variance).
#'
#' @return An object of class \code{"colley_recommendation"} (a list) with
#'   components including \code{outcome_type}, \code{clustered}, \code{design}
#'   (\code{"between"}, \code{"within"}, \code{"mixed"}, or
#'   \code{"between (clustered)"} for between-cluster predictors with repeated
#'   rows per cluster), \code{n_obs} (complete rows),
#'   \code{categorical} (which predictors are categorical), \code{within}
#'   (which predictors vary within clusters), \code{random} (the
#'   random-effect structure), \code{family}, \code{assumptions} (normality and
#'   homogeneity results with their test statistics), \code{dispersion} (for
#'   counts), \code{recommendation} (human-readable label),
#'   \code{model_function} (the R function to call, e.g.
#'   \code{"ordinal::clmm"}), \code{reporter} (the matching colleyRstats
#'   reporter), \code{fit_call} (a ready-to-edit call as a string),
#'   \code{alternatives}, \code{rationale}, \code{methods_text} (an APA-style
#'   sentence) and \code{methods_tex} (the same, escaped for LaTeX). A
#'   \code{print} method summarises it.
#' @references Barr, D. J., Levy, R., Scheepers, C., & Tily, H. J. (2013).
#'   Random effects structure for confirmatory hypothesis testing: Keep it
#'   maximal. \emph{Journal of Memory and Language, 68}(3), 255--278.
#'
#'   Chen, Z., & Kuo, L. (2001). A note on the estimation of the multinomial logit model
#'   with random effects. \emph{The American Statistician, 55}(2), 89--95.
#'   \doi{10.1198/000313001750358545}
#'
#'   Delacre, M., Lakens, D., & Leys, C. (2017). Why psychologists should by
#'   default use Welch's t-test instead of Student's t-test. \emph{International
#'   Review of Social Psychology, 30}(1), 92--101.
#'
#'   Rochon, J., Gondan, M., & Kieser, M. (2012). To test or not to test:
#'   Preliminary assessment of normality when comparing two independent
#'   samples. \emph{BMC Medical Research Methodology, 12}, 81.
#'
#'   Scandola, M., & Tidoni, E. (2024). Reliability and feasibility of linear mixed
#'   models in fully crossed experimental designs. \emph{Advances in Methods and
#'   Practices in Psychological Science, 7}(1). \doi{10.1177/25152459231214454}
#' @export
#'
#' @examples
#' set.seed(1)
#' d <- data.frame(
#'   id    = factor(rep(1:20, each = 3)),
#'   cond  = factor(rep(c("A", "B", "C"), times = 20)),
#'   score = rnorm(60),
#'   rating = factor(sample(1:5, 60, TRUE), ordered = TRUE)
#' )
#' # Ordinal outcome measured repeatedly within subject -> CLMM
#' recommend_test(d, outcome = "rating", predictors = "cond", cluster = "id")
#' # Continuous, between-subjects -> Welch's ANOVA
#' recommend_test(d, outcome = "score", predictors = "cond")
recommend_test <- function(data, outcome, predictors = NULL, cluster = NULL,
                           design = c("auto", "between", "within"),
                           outcome_type = c(
                             "auto", "continuous", "ordinal",
                             "binary", "count", "nominal"
                           ),
                           ordinal_max_levels = 11L, factors = NULL, random_slopes = NULL,
                           selection = c("prespecified", "pretest"),
                           rm_method = c("anova", "lmm"), art_error = c("strata", "mixed")) {
  not_empty(data)
  not_empty(outcome)
  design <- match.arg(design)
  outcome_type <- match.arg(outcome_type)
  selection <- match.arg(selection)
  rm_method <- match.arg(rm_method)
  art_error <- match.arg(art_error)
  .check_columns(data, c(outcome, predictors))
  if (!is.null(cluster)) {
    stopifnot(length(cluster) == 1L)
    .check_columns(data, cluster)
  }
  .check_factors_arg(factors, predictors)
  if (identical(outcome_type, "auto") && .is_time(data[[outcome]])) outcome_type <- "continuous"

  # Every check runs on the rows a model would actually use.
  raw <- as.data.frame(data)
  data <- .plain_numbers(raw, c(outcome, predictors), dates = TRUE)
  cc <- stats::complete.cases(data[, c(outcome, predictors, cluster), drop = FALSE])
  d <- data[cc, , drop = FALSE]
  if (nrow(d) == 0L) {
    stop("No row has `", outcome, "`, the predictors and the cluster all non-missing.", call. = FALSE)
  }
  d <- .drop_unused_levels(d, c(predictors, cluster))
  for (v in c(outcome, predictors)) {
    what <- paste0("The ", if (v == outcome) "outcome" else "predictor", " `", v, "` has ")
    if (is.numeric(d[[v]]) && any(is.infinite(d[[v]]))) {
      stop(what, "infinite values. Recode them or set them to `NA`.", call. = FALSE)
    }
    if (length(unique(d[[v]])) < 2L) {
      stop(
        what, "the same value in all ", nrow(d), " analysed rows, so ",
        if (v == outcome) "there is nothing to test." else "its effect cannot be estimated. Leave it out of `predictors`.",
        call. = FALSE
      )
    }
  }

  if (identical(outcome_type, "auto")) {
    outcome_type <- .classify_outcome(d[[outcome]], ordinal_max_levels = ordinal_max_levels, name = outcome)
  }
  if (identical(outcome_type, "nominal") && length(unique(d[[outcome]])) == 2L) outcome_type <- "binary"

  categorical <- .categorical_predictors(d, predictors, cluster, factors)
  dsg <- .design_info(d, predictors, categorical, cluster, design, random_slopes,
    few_answers = outcome_type %in% c("binary", "nominal")
  )
  if (dsg$clustered && !is.null(cluster) && nrow(unique(d[c(outcome, cluster)])) == length(unique(d[[cluster]]))) {
    stop(
      "The outcome `", outcome, "` has the same value in all rows of each `", cluster,
      "`. A predictor that varies within `", cluster, "` cannot have an effect on it. To test ",
      "other predictors, keep one row per `", cluster, "`: `data[!duplicated(data$", .bt(cluster), "), ]`.",
      call. = FALSE
    )
  }

  # A working copy with the categorical predictors as factors, so the checks
  # below estimate the same model the recommendation describes (a condition
  # coded 1/2/3 would otherwise enter them as a linear trend).
  dm <- d
  for (p in names(categorical)[categorical]) {
    if (!is.factor(dm[[p]])) dm[[p]] <- factor(dm[[p]])
  }

  if (outcome_type %in% c("binary", "count", "ordinal") && length(dsg$random$slopes) > 0L) {
    re <- .re_structures(cluster, dsg$random$slopes, dsg$numeric, crossed = dsg$random$slope_interaction)
    if (.few_clusters(re, dm, cluster)) {
      dsg$random$term <- paste(c(re$intercept, re$components), collapse = " + ")
      dsg$random$uncorrelated <- TRUE
    }
  }

  rm_design <- .rm_design(dm, predictors, categorical, cluster, dsg)
  normality <- NULL
  homogeneity <- NULL
  dispersion <- NULL
  if (identical(outcome_type, "continuous") && length(predictors) > 0 && is.numeric(dm[[outcome]])) {
    normality <- .residual_normality(dm, outcome, predictors, cluster, dsg)
    if (!dsg$clustered && any(categorical)) {
      homogeneity <- .variance_homogeneity(dm, outcome, names(categorical)[categorical])
    }
  }
  if (identical(outcome_type, "count")) {
    dispersion <- .count_dispersion(dm, outcome, predictors, cluster, dsg)
    if (isTRUE(dispersion$overdispersed)) {
      message(
        "`", outcome, "`: the Poisson model is over-dispersed (",
        .dispersion_text(dispersion), "), so a negative-binomial model is recommended instead."
      )
    }
  }
  normal <- if (is.null(normality)) NA else normality$normal
  homogeneous <- if (is.null(homogeneity)) NA else homogeneity$homogeneous

  cat_preds <- names(categorical)[categorical]
  n_groups <- if (length(cat_preds) == 1L) length(unique(dm[[cat_preds]])) else NA_integer_

  rec <- .build_recommendation(list(
    outcome = outcome, outcome_type = outcome_type, predictors = predictors,
    cluster = cluster, clustered = dsg$clustered, categorical = categorical,
    numeric = dsg$numeric,
    within = dsg$within,
    random = dsg$random, normal = normal, homogeneous = homogeneous,
    dispersion = dispersion, n_groups = n_groups, selection = selection,
    n_categories = length(unique(d[[outcome]])),
    only_within = dsg$clustered && is.null(random_slopes) && length(predictors) == 1L && all(categorical, dsg$within),
    several_rows = anyDuplicated(d[c(cluster, predictors)]) > 0L,
    safe_names = .safe_names(d, intersect(c(outcome, predictors, cluster), names(d))),
    rm_anova = identical(rm_method, "anova") && isTRUE(rm_design$needs_strata),
    rm_complete = isTRUE(rm_design$complete), art_strata = identical(art_error, "strata"),
    rm_within = rm_design$within, rm_between = rm_design$between, rm_few = rm_design$few,
    rm_clash = rm_design$clash
  ))

  # Rank-based engines are fitted with random intercepts only; the recommendation must
  # not claim slopes it will not fit.
  random <- dsg$random
  if (!is.null(random) && !(rec$model_function %in% .slope_engines)) {
    random$candidates <- utils::tail(random$candidates, 1)
    random$term <- random$candidates[[1]]
    random$slopes <- character(0)
    random$slope_interaction <- FALSE
  }
  if (identical(outcome_type, "nominal") && !is.null(random)) {
    re <- .re_structures(cluster, random$slopes, dsg$numeric, random$slope_interaction)
    random$term <- random$candidates <- paste(c(re$intercept, re$components), collapse = " + ")
  }
  if (rec$model_function %in% .classical_tests) random <- NULL

  n_clusters <- if (dsg$clustered && !is.null(cluster)) length(unique(d[[cluster]])) else NA_integer_

  out <- list(
    outcome = outcome,
    outcome_type = outcome_type,
    selection = selection,
    rm_method = rm_method,
    art_error = art_error,
    rm_design = rm_design,
    predictors = predictors,
    cluster = cluster,
    clustered = dsg$clustered,
    design = dsg$design,
    n_obs = nrow(d),
    n_clusters = n_clusters,
    categorical = categorical,
    within = dsg$within,
    random = random,
    family = rec$family,
    assumptions = list(
      normal = normal, homogeneous = homogeneous,
      normality = normality, homogeneity = homogeneity,
      # Convergence/singularity of the probe fits that routing rests on.
      probe = list(normality = normality$probe, dispersion = dispersion$probe)
    ),
    dispersion = dispersion,
    recommendation = rec$recommendation,
    model_function = rec$model_function,
    reporter = rec$reporter,
    fit_call = rec$fit_call,
    alternatives = rec$alternatives,
    rationale = rec$rationale
  )
  out$fit_call <- .rename_in_call(
    .raw_data_call(out$fit_call, raw, out),
    .safe_names(data, c(outcome, predictors, cluster))
  )
  out$methods_text <- .recommendation_methods_text(out)
  out$methods_tex <- .methods_tex(out$methods_text)
  class(out) <- "colley_recommendation"
  out
}


# Internal: the data argument of a printed afex::aov_car() call for independent
# observations. afex needs an identifier, which such data do not have.
.your_data_with_row_id <- "dplyr::ungroup(your_data) |> dplyr::mutate(row_id = dplyr::row_number())"


# Model functions that are fitted with the full random-slope structure (and
# simplified on a singular fit) by fit_recommended().
.slope_engines <- c("lme4::lmer", "lme4::glmer", "glmmTMB::glmmTMB", "ordinal::clmm")


# Internal: a p-value for plain-text (methods) sentences, never rounded across
# a significance boundary.
.fmt_p_text <- function(p) {
  if (is.null(p) || length(p) == 0 || is.na(p)) {
    return("p = NA")
  }
  if (p < 0.001) {
    paste0("p < ", .fmt_bounded(0.001, 3))
  } else {
    paste0("p = ", .fmt_p_number(p))
  }
}


# Internal: turn the resolved (outcome type, clustering, assumptions) state into
# a concrete model recommendation. Returns a plain list. `ctx` carries the
# outcome, predictors, cluster, design information and assumption results.
.build_recommendation <- function(ctx) {
  y <- .bt(ctx$outcome)
  predictors <- ctx$predictors
  rhs <- function(terms) if (length(terms) > 0) paste(terms, collapse = " * ") else "1"
  fixed_rhs <- rhs(.bt(predictors))
  cl <- if (is.null(ctx$cluster)) "cluster_id" else ctx$cluster
  re <- if (isTRUE(ctx$clustered)) ctx$random$term else NULL
  scaled_rhs <- rhs(.scaled_terms(predictors, ctx$numeric))
  f_scaled <- paste0(y, " ~ ", scaled_rhs)
  f_mixed <- paste0(f_scaled, if (!is.null(re)) paste0(" + ", re) else "")
  f_fixed <- paste0(y, " ~ ", fixed_rhs)
  clustered <- isTRUE(ctx$clustered)
  arguments <- function(fun) {
    paste0(", ", .argument_string(.fit_arguments(str2lang(fun), re)), recycle0 = TRUE, collapse = "")
  }

  make <- function(recommendation, model_function, reporter, fit_call,
                   rationale, family = NA_character_, alternatives = character(0)) {
    list(
      recommendation = recommendation, model_function = model_function,
      reporter = reporter, fit_call = fit_call, rationale = rationale,
      family = family, alternatives = alternatives
    )
  }

  switch(ctx$outcome_type,
    ordinal = if (clustered) {
      make(
        "Cumulative Link Mixed Model (CLMM)", "ordinal::clmm", "reportCLMM",
        paste0("ordinal::clmm(", f_mixed, arguments("ordinal::clmm"), ", data = your_data)"),
        "the outcome is ordinal and the observations are clustered, so an ordinal (proportional-odds) model with random effects is appropriate",
        family = "cumulative link (logit)",
        alternatives = "nparLD (rank-based repeated measures) if proportional odds is untenable"
      )
    } else {
      make(
        "Cumulative Link Model (CLM, proportional odds)", "ordinal::clm", "reportCLMM",
        paste0("ordinal::clm(", f_scaled, ", data = your_data)"),
        "the outcome is ordinal and the observations are independent, so a proportional-odds cumulative link model is appropriate",
        family = "cumulative link (logit)",
        alternatives = if (isTRUE(ctx$n_groups == 2L)) {
          "Mann-Whitney U (wilcox.test) as a rank-based alternative"
        } else {
          "Kruskal-Wallis + Dunn's test (reportDunnTest) as a rank-based alternative"
        }
      )
    },
    binary = if (clustered) {
      make(
        "Generalized Linear Mixed Model (GLMM), binomial", "lme4::glmer", "reportGLMM",
        paste0("lme4::glmer(", f_mixed, ", data = your_data, family = binomial", arguments("lme4::glmer"), ")"),
        "the outcome is binary and the observations are clustered, so a mixed-effects logistic regression is appropriate",
        family = "binomial (logit)",
        alternatives = "glmmTMB::glmmTMB(..., family = binomial) for more flexible random structures"
      )
    } else {
      make(
        "Logistic regression (GLM, binomial)", "stats::glm", "reportGLMM",
        paste0("stats::glm(", f_fixed, ", data = your_data, family = binomial)"),
        "the outcome is binary and the observations are independent, so logistic regression is appropriate",
        family = "binomial (logit)",
        alternatives = "chi-squared / Fisher's exact test for a simple two-way contingency"
      )
    },
    count = .recommend_count(ctx, f_mixed, f_fixed, make, if (clustered) arguments("lme4::glmer")),
    nominal = if (isTRUE(ctx$only_within)) {
      several <- isTRUE(ctx$several_rows)
      make(
        paste0(
          if (several) "Permutation test of the shares of the answers" else "Generalized Cochran-Mantel-Haenszel test",
          " (strata: ", cl, ")"
        ),
        if (several) "coin::independence_test" else "coin::cmh_test", NA_character_,
        .nominal_within_call(ctx$outcome, predictors, cl, several),
        paste0(
          "the outcome is unordered categorical and each `", cl, "` has ",
          if (several) "answers at several levels" else "one answer per level", " of `", predictors,
          "`, so the ", if (several) "shares of the ", "answers are compared within each `", cl, "`"
        ),
        alternatives = "a multinomial logistic mixed model (glmmTMB), which `random_slopes` requests"
      )
    } else if (clustered) {
      new <- function(x) ifelse(x %in% names(ctx$safe_names), ctx$safe_names[x], x)
      make(
        "Multinomial logistic mixed model (baseline-category logit)", "glmmTMB::glmmTMB", NA_character_,
        .restore_counted(.nominal_mixed(
          new(ctx$outcome), new(predictors), new(cl), ctx$n_categories, new(ctx$numeric),
          slopes = new(ctx$random$slopes), crossed = isTRUE(ctx$random$slope_interaction)
        )$call, ctx$safe_names),
        "the outcome is unordered categorical and the observations are clustered, so a multinomial model with random effects is needed; an ordinary multinomial regression would treat each cluster's repeated choices as independent",
        family = "multinomial (baseline-category logit)",
        alternatives = "collapse to a binary outcome and use a binomial GLMM if the research question allows"
      )
    } else {
      make(
        "Multinomial logistic regression", "nnet::multinom", NA_character_,
        paste0("nnet::multinom(", f_scaled, ", maxit = 1000, data = your_data)"),
        "the outcome is unordered categorical with more than two levels, so a multinomial model is appropriate",
        family = "multinomial",
        alternatives = "collapse to a binary outcome and use logistic regression if the research question allows"
      )
    },
    continuous = .recommend_continuous(ctx, y, fixed_rhs, f_mixed, f_fixed, make)
  )
}


# Internal: the count branch -- Poisson unless the Poisson fit is over-dispersed.
.recommend_count <- function(ctx, f_mixed, f_fixed, make, arguments) {
  dp <- ctx$dispersion
  od <- isTRUE(dp$overdispersed)
  disp_txt <- if (is.null(dp)) {
    "; over-dispersion could not be assessed, so check it before relying on the Poisson model"
  } else if (od) {
    paste0(
      "; the Poisson model is over-dispersed (", .dispersion_text(dp),
      "), so a negative-binomial model is used instead -- a Poisson model would understate the standard errors"
    )
  } else {
    paste0("; the Poisson model shows no significant over-dispersion (", .dispersion_text(dp), ")")
  }
  if (isTRUE(ctx$clustered)) {
    if (od) {
      return(make(
        "Generalized Linear Mixed Model (GLMM), negative binomial", "glmmTMB::glmmTMB", "reportGLMM",
        paste0("glmmTMB::glmmTMB(", f_mixed, ", data = your_data, family = glmmTMB::nbinom2)"),
        paste0("the outcome is a count and the observations are clustered", disp_txt),
        family = "negative binomial (log)",
        alternatives = "lme4::glmer.nb() fits the same model with lme4"
      ))
    }
    return(make(
      "Generalized Linear Mixed Model (GLMM), Poisson", "lme4::glmer", "reportGLMM",
      paste0("lme4::glmer(", f_mixed, ", data = your_data, family = poisson", arguments, ")"),
      paste0("the outcome is a count and the observations are clustered, so a mixed-effects Poisson model is appropriate", disp_txt),
      family = "poisson (log)",
      alternatives = "glmmTMB::glmmTMB(..., family = nbinom2) if the counts turn out over-dispersed"
    ))
  }
  if (od) {
    return(make(
      "Negative-binomial regression (GLM)", "MASS::glm.nb", "reportGLMM",
      paste0("MASS::glm.nb(", f_fixed, ", data = your_data)"),
      paste0("the outcome is a count and the observations are independent", disp_txt),
      family = "negative binomial (log)",
      alternatives = "a quasi-Poisson GLM as a simpler correction"
    ))
  }
  make(
    "Poisson regression (GLM)", "stats::glm", "reportGLMM",
    paste0("stats::glm(", f_fixed, ", data = your_data, family = poisson)"),
    paste0("the outcome is a count and the observations are independent, so Poisson regression is appropriate", disp_txt),
    family = "poisson (log)",
    alternatives = "MASS::glm.nb() if the counts turn out over-dispersed"
  )
}


# Internal: the continuous-outcome branch, where assumption checks select
# between a parametric model and a rank-based / robust alternative. Every route
# names a model that can be fitted to the design at hand.
.recommend_continuous <- function(ctx, y, fixed_rhs, f_mixed, f_fixed, make) {
  predictors <- ctx$predictors
  clustered <- isTRUE(ctx$clustered)
  cl <- if (is.null(ctx$cluster)) "cluster_id" else ctx$cluster
  cat_preds <- names(ctx$categorical)[ctx$categorical]
  covariates <- setdiff(predictors, cat_preds)
  normal <- ctx$normal
  is_normal <- isTRUE(normal)
  assessable <- !is.na(normal)
  factorial <- length(cat_preds) > 1L
  two_groups <- isTRUE(ctx$n_groups == 2L)
  lmm <- function(rationale, alternatives = "lmerTest::lmer gives Satterthwaite degrees of freedom and p-values") {
    make(
      "Linear Mixed Model (LMM)", "lme4::lmer", "reportGLMM",
      paste0("lme4::lmer(", f_mixed, ", data = your_data)"),
      rationale,
      family = "gaussian", alternatives = alternatives
    )
  }
  non_normal_note <- if (assessable && !is_normal) "; the residuals depart from normality, so inspect them (a transformation or a robust fit may be preferable)" else ""
  hc3 <- function(rationale, alternatives) {
    ctr <- paste0(.bt(cat_preds), " = \"contr.sum\"", collapse = ", ")
    make(
      "Factorial ANOVA with heteroscedasticity-robust (HC3) tests", "car::Anova", NA_character_,
      paste0(
        "car::Anova(stats::lm(", f_fixed, ", data = your_data, contrasts = list(", ctr,
        ")), type = 3, white.adjust = \"hc3\")"
      ),
      rationale, family = "gaussian", alternatives = alternatives
    )
  }
  welch <- function(rationale, alternatives) {
    make(
      if (two_groups) "Welch's t-test" else "Welch's ANOVA",
      "stats::oneway.test", NA_character_,
      paste0("stats::oneway.test(", f_fixed, ", data = your_data, var.equal = FALSE)"),
      rationale, family = "gaussian", alternatives = alternatives
    )
  }
  rm_anova <- function(rationale) {
    make(
      paste(
        if (length(ctx$rm_between)) "Mixed-design" else "Repeated-measures",
        "ANOVA (Greenhouse-Geisser corrected)"
      ),
      "afex::aov_car", NA_character_,
      paste0(
        "afex::aov_car(", y, " ~ ", fixed_rhs, " + ", .rm_error_term(cl, ctx$rm_within), ", data = your_data, ",
        "type = 3, anova_table = list(correction = \"GG\", es = \"ges\"))"
      ),
      rationale,
      family = "gaussian",
      alternatives = "a linear mixed model (rm_method = \"lmm\"), which assumes compound symmetry when only a random intercept is fitted"
    )
  }
  rm_why <- paste0(
    "the outcome is continuous and every `", cl, "` was measured once in every condition",
    if (length(ctx$rm_between)) " of the within-subject factors" else "", ", so a ",
    if (length(ctx$rm_between)) "mixed-design" else "repeated-measures",
    " ANOVA with Greenhouse-Geisser corrected degrees of freedom is appropriate; ",
    "a random-intercept mixed model would assume equal variances and covariances across conditions (compound symmetry)",
    if (isTRUE(ctx$rm_few)) {
      "; with so few participants 'afex' leaves out the correction of some terms, and `fit_recommended()` adds it"
    },
    if (length(ctx$rm_clash) > 0L) {
      paste0(
        "; the call renames the levels, because 'afex' gives wrong results when a level has the name of ",
        "another variable (", .and_list(ctx$rm_clash), ")"
      )
    }
  )
  prespecified <- !identical(ctx$selection, "pretest")
  apriori <- "; the test is chosen from the measurement scale and the design, not from tests of normality or equal variances"

  if (length(predictors) == 0) {
    if (clustered) {
      return(lmm("the outcome is continuous and the observations are clustered, so an intercept-only linear mixed model estimates the mean and the between-cluster variance"))
    }
    return(make(
      "Intercept-only linear model (no predictors)", "stats::lm", "reportGLMM",
      paste0("stats::lm(", y, " ~ 1, data = your_data)"),
      "no predictors were given, so there are no conditions to compare; an intercept-only model only estimates the mean",
      family = "gaussian"
    ))
  }

  # A continuous covariate: regression. The rank-based alternatives (ART,
  # nparLD, Kruskal-Wallis) accept only categorical predictors, so they are
  # never offered here.
  if (length(covariates) > 0) {
    cov_txt <- paste0("`", covariates, "`", collapse = ", ")
    if (clustered) {
      return(lmm(paste0(
        "the outcome is continuous with a continuous predictor (", cov_txt,
        ") and clustered observations, so a linear mixed model is appropriate (rank-based methods cannot include covariates)",
        non_normal_note
      )))
    }
    return(make(
      "Linear regression (lm)", "stats::lm", "reportGLMM",
      paste0("stats::lm(", f_fixed, ", data = your_data)"),
      paste0(
        "the outcome is continuous with a continuous predictor (", cov_txt,
        ") and independent observations, so linear regression is appropriate (rank-based methods cannot include covariates)",
        non_normal_note
      ),
      family = "gaussian",
      alternatives = "a robust regression (e.g. MASS::rlm) if the residuals are clearly non-normal"
    ))
  }

  if (clustered && prespecified) {
    if (isTRUE(ctx$rm_anova)) return(rm_anova(paste0(rm_why, apriori)))
    return(lmm(paste0(
      "the outcome is continuous and the observations are clustered, so a linear mixed model is appropriate",
      apriori
    )))
  }
  if (!clustered && prespecified) {
    if (factorial) {
      return(hc3(
        paste0(
          "the outcome is continuous and the design is a between-subjects factorial, so Type III tests with ",
          "heteroscedasticity-consistent (HC3) standard errors are appropriate; Welch's ANOVA has no factorial form",
          apriori
        ),
        "ARTool::art if a rank-based analysis is wanted for substantive reasons"
      ))
    }
    return(welch(
      paste0(
        "the outcome is continuous and the groups are independent, so a Welch-corrected ",
        if (two_groups) "t-test" else "ANOVA", " is appropriate; it loses almost no power when the variances are equal",
        apriori
      ),
      "a rank-based test if the outcome is only ordinal"
    ))
  }

  if (clustered) {
    # Normal residuals, or normality could not be assessed: the linear mixed
    # model is the standard modern approach for repeated continuous data.
    if ((is_normal || !assessable) && isTRUE(ctx$rm_anova)) {
      return(rm_anova(paste0(
        rm_why, if (!assessable) "; check the residuals, as their normality could not be assessed" else ""
      )))
    }
    if (is_normal || !assessable) {
      return(lmm(paste0(
        "the outcome is continuous",
        if (assessable) ", its residuals are approximately normal," else "",
        " and the observations are clustered, so a linear mixed model is appropriate",
        if (!assessable) "; check the residuals, as their normality could not be assessed" else ""
      )))
    }
    has_within <- any(ctx$within)
    # Several trials per participant and condition: the rank-based repeated-
    # measures methods need one value per participant and cell, and would treat
    # the trials as independent replicates. The LMM models the dependence
    # within clusters and its fixed-effect tests are robust to moderate
    # non-normality of the residuals.
    if (has_within && isTRUE(ctx$several_rows)) {
      return(lmm(
        paste0(
          "the outcome is continuous and its residuals depart from normality, but combinations of `", cl,
          "` and condition have more than one observation; rank-based repeated-measures methods ",
          "(ART, nparLD) assume one value per `", cl, "` and condition, so a linear mixed model ",
          "is recommended -- its fixed-effect tests are robust to moderate ",
          "non-normality, while ignoring the replication is not"
        ),
        alternatives = paste0(
          "aggregate to one value per `", cl, "` and condition, then use the aligned rank transform ",
          "(ARTool::art) or nparLD"
        )
      ))
    }
    if (factorial || !has_within) {
      strata <- isTRUE(ctx$rm_complete) && isTRUE(ctx$art_strata)
      return(make(
        "Aligned Rank Transform (ART), repeated measures", "ARTool::art", "reportART",
        paste0(
          "ARTool::art(", y, " ~ ", fixed_rhs,
          if (strata) paste0(" + ", .rm_error_term(cl, ctx$rm_within)) else paste0(" + (1 | ", .bt(cl), ")"),
          ", data = your_data)"
        ),
        paste0(
          "the outcome is continuous but its residuals depart from normality and the observations are clustered, ",
          "so the aligned rank transform ",
          if (strata) paste0("with a separate error term per effect (`Error(", cl, "/...)`)") else paste0("with a random intercept for `", cl, "`"),
          " is safer than a parametric mixed model (ART requires the full factorial model)"
        ),
        family = "gaussian (rank-based)",
        alternatives = "a linear mixed model (lme4::lmer) if a suitable transformation restores normality"
      ))
    }
    return(make(
      "Rank-based repeated measures (nparLD)", "nparLD::nparLD", "reportNparLD",
      paste0("nparLD::nparLD(", y, " ~ ", .bt(cat_preds), ", subject = \"", cl, "\", data = your_data)"),
      paste0(
        "the outcome is continuous but its residuals depart from normality and it was measured repeatedly ",
        "under one within-subject factor, so a rank-based repeated-measures analysis is safer than a parametric mixed model"
      ),
      family = "gaussian (rank-based)",
      alternatives = "a linear mixed model (lme4::lmer) if a suitable transformation restores normality"
    ))
  }

  # Between-subjects group comparison.
  homogeneous <- ctx$homogeneous
  if (is_normal) {
    if (isFALSE(homogeneous)) {
      if (factorial) {
        return(hc3(
          "the outcome is continuous with normal residuals but the variances differ across the design cells, so Type III tests with heteroscedasticity-consistent (HC3) standard errors are appropriate; Welch's ANOVA has no factorial form",
          "a rank-based analysis (ARTool::art) if normality is also doubtful"
        ))
      }
      return(welch(
        "the outcome is continuous with normal residuals but the group variances are unequal, so a Welch-corrected test is appropriate",
        "a rank-based test if normality is also doubtful"
      ))
    }
    homog_txt <- if (isTRUE(homogeneous)) {
      " and the variances are homogeneous across the design cells"
    } else {
      " (homogeneity of variance could not be tested)"
    }
    if (factorial) {
      return(make(
        "Factorial ANOVA (Type III sums of squares)", "afex::aov_car", NA_character_,
        paste0("afex::aov_car(", f_fixed, " + Error(row_id), data = ", .your_data_with_row_id, ", type = 3)"),
        paste0(
          "the outcome is continuous, its residuals are approximately normal", homog_txt,
          ", so a factorial ANOVA is appropriate; Type III sums of squares with sum-to-zero contrasts make the tests independent of the order of the predictors in an unbalanced design"
        ),
        family = "gaussian",
        alternatives = "car::Anova(stats::lm(..., contrasts = contr.sum), type = 3) gives the same tests"
      ))
    }
    return(make(
      if (two_groups) "t-test (parametric)" else "One-way ANOVA (parametric)",
      "stats::aov", NA_character_,
      paste0("stats::aov(", f_fixed, ", data = your_data)"),
      paste0(
        "the outcome is continuous, its residuals are approximately normal", homog_txt,
        ", so a parametric ", if (two_groups) "t-test" else "ANOVA", " is appropriate"
      ),
      family = "gaussian",
      alternatives = "ggbetweenstatsWithPriorNormalityCheck() for the figure with the omnibus test"
    ))
  }

  # Non-normal residuals, or normality could not be assessed: rank-based.
  why <- paste0(
    "the outcome is continuous but ",
    if (assessable) "its residuals depart significantly from normality" else "the normality of its residuals could not be assessed",
    ", so a rank-based test is safer than a parametric one"
  )
  if (factorial) {
    return(make(
      "Aligned Rank Transform (ART)", "ARTool::art", "reportART",
      paste0("ARTool::art(", f_fixed, ", data = your_data)"),
      paste0(why, " (ART requires the full factorial model)"),
      family = "gaussian (rank-based)",
      alternatives = "a parametric test if a transformation (e.g. log) restores normality"
    ))
  }
  if (two_groups) {
    return(make(
      "Mann-Whitney U test", "stats::wilcox.test", NA_character_,
      paste0("stats::wilcox.test(", f_fixed, ", data = your_data)"),
      why,
      family = "gaussian (rank-based)",
      alternatives = "a parametric test if a transformation (e.g. log) restores normality"
    ))
  }
  make(
    "Kruskal-Wallis + Dunn's test", "stats::kruskal.test", "reportDunnTest",
    paste0("stats::kruskal.test(", f_fixed, ", data = your_data)  # follow up with FSA::dunnTest() + reportDunnTest()"),
    why,
    family = "gaussian (rank-based)",
    alternatives = "a parametric test if a transformation (e.g. log) restores normality"
  )
}


# Internal: the outcome in plain text, or the value that replaced it, see .instead().
.outcome_label <- function(x) if (is.null(x$outcome_label)) x$outcome else x$outcome_label


# Internal: assemble the APA-style methods sentence for a recommendation (or,
# from fit_recommended(), for the model actually fitted). Column and function
# names are wrapped in backticks; .methods_tex() turns those into \texttt{}.
.recommendation_methods_text <- function(x) {
  type_desc <- switch(x$outcome_type,
    continuous = "continuous",
    ordinal = "ordinal",
    binary = "binary",
    count = "a count",
    nominal = "unordered categorical (nominal)"
  )
  dependence <- if (isTRUE(x$clustered)) {
    paste0(
      "the observations are clustered",
      if (!is.null(x$cluster)) paste0(" within `", x$cluster, "`") else "",
      if (!is.na(x$n_clusters)) paste0(" (", x$n_clusters, " clusters, ", x$n_obs, " observations)") else ""
    )
  } else {
    paste0("the observations are independent (", x$n_obs, " observations)")
  }
  # fit_recommended() can replace the outcome of a mixed model after the fit, see .instead().
  replaced <- !is.null(x$outcome_label)
  s <- paste0(if (replaced) "This value" else paste0("The outcome `", x$outcome, "`"), " is ", type_desc, ", and ", dependence, ".")

  apriori <- identical(x$outcome_type, "continuous") && identical(x$selection, "prespecified") &&
    length(x$predictors) > 0L
  if (apriori && !replaced) {
    s <- c(s, paste0(
      "The test was chosen a priori from the measurement scale and the design, ",
      "not from tests of the assumptions."
    ))
  }
  nt <- x$assumptions$normality
  if (identical(x$outcome_type, "continuous") && !is.null(nt) && !is.na(nt$p)) {
    s <- c(s, paste0(
      "A Shapiro-Wilk test on the ",
      if (!is.null(nt$tested)) nt$tested else paste0("residuals of the ", nt$model), " indicated ",
      if (isTRUE(nt$normal)) "no significant" else "a significant",
      " departure from normality (W = ", .fmt_bounded(nt$W), ", ", .fmt_p_text(nt$p), ")",
      if (apriori) "; it is reported as a diagnostic and did not determine the test." else "."
    ))
  }
  ht <- x$assumptions$homogeneity
  if (identical(x$outcome_type, "continuous") && !is.null(ht) && !is.null(ht$p) && !is.na(ht$p)) {
    s <- c(s, paste0(
      "A Brown-Forsythe test (Levene's test centred on the median) across the ", ht$cells,
      " cells of the between-subjects design indicated ",
      if (isTRUE(ht$homogeneous)) "homogeneous" else "heterogeneous",
      " variances (F(", .fmt_df(ht$df1), ", ", .fmt_df(ht$df2), ") = ", .fmt_num(ht$F), ", ",
      .fmt_p_text(ht$p), ")",
      if (apriori) "; it is reported as a diagnostic and did not determine the test." else "."
    ))
  }
  dp <- x$dispersion
  if (identical(x$outcome_type, "count") && !is.null(dp)) {
    s <- c(s, if (isTRUE(dp$overdispersed)) {
      paste0(
        "A Poisson model of the counts was over-dispersed (", .dispersion_text(dp),
        "), so a negative-binomial model was used."
      )
    } else {
      paste0(
        "A Poisson model of the counts showed no significant over-dispersion (",
        .dispersion_text(dp), ")."
      )
    })
  }
  rnd <- x$random
  if (isTRUE(x$clustered) && !is.null(rnd) && !is.null(x$cluster)) {
    initial <- if (!is.null(rnd$dropped) && length(rnd$dropped$slopes)) rnd$dropped else rnd
    tried <- initial$slopes
    if (length(tried) > 0) {
      sl <- .and_list(paste0("`", tried, "`"))
      if (isTRUE(initial$slope_interaction)) sl <- paste0(sl, " and their interaction")
      lead <- paste0(
        "To account for within-`", x$cluster, "` variation in ", sl,
        ", by-`", x$cluster, "` random slopes for ", sl
      )
      components <- if (isTRUE(rnd$uncorrelated)) " as uncorrelated variance components"
      source <- if (isTRUE(rnd$uncorrelated)) " (Barr et al., 2013; Scandola & Tidoni, 2024)" else " (Barr et al., 2013)"
      s <- c(s, if (!is.null(rnd$dropped)) {
        paste0(
          lead, " were included in the initial model", components, source, ", but the fit was ",
          # the term carries its own backticks for non-syntactic names ("(1 | `P id`)");
          # nested inside the quoting backticks they would break the LaTeX typesetting
          rnd$dropped$reason, ", so the random-effects structure was simplified to `",
          gsub("`", "", rnd$term, fixed = TRUE), "`."
        )
      } else if (isTRUE(rnd$uncorrelated)) {
        paste0(lead, " are included", components, ", `", gsub("`", "", rnd$term, fixed = TRUE), "`", source, ".")
      } else {
        paste0(lead, " are included alongside the random intercepts", source, ".")
      }, if (isTRUE(rnd$uncorrelated)) {
        paste0("Correlated slopes need at least five levels of `", x$cluster, "` per random coefficient.")
      })
    }
  }
  # A recommendation is advice, so it may name the reporter. The text of a fitted
  # analysis goes into the manuscript and says what was done.
  fitted <- !is.null(x$fitted_function)
  s <- c(s, paste0(
    .test_phrase(x$recommendation, if (fitted) x$fitted_function else x$model_function),
    if (!fitted) {
      " is therefore recommended"
    } else if (x$fitted_function %in% .classical_tests) {
      " was used"
    } else {
      " was fitted"
    },
    if (!fitted && !is.na(x$reporter)) paste0("; report it with `", x$reporter, "()`.") else "."
  ))
  points <- if (fitted) regmatches(x$fit_call, regexpr("nAGQ = [0-9]+", x$fit_call))
  if (length(points) > 0L) {
    s <- c(s, paste0(
      "The likelihood was computed with adaptive Gauss-Hermite quadrature (", sub("nAGQ = ", "", points), " points)."
    ))
  }
  if (identical(x$outcome_type, "nominal") && !is.null(x$random)) {
    s <- c(s, if (length(x$random$slopes) > 0L) {
      paste0("It has the random effects `", gsub("`", "", x$random$term, fixed = TRUE), "` for each category of the outcome.")
    } else {
      paste0("It has a random intercept of `", x$cluster, "` for each category of the outcome.")
    }, paste0(
      "It is estimated as the equivalent Poisson model of the counts (Chen & Kuo, 2001) with ",
      if (grepl("REML = FALSE", x$fit_call, fixed = TRUE)) "maximum likelihood." else "REML."
    ))
  }
  paste(s, collapse = " ")
}


# Internal: the routes that run a test without fitting a model.
.classical_tests <- c(
  "stats::t.test", "stats::oneway.test", "stats::wilcox.test", "stats::kruskal.test", "coin::cmh_test",
  "coin::independence_test", "nparLD::nparLD"
)


# Internal: a recommendation as the subject of a sentence, with the function in
# its closing parenthesis: "A repeated-measures ANOVA (Greenhouse-Geisser
# corrected; `afex::aov_car`)", "Welch's ANOVA (`stats::oneway.test`)".
.test_phrase <- function(name, fun) {
  s <- sub("Kruskal-Wallis + Dunn's test", "Kruskal-Wallis test with Dunn's post hoc test", name, fixed = TRUE)
  s <- sub("^Rank-based repeated measures", "Rank-based ANOVA-type test for repeated measures", s)
  s <- sub("(ART), repeated measures", "(ART) analysis of repeated measures", s, fixed = TRUE)
  s <- sub("\\(GLMM\\), (.*)$", "(GLMM) with a \\1 distribution", s)
  s <- if (grepl("\\)$", s)) sub("\\)$", paste0("; `", fun, "`)"), s) else paste0(s, " (`", fun, "`)")
  if (grepl("^Welch's", s)) {
    return(s)
  }
  # Descriptive first words lose their capital; names and acronyms keep it.
  article <- .indefinite_article(s)
  if (grepl("^(Factorial|Generalized Cochran|Intercept|Linear regression|Logistic|Mixed-design|Multinomial|Negative|One-way|Permutation|Rank|Repeated)", s)) {
    substr(s, 1L, 1L) <- tolower(substr(s, 1L, 1L))
  }
  paste(article, s)
}


# Internal: the LaTeX version of a plain-text methods sentence. Text outside
# backticks is escaped (so `tlx_mental` cannot become a subscript error), and
# names inside backticks are typeset with \texttt{}. The console text keeps
# its backticks, which read naturally there.
.methods_tex <- function(x) {
  vapply(as.character(x), function(s) {
    if (is.na(s) || !nzchar(s)) {
      return(s)
    }
    parts <- strsplit(s, "`", fixed = TRUE)[[1]]
    code <- seq_along(parts) %% 2 == 0
    parts[!code] <- latex_escape(parts[!code])
    parts[code] <- paste0("\\texttt{", latex_escape(parts[code]), "}")
    paste(parts, collapse = "")
  }, character(1), USE.NAMES = FALSE)
}


#' @export
print.colley_recommendation <- function(x, ...) {
  cat("<colleyRstats analysis recommendation>\n")
  cat("  Outcome        : ", .outcome_label(x), " (", x$outcome_type, ")\n", sep = "")
  pred_txt <- if (is.null(x$predictors)) {
    "(none)"
  } else {
    paste0(x$predictors, vapply(x$predictors, function(p) {
      if (!isTRUE(x$categorical[[p]])) {
        return(" (numeric)")
      }
      if (isTRUE(x$within[p])) " (categorical, within)" else " (categorical)"
    }, character(1)), collapse = ", ")
  }
  cat("  Predictors     : ", pred_txt, "\n", sep = "")
  cat("  Design         : ", x$design,
    if (x$clustered && !is.null(x$cluster)) paste0(" (cluster: ", x$cluster, ")") else "", "\n",
    sep = ""
  )
  if (!is.null(x$random)) cat("  Random effects : ", x$random$term, "\n", sep = "")
  if (identical(x$outcome_type, "continuous") && !is.na(x$assumptions$normal)) {
    cat("  Normality      : ", if (isTRUE(x$assumptions$normal)) "not rejected" else "rejected",
      " (residuals)\n",
      sep = ""
    )
  }
  if (identical(x$outcome_type, "continuous") && !is.na(x$assumptions$homogeneous)) {
    cat("  Homogeneity    : ", if (isTRUE(x$assumptions$homogeneous)) "not rejected" else "rejected",
      " (Brown-Forsythe, all cells)\n",
      sep = ""
    )
  }
  if (!is.null(x$dispersion)) {
    cat("  Dispersion     : ", if (!isTRUE(x$dispersion$overdispersed)) "not ", "over-dispersed (",
      .dispersion_text(x$dispersion), ")\n",
      sep = ""
    )
  }
  cat("  Recommendation : ", x$recommendation, "\n", sep = "")
  if (!is.na(x$family)) cat("  Family         : ", x$family, "\n", sep = "")
  cat("  Fit with       : ", x$fit_call, "\n", sep = "")
  if (!is.na(x$reporter)) cat("  Report with    : ", x$reporter, "()\n", sep = "")
  if (length(x$alternatives)) cat("  Alternative(s) : ", paste(x$alternatives, collapse = "; "), "\n", sep = "")
  cat("  Rationale      : ", x$rationale, "\n", sep = "")
  invisible(x)
}


# -------------------------------------------------------------------------
# Reporters for mixed models
# -------------------------------------------------------------------------

# Internal: TRUE when an expression contains a random-effect bar.
.has_bars <- function(x) {
  if (!is.call(x)) {
    return(FALSE)
  }
  if (identical(x[[1]], as.name("|")) || identical(x[[1]], as.name("||"))) {
    return(TRUE)
  }
  any(vapply(as.list(x)[-1], .has_bars, logical(1)))
}


# Internal: the random-effect terms of the right-hand side of a formula, as a list. They
# can be on both sides of a plus sign and before a minus sign, as in y ~ a * b + (1 | id) - a:b.
.bar_terms <- function(e) {
  if (!.has_bars(e)) {
    list()
  } else if (as.character(e[[1L]])[[1L]] %in% c("+", "-")) {
    do.call(c, lapply(as.list(e)[-1L], .bar_terms))
  } else {
    list(e)
  }
}


# Internal: normalise family names across glm / glm.nb / glmmTMB.
.normalise_family <- function(f) {
  if (is.null(f) || length(f) == 0 || is.na(f[[1]])) {
    return(NA_character_)
  }
  f <- as.character(f[[1]])
  if (grepl("^Negative Binomial", f, ignore.case = TRUE)) {
    return("negative binomial")
  }
  if (identical(f, "nbinom2")) {
    return("negative binomial (NB2)")
  }
  if (identical(f, "nbinom1")) {
    return("negative binomial (NB1)")
  }
  f
}


# Internal: describe a fitted model (kind, family, link, whether to
# exponentiate the coefficients, and the effect-size label to print). Odds
# ratios exist only on the logit scale and incidence-rate ratios only on the
# log scale: exp() of a probit coefficient is not an odds ratio, so other links
# report the raw coefficient and name the link. So do models of ordinal::clm() with
# scale effects, because the odds ratio of a condition then differs between the ratings.
.mixed_model_info <- function(model) {
  is_cumulative <- inherits(model, c("clmm", "clm"))
  family_raw <- if (is_cumulative) {
    "cumulative link"
  } else {
    tryCatch(stats::family(model)$family, error = function(e) NA_character_)
  }
  link <- if (is_cumulative) {
    l <- tryCatch(as.character(model$link), error = function(e) character(0))
    if (length(l)) l[[1]] else "logit"
  } else {
    tryCatch(stats::family(model)$link, error = function(e) NA_character_)
  }
  if (is.null(link) || length(link) == 0) link <- NA_character_
  family_name <- if (is_cumulative) "cumulative link" else .normalise_family(family_raw)

  has_random <- inherits(model, c("merMod", "clmm")) ||
    (inherits(model, "glmmTMB") &&
      isTRUE(tryCatch(.has_bars(stats::formula(model)[[3]]), error = function(e) TRUE)))
  gaussian <- !is.na(family_name) && identical(family_name, "gaussian") && identical(link, "identity")
  is_binomial <- !is.na(family_name) && family_name %in% c("binomial", "quasibinomial", "betabinomial")
  is_count <- !is.na(family_name) &&
    grepl("poisson|negative binomial|nbinom|genpois|compois", family_name, ignore.case = TRUE)

  exponentiate <- FALSE
  effect_label <- "b"
  effect_long <- NULL
  has_scale <- inherits(model, "clm") && length(model$zeta) > 0L
  if ((is_cumulative || is_binomial) && identical(link, "logit") && !has_scale) {
    exponentiate <- TRUE
    effect_label <- "OR"
    effect_long <- "odds ratios"
  } else if (is_binomial && identical(link, "log")) {
    exponentiate <- TRUE
    effect_label <- "RR"
    effect_long <- "risk ratios"
  } else if (is_count && identical(link, "log")) {
    exponentiate <- TRUE
    effect_label <- "IRR"
    effect_long <- "incidence-rate ratios"
  }

  kind <- if (inherits(model, "clmm")) {
    "cumulative link mixed model"
  } else if (inherits(model, "clm")) {
    "cumulative link model"
  } else if (has_random && gaussian) {
    "linear mixed model"
  } else if (has_random) {
    "generalized linear mixed model"
  } else if (gaussian) {
    "linear model"
  } else if (is.na(family_name)) {
    paste("model of class", class(model)[[1]]) # for example nlme::lme()
  } else {
    "generalized linear model"
  }

  family_desc <- if (is_cumulative) {
    if (!is.na(link)) paste0(link, " link") else NULL
  } else if (!is.na(family_name) && !gaussian) {
    paste0(family_name, " family", if (!is.na(link)) paste0(", ", link, " link") else "")
  } else {
    NULL
  }

  list(
    kind = kind, family = family_name, link = link, exponentiate = exponentiate,
    effect_label = effect_label, effect_long = effect_long,
    is_cumulative = is_cumulative, gaussian = gaussian, has_random = has_random,
    family_desc = family_desc, note = if (inherits(model, "clm")) .other_effects(model)
  )
}


# Internal: a sentence with the scale and nominal effects of ordinal::clm(), which are not
# reported. NULL without such effects.
.other_effects <- function(model) {
  terms <- lapply(c(scale = "S.terms", nominal = "nom.terms"), function(x) attr(model[[x]], "term.labels"))
  terms <- terms[lengths(terms) > 0L]
  if (length(terms) == 0L) {
    return(NULL)
  }
  terms <- vapply(terms, function(x) .and_list(paste0("\\textit{", latex_escape(x), "}")), character(1))
  paste0("The model has ", .and_list(paste(names(terms), "effects of", terms)), ", which are not reported.")
}


# Internal: degrees-of-freedom method for the coefficient t-tests of a linear
# mixed model. parameters::model_parameters() without it uses the residual
# degrees of freedom (n - p) for an lmer fit, which is anti-conservative for
# between-cluster effects (t(116) where Satterthwaite gives t(10)).
.coef_ci_method <- function(model, info) {
  if (inherits(model, "merMod") && isTRUE(info$gaussian)) {
    # Without lmerTest there is no small-sample df: say "asymptotic" (z) rather
    # than pretend the residual df apply.
    return(if (requireNamespace("lmerTest", quietly = TRUE)) "satterthwaite" else "normal")
  }
  if (.estimates_dispersion(model)) "residual"
}


# Internal: did glm() estimate the dispersion (Gamma, quasi families and others)? The
# tests then have the residual degrees of freedom, as in summary().
.estimates_dispersion <- function(model) {
  identical(class(model), c("glm", "lm")) && "t value" %in% colnames(stats::coef(summary(model)))
}

.df_method_label <- function(ci_method) {
  switch(ci_method,
    satterthwaite = "Satterthwaite's degrees of freedom",
    residual = "the residual degrees of freedom",
    "the asymptotic (normal) approximation"
  )
}


# Internal: tidy the fixed-effect (location / conditional-mean) coefficients
# into a data frame, dropping thresholds, scale and zero-inflation parameters
# and the intercept, and normalising the statistic column to `.stat` /
# `.stat_name`.
.mixed_fixed_effects <- function(model, exponentiate = FALSE, conf_level = 0.95,
                                 include_intercept = FALSE, ci_method = NULL) {
  ordinal <- inherits(model, c("clm", "clmm"))
  if (ordinal) {
    # 'insight' stops for this link. The table of the coefficients does not depend on it.
    if (identical(model$link, "loglog")) model$link <- "cloglog"
    # It also stops for a coefficient that clm() did not estimate, for example of an empty cell.
    model$beta <- model$beta[!is.na(model$beta)]
  }
  # The labels of 'parameters' give a warning for cbind(hit, miss) when the data are gone.
  args <- list(model, effects = "fixed", exponentiate = exponentiate, ci = conf_level, pretty_names = FALSE)
  # For a Gamma model, parameters returns t-tests with the residual degrees of freedom.
  glmm <- inherits(model, "glmerMod")
  if (glmm) ci_method <- "normal"
  if (!is.null(ci_method)) args$ci_method <- ci_method
  pars <- tryCatch(
    suppressMessages(do.call(parameters::model_parameters, args)),
    error = function(e) {
      args$effects <- NULL
      suppressMessages(do.call(parameters::model_parameters, args))
    }
  )
  df <- as.data.frame(pars)

  if ("Effects" %in% names(df)) {
    df <- df[df$Effects == "fixed", , drop = FALSE]
  }
  # Only the location / conditional-mean part describes predictor effects on
  # the outcome. parameters labels clm thresholds "intercept", scale effects
  # "scale", and glmmTMB zero-inflation / dispersion coefficients
  # "zero_inflated" / "dispersion" -- reporting those as "the effect of X"
  # would print the zero-inflation logit as an IRR.
  if ("Component" %in% names(df)) {
    df <- df[df$Component %in% c("conditional", "location", "beta"), , drop = FALSE]
  }
  # Cumulative-link models: keep exactly the location coefficients ($beta).
  # This drops thresholds named "1|2", but also the "threshold.1" / "spacing"
  # parameters of equidistant or symmetric thresholds. A level such as "tap|swipe"
  # has the same sign, so the name alone does not identify a threshold.
  if (ordinal) {
    df <- df[gsub("`", "", df$Parameter) %in% gsub("`", "", names(model$beta)), , drop = FALSE]
  } else if (!inherits(model, c("lm", "merMod", "glmmTMB", "polr"))) {
    df <- df[!grepl("|", df$Parameter, fixed = TRUE), , drop = FALSE]
  }
  if (!isTRUE(include_intercept)) {
    df <- df[df$Parameter != "(Intercept)", , drop = FALSE]
  }

  stat_col <- intersect(c("t", "z", "Statistic", "F"), names(df))
  stat_col <- if (length(stat_col)) stat_col[[1L]] else NA_character_
  df$.stat <- if (!is.na(stat_col)) df[[stat_col]] else rep(NA_real_, nrow(df))
  df$.stat_name <- rep(if (glmm) "z" else stat_col, nrow(df))
  if (!"df_error" %in% names(df)) df$df_error <- rep(NA_real_, nrow(df))
  rownames(df) <- NULL
  df
}


# Internal: an odds or rate ratio, or a log odds difference, which can be infinite.
.fmt_or <- function(x) {
  if (is.infinite(x)) paste0(if (x < 0) "-", "\\infty") else if (x == 0) "0" else .fmt_num(x)
}


# Internal: format a test statistic, e.g. "$t(55) = 2.31$" or "$z = 2.55$".
.fmt_stat <- function(stat_name, value, df_error = NA_real_) {
  if (is.na(stat_name) || is.na(value)) {
    return("")
  }
  if (identical(stat_name, "chisq")) {
    return(paste0("$\\chi^2(", .fmt_df(df_error), ") = ", .fmt_num(value), "$"))
  }
  if (identical(stat_name, "t") && !is.na(df_error) && is.finite(df_error)) {
    df_txt <- if (abs(df_error - round(df_error)) < 1e-6) {
      .fmt_df(round(df_error))
    } else {
      .fmt_num(df_error, 1)
    }
    return(paste0("$t(", df_txt, ") = ", .fmt_num(value), "$"))
  }
  label <- if (identical(stat_name, "Statistic")) "z" else stat_name
  paste0("$", label, " = ", .fmt_num(value), "$")
}


# Internal: Type III omnibus tests of the model terms, as a standard table
# (term, df1, df2, statistic, stat_name = "F"/"chisq", p, method).
#   * linear mixed models: lmerTest's Type III F-tests with Satterthwaite's
#     degrees of freedom (contrast-coding independent);
#   * everything else, and every model with a numeric covariate:
#     emmeans::joint_tests(), which builds the tests from the reference grid and
#     is therefore independent of the contrast coding too -- an F-test for lm
#     and LMMs (Satterthwaite df), a Wald chi-squared for GLM(M)s and
#     cumulative link models.
#
# A numeric covariate needs the second route. Type III tests are independent of
# how the factors are coded, but not of where the covariate is zero: in
# y ~ cond * age, lmerTest's "main effect of cond" is the cond effect at age = 0,
# which for ages of 20-60 years is a prediction nobody asked about (F = 0.11,
# p = .74, against p < .001 for the same effect at the mean age, as the post-hoc
# contrasts report). The covariate is therefore entered at its mean +/- 1 SD: the
# factor effects are then averaged to the mean, and the covariate's own slope
# and its interactions are still tested. For a term linear in the covariate, the
# spacing of the two points does not change the test, but points that are close
# together in the unit of the data cause rounding errors. A curved effect needs more
# points, see .covariate_points().
#
# `response` names the outcome of a .nominal_mixed(). It is a factor there, and its
# interaction with a term is the test of this term. With `lrt`, the same hypotheses are
# tested with likelihood-ratio tests.
.omnibus_table <- function(model, info = .mixed_model_info(model), response = NULL,
                           lrt = !is.null(.separation(model, info))) {
  empty <- data.frame(term = character(0), df1 = numeric(0), df2 = numeric(0),
                      statistic = numeric(0), stat_name = character(0), p = numeric(0),
                      method = character(0), stringsAsFactors = FALSE)
  lmm <- inherits(model, "merMod") && isTRUE(info$gaussian)
  has_lmertest <- requireNamespace("lmerTest", quietly = TRUE)
  # Only the hypotheses are used for likelihood-ratio tests. The covariance matrix of
  # the model may not exist.
  unit <- if (lrt) list(vcov. = diag(nrow(.fixed_vcov(model))))
  covariates <- .omnibus_covariates(model, unit)

  if (lmm && has_lmertest && length(covariates) == 0L) {
    m <- if (inherits(model, "lmerModLmerTest")) model else lmerTest::as_lmerModLmerTest(model)
    a <- as.data.frame(stats::anova(m, type = 3, ddf = "Satterthwaite"))
    if (nrow(a) == 0L) {
      return(empty)
    }
    return(data.frame(
      term = gsub("`", "", rownames(a)), df1 = a$NumDF, df2 = a$DenDF,
      statistic = a$`F value`, stat_name = "F", p = a$`Pr(>F)`,
      method = "Satterthwaite", stringsAsFactors = FALSE
    ))
  }
  if (!requireNamespace("emmeans", quietly = TRUE)) {
    stop("the 'emmeans' package is needed for omnibus tests of this model class", call. = FALSE)
  }
  args <- list(model, cov.keep = 0)
  method <- "Wald"
  if (lmm) {
    # Satterthwaite with lmerTest; without it no small-sample df are available.
    args$lmer.df <- if (has_lmertest) "satterthwaite" else "asymptotic"
    args$lmerTest.limit <- stats::nobs(model) # the default uses z-tests beyond 3000 rows
    method <- if (has_lmertest) "Satterthwaite" else "asymptotic"
  }
  if (.estimates_dispersion(model)) {
    args$df <- stats::df.residual(model)
    if (!isTRUE(info$gaussian)) method <- "Wald F"
  }
  if (length(covariates) > 0L) args$cov.reduce <- .covariate_points(model, names(covariates))
  args <- c(args, unit)
  jt <- tryCatch(
    withCallingHandlers(
      suppressMessages(do.call(emmeans::joint_tests, args)),
      # Noise for a name in backticks, see .omnibus_covariates()
      warning = function(w) if (grepl("is not a factor", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
    ),
    error = function(e) {
      # an intercept-only model has nothing to test
      if (grepl("no factors to test", conditionMessage(e), fixed = TRUE)) NULL else stop(e)
    }
  )
  if (is.null(jt)) {
    return(empty)
  }
  hypotheses <- attr(jt, "est.fcns")
  jt <- as.data.frame(jt)
  jt <- jt[!grepl("^\\(", jt[["model term"]]), , drop = FALSE]
  jt$term <- gsub("`", "", as.character(jt[["model term"]]), fixed = TRUE)
  if (!is.null(response)) {
    jt <- jt[startsWith(jt$term, paste0(response, ":")), , drop = FALSE]
    jt$term <- substring(jt$term, nchar(response) + 2L)
  }
  if (nrow(jt) == 0L) {
    return(empty)
  }
  if (lrt) {
    tests <- .lrt(model, hypotheses[as.character(jt[["model term"]])])
    return(data.frame(
      term = jt$term, df1 = tests$df, df2 = Inf, statistic = tests$chisq,
      stat_name = "chisq", p = tests$p, method = "LRT", stringsAsFactors = FALSE
    ))
  }
  inf <- !is.finite(jt$df2)
  # joint_tests() rounds its F ratios to three decimals; recover the statistic
  # from the exact p-value where that is numerically safe.
  stat <- ifelse(inf, jt$F.ratio * jt$df1, jt$F.ratio)
  exact <- is.finite(jt$p.value) & jt$p.value > 1e-12 & jt$p.value < 1
  stat[exact & inf] <- stats::qchisq(jt$p.value[exact & inf], jt$df1[exact & inf], lower.tail = FALSE)
  stat[exact & !inf] <- stats::qf(jt$p.value[exact & !inf], jt$df1[exact & !inf],
                                  jt$df2[exact & !inf], lower.tail = FALSE)
  data.frame(
    term = jt$term, df1 = jt$df1, df2 = jt$df2,
    statistic = stat, stat_name = ifelse(inf, "chisq", "F"), p = jt$p.value,
    method = method, stringsAsFactors = FALSE
  )
}

# Internal: the numeric covariates of a model and their means, as a named list,
# read from emmeans' reference grid (which holds a covariate at its mean and a
# factor at its levels). Empty when there are none. A covariate that emmeans cannot
# handle (`log(x)` as a column name) is an error: the tests of lmerTest would then
# be about another hypothesis. `args` has further arguments for emmeans.
.omnibus_covariates <- function(model, args = NULL) {
  if (!requireNamespace("emmeans", quietly = TRUE)) {
    return(list())
  }
  # A probe only: for a backticked name such as `Condition ID` model.frame()
  # warns that the variable "is not a factor" while emmeans still reads its
  # levels correctly, so that warning is noise here.
  # The grid needs no degrees of freedom. The default of 'emmeans' for lmer() takes 20 seconds
  # for 2000 rows.
  if (inherits(model, "lmerMod")) args <- c(args, lmer.df = "asymptotic")
  rg <- tryCatch(suppressWarnings(suppressMessages(do.call(emmeans::ref_grid, c(list(model, cov.keep = 0), args)))), error = identity)
  if (inherits(rg, "error")) {
    mf <- .model_frame(model)
    used <- attr(.fixed_terms(model), "factors")
    vars <- gsub("^`|`$", "", rownames(used)[rowSums(used) > 0])
    if (any(vapply(vars, function(v) is.numeric(mf[[v]]), logical(1)))) {
      odd <- vars[make.names(vars) != vars]
      stop(if (length(odd)) {
        paste0("'emmeans' cannot read the column name", if (length(odd) > 1L) "s", " ", .and_list(paste0("`", odd, "`")))
      } else {
        conditionMessage(rg)
      }, call. = FALSE)
    }
    return(list())
  }
  lv <- rg@levels
  lv[vapply(lv, function(v) is.numeric(v) && length(v) == 1L, logical(1))]
}


# Internal: the values at which the omnibus tests compare each covariate, as functions of
# the covariate for emmeans. Two values are enough for a linear effect. poly(x, 2),
# x + I(x^2) or a spline need one value more than columns, or a U-shaped effect has no
# test. emmeans can get the rank wrong with more values than that. They get quantiles of
# the data. So a factor effect is averaged over the distribution of the covariate, and a
# transformation such as log(x) gets no values that it cannot take.
.covariate_points <- function(model, covariates) {
  mf <- .model_frame(model)
  used <- rownames(attr(.fixed_terms(model), "factors"))
  lapply(stats::setNames(nm = covariates), function(x) {
    forms <- gsub("^`|`$", "", Filter(function(v) x %in% all.vars(str2lang(v)), used))
    if (length(forms) == 1L && (forms == x || startsWith(forms, "scale("))) {
      return(function(v) mean(v) + c(-1, 1) * stats::sd(v))
    }
    n <- 1 + sum(vapply(forms, function(v) NCOL(mf[[v]]), numeric(1)))
    function(v) {
      points <- unique(stats::quantile(v, (seq_len(n) - 0.5) / n, type = 1, names = FALSE))
      if (length(points) == n) {
        return(points)
      }
      all <- sort(unique(v))
      all[unique(round(seq(1, length(all), length.out = n)))]
    }
  })
}


# Internal: one sentence per omnibus test ("The main effect of a ...", "The
# interaction effect of a x b ...").
.omnibus_sentences <- function(tab, dv_tex, alpha = 0.05) {
  if (is.null(tab) || nrow(tab) == 0L) {
    return(character(0))
  }
  vapply(seq_len(nrow(tab)), function(i) {
    r <- tab[i, ]
    vars <- strsplit(gsub("`", "", r$term), ":", fixed = TRUE)[[1]]
    name <- paste0("\\textit{", latex_escape(vars), "}", collapse = " $\\times$ ")
    what <- if (length(vars) > 1L) "interaction effect" else "main effect"
    gg <- !is.null(r$epsilon) && !is.na(r$epsilon) && r$df1 > 1 + 1e-8
    stat <- if (identical(r$stat_name, "F")) {
      paste0(
        "\\F{", if (gg) sprintf("%.2f", r$df1) else .fmt_df(r$df1), "}{",
        if (gg) sprintf("%.2f", r$df2) else .fmt_df(r$df2), "}{", .fmt_num(r$statistic), "}"
      )
    } else if (!is.na(r$statistic)) {
      paste0("$\\chi^2(", .fmt_df(r$df1), ") = ", .fmt_num(r$statistic), "$")
    }
    p_na <- is.na(r$p)
    p_macro <- if (p_na) "$p$ = NA" else .fmt_p_macro(r$p)
    verdict <- if (p_na) {
      "could not be assessed"
    } else if (r$p < alpha) {
      "was significant"
    } else {
      "was not significant"
    }
    paste0(
      "The ", what, " of ", name, " on ", dv_tex, " ", verdict, " (", paste(c(stat, p_macro), collapse = ", "),
      if (gg) paste0(", $\\varepsilon_{\\mathrm{GG}}$ = ", .fmt_bounded(r$epsilon)) else "",
      .omnibus_effect_size(r), ")."
    )
  }, character(1))
}


# Internal: effect size clause of one omnibus row: partial eta squared with a
# two-sided 95% CI from the F statistic (exact for classical ANOVA tables,
# labelled approximate for Satterthwaite, asymptotic and robust F tests), plus
# generalized eta squared when the table carries it (afex, within designs).
# Wald chi-square rows have no such effect size; their coefficients carry odds
# or rate ratios instead.
.omnibus_effect_size <- function(r) {
  if (!identical(r$stat_name, "F") || !is.finite(r$df2)) {
    return("")
  }
  out <- .eta2p_text(r$statistic, r$df1, r$df2)
  if (nzchar(out) && !is.null(r$method) && !is.na(r$method) && !r$method %in% c("F", "Wald")) {
    out <- sub(", \\$", ", approximate $", out)
  }
  if (!is.null(r$ges) && !is.na(r$ges)) {
    out <- paste0(out, .es_clause("\\eta_{G}^{2}", r$ges, r$ges_low, r$ges_high))
  }
  out
}


# Internal: the fixed-effect terms object of a model.
.fixed_terms <- function(model) {
  if (inherits(model, "merMod")) {
    return(stats::terms(model, fixed.only = TRUE))
  }
  if (inherits(model, "lm")) {
    return(stats::terms(model))
  }
  if (inherits(model, c("clm", "clmm")) && !is.null(model$terms)) {
    return(stats::delete.response(model$terms))
  }
  stats::terms(model)
}

.model_frame <- function(model) {
  if (!isS4(model) && is.data.frame(model$model)) {
    return(model$model)
  }
  tryCatch(stats::model.frame(model), error = function(e) NULL)
}


# Internal: a copy of a model whose call has its own formula and data. 'lmerTest', 'emmeans'
# and 'insight' evaluate the call again. Its names can belong to other objects then, for
# example when a function fitted the model, and the data can have changed since the fit. The
# tests were wrong without a message in these cases.
#
# The data of the call are used if they still give the same model frame. Otherwise the model
# frame takes their place, and a column such as `log(rt)` is a variable. Predictors with a
# function are an error then, because 'emmeans' needs x for the means of log(x).
.with_data <- function(model) {
  known <- c("lm", "glm", "negbin", "lmerMod", "lmerModLmerTest", "glmerMod", "glmmTMB", "clm", "clmm")
  cl <- as.list(stats::getCall(model))
  mf <- .model_frame(model)
  if (!class(model)[[1L]] %in% known || length(cl) == 0L || is.null(mf)) {
    return(model)
  }
  f <- stats::formula(model)
  env <- if (is.null(environment(f))) globalenv() else environment(f)
  columns <- setdiff(names(mf), c("(weights)", "(offset)"))
  forms <- c(list(f), if (!isS4(model)) c(model$modelInfo$allForm, model$formulas))
  calls <- setdiff(columns, unlist(lapply(forms, all.vars)))

  data <- tryCatch(if (is.null(cl$data)) env else eval(cl$data, env), error = function(e) NULL)
  if (.gives_frame(data, mf, columns, calls, cl[c("subset", "weights", "offset", "na.action")], env)) {
    if (!is.null(cl$data)) cl$data <- as.call(list(function() data)) # short, when a package turns the call into text
  } else {
    fixed <- intersect(rownames(attr(.fixed_terms(model), "factors")), calls)
    if (length(setdiff(fixed, names(mf)[[1L]])) > 0L) {
      stop(
        "The data of this model changed after the fit, or they are gone. The tests of ",
        .and_list(paste0("`", setdiff(fixed, names(mf)[[1L]]), "`")), " need them. Fit the model again with the current data.",
        call. = FALSE
      )
    }
    as_column <- function(e) {
      if (!is.call(e)) return(e)
      key <- paste(deparse(e, width.cutoff = 500L), collapse = " ")
      if (key %in% calls) return(as.name(key))
      e[-1L] <- lapply(as.list(e)[-1L], as_column)
      e
    }
    f[] <- as_column(f)
    # The model has the positions of the rows that it left out because of missing values.
    rows <- seq_len(nrow(mf) + length(attr(mf, "na.action")))
    left_out <- rows %in% attr(mf, "na.action")
    rows[left_out] <- NA
    rows[!left_out] <- seq_len(nrow(mf))
    data <- mf[rows, , drop = FALSE]
    cl$data <- as.call(list(function() data))
    cl[c("subset", "weights", "offset")] <- NULL
    if (!is.null(mf[["(weights)"]])) cl$weights <- as.name("(weights)")
    if (!is.null(mf[["(offset)"]])) cl$offset <- as.name("(offset)")
  }
  cl$formula <- f
  if (inherits(model, "lmerMod")) { # for lmerTest::as_lmerModLmerTest()
    cl$REML <- lme4::isREML(model)
    cl$contrasts <- attr(lme4::getME(model, "X"), "contrasts")
    cl$control <- tryCatch(eval(cl$control, env), error = function(e) NULL)
  }
  if (isS4(model)) model@call <- as.call(cl) else model$call <- as.call(cl)
  model
}


# Internal: do the `data` still give the `columns` of a model frame? `calls` are those that are
# not variables. scale(x) is computed with the mean and the SD at the time of the fit, which
# the terms contain, because it would be the same for another x. `arguments` are those of the
# model that select rows. The order of rows with names does not matter.
.gives_frame <- function(data, mf, columns, calls, arguments, env) {
  values <- function(x) if (is.factor(x)) as.character(x) else x
  same <- function(old, new) {
    if (is.factor(old) && is.factor(new) && !identical(levels(droplevels(old)), levels(droplevels(new)))) {
      return(FALSE)
    }
    isTRUE(all.equal(values(old), values(new), check.attributes = FALSE))
  }
  tryCatch({
    text <- function(e) paste(deparse(e, width.cutoff = 500L), collapse = " ")
    terms <- attr(mf, "terms")
    known <- stats::setNames(as.list(attr(terms, "predvars")), vapply(as.list(attr(terms, "variables")), text, character(1)))
    parts <- lapply(columns, function(v) if (!v %in% calls) as.name(v) else if (is.null(known[[v]])) str2lang(v) else known[[v]])
    formula <- stats::as.formula(call("~", Reduce(function(a, b) call("+", a, b), parts)), env)
    arguments <- c(list(formula = formula, data = data, drop.unused.levels = TRUE), Filter(Negate(is.null), arguments))
    new <- suppressWarnings(eval(as.call(c(list(quote(stats::model.frame)), arguments)), env))
    if (setequal(rownames(new), rownames(mf))) new <- new[rownames(mf), , drop = FALSE]
    nrow(new) == nrow(mf) && all(mapply(same, mf[columns], new[seq_along(columns)]))
  }, error = function(e) FALSE)
}

.model_contrasts <- function(model) {
  ctr <- NULL
  if (!isS4(model) && is.list(model$contrasts)) ctr <- model$contrasts
  if (is.null(ctr)) {
    ctr <- tryCatch(attr(stats::model.matrix(model), "contrasts"), error = function(e) NULL)
  }
  if (is.null(ctr)) list() else ctr
}

# Internal: how a model variable is coded -- a factor (levels, reference level,
# treatment coding or not), a numeric covariate, or something else (a spline
# basis, a matrix) that is labelled generically. For scale(x) the coding holds the
# name, the centre and the SD of x.
.var_coding <- function(var, mf, contrasts) {
  vname <- gsub("^`|`$", "", var)
  x <- if (!is.null(mf)) mf[[vname]] else NULL
  if (is.null(x)) {
    return(list(type = "other"))
  }
  if (is.logical(x) || is.character(x)) x <- factor(x)
  if (is.factor(x)) {
    ctr <- contrasts[[vname]]
    if (is.null(ctr)) ctr <- getOption("contrasts")[[if (is.ordered(x)) 2L else 1L]]
    treatment <- (is.character(ctr) && identical(ctr, "contr.treatment")) ||
      (is.function(ctr) && identical(ctr, stats::contr.treatment))
    return(list(type = "factor", levels = levels(x), ref = levels(x)[[1]], treatment = treatment))
  }
  if (is.numeric(x) && is.null(dim(x))) {
    return(list(type = "numeric"))
  }
  if (startsWith(vname, "scale(") && !is.null(attr(x, "scaled:center")) && !is.null(attr(x, "scaled:scale"))) {
    return(list(
      type = "numeric", x = .unscaled_terms(vname),
      center = attr(x, "scaled:center"), sd = attr(x, "scaled:scale")
    ))
  }
  list(type = "other")
}

.esc_var <- function(v) latex_escape(gsub("`", "", v))

.coef_label_text <- function(comp) {
  part <- function(ci) {
    if (!is.null(ci$level)) {
      paste0("\\textit{", latex_escape(ci$level), "} vs.\\ \\textit{", latex_escape(ci$ref), "}")
    } else {
      paste0("\\textit{", .esc_var(ci$var), "}")
    }
  }
  if (length(comp) == 1L) {
    ci <- comp[[1]]
    if (!is.null(ci$level)) {
      return(paste0("the contrast ", part(ci), " of \\textit{", .esc_var(ci$var), "}"))
    }
    return(paste0("the slope of \\textit{", .esc_var(ci$var), "}"))
  }
  paste0(
    "the interaction contrast ",
    paste(vapply(comp, function(ci) {
      if (!is.null(ci$level)) paste0("(", part(ci), ")") else part(ci)
    }, character(1)), collapse = " $\\times$ ")
  )
}


# Internal: map each treatment-coded coefficient to an honest label. With
# treatment contrasts, `aa2` is the a2 - a1 difference *at the reference level
# of every variable a interacts with* (a simple effect, not "the effect of a"),
# and a slope in an interaction model is the slope where the interacting
# covariates are 0. Returns a list keyed by coefficient name (backticks
# removed), each entry list(label, cond); NULL when the coding is not
# treatment coding, in which case coefficients are labelled generically.
# With `data_units`, scale(x) is labelled as x.
.coef_label_map <- function(model, data_units = FALSE) {
  tt <- tryCatch(.fixed_terms(model), error = function(e) NULL)
  if (is.null(tt)) {
    return(NULL)
  }
  fac <- attr(tt, "factors")
  labels <- attr(tt, "term.labels")
  if (length(labels) == 0 || is.null(dim(fac))) {
    return(NULL)
  }
  vars <- rownames(fac)
  mf <- .model_frame(model)
  ctr <- .model_contrasts(model)
  coding <- stats::setNames(lapply(vars, .var_coding, mf = mf, contrasts = ctr), vars)
  shown <- vapply(vars, function(v) if (data_units && !is.null(coding[[v]]$x)) coding[[v]]$x else v, character(1))
  if (any(vapply(coding, function(z) identical(z$type, "factor") && !isTRUE(z$treatment), logical(1)))) {
    return(NULL)
  }

  out <- list()
  for (t in labels) {
    tv <- vars[fac[, t] > 0]
    if (any(fac[tv, t] == 2)) next
    pieces <- lapply(tv, function(v) {
      vi <- coding[[v]]
      if (identical(vi$type, "factor")) {
        lapply(vi$levels[-1], function(L) list(var = v, level = L, ref = vi$ref, key = paste0(v, L)))
      } else if (identical(vi$type, "numeric")) {
        list(list(var = shown[[v]], level = NULL, key = v))
      } else {
        NULL
      }
    })
    if (any(vapply(pieces, function(p) length(p) == 0, logical(1)))) next

    higher <- labels[vapply(labels, function(h) {
      all(fac[tv, h] > 0) && sum(fac[, h] > 0) > length(tv)
    }, logical(1))]
    cond_vars <- setdiff(unique(unlist(lapply(higher, function(h) vars[fac[, h] > 0]))), tv)
    cond <- vapply(cond_vars, function(v) {
      vi <- coding[[v]]
      if (identical(vi$type, "factor")) {
        paste0("\\textit{", .esc_var(v), "} = \\textit{", latex_escape(vi$ref), "}")
      } else {
        zero <- if (data_units && !is.null(vi$x)) .fmt_num(vi$center, .decimals(vi$sd)) else "0"
        paste0("\\textit{", .esc_var(shown[[v]]), "} = ", zero)
      }
    }, character(1), USE.NAMES = FALSE)

    combos <- expand.grid(lapply(pieces, seq_along))
    for (i in seq_len(nrow(combos))) {
      comp <- Map(function(p, j) p[[j]], pieces, as.integer(combos[i, ]))
      key <- paste(vapply(comp, function(ci) ci$key, character(1)), collapse = ":")
      out[[gsub("`", "", key)]] <- list(label = .coef_label_text(comp), cond = cond)
    }
  }
  attr(out, "has_factor") <- any(vapply(coding[vars %in% unlist(lapply(labels, function(t) vars[fac[, t] > 0]))],
    function(z) identical(z$type, "factor"), logical(1)))
  out
}


# Internal: the name of a family or link for LaTeX, such as "truncated_nbinom2" or "1/mu^2".
.family_tex <- function(x) {
  gsub("(1/)?mu\\\\textasciicircum\\{\\}(-?[0-9.]+)", "$\\1\\\\mu^{\\2}$", latex_escape(x))
}


# Internal: the opening sentence -- what was fitted and how it was tested.
.report_intro <- function(info, dv_tex, omni, label, exponentiate, ci_method, labelled,
                          coefficients = TRUE) {
  s <- paste0(
    "A ", info$kind, if (!is.null(info$family_desc)) paste0(" (", .family_tex(info$family_desc), ")") else "",
    " was fitted for ", dv_tex, "."
  )
  df_txt <- if (!is.null(ci_method)) paste0(", using ", .df_method_label(ci_method)) else ""
  if (!is.null(omni) && any(!is.na(omni$p))) {
    lrt <- "method" %in% names(omni) && all(omni$method == "LRT")
    test <- if (lrt) {
      "likelihood-ratio $\\chi^2$ tests"
    } else if (all(omni$stat_name == "F")) {
      "$F$-tests"
    } else {
      "Wald $\\chi^2$ tests"
    }
    s <- paste0(
      s, " Model terms were tested with Type III ", test,
      if (!is.null(ci_method) && all(omni$stat_name == "F")) paste0(" and coefficients with $t$-tests", df_txt) else "",
      "."
    )
  } else if (nzchar(df_txt)) {
    s <- paste0(s, " Coefficients were tested with $t$-tests", df_txt, ".")
  }
  if (!isTRUE(coefficients)) {
    return(paste0(s, if (isTRUE(info$is_cumulative) && exponentiate) {
      paste0(" Odds ratios above 1 indicate higher odds of a higher rating.")
    } else {
      ""
    }))
  }
  coef_txt <- if (exponentiate && identical(label, info$effect_label) && !is.null(info$effect_long)) {
    paste0(" are reported as ", info$effect_long, " (", label, ")")
  } else if (exponentiate) {
    " are reported exponentiated"
  } else if (!is.na(info$link) && !identical(info$link, "identity")) {
    paste0(" are on the ", .family_tex(info$link), " scale")
  } else {
    ""
  }
  if (labelled) {
    coef_txt <- paste0(
      coef_txt, if (nzchar(coef_txt)) " and" else "",
      " are unadjusted treatment contrasts against each factor's reference level"
    )
  }
  if (nzchar(coef_txt)) s <- paste0(s, " Coefficients", coef_txt, ".")
  if (isTRUE(info$is_cumulative) && exponentiate) {
    s <- paste0(s, " Odds ratios above 1 indicate higher odds of a higher rating.")
  }
  s
}


# Internal: the number of levels of each grouping factor of a mixed model. insight
# also counts the levels of `a` for the grouping factor of (1 | id:a).
.re_group_sizes <- function(model) {
  if (inherits(model, "merMod")) {
    lme4::ngrps(model)
  } else if (inherits(model, "clmm")) {
    model$dims$nlev.gf
  } else if (inherits(model, "glmmTMB")) {
    vapply(model$modelInfo$reTrms$cond$flist, nlevels, integer(1))
  } else {
    n <- insight::n_grouplevels(model)
    stats::setNames(n$N_levels, n$Group)
  }
}


# Internal: the SDs and correlations of the random effects: kind, name, group, value,
# and for glmmTMB models the limits of the 95% Wald interval. lme4 and ordinal offer
# no such interval. glmmTMB 1.1.15.2 computes wrong limits for the correlations of three
# or more random effects, so those are left out. parameters::model_parameters() is not
# used, because version 0.32.0 loses the names of some correlations of a clmm and the
# intervals of scale(x).
.re_table <- function(model) {
  v <- .re_covariances(model)
  z <- .re_designs(model)
  tab <- do.call(rbind, lapply(seq_along(v), function(i) {
    sds <- sqrt(diag(v[[i]])) * .re_scale(model)
    r <- stats::cov2cor(v[[i]])
    k <- which(lower.tri(r), arr.ind = TRUE)
    nm <- sub("^\\(Intercept\\)$", "Intercept", rownames(r))
    data.frame(
      kind = rep(c("SD", "correlation"), c(length(sds), nrow(k))),
      name = c(nm, sprintf("%s and %s", nm[k[, 2L]], nm[k[, 1L]])),
      group = names(v)[[i]], value = c(sds, r[k]), low = NA_real_, high = NA_real_,
      size = c(sds * sqrt(colMeans(z[[i]]^2)), rep(NA, nrow(k))), # in the unit of the predictions
      valid = rep(c(TRUE, length(sds) == 2L), c(length(sds), nrow(k)))
    )
  }))
  if (inherits(model, "glmmTMB")) {
    ci <- tryCatch(stats::confint(model, parm = "theta_"), error = function(e) NULL)
    if (isTRUE(all.equal(unname(ci[, "Estimate"]), tab$value))) {
      tab[tab$valid, c("low", "high")] <- ci[tab$valid, 1:2]
    }
  }
  tab[!is.na(tab$value), ]
}


# Internal: model-level reporting for mixed models: Nakagawa's marginal and
# conditional R squared, the ICC, random-effect SDs and correlations, and the number of
# observations and clusters. Each part is dropped silently when the package
# cannot compute it for the model class.
.mixed_summary_sentences <- function(model, info) {
  if (!isTRUE(info$has_random)) {
    return(character(0))
  }
  out <- character(0)
  plain <- function(x) latex_escape(gsub("`", "", x, fixed = TRUE))
  nobs <- tryCatch(insight::n_obs(model), error = function(e) NA)
  ng <- tryCatch(.re_group_sizes(model), error = function(e) NULL)
  if (!is.na(nobs)) {
    grp <- if (length(ng)) {
      paste0(" from ", .and_list(paste0(ng, " levels of \\textit{", plain(names(ng)), "}")))
    } else {
      ""
    }
    out <- c(out, paste0("The model was based on ", .fmt_df(nobs), " observations", grp, "."))
  }
  # insight warns and returns no variance for singular fits; those parts are dropped.
  quiet <- function(expr) {
    out <- NULL
    utils::capture.output(utils::capture.output(
      out <- tryCatch(suppressWarnings(suppressMessages(expr)), error = function(e) NULL),
      type = "message"
    ))
    out
  }
  v <- quiet(.variances(model, info))
  reason <- if (!is.null(v) && !.has_one_dispersion(model)) {
    "the residual variance is not the same for all observations."
  } else if (!is.null(v) && identical(info$family, "betabinomial")) {
    "the residual variance of 'insight' is that of all trials of a row."
  } else if (!is.null(v) && !.has_valid_r2(model, info)) {
    paste0("'insight' has no valid residual variance for this model (", info$family_desc, ").")
  } else if (isTRUE(v$residual < 1e-8 * v$random)) {
    "'insight' could not compute the residual variance."
  }
  if (!is.null(reason)) {
    message("R squared and the ICC are not reported: ", reason)
  } else if (!is.null(v)) {
    # R squared has no meaning when a coefficient is infinite.
    separation <- .separation(model, info)
    r2 <- if (is.null(separation) || !is.null(attr(separation, "why"))) {
      share <- .fmt_bounded(c(v$fixed, v$fixed + v$random) / (v$fixed + v$random + v$residual))
      paste0("marginal $R^2$ = ", share[[1L]], " and conditional $R^2$ = ", share[[2L]], " (Nakagawa's method)")
    }
    icc <- paste0("an adjusted intraclass correlation of ", .fmt_bounded(v$random / (v$random + v$residual)))
    out <- c(out, paste0("The model had ", paste(c(r2, icc), collapse = " and "), "."))
  }
  re <- quiet(.re_table(model))
  if (!is.null(re)) {
    # The decimals of a standard deviation follow its interval, or the value without one. A
    # variance of zero is often a small number.
    residual <- if (identical(info$family, "gaussian")) stats::sigma(model) else 1
    width <- ifelse(is.na(re$high - re$low), re$value, re$high - re$low)
    digits <- ifelse(re$kind == "SD" & re$size > 1e-3 * residual, vapply(width, .decimals, numeric(1)), 2)
    number <- function(x) ifelse(re$kind == "SD", .fmt_num(x, digits), .fmt_bounded(x))
    one <- paste0(
      re$kind, " ", plain(re$name), " (", plain(re$group), ") = ", number(re$value),
      ifelse(is.na(re$low + re$high), "", paste0(", 95\\% CI $[", number(re$low), ", ", number(re$high), "]$"))
    )
    if (identical(info$family, "gaussian") && .has_one_dispersion(model)) {
      one <- c(one, paste0("SD of the residuals = ", .fmt_num(residual, .decimals(residual))))
    }
    out <- c(out, paste0("The random effects had ", paste(one, collapse = "; "), "."))
  }
  out
}


# Internal: the variances of the fixed effects, the random effects and the residuals on the
# scale of the linear predictor, for R squared and the ICC (Nakagawa et al., 2017). The first
# and the last one come from 'insight'. Its variance of the random effects is not used, because
# 'insight' 1.8.0 needs a fixed effect of the same name for each random one. It returned .16
# instead of .47 for (0 + a | id), and 0 for the structures of 'glmmTMB' such as ar1(). The
# value here is the mean of z' V z over the observations (Johnson, 2014), as in pull request
# 1461 of 'insight'. Random effects with one level per observation are part of the residual
# variance.
#
# For successes and failures in two columns, 'insight' divides the residual variance by the
# number of trials. Here it is always that of one trial, as for the same model of single trials.
#
# For count models 'insight' fits a model without predictors. When that fails, e.g. because
# the name of the cluster needs backticks, the residual variance is zero.
.variances <- function(model, info) {
  v <- insight::get_variance(model)
  # A part is missing for a singular fit and for a fixed effect without a coefficient.
  if (is.null(v$var.fixed) || is.null(v$var.random) || is.null(v$var.residual)) {
    return(NULL)
  }
  covariances <- .re_covariances(model)
  random <- unlist(Map(function(z, s) mean(rowSums((z %*% s) * z)), .re_designs(model), covariances))
  several <- .re_group_sizes(model)[names(covariances)] < stats::nobs(model)
  trial <- if (identical(info$family, "binomial")) list(logit = pi^2 / 3, probit = 1, cloglog = pi^2 / 6)[[info$link]]
  list(
    fixed = v$var.fixed, random = sum(random[several]) * .re_scale(model)^2,
    residual = if (is.null(trial)) v$var.residual else trial + sum(random[!several])
  )
}


# Internal: are the R squared and the ICC of 'insight' valid for a mixed model? Both need the
# residual variance on the scale of the linear predictor. That of 'insight' 1.8.0 was compared
# with the variance of simulated values for the families of 'glmmTMB'. It was within 5% for
# the families and links below. It was wrong, and could depend on the unit of the outcome, for
# nbinom1, nbinom12, truncated_genpois, ordbeta and t, for a negative binomial model with a
# square-root link, and for an identity or inverse link of other families. With a part for
# additional zeros, it was within 3% for counts and wrong for Gamma and lognormal.
.has_valid_r2 <- function(model, info) {
  zeros <- .has_zero_part(model)
  if (!zeros && isTRUE(info$gaussian)) return(TRUE)
  if (!zeros && info$link %in% c("logit", "probit", "cloglog")) return(info$family != "ordbeta")
  counts <- "poisson|negative binomial( .NB2.)?|genpois|truncated_(poisson|nbinom[12])"
  families <- switch(as.character(info$link),
    log = if (zeros) counts else paste0(counts, "|compois|Gamma|lognormal|tweedie"),
    sqrt = if (!zeros) "poisson|genpois|compois"
  )
  !is.null(families) && grepl(paste0("^(", families, ")$"), info$family)
}


# Internal: do all observations have the same dispersion, for example the same residual
# variance? A formula of glmmTMB() and weights of lme4 change it. The unit of the weights
# changes sigma(), too.
.has_one_dispersion <- function(model) {
  if (inherits(model, "merMod")) {
    return(model@devcomp$dims[["useSc"]] == 0L || all(stats::weights(model) == 1))
  }
  !inherits(model, "glmmTMB") || deparse(model$modelInfo$allForm$dispformula)[[1L]] %in% c("~1", "~0")
}


# Internal: does a model of glmmTMB() have a part for additional zeros?
.has_zero_part <- function(model) {
  inherits(model, "glmmTMB") && !identical(deparse(model$modelInfo$allForm$ziformula), "~0")
}


# Internal: another value, such as "LRT", would leave out the tests without a word.
.check_omnibus <- function(omnibus) {
  if (!isTRUE(omnibus) && !isFALSE(omnibus)) {
    stop(
      "`omnibus` must be TRUE or FALSE. `fit_recommended(omnibus_test = \"LRT\")` has likelihood-ratio tests.",
      call. = FALSE
    )
  }
}


# Internal: stop for a model of ordinal::clmm2(), the older version of clmm(). Its second
# derivatives come from a likelihood with numerical noise, so its standard errors can be far
# too small. clmm() has this problem, too, and .check_estimates() finds it with a second fit.
# No other function fits the scale and nominal effects of clmm2(). With scale effects and the
# default `nAGQ = 1`, 62% of the tests in simulated data without an effect were significant
# (data-raw/model_errors.R). In 31% of 400 such data sets, the likelihood of the model was
# below that of a model without the effect. With `nAGQ = 10`, the tests of scale effects were
# valid, and 1% of the likelihood-ratio tests of nominal effects had p < 1e-6.
.refuse_clmm2 <- function(model) {
  if (inherits(model, "clmm2")) {
    stop(
      "The standard errors of `ordinal::clmm2()` can be far too small, so its models are not reported. Fit the same model ",
      "with `ordinal::clmm()`, for example `clmm(rating ~ cond + (1 | id), data = d, nAGQ = 20)`. For scale or nominal ",
      "effects, use a rank-based analysis (nparLD).",
      call. = FALSE
    )
  }
}


# Internal: load the package of the model. Its methods are missing when the model was read from
# a file in a new session.
.load_methods <- function(model) {
  package <- c(
    lmerMod = "lme4", lmerModLmerTest = "lmerTest", glmerMod = "lme4", glmmTMB = "glmmTMB",
    clm = "ordinal", clmm = "ordinal"
  )[class(model)[[1L]]]
  if (!is.na(package) && !requireNamespace(package, quietly = TRUE)) {
    stop("Package '", package, "' is required to report this model. Please install it.", call. = FALSE)
  }
}


# Internal: stop for a factor in a model without an intercept. One coefficient per level is the
# mean of this level then, and the test of the factor compares all means with zero.
.check_intercept <- function(model) {
  terms <- .fixed_terms(model)
  mf <- .model_frame(model)
  used <- gsub("^`|`$", "", rownames(attr(terms, "factors"))[rowSums(as.matrix(attr(terms, "factors"))) > 0])
  factors <- Filter(function(v) is.factor(mf[[v]]) || is.character(mf[[v]]) || is.logical(mf[[v]]), used)
  if (attr(terms, "intercept") == 0L && length(factors) > 0L) {
    stop(
      "This model has no intercept, so its tests compare the levels of ", .and_list(paste0("`", factors, "`")), " with zero and not ",
      "with each other. Remove `0 +` or `- 1` from the formula, and fit the model again.",
      call. = FALSE
    )
  }
}


# Internal: shared workhorse for reportGLMM()/reportCLMM(). `omnibus` can also be a
# table of omnibus tests to report. With `data_units`, the slope of scale(x) is
# reported per unit of x, not per SD.
.report_mixed <- function(model, dv, info = .mixed_model_info(model), exponentiate = info$exponentiate,
                          include_intercept = FALSE, conf_level = 0.95, alpha = 0.05,
                          write_to_clipboard = FALSE, sink_to = NULL,
                          omnibus = TRUE, coefficients = TRUE, data_units = FALSE) {
  if (!requireNamespace("parameters", quietly = TRUE)) {
    stop("Package 'parameters' is required to report a mixed model. Please install it.", call. = FALSE)
  }
  model <- .with_data(model)
  ci_method <- .coef_ci_method(model, info)
  eff <- .mixed_fixed_effects(
    model,
    exponentiate = exponentiate, conf_level = conf_level,
    include_intercept = include_intercept, ci_method = ci_method
  )
  separation <- .separation(model, info)
  if (!is.null(separation) && nrow(eff) > 0L) eff <- .lrt_coefficients(eff, model, exponentiate, conf_level)

  dropped <- .dropped_coefs(model)
  if (length(dropped)) {
    warning(
      "The effects in this model cannot be separated: ", .and_list(paste0("`", dropped, "`")),
      if (length(dropped) > 1L) " follow" else " follows", " from the other columns of the model matrix and ",
      if (length(dropped) > 1L) "have" else "has", " no coefficient. Tests can be missing or cover only a part ",
      "of an effect. Leave out a predictor or an interaction.",
      call. = FALSE
    )
  }

  omni <- if (is.data.frame(omnibus)) omnibus
  if (isTRUE(omnibus)) {
    omni <- tryCatch(.omnibus_table(model, info), error = function(e) {
      message(
        "Type III omnibus tests could not be computed (", conditionMessage(e),
        "); reporting the coefficients only."
      )
      NULL
    })
  }

  dv_tex <- latex_escape(dv)
  label <- if (!exponentiate) {
    "b"
  } else if (!identical(info$effect_label, "b")) {
    info$effect_label
  } else {
    "\\exp(b)"
  }
  label_map <- .coef_label_map(model, data_units)
  intro <- .report_intro(info, dv_tex, omni, label, exponentiate, ci_method, labelled = !is.null(label_map) && isTRUE(attr(label_map, "has_factor")),
    coefficients = coefficients)
  intro <- paste(c(intro, info$note), collapse = " ")
  if (!is.null(separation) && isTRUE(coefficients)) {
    why <- paste(
      .separation_text(separation, dv),
      paste(c(if ("chisq" %in% eff$.stat_name) {
        c("All tests are likelihood-ratio tests.", .few_events_text(model, dv))
      } else {
        "Such coefficients are not tested."
      }), collapse = " ")
    )
    intro <- paste(intro, .methods_tex(why))
  }

  if (nrow(eff) == 0L && (is.null(omni) || nrow(omni) == 0L)) {
    intro <- paste(c(
      paste0("A ", info$kind, " was fitted for ", dv_tex, "."), if (info$is_cumulative) info$note,
      "No fixed-effect terms were available to report."
    ), collapse = " ")
    message(intro)
    if (write_to_clipboard) .write_clipboard(intro)
    if (!is.null(sink_to)) .write_tex(intro, sink_to)
    return(invisible(intro))
  }

  ci_pct <- .fmt_percent(conf_level)
  sentences <- .omnibus_sentences(omni, dv_tex, alpha)
  coding <- lapply(eff$Parameter, .var_coding, mf = .model_frame(model), contrasts = list())
  if (!isTRUE(coefficients)) {
    # Omnibus tests only, plus the slopes of numeric covariates (no factor
    # contrasts: those come from adjusted post hoc comparisons).
    is_slope <- vapply(coding, function(v) identical(v$type, "numeric"), logical(1))
    eff <- eff[is_slope, , drop = FALSE]
    coding <- coding[is_slope]
  }
  for (i in seq_len(nrow(eff))) {
    row <- eff[i, ]
    values <- unlist(row[c("Coefficient", "CI_low", "CI_high")])
    if (data_units && !is.null(coding[[i]]$x)) {
      sd <- coding[[i]]$sd
      values <- if (exponentiate) values^(1 / sd) else values / sd
    }
    interval <- !anyNA(values)
    est <- if (is.na(values[[1L]])) NULL else if (interval) .fmt_estimate(values)[[1L]] else .fmt_or(values[[1L]])
    ci <- if (interval) paste0("[", paste(.fmt_estimate(values)[-1L], collapse = ", "), "]")
    stat_txt <- .fmt_stat(row$.stat_name, row$.stat, row$df_error)
    # A fixed effect can have an un-estimable p-value (NA) when the model is
    # rank-deficient or the optimiser did not converge for that term; report it
    # as un-assessable rather than crashing or claiming non-significance.
    p_na <- is.na(row$p)
    p_macro <- if (p_na) "$p$ = NA" else .fmt_p_macro(row$p)
    significant <- !p_na && row$p < alpha

    clause <- paste(c(
      if (!is.null(est)) paste0("$", label, " = ", est, "$"),
      if (!is.null(ci)) paste0(ci_pct, "\\% CI $", ci, "$"),
      if (nzchar(stat_txt)) stat_txt,
      p_macro
    ), collapse = ", ")
    lab <- if (!is.null(label_map)) label_map[[gsub("`", "", row$Parameter)]] else NULL
    subject <- if (!is.null(lab)) {
      paste0(
        lab$label,
        if (length(lab$cond)) paste0(" (at ", paste(lab$cond, collapse = " and "), ")") else ""
      )
    } else {
      paste0("the coefficient \\textit{", latex_escape(if (data_units && !is.null(coding[[i]]$x)) coding[[i]]$x else row$Parameter), "}")
    }
    subject <- paste0(toupper(substr(subject, 1, 1)), substring(subject, 2))
    sentence <- paste0(
      subject, " on ", dv_tex, " ",
      if (p_na) "could not be assessed" else if (significant) "was significant" else "was not significant",
      " (", clause, ")."
    )
    sentences <- c(sentences, sentence)
  }

  all_sentences <- c(intro, sentences, .mixed_summary_sentences(model, info))
  for (s in all_sentences) message(s)
  if (write_to_clipboard) .write_clipboard(paste(all_sentences, collapse = " "))
  if (!is.null(sink_to)) .write_tex(all_sentences, sink_to)
  invisible(all_sentences)
}


#' Report a (generalized) linear mixed model in LaTeX/APA style
#'
#' Turns a fitted mixed model into ready-to-paste manuscript sentences: first a
#' Type III omnibus test per model term (main effects and interactions), then
#' one sentence per fixed-effect coefficient with its estimate (or odds /
#' incidence-rate ratio), confidence interval, test statistic and p-value.
#' Works with linear mixed models (\code{lme4::lmer}, \code{lmerTest::lmer}),
#' generalized linear mixed models (\code{lme4::glmer},
#' \code{glmmTMB::glmmTMB}) and, for convenience, ordinary \code{lm},
#' \code{glm} and \code{MASS::glm.nb} fits.
#'
#' \strong{Omnibus tests.} With treatment (dummy) coding -- R's default -- a
#' coefficient such as \code{aa2} in \code{y ~ a * b} is the a2 - a1
#' difference \emph{at the reference level of b}, not "the effect of a", and a
#' factor with three or more levels has no single coefficient at all. The
#' omnibus tests answer the questions a results section asks: for linear mixed
#' models, \pkg{lmerTest}'s Type III \eqn{F}-tests with Satterthwaite's degrees
#' of freedom; for all other models, \code{emmeans::joint_tests()} (Type III
#' Wald \eqn{F} for \code{lm}, Wald \eqn{\chi^2} otherwise). Both are
#' independent of the contrast coding. A numeric predictor with a curved effect
#' (\code{poly(x, 2)}, \code{x + I(x^2)}, a spline) has one test for all of its
#' coefficients. The coefficient sentences that follow
#' are labelled as what they are, e.g. "the contrast a2 vs. a1 of a (at b =
#' b1)", "the slope of age (at cond = A)". Wald tests are not valid when a condition
#' of a model for a binary, count or ordinal outcome has only the lowest or only the
#' highest value. All tests are then likelihood-ratio tests, and the text says why;
#' see "Conditions in which all values are equal" in [fit_recommended()]. The reports stop
#' for a model with a factor and without an intercept, such as \code{y ~ 0 + a}. Its tests
#' compare each level with zero.
#'
#' \strong{Data of the model.} Other packages read the data of a model again from the object
#' that its call names. The reports use the data of the fit when this object has changed, is
#' gone, or belongs to another analysis. They stop when a test needs the values of a predictor
#' in a function, such as \code{log(age)}, and these values are gone.
#'
#' \strong{Quadrature.} Fit a \code{glmer()} with one random intercept and few
#' observations per participant with \code{nAGQ = 20}. The default of \pkg{lme4}, the
#' Laplace approximation of the likelihood, is far off for few binary observations.
#' Likelihood-ratio tests use quadrature for such a model in any case. A warning says when
#' the Wald tests of a model without quadrature are not valid, because participants differ
#' too much. With \code{nAGQ = 0}, the estimates of \code{glmer()} are not those with the highest
#' likelihood. The reports stop when they differ from the right ones as described in the next
#' paragraph.
#'
#' \strong{Numeric predictors.} Standardize them with \code{scale()} before you fit a
#' generalized mixed model. \code{glmer()}, \code{glmmTMB()} and \code{ordinal::clmm()} have
#' numerical errors when a predictor has very large values, very small values, or a mean far
#' from zero. Examples are times in milliseconds and a year. In 1000 simulated data sets without
#' an effect (20 participants, the years 2016 to 2025), 74% of the Wald tests of \code{year} in
#' a logistic \code{glmer()} were significant, and 4% of those of \code{scale(year)}. The
#' reports check such models with a second calculation. They stop when an estimate is wrong by
#' a quarter of its standard error, or a standard error by 25%. A warning says when no check is
#' possible. The reports also stop for models with
#' \code{autoscale = TRUE}, because \pkg{lme4} 2.1-0 does not convert all results into the
#' units of the data.
#'
#' \strong{Unit of the outcome.} \code{glmmTMB()} can stop before the maximum of the likelihood
#' when the standard deviation of a continuous outcome is far from 1. In 1000 simulated data
#' sets of times in milliseconds without an effect (20 participants with an SD of 150, residual
#' SD 250), the estimated SD of the participants was almost zero in 18% of the linear models, and
#' in 58% with \code{REML = TRUE}. In these models, 30% of the tests of a condition between
#' participants were significant. \code{reportGLMM()} stops for such models. Use seconds, or
#' \code{lme4::lmer()}.
#'
#' \strong{Random slopes.} Standardize the predictor of a random slope in a linear mixed model,
#' too. In \code{(year | id)}, the intercept describes the year 0. Its variance is huge, and its
#' correlation with the slope is almost -1. \code{lme4::lmer()} and \code{glmmTMB()} with
#' \code{REML = TRUE} often stop before the maximum of the likelihood then. In 1000 simulated
#' data sets without an effect on average, 17% of the tests of \code{year} were significant with
#' \code{lmer()}, and 5% of those of \code{scale(year)}. The reports fit the same model with
#' standardized predictors. They stop when its log-likelihood is more than 0.1 higher, or when
#' its results differ as described above. When the variance of a random slope is almost zero, or
#' a correlation almost 1, the standard errors of \code{glmer()} and \code{glmmTMB()} can be wrong,
#' and \code{glmer()} can stop at a local maximum of the likelihood. \code{reportGLMM()} stops for
#' such a model when its results are wrong. Simplify the random effects then, as
#' [fit_recommended()] does.
#'
#' \strong{Response times.} For a \code{glmer()} with an estimated dispersion, such as a
#' Gamma model of response times, \pkg{lme4} 2.1-0 can return standard errors that are far too
#' small. The reasons are an identity link and times in milliseconds, a numeric predictor as
#' described above, a random effect without variance, 10,000 or more observations, and the
#' settings \code{nAGQ = 0} and \code{calc.derivs = FALSE}. In simulated times in
#' milliseconds without an effect and with an identity link, 12% of the Wald tests of Gamma
#' models and 32% of those of inverse Gaussian models were significant. \code{reportGLMM()}
#' uses the standard errors for known variances of the random effects then (3% and 5%), and a
#' warning and the text say so.
#'
#' \strong{R squared and ICC.} The variances of the fixed effects and of the residuals come from
#' \pkg{insight} (Nakagawa et al., 2017). The variance of the random effects is its mean over the
#' observations (Johnson, 2014), also for random slopes and autocorrelated trials. The residual
#' variance of a model of proportions is that of one trial, so the same model of single trials has
#' the same values. R squared and the ICC are left out with a message for beta-binomial models, and
#' when the residual variance differs between observations, as with \code{weights} in
#' \code{lmer()} or a formula for the dispersion. They are also left out when \pkg{insight} 1.8.0
#' has no valid residual variance for the family and link of the model. Examples are an identity
#' or inverse link of a Gamma model, the inverse Gaussian family, \code{nbinom1()}, and the zeros
#' in a model of a continuous outcome. The values would depend on the unit of the outcome or
#' differ much from the variance of simulated values.
#'
#' \strong{Settings of \code{glmer()}.} With the defaults of \pkg{lme4}, the fit can stop
#' below the maximum of the likelihood, and the standard errors can be far too small, both
#' without a message. \code{reportGLMM()} stops when such standard errors are more than 25%
#' off. Use \code{control = glmerControl(optimizer = "bobyqa", tolPwrss = 1e-10)}.
#'
#' \strong{Degrees of freedom.} Coefficient \eqn{t}-tests of linear mixed
#' models use Satterthwaite's degrees of freedom (\pkg{lmerTest}; the
#' asymptotic normal approximation when it is not installed), and the sentence
#' says so -- never the residual degrees of freedom.
#'
#' \strong{Effect labels.} Coefficients are exponentiated automatically only
#' where the ratio has a name: odds ratios (OR) for a logit link, risk ratios
#' (RR) for a binomial log link, incidence-rate ratios (IRR) for a log-link
#' count family (Poisson, negative binomial). Other links (probit, cloglog,
#' identity) report the raw coefficient and name the link. Only the
#' conditional-mean (location) coefficients are reported: zero-inflation,
#' dispersion and scale parameters are not predictor effects on the mean.
#'
#' The reported statistics rely on the \pkg{parameters} package. The LaTeX
#' output uses the \code{\\p}/\code{\\pminor} and \code{\\F} macros from
#' [latex_preamble()].
#'
#' @param model A fitted model (\code{lmer}, \code{glmer}, \code{glmmTMB},
#'   \code{lm}, \code{aov} without \code{Error()}, \code{glm}, or \code{glm.nb}). Other
#'   classes give a warning.
#' @param dv Name of the dependent variable, used in the sentence text.
#' @param exponentiate \code{"auto"} (default; exponentiate for logit-link
#'   binomial and log-link count families), or \code{TRUE}/\code{FALSE} to
#'   force it.
#' @param include_intercept Whether to also report the intercept. Default
#'   \code{FALSE}.
#' @param conf_level Confidence level for the intervals. Default 0.95.
#' @param write_to_clipboard Whether to copy the sentences to the clipboard.
#' @param sink_to Optional path of a \code{.tex} file to write the sentences to,
#'   so a manuscript can \code{\\input{}} them.
#' @param omnibus Logical. Report the Type III omnibus test of every model term
#'   before the coefficients. Default \code{TRUE}; needs \pkg{lmerTest} (linear
#'   mixed models) or \pkg{emmeans} (all other models).
#' @param alpha Significance level used for "was significant" in the sentences.
#'   Default 0.05.
#' @param coefficients Logical. Report one sentence per fixed-effect
#'   coefficient. Default \code{TRUE}; these are unadjusted tests, and factor
#'   coefficients are contrasts against the reference level, not pairwise
#'   comparisons. \code{FALSE} keeps the omnibus tests and the slopes of numeric
#'   covariates; [fit_recommended()] uses it and writes the pairwise sentences
#'   from its multiplicity-adjusted post hoc contrasts instead.
#'
#' @return Invisibly returns the reported sentence(s) as a character vector; the
#'   text is also emitted via \code{message()}.
#' @references Johnson, P. C. D. (2014). Extension of Nakagawa & Schielzeth's R2GLMM to
#'   random slopes models. \emph{Methods in Ecology and Evolution}, 5(9), 944--946.
#'   \doi{10.1111/2041-210X.12225}
#'
#'   Nakagawa, S., Johnson, P. C. D., & Schielzeth, H. (2017). The coefficient of
#'   determination R2 and intra-class correlation coefficient from generalized linear
#'   mixed-effects models revisited and expanded. \emph{Journal of the Royal Society
#'   Interface}, 14(134), 20170213. \doi{10.1098/rsif.2017.0213}
#' @export
#'
#' @examples
#' \donttest{
#' if (requireNamespace("lme4", quietly = TRUE) &&
#'   requireNamespace("parameters", quietly = TRUE)) {
#'   m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
#'   reportGLMM(m, dv = "reaction time")
#' }
#' }
reportGLMM <- function(model, dv = "Testdependentvariable", exponentiate = "auto",
                       include_intercept = FALSE, conf_level = 0.95,
                       write_to_clipboard = FALSE, sink_to = NULL, omnibus = TRUE,
                       alpha = 0.05, coefficients = TRUE) {
  not_empty(model)
  not_empty(dv)
  .check_alpha(alpha)
  .check_omnibus(omnibus)

  if (inherits(model, "aovlist")) {
    stop(
      "`reportGLMM()` cannot report a model of `aov()` with `Error()`. Use `fit_recommended()` with `cluster`, or fit ",
      "`lme4::lmer()` with a random intercept.",
      call. = FALSE
    )
  }
  if (inherits(model, "aov")) class(model) <- "lm" # the same model
  .refuse_clmm2(model)
  known <- c("lm", "glm", "negbin", "lmerMod", "lmerModLmerTest", "glmerMod", "glmmTMB", "clm", "clmm")
  if (!class(model)[[1]] %in% known) {
    warning("`reportGLMM()` does not know the class \"", class(model)[[1]], "\". Check the description of the model and all tests.", call. = FALSE)
  }

  .load_methods(model)
  info <- .mixed_model_info(model)
  exp <- if (identical(exponentiate, "auto")) info$exponentiate else isTRUE(exponentiate)
  .check_intercept(model)
  .check_autoscale(model)
  .check_estimates(model, info)
  corrected <- .corrected_glmer(model)
  if (!is.null(corrected)) {
    model <- corrected
    info$note <- "The standard errors are those for known variances of the random effects."
  }
  .warn_extreme_sd(model)

  .report_mixed(
    model = model, dv = dv, info = info, exponentiate = exp,
    include_intercept = include_intercept, conf_level = conf_level,
    alpha = alpha, write_to_clipboard = write_to_clipboard, sink_to = sink_to,
    omnibus = omnibus, coefficients = coefficients
  )
}


#' Report a cumulative link (mixed) model in LaTeX/APA style
#'
#' Reporter for ordinal proportional-odds models fitted with \pkg{ordinal}:
#' cumulative link mixed models (\code{ordinal::clmm}) and their fixed-effects
#' counterpart (\code{ordinal::clm}). Each model term is first tested with a
#' Type III Wald \eqn{\chi^2} test (\code{emmeans::joint_tests()},
#' independent of the contrast coding); each location coefficient is then
#' reported -- as an odds ratio for the logit link (the multiplicative change
#' in the odds of being in a higher outcome category), as the raw coefficient
#' with the link named otherwise -- with its confidence interval, z statistic
#' and p-value, labelled as the contrast it is (see [reportGLMM()]). Likelihood-ratio
#' tests replace all Wald tests when a condition has only the lowest or only the
#' highest category.
#'
#' @param model A fitted \code{ordinal::clmm} or \code{ordinal::clm} model.
#' @param dv Name of the (ordinal) dependent variable, used in the sentence text.
#' @param exponentiate \code{"auto"} (default; odds ratios for the logit link,
#'   raw coefficients for probit, cloglog and other links) or
#'   \code{TRUE}/\code{FALSE} to force it. \code{FALSE} reports raw log-odds.
#' @param conf_level Confidence level for the intervals. Default 0.95.
#' @param write_to_clipboard Whether to copy the sentences to the clipboard.
#' @param sink_to Optional path of a \code{.tex} file to write the sentences to.
#' @param omnibus Logical. Report the Type III omnibus test of every model term
#'   before the coefficients. Default \code{TRUE}; needs \pkg{emmeans}.
#' @param alpha Significance level used for "was significant" in the sentences.
#'   Default 0.05.
#' @param coefficients Logical. Report one sentence per fixed-effect
#'   coefficient. Default \code{TRUE}; these are unadjusted tests, and factor
#'   coefficients are contrasts against the reference level, not pairwise
#'   comparisons. \code{FALSE} keeps the omnibus tests and the slopes of numeric
#'   covariates; [fit_recommended()] uses it and writes the pairwise sentences
#'   from its multiplicity-adjusted post hoc contrasts instead.
#'
#' @details Only the location coefficients are reported: the thresholds
#'   (cut-points, including the \code{threshold.1}/\code{spacing} parameters of
#'   equidistant thresholds), scale effects and nominal effects are not
#'   predictor effects on the location, so unlike [reportGLMM()] this reporter
#'   has no \code{include_intercept} argument. The text names the scale and nominal effects.
#'   With scale effects, the odds ratio of a condition differs between the ratings, so the
#'   coefficients are then on the logit scale.
#'
#'   Models of \code{ordinal::clmm2()}, the older version of \code{clmm()}, are refused, because
#'   their standard errors can be far too small. In simulated ratings of 40 participants in
#'   three conditions, with scale effects but no other effect, 62% of the tests were
#'   significant. \pkg{ordinal} gave a warning for 98% of the wrong models. Fit the same model
#'   with \code{clmm()}.
#'
#'   Fit a \code{clmm()} with one random intercept with \code{nAGQ = 20}. Without
#'   quadrature, \pkg{ordinal} can return standard errors that are far too small,
#'   so that p is 0 without any effect. \code{reportCLMM()} compares the standard
#'   errors of such a model with those from quadrature and stops when they differ
#'   by more than 25%. When the SD of the random intercepts is above 5, these standard
#'   errors are not reliable either, and all tests are likelihood-ratio tests.
#'
#'   Standardize numeric predictors with \code{scale()}. The sections "Numeric predictors",
#'   "Random slopes", "Data of the model" and "R squared and ICC" of [reportGLMM()] also
#'   apply here.
#'
#' @return Invisibly returns the reported sentence(s) as a character vector; the
#'   text is also emitted via \code{message()}.
#' @export
#'
#' @examples
#' \donttest{
#' if (requireNamespace("ordinal", quietly = TRUE) &&
#'   requireNamespace("parameters", quietly = TRUE)) {
#'   m <- ordinal::clmm(rating ~ temp + contact + (1 | judge), data = ordinal::wine, nAGQ = 20)
#'   reportCLMM(m, dv = "wine rating")
#' }
#' }
reportCLMM <- function(model, dv = "Testdependentvariable", exponentiate = "auto",
                       conf_level = 0.95,
                       write_to_clipboard = FALSE, sink_to = NULL, omnibus = TRUE,
                       alpha = 0.05, coefficients = TRUE) {
  not_empty(model)
  not_empty(dv)
  .check_alpha(alpha)
  .check_omnibus(omnibus)
  .refuse_clmm2(model)
  if (!inherits(model, c("clmm", "clm"))) {
    stop(
      "reportCLMM() expects an ordinal::clmm or ordinal::clm model; ",
      "got an object of class ", paste(class(model), collapse = "/"),
      ". Use reportGLMM() for lme4/glmmTMB models.",
      call. = FALSE
    )
  }

  .load_methods(model)
  info <- .mixed_model_info(model)
  exp <- if (identical(exponentiate, "auto")) info$exponentiate else isTRUE(exponentiate)
  .check_intercept(model)
  if (inherits(model, "clmm")) model <- .without_flat_directions(model)
  .check_estimates(model, info)
  if (inherits(model, "clmm")) .warn_extreme_sd(model)

  .report_mixed(
    model = model, dv = dv, info = info, exponentiate = exp,
    include_intercept = FALSE, conf_level = conf_level,
    alpha = alpha, write_to_clipboard = write_to_clipboard, sink_to = sink_to,
    omnibus = omnibus, coefficients = coefficients
  )
}
