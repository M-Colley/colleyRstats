# Fitting the model that recommend_test() recommends.
#
# recommend_test() stops at advice: it returns the name of a function and a
# fit_call string to paste. That leaves the most error-prone step -- getting the
# outcome into the class the model needs, building the random-effect term,
# picking the post-hoc machinery that matches the fit -- to be redone by hand in
# every project. fit_recommended() carries the recommendation through to a
# fitted model, its post-hoc contrasts, and the manuscript sentence, so the
# choice of test and the analysis that is actually run cannot drift apart.


# Internal: build the model formula implied by a recommendation. Names are
# backtick-quoted, so "tlx-mental" or "Condition ID" survive being pasted into
# a formula. `random` overrides the default random-intercept term. The predictors
# in `scaled` are standardized (.scaled_terms()).
.fit_formula <- function(outcome, predictors, cluster = NULL, interaction = TRUE, random = NULL,
                         scaled = NULL) {
  fixed <- if (length(predictors) == 0) {
    "1"
  } else {
    paste(.scaled_terms(predictors, scaled), collapse = if (interaction) " * " else " + ")
  }
  re <- if (!is.null(random)) {
    random
  } else if (!is.null(cluster)) {
    paste0("(1 | ", .bt(cluster), ")")
  } else {
    NULL
  }
  rhs <- if (is.null(re)) fixed else paste0(fixed, " + ", re)
  stats::as.formula(paste(.bt(outcome), "~", rhs))
}


# Internal: coerce the columns a model family requires into the class it needs,
# reporting every coercion. Silently turning a numeric 1-5 rating into an
# ordered factor changes what is being estimated, so it is said out loud -- as
# is turning a numeric predictor into a factor, or leaving a few-valued numeric
# predictor numeric.
.fit_coerce <- function(data, outcome, predictors, cluster, outcome_type,
                        categorical = NULL, verbose = TRUE) {
  say <- function(...) if (isTRUE(verbose)) message(...)
  if (is.null(categorical)) categorical <- .categorical_predictors(data, predictors, cluster)

  if (identical(outcome_type, "ordinal") && !is.ordered(data[[outcome]])) {
    # sort() on a character column is collation order, not response order, so
    # c("low", "medium", "high") would become high < low < medium and the
    # proportional-odds model would estimate a scrambled scale. Refuse rather
    # than guess: only the caller knows the real order.
    if (is.character(data[[outcome]]) || (is.factor(data[[outcome]]) && !is.ordered(data[[outcome]]))) {
      stop(
        "`", outcome, "` holds labels, so its response order cannot be inferred ",
        "(sorting them gives collation order, not the scale's order). Supply it ",
        "as an ordered factor, e.g. factor(", outcome,
        ", levels = c(\"low\", \"medium\", \"high\"), ordered = TRUE).",
        call. = FALSE
      )
    }
    lv <- sort(unique(stats::na.omit(data[[outcome]])))
    data[[outcome]] <- factor(data[[outcome]], levels = lv, ordered = TRUE)
    say(
      "Coerced `", outcome, "` to an ordered factor with ", length(lv),
      " levels (", paste(utils::head(lv, 3), collapse = " < "),
      if (length(lv) > 3) " < ..." else "", ")."
    )
  }

  if (identical(outcome_type, "binary") && !is.factor(data[[outcome]])) {
    data[[outcome]] <- factor(data[[outcome]])
    lv <- levels(data[[outcome]])
    if (length(lv) == 2L) {
      say("Coerced `", outcome, "` to a factor; modelling P(", lv[2], ").")
    } else {
      # A binomial model codes the first level as failure and EVERY other level
      # as success, so with three codes it models P(not first), not P(second).
      warning(
        "`", outcome, "` has ", length(lv), " distinct values but was declared binary: ",
        "the binomial model contrasts '", lv[1], "' with all other values, i.e. it models ",
        "P(", outcome, " != ", lv[1], "). Recode it to two values if that is not what you mean.",
        call. = FALSE
      )
    }
  }

  if (identical(outcome_type, "nominal") && !is.factor(data[[outcome]])) {
    data[[outcome]] <- factor(data[[outcome]])
    say("Coerced `", outcome, "` to a factor with ", nlevels(data[[outcome]]), " categories.")
  }

  for (p in predictors) {
    v <- data[[p]]
    if (isTRUE(categorical[[p]]) && !is.factor(v)) {
      data[[p]] <- factor(v)
      if (is.numeric(v)) {
        say(
          "Treating numeric predictor `", p, "` (values ",
          paste(utils::head(levels(data[[p]]), 6), collapse = ", "),
          if (nlevels(data[[p]]) > 6) ", ..." else "",
          ") as categorical: its values look like condition codes. Declare the ",
          "categorical predictors with `factors` to override (factors = character(0) ",
          "keeps every numeric predictor numeric)."
        )
      } else {
        say("Coerced predictor `", p, "` to a factor with ", nlevels(data[[p]]), " levels.")
      }
    } else if (!isTRUE(categorical[[p]]) && is.numeric(v) &&
      length(unique(stats::na.omit(v))) <= 10L) {
      say(
        "Kept numeric predictor `", p, "` (", length(unique(stats::na.omit(v))),
        " distinct values) as a continuous covariate; list it in `factors` to treat it ",
        "as categorical."
      )
    }
  }

  if (!is.null(cluster) && !is.factor(data[[cluster]])) {
    data[[cluster]] <- factor(data[[cluster]])
    say("Coerced cluster `", cluster, "` to a factor with ", nlevels(data[[cluster]]), " levels.")
  }

  data
}


# Internal: require a Suggests package, naming the model it is needed for.
.fit_need <- function(pkg, what, version = NULL) {
  check <- if (!is.null(version)) list(op = ">=", version = version)
  if (!requireNamespace(pkg, versionCheck = check, quietly = TRUE)) {
    stop(
      "Fitting ", what, " needs the '", pkg, "' package",
      if (!is.null(version)) paste0(" (version ", version, " or later)"), ". Install it with ",
      "install.packages(\"", pkg, "\").",
      call. = FALSE
    )
  }
  invisible(TRUE)
}


# Internal: evaluate a model-fitting call so that the fitted object is
# self-contained. The call is built with the formula itself (so it prints
# readably) and `data` bound in an environment that is also the formula's
# environment: emmeans' recover_data() and lme4's update() look the data up
# there, so post-hoc contrasts and Type III tests work on the returned object
# outside this function. Warnings and messages are captured, not printed, so
# the caller can decide which of them describe the final model.
.fit_eval <- function(fun, formula, data, ...) {
  env <- new.env(parent = globalenv())
  assign("data", data, envir = env)
  if (inherits(formula, "formula")) environment(formula) <- env
  cl <- as.call(c(list(fun), list(formula = formula, data = quote(data)), list(...)))
  warns <- character(0)
  msgs <- character(0)
  model <- withCallingHandlers(
    eval(cl, env),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  args <- list(...)
  if (!is.null(args$nAGQ) && .is_coarse(model)) {
    args$nAGQ <- .points(model)
    precise <- tryCatch(do.call(.fit_eval, c(list(fun, formula, data), args)), error = function(e) NULL)
    if (!is.null(precise)) return(precise)
  }
  if (inherits(model, "clmm")) model <- .without_flat_directions(model)
  list(model = model, warnings = .model_warnings(model, warns), messages = msgs)
}


.conv_pattern <- "converge|Hessian|non-positive-definite"


# Internal: the warnings of a fit without those that an infinite coefficient causes,
# see .separation(). The random effects would be simplified because of them.
.model_warnings <- function(model, warnings) {
  flat <- grepl("nearly unidentifiable|scaled gradient|Hessian|algorithm did not converge|numerically 0", warnings)
  if (any(flat) && !is.null(.separation(model))) warnings[!flat] else warnings
}


# Internal: fitting engines do not share a convergence field. Prefer their
# explicit status and also retain convergence warnings from the fitting call.
.fit_converged <- function(model, warnings = character(0)) {
  if (any(grepl(paste0(.conv_pattern, "|iteration limit reached|maximum.*iterations"),
                warnings, ignore.case = TRUE))) return(FALSE)
  if (!is.null(.separation(model))) return(TRUE)
  if (!isS4(model) && is.list(model)) {
    if (is.logical(model$converged) && length(model$converged) == 1L) {
      return(isTRUE(model$converged))
    }
    code <- model$convergence
    if (is.list(code)) code <- code$code
    if (is.numeric(code) && length(code) == 1L) return(isTRUE(code == 0))
  }
  TRUE
}


# Internal: the optimizer for lme4::glmer(). The default of lme4 2.1-0 ends with the
# Nelder-Mead method, which often stops below the maximum of the likelihood without a
# message. In 65 simulated data sets with several random terms, the p-values differed by up
# to .065 from those at the maximum, and by more than .02 in 5% of the data sets. bobyqa
# reached the highest likelihood there and in 87 data sets with one random intercept, in
# less than half the time. The tolerance is smaller than the default because of the standard
# errors, see .check_estimates().
#
# bobyqa stops after 10,000 evaluations. When participants differ extremely, the likelihood of
# correlated slopes can increase with every step. Without this limit, one fit took 142 s
# (121,391 evaluations). 322 fits with usual data and no variance of zero needed at most 1740.
.glmer_control <- quote(lme4::glmerControl(optimizer = "bobyqa", tolPwrss = 1e-10))


# Internal: the arguments of `fun` that are not the defaults. A clmm() or glmer() with one
# random intercept is fitted with quadrature, because the tests can be wrong otherwise, see
# .is_coarse(). .fit_eval() repeats the fit with more points if the participants differ very
# much. These functions have no quadrature for other random effects.
.fit_arguments <- function(fun, random) {
  glmer <- identical(fun, quote(lme4::glmer))
  quadrature <- (glmer || identical(fun, quote(ordinal::clmm))) && grepl("^\\(1 \\| [^|]+\\)$", random)
  c(if (quadrature) list(nAGQ = 20), if (glmer) list(control = .glmer_control))
}


# Internal: ordinal::clmm() can return a fit whose Hessian is not positive definite
# without a warning. No term of such a model can be tested.
.has_standard_errors <- function(model) {
  !inherits(model, "clmm") || !inherits(try(stats::vcov(model), silent = TRUE), "try-error") ||
    !is.null(.separation(model))
}


# Internal: is a mixed model's random-effects structure singular (a variance
# estimated at zero, or a correlation at +/-1)?
.is_singular_fit <- function(m, tol = 1e-4) {
  if (inherits(m, "merMod")) {
    return(lme4::isSingular(m, tol = tol))
  }
  vc <- NULL
  if (inherits(m, "clmm")) {
    vc <- ordinal::VarCorr(m)
  } else if (inherits(m, "glmmTMB")) {
    vc <- glmmTMB::VarCorr(m)$cond
  }
  if (is.null(vc)) {
    return(FALSE)
  }
  sds <- unlist(lapply(vc, function(v) attr(v, "stddev")))
  cors <- unlist(lapply(vc, function(v) {
    r <- attr(v, "correlation")
    if (is.null(r) || length(r) < 4) numeric(0) else r[upper.tri(r)]
  }))
  any(sds < tol) || any(abs(cors) > 1 - tol, na.rm = TRUE)
}


# Internal: the smallest standard deviation among the random effects and that of
# their sum, relative to the residual one. The stepwise reduction calls a fit singular
# when the smallest one is below 1%. For correlated random slopes it is the smallest
# principal component of their contribution to the fitted values. That does not depend
# on the coding of a factor or the unit of a numeric predictor, whereas
# lme4::isSingular() compares single elements of theta, so that the order of the
# factor levels could decide which model was reported.
# A model for ratings, counts or yes/no answers has no residual variance: its
# standard deviations are in the unit of the linear predictor.
#
# The likelihood of such a model is approximated. With few trials per condition and
# correlated slopes, the approximation can lead to a huge standard deviation and to
# standard errors that are far too small. Significant tests in simulated yes/no data
# without an effect (461 data sets with 2 or 3 trials and an effect that differs much
# between participants), by the standard deviation of the sum:
#                           up to 5   5 to 8   8 to 10
#   correlated slopes          5%       22%       30%
#   uncorrelated components    5%        6%        3%
# Correlated slopes with a standard deviation above 5 therefore count as singular. For
# uncorrelated components with a larger one, see .extreme_sd().
.re_singular_tol <- 0.01
.re_extreme_sd <- 5
.re_sds <- function(m) {
  sds <- Map(function(x, v) {
    e <- eigen(v, symmetric = TRUE)
    svd(x %*% (e$vectors %*% diag(sqrt(pmax(e$values, 0)), ncol(x))), 0L, 0L)$d / sqrt(nrow(x))
  }, .re_designs(m), .re_covariances(m))
  c(smallest = min(unlist(sds)), sum = sqrt(sum(unlist(sds)^2)))
}


# Internal: the design matrix of each random-effects term, with one column per coefficient.
.re_designs <- function(m) {
  if (inherits(m, "clmm")) {
    if (is.null(m$Zt)) return(list(matrix(1, stats::nobs(m)))) # only (1 | cluster)
    z <- Matrix::t(m$Zt)
    clusters <- m$dims$nlev.re
  } else {
    z <- lme4::getME(m, "Z")
    f <- lme4::getME(m, "flist")
    clusters <- vapply(f, nlevels, integer(1))[attr(f, "assign")]
  }
  # One column per term, cluster and coefficient. clmm() sorts them by coefficient, then cluster.
  size <- vapply(.re_covariances(m), nrow, integer(1))
  before <- cumsum(size * clusters) - size * clusters
  lapply(seq_along(size), function(i) {
    p <- size[[i]]
    columns <- before[[i]] + if (inherits(m, "clmm")) {
      matrix(seq_len(p * clusters[[i]]), nrow = p, byrow = TRUE)
    } else {
      matrix(seq_len(p * clusters[[i]]), nrow = p)
    }
    vapply(seq_len(p), function(k) Matrix::rowSums(z[, columns[k, ], drop = FALSE]), numeric(nrow(z)))
  })
}


# Internal: the coefficients of a random-effects term: "1 + a" for "(1 + a | id)".
.re_lhs <- function(term) sub("^\\((.*) \\| .*$", "\\1", term)


# Internal: the covariance matrix of each random-effects term relative to the
# variance .re_scale(m)^2, named by grouping factor.
.re_covariances <- function(m) {
  if (inherits(m, "clmm")) {
    v <- ordinal::VarCorr(m)
  } else if (inherits(m, "glmmTMB")) {
    v <- glmmTMB::VarCorr(m)$cond
    names(v) <- names(m$modelInfo$reTrms$cond$cnms)
  } else {
    v <- lme4::VarCorr(m)
    names(v) <- names(lme4::getME(m, "cnms"))
  }
  lapply(v, function(x) as.matrix(x) / .re_scale(m)^2)
}


# Internal: the standard deviation of the residuals of a linear mixed model. The models of
# lme4 have this scale, and it is 1 for a binary, count or ordinal outcome.
.re_scale <- function(m) {
  linear <- inherits(m, "glmmTMB") && stats::family(m)$family == "gaussian" && .has_one_dispersion(m)
  if (linear || inherits(m, "merMod")) stats::sigma(m) else 1
}


# Internal: fit a mixed model with the maximal justified random-effects
# structure, simplifying it step by step -- interaction slopes, then main-effect
# slopes, then random intercepts only -- while the fit is singular or fails to
# converge (Barr et al., 2013; Matuschek et al., 2017). A convergence warning
# first earns one refit with a more patient optimiser (`retry_control`). The
# simplest structure is kept, flagged, when nothing simpler is left.
.fit_mixed <- function(fun, outcome, predictors, cluster, candidates, data,
                       interaction = TRUE, extra = list(), retry_control = NULL) {
  conv_bad <- function(w) any(grepl(.conv_pattern, w, ignore.case = TRUE))
  attempts <- list()
  for (re in candidates) {
    fml <- .fit_formula(outcome, predictors, cluster, interaction, random = re)
    args <- .fit_arguments(fun, re)
    res <- tryCatch(
      do.call(.fit_eval, c(list(fun, fml, data), extra, args)),
      error = function(e) list(error = conditionMessage(e))
    )
    if (is.null(res$error) && conv_bad(res$warnings) && !is.null(retry_control)) {
      other <- args
      other$control <- retry_control
      retry <- tryCatch(
        do.call(.fit_eval, c(list(fun, fml, data), extra, other)),
        error = function(e) NULL
      )
      if (!is.null(retry) && !conv_bad(retry$warnings)) {
        res <- retry
        args <- other
      }
    }
    res$random <- re
    if (is.null(res$error) && !is.null(args$nAGQ)) args$nAGQ <- .n_points(res$model)
    res$args <- args
    if (is.null(res$error)) {
      res$converged <- !conv_bad(res$warnings)
      res$singular <- isTRUE(tryCatch(.is_singular_fit(res$model), error = function(e) FALSE))
    }
    attempts[[length(attempts) + 1L]] <- res
    if (is.null(res$error) && res$converged && !res$singular) break
  }
  ok <- Filter(function(a) is.null(a$error), attempts)
  if (length(ok) == 0) {
    stop(attempts[[length(attempts)]]$error, call. = FALSE)
  }
  clean <- Filter(function(a) a$converged && !a$singular, ok)
  final <- if (length(clean) > 0) clean[[1]] else ok[[length(ok)]]
  first <- attempts[[1]]
  final$dropped <- if (identical(final$random, candidates[[1]])) {
    NULL
  } else if (!is.null(first$error)) {
    "not estimable"
  } else if (isTRUE(first$singular)) {
    "singular (a variance component was estimated at zero or a correlation at +/-1)"
  } else {
    "not converged"
  }
  final
}


# Internal: the two random-effects structures of the stepwise reduction. `full` has
# correlated random slopes. `components` has one uncorrelated variance component
# per slope term: a random intercept for each combination of cluster and factor
# level, `(1 | id:a)`, or the slope of a numeric predictor. These complex random
# intercepts (Scandola & Tidoni, 2024) do not depend on the coding of a factor or
# the order of its levels, unlike the dummy variables of the `||` syntax. The slopes
# in `numeric` are standardized (.scaled_terms()).
.re_structures <- function(cluster, slopes, numeric, crossed) {
  cl <- .bt(cluster)
  out <- list(full = paste0("(1 | ", cl, ")"), components = character(0), intercept = paste0("(1 | ", cl, ")"))
  if (length(slopes) == 0L) {
    return(out)
  }
  v <- .bt(slopes)
  scaled <- .scaled_terms(slopes, numeric)
  z <- slopes %in% numeric
  op <- if (crossed) " * " else " + "
  out$full <- paste0("(1 + ", paste(scaled, collapse = op), " | ", cl, ")")
  used <- attr(stats::terms(stats::as.formula(paste("~", paste(v, collapse = op)))), "factors") > 0
  out$components <- vapply(colnames(used), function(term) {
    u <- used[, term]
    lhs <- if (any(u & z)) paste0("0 + ", paste(scaled[u & z], collapse = ":")) else "1"
    paste0("(", lhs, " | ", paste(c(cl, v[u & !z]), collapse = ":"), ")")
  }, character(1))
  out
}


# Internal: does a data set have too few clusters for the correlated random slopes of `re`,
# from .re_structures()? The covariance matrix of the slopes is estimated from the clusters.
# With few clusters, the Wald tests of a generalized or cumulative link model are therefore
# too often significant, and the fit takes much longer. Significant tests of a count in
# simulated data without an effect on average (three trials per condition, in parentheses
# the data sets), by the ratio of the largest and the smallest SD of the clusters' effects.
# The SDs increase by the same difference from condition to condition, or by the same factor:
#                                            1           3           20       20 (factor)
#   16 clusters, 4 conditions
#     correlated slopes, then components   13% (418)   8% (337)    7% (153)   14% (182)
#     components from the start             8% (2000)  9% (1000)  11% (1000)  15% (1000)
#   24 clusters, 6 conditions
#     correlated slopes, then components   15% (127)  15% (105)   13% (31)    28% (72)
#     components from the start             7% (2000) 12% (1000)  15% (1000)  24% (1000)
# With 12 clusters and 3 conditions, it was 9% to 11% with both. Linear mixed models do not
# need this rule: with 16 clusters and 6 conditions, it was 6% (342 data sets), because the
# degrees of freedom of their F tests account for the number of clusters.
.few_clusters <- function(re, data, cluster) {
  if (length(re$components) == 0L) {
    return(FALSE)
  }
  slopes <- stats::model.matrix(stats::as.formula(paste("~", .re_lhs(re$full))), data)
  length(unique(data[[cluster]])) < 5L * ncol(slopes)
}


# Internal: the standard deviations of uncorrelated components, relative to the
# residual one, in the order of `components`. The fitting functions sort the terms
# themselves, so they are matched by grouping factor and coefficient.
.re_component_sds <- function(m, components) {
  plain <- function(x) gsub("`", "", x, fixed = TRUE)
  v <- .re_covariances(m)
  fitted <- paste(plain(vapply(v, function(x) rownames(x)[[1L]], character(1))), plain(names(v)))
  lhs <- sub("^0 \\+ ", "", .re_lhs(components))
  wanted <- paste(plain(ifelse(lhs == "1", "(Intercept)", lhs)), plain(sub("^.* \\| (.*)\\)$", "\\1", components)))
  sds <- sqrt(vapply(v, `[[`, numeric(1), 1L))
  stats::setNames(unname(sds)[match(wanted, fitted)], names(components))
}


# Internal: the optimizers that compete with the first one when its fit is singular or does
# not converge. The likelihood of a glmer() can have a second maximum where a variance is
# zero. In 1200 simulated fits, bobyqa stopped there in 4 of them with its default steps and
# in 1 with first steps of 0.2. The controls of glmmTMB() are for .refit().
.retry_controls <- list(
  lmer = list(
    bobyqa = quote(lme4::lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))),
    nlminbwrap = quote(lme4::lmerControl(optimizer = "nlminbwrap"))
  ),
  glmer = list(
    `bobyqa with larger steps` = quote(
      lme4::glmerControl(optimizer = "bobyqa", tolPwrss = 1e-10, optCtrl = list(rhobeg = 0.2))
    ),
    nlminbwrap = quote(lme4::glmerControl(optimizer = "nlminbwrap", tolPwrss = 1e-10))
  ),
  glmmTMB = list(
    BFGS = quote(glmmTMB::glmmTMBControl(optimizer = stats::optim, optArgs = list(method = "BFGS")))
  )
)


# Internal: fit a mixed model with a stepwise random-effects reduction instead of
# the all-or-nothing candidate list. The full structure is fitted first. When it is
# singular or does not converge, uncorrelated components replace it, and components
# that are practically zero are removed one at a time, the smallest first. A component
# with a positive variance stays: without it, the test of its fixed effect has too
# small an error term. Returns what .fit_mixed() returns plus `steps` (one row per
# structure), the terms kept (`slopes`) and the call string of the final model.
#
# `lost` names structures that could not be estimated or did not converge, although no
# component was zero. This happens when participants differ extremely, and never in 703
# simulated data sets with usual differences. A component is then removed without evidence,
# so the tests of the final model are not valid: with ordinal outcomes, 52% of 54 such tests
# were significant without an effect.
#
# The random intercept of the cluster is the last one to be removed, when its variance
# is zero and another component stays. That does not change the model, but it does change
# the standard errors of a binary outcome: lme4 2.1-0 computes no Hessian when a variance
# is zero, and then ignores the uncertainty of the random effects. In 29 simulated data
# sets, the p-values differed by up to .03 from those of 'glmmTMB', and by less than .0001
# without this term. The order of the factor levels could decide about the Hessian. The
# likelihood of a single remaining component can also be computed by quadrature.
#
# A convergence warning can be a false alarm, and a singular fit can be a local optimum.
# The optimizers in `controls` then compete with the first one: a converged fit is
# preferred, and then the highest likelihood. This is what lme4::allFit() does, but in
# lme4 2.1-0 it does not find the data of a model that was fitted inside a function.
.fit_mixed_stepwise <- function(fun, fun_chr, outcome, predictors, cluster, data,
                                slopes, slope_interaction, interaction = TRUE, scaled = NULL,
                                extra = list(), extra_str = NULL, controls = list()) {
  re <- .re_structures(cluster, slopes,
    numeric = scaled,
    crossed = isTRUE(slope_interaction) && isTRUE(interaction) && length(slopes) > 1L
  )
  uncorrelated <- !grepl("::lmer$", fun_chr) && .few_clusters(re, data, cluster)
  steps <- list()
  attempts <- list()

  fit_with <- function(fml, args) {
    res <- tryCatch(
      do.call(.fit_eval, c(list(fun, fml, data), extra, args)),
      error = function(e) list(error = conditionMessage(e))
    )
    if (!is.null(res$error)) {
      return(res)
    }
    if (!is.null(args$nAGQ)) args$nAGQ <- .n_points(res$model)
    res$args <- args
    res$converged <- !any(grepl(.conv_pattern, res$warnings, ignore.case = TRUE)) &&
      .has_standard_errors(res$model)
    sds <- .re_sds(res$model)
    res$smallest <- sds[["smallest"]]
    res$singular <- res$smallest < .re_singular_tol
    res$extreme <- !inherits(res$model, "lmerMod") && sds[["sum"]] > .re_extreme_sd
    res$loglik <- as.numeric(stats::logLik(res$model))
    res
  }
  better <- function(new, old) {
    if (!is.null(new$error) || !is.null(old$error)) {
      return(is.null(new$error))
    }
    gain <- new$loglik - old$loglik
    new$converged > old$converged || (new$converged == old$converged &&
      (gain > 1e-4 || (gain > -1e-4 && new$singular && !old$singular)))
  }
  try_fit <- function(step, terms, kept) {
    random <- paste(terms, collapse = " + ")
    fml <- .fit_formula(outcome, predictors, cluster, interaction, random = random, scaled = scaled)
    args <- .fit_arguments(fun, random)
    res <- fit_with(fml, args)
    correlated <- identical(step, "full model") && length(kept) > 0L
    # The likelihood is flat where a variance is almost zero, so each optimizer stops
    # at another value there. A singular fit with the same likelihood decides. Correlated
    # slopes with an extreme SD are replaced in any case.
    if (!(correlated && isTRUE(res$extreme)) && (!isTRUE(res$converged) || res$smallest < 5 * .re_singular_tol)) {
      for (optimizer in names(controls)) {
        args$control <- controls[[optimizer]]
        new <- fit_with(fml, args)
        if (better(new, res)) res <- c(new, list(optimizer = optimizer))
      }
    }
    if (!is.null(res$optimizer)) step <- paste0(step, " (optimizer ", res$optimizer, ")")
    # A condition with one outcome value has no information on its own slope.
    separation <- if (correlated && is.null(res$error)) .separation(res$model)
    res$unidentified <- !is.null(separation) && is.null(attr(separation, "why"))
    res$extreme <- correlated && isTRUE(res$extreme)
    if (res$unidentified || res$extreme) res$singular <- TRUE
    res$random <- random
    res$slopes <- kept
    res$fun <- fun_chr
    res$call_str <- .call_string(fun_chr, fml, c(extra_str, .argument_string(res$args)))
    steps[[length(steps) + 1L]] <<- data.frame(
      step = step, formula = paste(deparse(fml, width.cutoff = 500L), collapse = " "),
      random = random,
      singular = if (is.null(res$error)) res$singular else NA,
      converged = if (is.null(res$error)) res$converged else NA,
      stringsAsFactors = FALSE
    )
    attempts[[length(attempts) + 1L]] <<- res
    res
  }

  removed <- function(what, fit, sd) {
    if (inherits(fit$model, "merMod")) sd <- sd * stats::sigma(fit$model)
    paste0("removed ", what, " (SD ", .fmt_num(sd, 3), ")")
  }
  keep <- re$components
  final <- NULL
  lost <- NULL
  if (!uncorrelated) {
    fit <- try_fit("full model", re$full, names(keep))
    if (is.null(fit$error) && fit$converged && !fit$singular) final <- fit
  }
  step <- "uncorrelated components"
  while (is.null(final) && length(re$components) > 0L) {
    fit <- try_fit(step, c(re$intercept, keep), names(keep))
    sds <- if (is.null(fit$error)) .re_component_sds(fit$model, keep) else NULL
    # A cluster without a variance of its own is no reason to remove a component.
    if (is.null(fit$error) && fit$converged && !any(sds < .re_singular_tol)) final <- fit
    if (!is.null(final) || length(keep) == 0L) break
    drop <- if (is.null(sds)) length(keep) else max(which(sds == min(sds)))
    if (is.null(sds) || sds[[drop]] >= .re_singular_tol) lost <- c(lost, fit$random)
    step <- if (is.null(sds)) paste("removed", names(keep)[[drop]]) else removed(names(keep)[[drop]], fit, sds[[drop]])
    keep <- keep[-drop]
  }
  if (isTRUE(final$singular) && length(keep) > 0L) {
    sd <- .re_component_sds(final$model, re$intercept)
    fit <- try_fit(removed("the intercept", final, sd), keep, names(keep))
    if (is.null(fit$error) && fit$converged && !fit$singular) final <- fit
  }

  ok <- Filter(function(a) is.null(a$error), attempts)
  if (length(ok) == 0L) {
    stop(attempts[[length(attempts)]]$error, call. = FALSE)
  }
  # No clean fit: keep the last converged one, else the last that was estimated.
  if (is.null(final)) {
    conv <- Filter(function(a) isTRUE(a$converged), ok)
    final <- if (length(conv) > 0L) conv[[length(conv)]] else ok[[length(ok)]]
  }
  first <- attempts[[1L]]
  final$dropped <- if (identical(final$random, first$random)) {
    NULL
  } else if (!is.null(first$error)) {
    "not estimable"
  } else if (first$unidentified) {
    "not identified (a condition has only one outcome value)"
  } else if (first$extreme) {
    paste("not reliable (correlated slopes with a standard deviation above", .re_extreme_sd, "on the scale of the linear predictor)")
  } else if (!isTRUE(first$converged)) {
    "not converged"
  } else {
    "singular (a variance component at or near zero, or a correlation at or near +/-1)"
  }
  final$steps <- do.call(rbind, steps)
  final$lost <- lost
  final
}


# Internal: why the tests of a mixed model for yes/no answers, ratings or counts are not
# valid, or NULL. fit_recommended() then compares one value per cluster and condition. In
# simulated yes/no data and ratings of participants who differ extremely (600 data sets for
# each of five designs, no effect), 3% to 5% of the tests of these values were significant.
.invalid_tests <- function(fit, outcome) {
  if (!fit$engine %in% c("glmer", "glmmtmb", "clmm")) {
    return(NULL)
  }
  if (!is.null(fit$lost)) {
    return(paste0(
      "It could not be estimated with the random effects `", gsub("`", "", fit$lost[[1L]], fixed = TRUE),
      "`, and its tests are not valid without them."
    ))
  }
  sd <- .extreme_sd(fit$model)
  if (!is.null(sd)) {
    paste0(
      "The SD of its random effects is ", .fmt_num(sd, 0), " on the scale of the linear predictor, so `", outcome,
      "` hardly varies within a cluster and condition. The p-values can be far too small then."
    )
  }
}


# Internal: the analysis `out` of the values of .cell_means(), which replaces a model whose
# tests are not valid. `why` is the reason.
.instead <- function(out, why, values, sink_to, verbose) {
  rec <- out$recommendation
  notes <- substring(out$methods, nchar(rec$methods_text) + 1L)
  rec$fit_call <- gsub("dplyr::ungroup(your_data)", "your_data", rec$fit_call, fixed = TRUE)
  rec$fit_call <- gsub("your_data", values$call, rec$fit_call, fixed = TRUE)
  rec$outcome_label <- values$label
  rec$methods_text <- paste(why, .recommendation_methods_text(rec))
  rec$methods_tex <- .methods_tex(rec$methods_text)
  out$recommendation <- rec
  out$warnings <- c(why, out$warnings)
  out$methods <- paste0(rec$methods_text, notes)
  out$methods_tex <- .methods_tex(out$methods)
  out$sentences <- c(out$methods_tex, out$text)
  warning(why, call. = FALSE)
  if (isTRUE(verbose)) message("Fitted: ", out$recommendation$recommendation, " -- ", out$recommendation$fit_call)
  if (!is.null(sink_to)) .write_tex(out$sentences, sink_to)
  out
}


# Internal: one value per cluster and combination of the predictors: the share of successes
# of a binary outcome, otherwise the mean. `call` is the code for the raw data. A binomial
# model takes all values except the first one as successes.
.cell_means <- function(raw, rec) {
  complete <- stats::complete.cases(as.data.frame(raw)[c(rec$outcome, rec$cluster, rec$predictors)])
  x <- raw[[rec$outcome]][complete]
  y <- .bt(rec$outcome)
  by <- .bt(c(rec$cluster, rec$predictors))
  if (identical(rec$outcome_type, "binary")) {
    values <- levels(factor(x))
    two <- length(values) == 2L
    event <- values[[if (two) 2L else 1L]]
    # The printed value of a code such as 2/3 is rounded.
    rounded <- is.numeric(x) && any(x[as.character(x) == event] != as.numeric(event))
    value <- paste(
      if (rounded) paste0("as.character(", y, ")") else y,
      if (two) "==" else "!=",
      if (is.logical(x) || (is.numeric(x) && !rounded)) event else deparse(event)
    )
    what <- paste0("share of `", rec$outcome, "` ", if (two) "= " else "other than ", event)
  } else {
    value <- if (is.numeric(x)) y else paste0("as.integer(", if (is.factor(x)) y else paste0("factor(", y, ")"), ")")
    what <- paste0("mean of `", rec$outcome, "`", if (!is.numeric(x)) " (the categories as numbers from 1)")
  }
  call <- paste0(
    "dplyr::ungroup(your_data) |> tidyr::drop_na(", paste(c(y, by), collapse = ", "), ") |> ",
    "dplyr::summarise(", y, " = mean(", value, "), .by = c(", paste(by, collapse = ", "), "))"
  )
  list(
    call = call, label = gsub("`", "", what, fixed = TRUE),
    what = paste0("the ", what, " for each combination of ", .and_list(paste0("`", c(rec$cluster, rec$predictors), "`")))
  )
}


# Internal: say that the analysis has no likelihood-ratio tests, although they were requested.
.say_no_lrt <- function(test) {
  message("`omnibus_test = \"LRT\"` applies to regression models of binary, count, ordinal and nominal outcomes. ",
          "The test is unchanged: ", test, ".")
}


# Internal: validate `equivalence_bounds` and return c(lower, upper) or NULL.
.check_equivalence_bounds <- function(b) {
  if (is.null(b)) return(NULL)
  if (!is.numeric(b) || anyNA(b) || !all(is.finite(b)) || !length(b) %in% 1:2) {
    stop("`equivalence_bounds` must be NULL, one positive number, or c(lower, upper).", call. = FALSE)
  }
  if (length(b) == 1L) {
    if (b <= 0) stop("A single equivalence bound must be positive (it means +/- delta).", call. = FALSE)
    return(c(-b, b))
  }
  if (b[[1]] >= b[[2]]) stop("`equivalence_bounds` must satisfy lower < upper.", call. = FALSE)
  b
}

# Internal: equivalence bounds as text, with at least two decimals and unrounded.
.eq_bounds_txt <- function(b) {
  txt <- vapply(b, format, character(1), nsmall = 2, digits = 15, scientific = FALSE, decimal.mark = ".")
  if (isTRUE(all.equal(b[[1]], -b[[2]]))) paste0("+/-", txt[[2]]) else paste0("[", txt[[1]], ", ", txt[[2]], "]")
}

# Internal: equivalence bounds are in raw outcome units, so they need a
# continuous outcome analysed on that scale.
.check_equivalence_supported <- function(fit, rec, b) {
  ok_engines <- c("lm", "lmer", "afex", "afex_rm", "anova3", "lm_hc3", "aov", "htest")
  if (!identical(rec$outcome_type, "continuous") || !fit$engine %in% ok_engines ||
      identical(fit$fun, "stats::kruskal.test")) {
    stop(
      "`equivalence_bounds` are in raw outcome units and are supported for continuous outcomes ",
      "analysed with linear models, Welch's test or the Wilcoxon test, not for the ", rec$recommendation,
      ". Use selection = \"prespecified\" (the default) for a continuous outcome.",
      call. = FALSE
    )
  }
  asym <- !isTRUE(all.equal(b[[1]], -b[[2]]))
  if (asym && !identical(fit$engine, "htest")) {
    stop(
      "emmeans::test(side = \"equivalence\") accepts one symmetric delta only; asymmetric ",
      "`equivalence_bounds` are supported for the Welch and Wilcoxon routes (TOSTER).",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

# Internal: TOST for each emmeans contrast family, with the contrasts' adjustment.
# emmeans replaces Tukey and Scheffe adjustments by Sidak for these one-sided tests,
# so `adjust` is read from its message. The rows are those of `con` (the `$contrasts`
# table), in the same order.
.equivalence_emmeans <- function(cgrids, con, b, adjust) {
  rows <- lapply(names(cgrids), function(key) {
    sm <- emmeans::test(cgrids[[key]], delta = b[[2]], side = "equivalence", adjust = adjust)
    msg <- grep("^P value adjustment: ", attr(sm, "mesg"), value = TRUE)
    if (length(msg)) adjust <- sub("^P value adjustment: (\\S+) .*$", "\\1", msg[[1]])
    tt <- as.data.frame(sm)
    tab <- con[con$term == key, , drop = FALSE]
    stopifnot(isTRUE(all.equal(tt$estimate, tab$estimate)))
    data.frame(
      tab[c("term", "by", "contrast", "level1", "level2")],
      estimate = tt$estimate, SE = tt$SE, df = tt$df,
      lower = b[[1]], upper = b[[2]], p.value = tt$p.value, adjust = adjust,
      method = "emmeans TOST", stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  # 'emmeans' replaces e.g. Tukey by Sidak here. It reports this only for families
  # with several contrasts, and one contrast has the same p-value with both.
  several <- out$term[duplicated(out$term)]
  if (length(several) > 0L) out$adjust <- out$adjust[match(several[[1L]], out$term)]
  out
}

# Internal: TOSTER for a Welch (t_TOST) or Wilcoxon (wilcox_TOST) route, one test
# per pair of groups. With three or more groups (Welch's ANOVA) the rows are
# those of the pairwise Welch t-tests in `con` and take their correction.
.equivalence_toster <- function(fit, rec, data, con, b, alpha) {
  rlang::check_installed("TOSTER", reason = "to test equivalence of independent groups.")
  pred <- rec$predictors[[1]]
  d <- data[stats::complete.cases(data[c(rec$outcome, pred)]), , drop = FALSE]
  d[[pred]] <- droplevels(as.factor(d[[pred]]))
  if (is.null(con) && nlevels(d[[pred]]) != 2L) return(NULL)
  f <- stats::as.formula(paste(.bt(rec$outcome), "~", .bt(pred)))
  wil <- identical(fit$fun, "stats::wilcox.test")
  if (!wil) d <- .vary_constant_cells(d, rec$outcome, pred)$data
  out <- do.call(rbind, utils::combn(levels(d[[pred]]), 2L, simplify = FALSE, FUN = function(lv) {
    dp <- droplevels(d[d[[pred]] %in% lv, , drop = FALSE])
    res <- tryCatch(
      if (wil) {
        TOSTER::wilcox_TOST(f, data = dp, eqb = b, alpha = alpha)
      } else {
        TOSTER::t_TOST(f, data = dp, eqb = b, var.equal = FALSE, paired = FALSE, alpha = alpha)
      },
      error = function(e) {
        warning(
          "The equivalence of ", lv[[1]], " and ", lv[[2]], " could not be tested: ",
          conditionMessage(e), call. = FALSE
        )
        list(effsize = data.frame(estimate = NA_real_), TOST = data.frame(p.value = NA_real_))
      }
    )
    tt <- res$TOST
    data.frame(
      term = pred, by = NA_character_, contrast = paste(lv[[1]], "-", lv[[2]]),
      level1 = lv[[1]], level2 = lv[[2]],
      estimate = unname(res$effsize$estimate[[1]]), SE = if ("SE" %in% names(tt)) tt$SE[[1]] else NA_real_,
      df = if ("df" %in% names(tt)) tt$df[[1]] else NA_real_,
      lower = b[[1]], upper = b[[2]], p.value = if (nrow(tt) > 1L) max(tt$p.value[-1]) else NA_real_, adjust = "none",
      method = if (wil) "TOSTER::wilcox_TOST" else "TOSTER::t_TOST (Welch)", stringsAsFactors = FALSE
    )
  }))
  if (!is.null(con)) {
    out$adjust <- con$adjust
    out$p.value <- stats::p.adjust(out$p.value, method = con$adjust[[1]])
  }
  out
}

# Internal: one sentence per non-significant contrast (or per equivalence row
# when there is no contrast table) stating whether equivalence was shown. `eq`
# has the rows of `con`; a contrast without a p-value gets no sentence.
.equivalence_sentences <- function(eq, con, outcome, alpha, b) {
  if (!is.null(con)) {
    eq$averaged <- con$averaged
    eq <- eq[which(is.na(con$note) & con$p.value >= alpha), , drop = FALSE]
  }
  eq <- eq[!is.na(eq$p.value), , drop = FALSE]
  if (nrow(eq) == 0L) return(character(0))
  vapply(seq_len(nrow(eq)), function(i) {
    r <- eq[i, ]
    contrast <- .contrast_tex(r)
    padj <- if (.adjustment_is_none(r$adjust)) c("p", "pminor") else c("padj", "padjminor")
    paste0(
      "An equivalence test (TOST, bounds ", .eq_bounds_txt(c(r$lower, r$upper)), " in the units of ",
      latex_escape(outcome), ") of the contrast ", contrast, .contrast_at(r),
      if (r$p.value < alpha) " showed equivalence" else " did not show equivalence",
      " (", .fmt_p_macro(r$p.value, padj[[1]], padj[[2]]),
      if (.adjustment_is_none(r$adjust)) "" else paste0(", ", .adjust_label(r$adjust), "-adjusted"), ")."
    )
  }, character(1))
}


# Internal: the methods sentence for the steps of a stepwise random-effects
# reduction. `residual`: does the model have a residual standard deviation?
# `separated`: does a condition have only one outcome value?
.re_steps_text <- function(steps, residual = TRUE, separated = FALSE) {
  status <- ifelse(is.na(steps$converged), "could not be estimated",
    ifelse(!steps$converged, "did not converge",
      ifelse(steps$singular, "was singular", "converged without a singular fit")
    )
  )
  paste0(
    "The random-effects structure was reduced stepwise (Bates et al., 2015; Scandola & Tidoni, 2024; ",
    "singular: a component with a standard deviation below ",
    if (residual) {
      paste0(100 * .re_singular_tol, "% of the residual one")
    } else {
      paste0(.fmt_num(.re_singular_tol), " on the scale of the linear predictor, or correlated slopes with one above ", .re_extreme_sd)
    },
    if (separated) ", or correlated slopes that include a condition with only one outcome value",
    "): ",
    paste0(gsub("`", "", steps$step), ", `", gsub("`", "", steps$random), "` ", status, collapse = "; "), "."
  )
}


# Internal: the call that was run, as a string with the data argument shown as
# `your_data`, e.g. "stats::glm(hit ~ cond, family = binomial, data = your_data)".
.call_string <- function(fun, formula, extra = NULL) {
  paste0(
    fun, "(", paste(deparse(formula, width.cutoff = 500L), collapse = " "),
    if (length(extra)) paste0(", ", paste(extra, collapse = ", ")) else "",
    ", data = your_data)"
  )
}


# Internal: further arguments of a fit for .call_string(), without those that are NULL.
.argument_string <- function(args) {
  args <- Filter(Negate(is.null), args)
  vapply(names(args), function(a) {
    paste(a, "=", paste(deparse(args[[a]], width.cutoff = 500L), collapse = " "))
  }, character(1), USE.NAMES = FALSE)
}


# Internal: names that emmeans uses for the columns of its tables, and names that
# ARTool, emmeans and the ANOVA tables use themselves. A factor with such a name would
# be mistaken for the statistic, the weights or the residuals.
.reserved_names <- c(
  ".y", "Error", ".wgt.", "Residuals", ".n", ".share",
  "contrast", "emmean", "estimate", "odds.ratio", "ratio", "difference", "SE", "df", "null",
  "t.ratio", "z.ratio", "p.value", "lower.CL", "upper.CL", "asymp.LCL", "asymp.UCL"
)


# Internal: syntactic names for the columns whose names the model packages cannot
# handle, as c(`Time (s)` = "Time_s_"); empty when there are none. emmeans reads
# `Time (s)` as a function call and insight splits `P ID` at the space, so that a
# test or a variance was wrong or missing. It also takes the function in `scale(x)`
# for a column with this name, and a column `pi` for the number. A new name ends with
# "_" and does not occur in the data, so that .restore_names() can find it in any text.
.safe_names <- function(data, vars) {
  vars <- unique(vars)
  need <- vars[make.names(vars) != vars | vars %in% c(.reserved_names, "scale", "pi")]
  taken <- c(names(data), unlist(lapply(data[vars], function(v) if (!is.numeric(v)) unique(as.character(v)))))
  map <- character(0)
  for (v in need) {
    new <- paste0(sub("_+$", "", gsub("[^[:alnum:]]+", "_", make.names(v))), "_")
    while (any(grepl(new, c(taken, map), fixed = TRUE))) new <- paste0(new, "_")
    map[[v]] <- new
  }
  map
}


# Internal: put the names of the data back into `x`, a character vector with names
# from .safe_names(). `style` is "text" for tables and running text, "code" for calls,
# formulas and messages, where a non-syntactic name needs backticks, or "tex".
.restore_names <- function(x, map, style = "text") {
  counted <- identical(style, "code") & grepl("dplyr::count(", x, fixed = TRUE)
  if (any(counted)) {
    x[counted] <- .restore_counted(x[counted], map)
    x[!counted] <- .restore_names(x[!counted], map, style)
    return(x)
  }
  for (new in map[order(nchar(map), decreasing = TRUE)]) {
    old <- names(map)[match(new, map)]
    if (identical(style, "code")) {
      for (q in c("`", "\"")) x <- gsub(paste0(q, new, q), paste0(q, old, q), x, fixed = TRUE)
      old <- .bt(old)
    } else if (identical(style, "tex")) {
      new <- latex_escape(new)
      old <- latex_escape(old)
    }
    x <- gsub(new, old, x, fixed = TRUE)
  }
  if (identical(style, "code")) .rename_in_call(x, map) else x
}


# Internal: these functions stop at a name such as `P ID`. Their printed calls in `x` get
# the names of `map`, from .safe_names(), and rename the columns.
.rename_in_call <- function(x, map) {
  map <- map[make.names(names(map)) != names(map)]
  i <- grepl("(afex::aov_car|ARTool::art|glmmTMB::glmmTMB|nparLD::nparLD)\\(.*your_data", x)
  if (length(map) == 0L || !any(i)) {
    return(x)
  }
  for (old in names(map)) {
    x[i] <- gsub(.bt(old), map[[old]], x[i], fixed = TRUE)
    x[i] <- gsub(paste0("\"", old, "\""), paste0("\"", map[[old]], "\""), x[i], fixed = TRUE)
  }
  columns <- paste(map, "=", .bt(names(map)), collapse = ", ")
  x[i] <- sub("your_data", paste0("dplyr::rename(your_data, ", columns, ")"), x[i], fixed = TRUE)
  x
}


# Internal: .restore_names() for the call of a .nominal_mixed(). The columns get their
# new names in mutate(), and the model keeps these names, because
# Matrix::sparse.model.matrix() (1.7-8) stops at a non-syntactic name of a factor.
.restore_counted <- function(call, map) {
  start <- regexpr("dplyr::mutate(", call, fixed = TRUE)
  before <- .restore_names(substr(call, 1L, start - 1L), map, "code")
  call <- substring(call, start)
  for (new in map) {
    old <- gsub("\\", "\\\\", .bt(names(map)[match(new, map)]), fixed = TRUE)
    call <- gsub(paste0("(factor|scale)\\(", new, "\\)"), paste0("\\1(", old, ")"), call)
  }
  paste0(before, call)
}


# Internal: evaluate `expr`, a fit_recommended() call on renamed columns, and return
# its result, messages, warnings and errors with the names of the data.
.with_data_names <- function(expr, map) {
  text <- function(cond) .restore_names(conditionMessage(cond), map, "code")
  fit <- tryCatch(
    withCallingHandlers(expr,
      message = function(m) {
        message(text(m), appendLF = FALSE)
        invokeRestart("muffleMessage")
      },
      warning = function(w) {
        warning(text(w), call. = FALSE)
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) if (identical(text(e), conditionMessage(e))) stop(e) else stop(text(e), call. = FALSE)
  )
  walk <- function(x, key) {
    if (is.character(x)) {
      code <- key %in% c("fit_call", "formula", "warnings") | grepl("^\\(.* \\| ", x)
      x[code] <- .restore_names(x[code], map, "code")
      x[!code] <- .restore_names(x[!code], map, if (identical(key, "text")) "tex" else "text")
    } else if (is.list(x)) {
      x[] <- Map(walk, x, if (is.null(names(x))) "" else names(x))
      if (is.character(attr(x, "row.names"))) rownames(x) <- .restore_names(rownames(x), map)
    }
    if (!is.null(names(x))) names(x) <- .restore_names(names(x), map)
    x
  }
  keep <- c("model", "emmeans", "formula")
  fit[setdiff(names(fit), keep)] <- walk(unclass(fit)[setdiff(names(fit), keep)], "")
  if (length(fit$emmeans)) names(fit$emmeans) <- .restore_names(names(fit$emmeans), map)
  # The grids show the names of the data, except those that emmeans needs itself.
  shown <- map[!names(map) %in% .reserved_names]
  fit$emmeans <- lapply(fit$emmeans, function(em) {
    if (inherits(em, "emmGrid")) .relabel_grid(em, em@levels, shown) else em
  })
  if (!is.null(fit$formula)) {
    fit$formula <- stats::as.formula(
      .restore_names(paste(deparse(fit$formula, width.cutoff = 500L), collapse = " "), map, "code"),
      env = globalenv()
    )
  }
  fit$recommendation$methods_tex <- .methods_tex(fit$recommendation$methods_text)
  fit$methods_tex <- .methods_tex(fit$methods)
  fit$sentences <- c(fit$methods_tex, fit$text)
  fit
}


# Internal: a standard omnibus table (term, df1, df2, statistic, stat_name, p)
# from an ANOVA table of aov, afex, car::Anova or ARTool.
.anova_rows <- function(tab) {
  tab <- as.data.frame(tab)
  terms <- if ("Term" %in% names(tab)) as.character(tab$Term) else trimws(rownames(tab))
  fcol <- intersect(c("F value", "F"), names(tab))
  df1col <- intersect(c("num Df", "NumDF", "Df"), names(tab))
  if (length(fcol) == 0 || length(df1col) == 0 || !"Pr(>F)" %in% names(tab)) {
    return(NULL)
  }
  fcol <- fcol[[1]]
  df1col <- df1col[[1]]
  df2 <- if ("den Df" %in% names(tab)) {
    tab[["den Df"]]
  } else if ("Df.res" %in% names(tab)) {
    tab[["Df.res"]]
  } else if ("DenDF" %in% names(tab)) {
    tab[["DenDF"]]
  } else if (any(terms == "Residuals")) {
    rep(tab[terms == "Residuals", df1col][[1]], nrow(tab))
  } else {
    rep(NA_real_, nrow(tab))
  }
  keep <- !(terms %in% c("(Intercept)", "Residuals")) & !is.na(tab[["Pr(>F)"]])
  out <- data.frame(
    term = gsub("`", "", terms[keep]), df1 = tab[[df1col]][keep], df2 = df2[keep],
    statistic = tab[[fcol]][keep], stat_name = "F", p = tab[["Pr(>F)"]][keep],
    method = "F", stringsAsFactors = FALSE
  )
  out
}


# Internal: check the proportional-odds assumption of a cumulative link model.
# For a CLMM the fixed-effects counterpart (ordinal::clm, same fixed part and
# data) is fitted, because ordinal::nominal_test() and scale_test() exist only
# for clm. Returns list(note, violated, nominal, scale). `violated` is NA when no
# test was significant and at least one could not be computed.
.po_check <- function(data, outcome, predictors, interaction, cluster = NULL, alpha = 0.05) {
  if (!requireNamespace("ordinal", quietly = TRUE) || length(predictors) == 0L) {
    return(NULL)
  }
  # The formulas of nominal and scale effects of 'ordinal' (2026.7-26) cannot have
  # names with a space, so the model has the names x1, x2, etc.
  x <- paste0("x", seq_along(predictors))
  numeric <- vapply(data[predictors], is.numeric, logical(1))
  d <- stats::setNames(data[c(outcome, predictors)], c("y", x))
  fml <- .fit_formula("y", x, NULL, interaction = interaction, scaled = x[numeric])
  # nominal_test()/scale_test() refit via update(), which re-evaluates the
  # call: the data go into it as a value, not as a name that may not resolve.
  m <- suppressWarnings(do.call(ordinal::clm, list(formula = fml, data = d)))
  # The predictors of each term
  vars <- strsplit(.unscaled_terms(attr(m$terms, "term.labels")), ":", fixed = TRUE)
  vars <- lapply(vars, function(v) predictors[match(v, x)])
  run <- function(fun) {
    tab <- suppressWarnings(as.data.frame(fun(m)))[-1L, , drop = FALSE]
    rownames(tab) <- vapply(vars, paste, character(1), collapse = ":")
    tab
  }
  # With a rating that nobody gave in one condition, the thresholds of this
  # condition have no finite estimate, and the test is not computed.
  unused <- vapply(vars, function(v) !any(numeric[v]) && any(table(data[c(outcome, v)]) == 0L), logical(1))
  describe <- function(tab, effect) {
    p <- tab[["Pr(>Chi)"]]
    term <- paste0("`", rownames(tab), "`")
    say <- function(i, verdict, detail = "") {
      if (length(i) > 0L) paste0(" The test of ", effect, " ", verdict, " for ", .and_list(term[i]), detail, ".")
    }
    bad <- which(p < alpha)
    good <- which(p >= alpha)
    none <- which(is.na(p))
    smallest <- function(i) {
      if (length(i) > 0L) paste0(" (", if (length(i) > 1L) "smallest ", .fmt_p_text(min(p[i])), ")")
    }
    paste0(c(
      if (length(bad) > 0L) paste0(" There was evidence of ", effect, " for ", .and_list(
        paste0(term[bad], " (", vapply(p[bad], .fmt_p_text, character(1)), ")")), "."
      ),
      say(good, "was not significant", smallest(good)),
      say(none, "could not be computed", if (all(unused[none])) {
        paste0(", because not every category of `", outcome, "` occurs in every condition")
      })
    ), collapse = "")
  }
  tests <- list(nominal = run(ordinal::nominal_test), scale = run(ordinal::scale_test))
  p <- unlist(lapply(tests, `[[`, "Pr(>Chi)"))
  # The arguments of the more general model, e.g. `nominal = ~ a * b, scale = ~ c`.
  args <- unlist(lapply(names(tests), function(arg) {
    bad <- vars[which(tests[[arg]][["Pr(>Chi)"]] < alpha)]
    if (length(bad) > 0L) {
      paste0("`", arg, " = ~ ", paste(vapply(bad, function(v) paste(.bt(v), collapse = " * "), ""), collapse = " + "), "`")
    }
  }))
  list(
    note = paste0(
      "The proportional-odds assumption was checked on the fixed-effects cumulative link model ",
      "(`ordinal::nominal_test()` for non-proportional odds and `ordinal::scale_test()` for scale effects).",
      describe(tests$nominal, "non-proportional odds"), describe(tests$scale, "scale effects"),
      if (length(args) > 0L) paste0(
        " The proportional-odds model may misdescribe these data. Consider ",
        if (is.null(cluster)) {
          paste0("a model that allows for these effects (`ordinal::clm()` with ", .and_list(args), ").")
        } else {
          "a rank-based analysis (nparLD)." # ordinal::clmm2() is not reliable, see .refuse_clmm2()
        }
      )
    ),
    violated = if (any(p < alpha, na.rm = TRUE)) TRUE else if (anyNA(p)) NA else FALSE,
    nominal = tests$nominal, scale = tests$scale
  )
}


# Internal: validate a significance level.
.check_alpha <- function(alpha) {
  if (!is.numeric(alpha) || length(alpha) != 1L || is.na(alpha) || alpha <= 0 || alpha >= 1) {
    stop("`alpha` must be a single number between 0 and 1.", call. = FALSE)
  }
  invisible(alpha)
}


# Internal: label the test method of an omnibus table (NULL passes through).
.tag_method <- function(omni, method) {
  if (!is.null(omni)) omni$method <- method
  omni
}


# Internal: names of the levels of the within factors for 'afex', which turns them into column
# names of the wide data, joined with "_": "3 m" becomes "X3.m", and levels with an underscore can
# collide. A level with the name of the participant column or a between-subjects factor
# (`others`), e.g. a condition "ar" and a factor `ar`, gives wrong tests without a message, so
# all levels get a prefix then. Returns the original levels, named by the new ones, per factor.
.afex_levels <- function(data, within, others) {
  prefix <- ""
  repeat {
    map <- lapply(stats::setNames(within, within), function(v) {
      lev <- levels(droplevels(as.factor(data[[v]])))
      stats::setNames(lev, make.names(paste0(prefix, gsub("_", ".", lev, fixed = TRUE)), unique = TRUE))
    })
    if (length(.afex_clash(lapply(map, names), others)) == 0L) {
      return(map)
    }
    prefix <- paste0(prefix, "L")
  }
}

# Internal: the columns of the wide data of 'afex', and the variables with such a name.
.afex_columns <- function(levels) {
  do.call(paste, c(expand.grid(levels), sep = "_"))
}
.afex_clash <- function(levels, others) {
  intersect(others, .afex_columns(levels))
}


# Internal: the Greenhouse-Geisser epsilon of a within-subjects term, from its error matrix and
# the contrasts `P` between the conditions. The formula needs no inverse of the error matrix.
.gg_epsilon <- function(SSPE, P) {
  U <- solve(crossprod(P), SSPE)
  sum(diag(U))^2 / (ncol(P) * sum(U * t(U)))
}


# Internal: the ANOVA table of an 'afex' model in which each within-subjects term has the
# Greenhouse-Geisser correction, and the epsilon of each term. 'afex' leaves the correction
# out without a message when the error matrix of a term is singular (`left_out`), e.g. for the
# interaction of 4 x 4 conditions with 8 participants, or when two conditions have the same
# value for each participant.
.gg_table <- function(model) {
  tab <- model$anova_table
  terms <- rownames(tab)
  epsilon <- vapply(terms, function(term) {
    P <- model$Anova$P[[term]]
    if (ncol(P) < 2L) NA_real_ else .gg_epsilon(model$Anova$SSPE[[term]], P)
  }, numeric(1))
  left_out <- !is.na(epsilon) & model$Anova$singular[terms] %in% TRUE
  for (i in which(left_out)) {
    tab[i, c("num Df", "den Df")] <- tab[i, c("num Df", "den Df")] * epsilon[[i]]
    tab[i, "MSE"] <- tab[i, "MSE"] / epsilon[[i]]
    tab[i, "Pr(>F)"] <- stats::pf(tab[i, "F"], tab[i, "num Df"], tab[i, "den Df"], lower.tail = FALSE)
  }
  list(table = tab, epsilon = epsilon, left_out = terms[left_out])
}


# Internal: add the generalized eta squared of a repeated-measures ANOVA to its
# omnibus table, with a two-sided 95% CI (columns ges, ges_low, ges_high for
# .omnibus_sentences()). `ges` are the values of afex. The interval is the one of
# effectsize::eta_squared(generalized = TRUE), which cannot be used itself: version
# 1.0.3 assigns the terms to their error strata by words in their names, so that the
# estimates are wrong for factors such as `ui.type` and `type`.
.add_ges <- function(omni, ges) {
  uncorrected <- ifelse(is.na(omni$epsilon), 1, omni$epsilon)
  df1 <- omni$df1 / uncorrected
  df2 <- omni$df2 / uncorrected
  lim <- effectsize::F_to_eta2((ges / df1) / ((1 - ges) / df2), df1, df2, alternative = "two.sided")
  omni$ges <- ges
  omni$ges_low <- lim$CI_low
  omni$ges_high <- lim$CI_high
  omni
}


# Internal: ", $label$ = est, 95\% CI: [low, high]" for an effect size.
.es_clause <- function(label, est, low = NA_real_, high = NA_real_) {
  if (length(est) != 1L || is.na(est)) {
    return("")
  }
  out <- paste0(", $", label, "$ = ", .fmt_bounded(est))
  if (!anyNA(c(low, high))) {
    out <- paste0(out, ", 95\\% CI: [", .fmt_bounded(low), ", ", .fmt_bounded(high), "]")
  }
  out
}


# Internal: preserve classical tests in the same table shape as model tests.
.htest_rows <- function(model, predictors) {
  stat <- names(model$statistic)[[1L]]
  df <- as.numeric(model$parameter)
  data.frame(
    term = paste(predictors, collapse = ":"),
    df1 = if (length(df)) df[[1L]] else NA_real_,
    df2 = if (length(df) > 1L) df[[2L]] else NA_real_,
    statistic = unname(model$statistic[[1L]]),
    stat_name = if (grepl("chi|\\^2|squared", stat, ignore.case = TRUE)) "chisq" else stat,
    p = model$p.value, method = model$method, stringsAsFactors = FALSE
  )
}


.htest_sentence <- function(model, outcome, predictors, data, alpha = 0.05) {
  tab <- .htest_rows(model, predictors)
  test <- if (grepl("Mantel", tab$method, fixed = TRUE)) {
    "The generalized Cochran--Mantel--Haenszel test"
  } else if (grepl("Permutation", tab$method, fixed = TRUE)) {
    "The permutation test"
  } else if (identical(tab$stat_name, "F")) {
    "Welch's test"
  } else if (identical(tab$stat_name, "chisq")) {
    "The Kruskal--Wallis test"
  } else {
    "The Wilcoxon rank-sum test"
  }
  stat <- if (identical(tab$stat_name, "F")) {
    paste0("\\F{", .fmt_df(tab$df1), "}{", .fmt_df(tab$df2), "}{", .fmt_num(tab$statistic), "}")
  } else if (identical(tab$stat_name, "chisq")) {
    paste0("$\\chi^2(", .fmt_df(tab$df1), ") = ", .fmt_num(tab$statistic), "$")
  } else {
    paste0("$W = ", .fmt_num(tab$statistic), "$")
  }
  paste0(
    test, " of ", latex_escape(outcome), " across ", latex_escape(predictors[[1L]]),
    if (is.na(tab$p)) " could not be assessed" else if (tab$p < alpha) " was significant" else " was not significant",
    " (", stat, ", ", if (grepl("Mantel|Permutation", tab$method)) "permutation ",
    if (is.na(tab$p)) "$p$ = NA" else .fmt_p_macro(tab$p),
    .htest_effect_size(tab, outcome, predictors, data), ")."
  )
}


# Internal: effect size clause of a classical test, with a two-sided 95% CI:
# omega squared from the Welch F (approximate), rank epsilon squared
# (Kruskal-Wallis; the CI is a percentile bootstrap, seeded here) and the
# rank-biserial correlation (Wilcoxon).
.htest_effect_size <- function(tab, outcome, predictors, data) {
  if (grepl("Mantel|Permutation", tab$method)) {
    return("")
  }
  tryCatch(
    {
      if (identical(tab$stat_name, "F")) {
        lim <- .omega2_ci(tab$statistic, tab$df1, tab$df2, n = nrow(data))
        return(sub(", \\$", ", approximate $", .es_clause(
          "\\omega^{2}", .omega2(tab$statistic, tab$df1, nrow(data)), lim[[1]], lim[[2]]
        )))
      }
      d <- data.frame(y = data[[outcome]], g = droplevels(as.factor(data[[predictors[[1L]]]])))
      if (identical(tab$stat_name, "chisq")) {
        run <- function() {
          effectsize::rank_epsilon_squared(y ~ g, data = d, ci = 0.95, alternative = "two.sided", verbose = FALSE)
        }
        es <- as.data.frame(if (requireNamespace("withr", quietly = TRUE)) withr::with_seed(1L, run()) else run())
        .es_clause("\\epsilon^{2}_{ordinal}", es$rank_epsilon_squared, es$CI_low, es$CI_high)
      } else {
        es <- as.data.frame(effectsize::rank_biserial(y ~ g, data = d, ci = 0.95, verbose = FALSE))
        lim <- .rb_limits(es$r_rank_biserial, es$CI_low, es$CI_high)
        .es_clause("r_{rb}", es$r_rank_biserial, lim[[1L]], lim[[2L]])
      }
    },
    error = function(e) ""
  )
}


# Internal: ARTool's alignment check (summary.art() prints and checks).
.art_alignment_check <- function(model) {
  utils::capture.output(summary(model))
  invisible(NULL)
}


# Internal: a warning about a missing result. .fit_contrasts() passes it on, but no other
# warnings, which are those of 'emmeans'.
.result_warning <- function(...) {
  warning(warningCondition(paste0(...), class = "colleyRstats_result"))
}


# Internal: the data with a tiny variance in the cells of `factors` in which all
# values of the outcome are equal, e.g. because nobody made an error there. Tests for
# unequal variances have a limit when the variance of a cell goes to zero. For two
# groups it is the result of stats::t.test(). But stats::oneway.test() returns NaN and
# car::hccm() stops when it is zero. $cells has the names of the changed cells, $rows
# their rows, and $call the code for the data.
.vary_constant_cells <- function(data, outcome, factors) {
  y <- data[[outcome]]
  cell <- interaction(lapply(data[factors], as.character), drop = TRUE, sep = "\r")
  label <- function(cells) {
    rows <- data[match(cells, cell), factors, drop = FALSE]
    apply(rows, 1L, function(v) paste0("`", factors, "` = ", v, collapse = " and "))
  }
  n <- table(cell)
  if (any(n == 1L)) {
    single <- label(names(n)[n == 1L])
    stop(
      "There is only one observation with ", single[[1L]],
      if (length(single) > 1L) paste0(" (and in ", length(single) - 1L, " other groups)"),
      ". A test that allows unequal variances needs at least two observations in every group. ",
      if (length(factors) > 1L) "Use `interaction = FALSE` to test the main effects only." else "Leave this group out.",
      call. = FALSE
    )
  }
  constant <- tapply(y, cell, function(v) min(v) == max(v))
  cells <- names(constant)[constant]
  i <- cell %in% cells
  call <- "your_data"
  if (length(cells) > 0L) {
    sd <- signif(min(tapply(y, cell, stats::sd)[!constant]) / 1000, 3)
    pattern <- stats::ave(seq_along(y), cell, FUN = function(i) as.vector(scale(seq_along(i) %% 2)))
    data[[outcome]] <- as.numeric(y)
    data[[outcome]][i] <- y[i] + sd * pattern[i]
    v <- .bt(outcome)
    call <- paste0(
      "your_data |> dplyr::mutate(", v, " = ", v, " + if (dplyr::n_distinct(", v, ") == 1) ", deparse(sd),
      " * c(scale(dplyr::row_number() %% 2)) else 0, .by = c(", paste(.bt(factors), collapse = ", "), "))"
    )
  }
  list(data = data, cells = unname(label(cells)), rows = i, values = length(unique(y[i])), call = call)
}


# Internal: the note on the cells that .vary_constant_cells() changed; `where` names them.
.constant_note <- function(where) {
  if (length(where) > 0L) {
    paste0(
      "All values ", where, " are equal. The test is not defined for a variance of zero, so it was ",
      "computed with a tiny variance there (SD = 1/1000 of the smallest other SD)."
    )
  }
}


# Internal: does the hypothesis `L` (rows) about the coefficients of a linear model have no
# HC3 test? This is so when a part of it compares only cells without variance (`constant`:
# their rows) and their values differ. The tiny variance of .vary_constant_cells() would
# decide about the result then.
.no_hc3_test <- function(model, constant, L) {
  X <- stats::model.matrix(model)
  e <- ifelse(constant, 0, stats::residuals(model) / (1 - stats::hatvalues(model)))
  bread <- solve(crossprod(X))
  V <- bread %*% crossprod(X * e) %*% bread
  s <- eigen(L %*% V %*% t(L), symmetric = TRUE)
  zero <- s$values < 1e-10 * max(diag(V)) * max(rowSums(L^2))
  part <- crossprod(s$vectors[, zero, drop = FALSE], L %*% stats::coef(model))
  any(abs(part) > 1e-6 * stats::sd(stats::model.response(stats::model.frame(model))))
}


# Internal: a model with interactions needs observations in every combination of the
# factor levels. Otherwise its Type III main effects are not defined, and the
# fitting functions drop a coefficient without a word or stop with "aliased
# coefficients".
.check_cells <- function(data, factors, rank_based = FALSE) {
  if (length(factors) < 2L) {
    return(invisible())
  }
  n <- table(lapply(data[factors], function(v) droplevels(as.factor(v))))
  empty <- which(n == 0L, arr.ind = TRUE)
  others <- nrow(empty) - 1L
  if (others < 0L) {
    return(invisible())
  }
  stop(
    "There are no observations with ",
    paste0("`", factors, "` = ", mapply(`[[`, dimnames(n), empty[1L, ]), collapse = " and "),
    if (others > 0L) paste0(" (and in ", others, " other combination", if (others > 1L) "s", ")"),
    ", so the main effects are not defined in a model with interactions. Use ",
    "`interaction = FALSE`", if (rank_based) " with `selection = \"prespecified\"`",
    " to test the main effects only, or compare the observed ",
    "combinations as the levels of one predictor: `interaction(", paste(.bt(factors), collapse = ", "),
    ", drop = TRUE)`.",
    call. = FALSE
  )
}


# Internal: the checks of the fixed effects before a model is fitted.
.check_fixed_effects <- function(rec, data, interaction) {
  if (length(rec$predictors) == 0L) {
    return(invisible())
  }
  numeric <- rec$predictors[vapply(data[rec$predictors], is.numeric, logical(1))]
  fml <- .fit_formula(rec$outcome, rec$predictors, NULL, interaction = interaction, scaled = numeric)
  # Unused levels and stored contrasts have no influence on the fitted models.
  X <- stats::model.matrix(fml, droplevels(data))
  .check_rank(X, stats::terms(fml))
  if (identical(rec$family, "gaussian")) .check_error_variance(rec, data, X)
}


# Internal: each effect needs its own information. When a column of the model matrix
# `X` follows from other columns (`age` and `birth_year`, a condition and its numeric
# code), the fitting functions drop it, and a term loses its test or a part of it.
.check_rank <- function(X, model_terms) {
  q <- qr(X)
  if (q$rank == ncol(X)) {
    return(invisible())
  }
  kept <- q$pivot[seq_len(q$rank)]
  extra <- q$pivot[-seq_len(q$rank)]
  size <- sqrt(colSums(X^2))
  share <- abs(as.matrix(qr.coef(q, X[, extra, drop = FALSE]))[kept, , drop = FALSE]) * size[kept]
  used <- c(extra, kept[rowSums(share > 1e-6 * rep(size[extra], each = length(kept))) > 0])
  term <- attr(X, "assign")
  terms <- .unscaled_terms(attr(model_terms, "term.labels"))[sort(setdiff(term[used], 0L))]
  main <- X[, c(0L, attr(model_terms, "order"))[term + 1L] < 2L, drop = FALSE]
  stop(
    "The effects of ", .and_list(paste0("`", terms, "`")), " cannot be separated, because one of them ",
    "follows from the other", if (length(terms) > 2L) "s", " in these data. ",
    if (ncol(main) < ncol(X) && qr(main)$rank == ncol(main)) {
      "Use `interaction = FALSE`, or leave one of these variables out of `predictors`."
    } else {
      "Leave one of them out of `predictors`."
    },
    call. = FALSE
  )
}


# Internal: a model of a continuous outcome needs error variance. Without it, its
# tests divide by zero: 'lmerTest' gave p = 1 for two conditions in which every
# participant had the values 0 and 1. `X` is the matrix of the fixed effects.
.check_error_variance <- function(rec, data, X) {
  y <- data[[rec$outcome]] - mean(data[[rec$outcome]])
  size <- max(abs(y))
  sources <- paste0("`", rec$predictors, "`")
  if (isTRUE(rec$clustered)) {
    # The deviations from the cluster means are what a term for the clusters leaves.
    centred <- function(v) v - stats::ave(v, data[[rec$cluster]])
    X <- apply(X, 2L, centred)
    y <- centred(y)
    sources <- c(sources, paste0("the mean of each `", rec$cluster, "`"))
  }
  if (max(abs(stats::lm.fit(X, y)$residuals)) < 1e-8 * size) {
    stop(
      .and_list(sources), if (length(sources) > 1L) " explain" else " explains", " every value of `",
      rec$outcome, "` exactly. There is no error variance, so no test is defined.",
      call. = FALSE
    )
  }
}


# Internal: fit the model a recommendation names. Returns the fitted object
# plus the engine that produced it, the function actually called, the call as
# a string, and -- for mixed models -- the random-effects structure that was
# kept and why a richer one was dropped.
.fit_dispatch <- function(rec, data, interaction = TRUE, verbose = TRUE, re_reduction = "stepwise") {
  outcome <- rec$outcome
  predictors <- rec$predictors
  cluster <- if (isTRUE(rec$clustered)) rec$cluster else NULL
  categorical <- rec$categorical
  if (is.null(categorical)) categorical <- .categorical_predictors(data, predictors, cluster)
  cat_preds <- names(categorical)[categorical]
  no_re <- .fit_formula(outcome, predictors, NULL, interaction = interaction)
  scaled <- predictors[vapply(data[predictors], is.numeric, logical(1))]
  no_re_scaled <- .fit_formula(outcome, predictors, NULL, interaction = interaction, scaled = scaled)
  candidates <- if (!is.null(cluster)) {
    .random_terms(cluster, rec$random$slopes, rec$random$slope_interaction, interaction)
  } else {
    NULL
  }

  result <- function(model, engine, reporter, fun, call_str, report_object = NULL,
                     anova = NULL, random = NULL, dropped = NULL, singular = FALSE,
                     converged = NULL, warnings = character(0), messages = character(0),
                     notes = character(0), art_error = NULL, re_steps = NULL,
                     rm_within = NULL, con_model = NULL, level_map = NULL, slopes = NULL,
                     scaled = NULL, lost = NULL) {
    list(art_error = art_error, re_steps = re_steps, rm_within = rm_within, con_model = con_model,
      level_map = level_map, slopes = slopes, scaled = scaled, lost = lost,
      model = model, engine = engine, reporter = reporter, fun = fun,
      call_str = call_str, report_object = report_object, anova = anova,
      random = random, dropped = dropped, singular = singular,
      converged = if (is.null(converged)) .fit_converged(model, warnings) else converged,
      warnings = warnings, messages = messages,
      notes = notes
    )
  }
  mixed <- function(fun_chr, fun, extra = list(), extra_str = NULL, engine, reporter,
                    controls = list()) {
    if (identical(re_reduction, "stepwise")) {
      r <- .fit_mixed_stepwise(fun, fun_chr, outcome, predictors, cluster, data,
        slopes = rec$random$slopes, slope_interaction = isTRUE(rec$random$slope_interaction),
        interaction = interaction, scaled = scaled, extra = extra, extra_str = extra_str,
        controls = controls
      )
      return(result(
        r$model, engine, reporter, r$fun, r$call_str,
        random = r$random, dropped = r$dropped, singular = r$singular,
        converged = r$converged, warnings = r$warnings, messages = r$messages,
        re_steps = r$steps, slopes = r$slopes, scaled = scaled, lost = r$lost
      ))
    }
    r <- .fit_mixed(fun, outcome, predictors, cluster, candidates, data,
      interaction = interaction, extra = extra, retry_control = if (length(controls) > 0L) controls[[1L]]
    )
    result(
      r$model, engine, reporter, fun_chr,
      .call_string(fun_chr, stats::formula(r$model), c(extra_str, .argument_string(r$args))),
      random = r$random, dropped = r$dropped, singular = r$singular,
      converged = r$converged, warnings = r$warnings, messages = r$messages
    )
  }
  single <- function(fun_chr, fun, formula, extra = list(), extra_str = NULL, engine,
                     reporter, ...) {
    r <- do.call(.fit_eval, c(list(fun, formula, data), extra))
    result(r$model, engine, reporter, fun_chr, .call_string(fun_chr, formula, extra_str),
      warnings = r$warnings, messages = r$messages, ...
    )
  }
  classical <- function(model, fun, extra = NULL, notes = character(0)) {
    result(model, "htest", NA_character_, fun,
      .call_string(fun, one_way, extra), anova = .htest_rows(model, predictors), notes = notes
    )
  }
  constant_note <- function(cells) .constant_note(if (length(cells) > 0L) paste("with", .and_list(cells)))

  # The classical one-way tests have no multi-factor semantics. Given a
  # multi-term right-hand side, stats::oneway.test() and kruskal.test() do not
  # complain -- they silently collapse the predictors with interaction() and
  # analyse the resulting cells, so the object would answer a different question
  # from the one the recommendation describes.
  htest_fns <- c("stats::oneway.test", "stats::kruskal.test", "stats::wilcox.test")
  if (rec$model_function %in% htest_fns) {
    if (length(predictors) == 0) {
      stop(
        rec$model_function, "() compares groups, but no predictor was given. ",
        "Pass `predictors`, or model the outcome directly.",
        call. = FALSE
      )
    }
    if (length(predictors) > 1L) {
      stop(
        rec$recommendation, " (", rec$model_function, ") is a one-way test, but ",
        length(predictors), " predictors were given. Analyse the factorial design ",
        "with the aligned rank transform instead -- ARTool::art(", deparse(no_re),
        ") -- or call fit_recommended() with a single predictor.",
        call. = FALSE
      )
    }
    one_way <- .fit_formula(outcome, predictors[[1L]], NULL, interaction = FALSE)
  }

  switch(rec$model_function,
    "ordinal::clmm" = {
      .fit_need("ordinal", "a cumulative link mixed model")
      mixed("ordinal::clmm", quote(ordinal::clmm), engine = "clmm", reporter = "report_clmm")
    },
    "ordinal::clm" = {
      .fit_need("ordinal", "a cumulative link model")
      single("ordinal::clm", quote(ordinal::clm), no_re_scaled,
        engine = "clm", reporter = "report_clmm", scaled = scaled
      )
    },
    "lme4::glmer" = {
      .fit_need("lme4", "a generalized linear mixed model")
      binary <- identical(rec$outcome_type, "binary")
      mixed(
        "lme4::glmer", quote(lme4::glmer),
        extra = list(family = if (binary) quote(stats::binomial()) else quote(stats::poisson())),
        extra_str = paste0("family = ", if (binary) "binomial" else "poisson"),
        engine = "glmer", reporter = "report_glmm",
        controls = .retry_controls$glmer
      )
    },
    "glmmTMB::glmmTMB" = if (identical(rec$outcome_type, "nominal")) {
      # nnet::multinom() would treat the repeated choices of a participant as independent
      # (pseudo-replication). mclogit::mblogit() 0.9.15 is not reliable: it often estimates
      # that clusters do not vary although they do. mgcv::gam() needs minutes.
      .fit_need("glmmTMB", "a multinomial logistic mixed model for a clustered nominal outcome")
      if (is.null(cluster)) {
        stop("A clustered nominal outcome needs the `cluster` column.", call. = FALSE)
      }
      r <- .fit_nominal_mixed(rec, data, scaled, interaction)
      c(result(
        r$model, "multinom_mixed", NA_character_, "glmmTMB::glmmTMB", r$call,
        random = paste(r$random, collapse = " + "), converged = r$converged,
        warnings = r$warnings, messages = r$messages, scaled = scaled
      ), r["separation"])
    } else {
      .fit_need("glmmTMB", "a negative-binomial mixed model")
      mixed(
        "glmmTMB::glmmTMB", quote(glmmTMB::glmmTMB),
        extra = list(family = quote(glmmTMB::nbinom2)),
        extra_str = "family = glmmTMB::nbinom2",
        engine = "glmmtmb", reporter = "report_glmm"
      )
    },
    "stats::glm" = {
      binary <- identical(rec$outcome_type, "binary")
      single(
        "stats::glm", quote(stats::glm), no_re,
        extra = list(family = if (binary) quote(stats::binomial()) else quote(stats::poisson())),
        extra_str = paste0("family = ", if (binary) "binomial" else "poisson"),
        engine = "glm", reporter = "report_glmm"
      )
    },
    "MASS::glm.nb" = {
      .fit_need("MASS", "a negative-binomial regression")
      single("MASS::glm.nb", quote(MASS::glm.nb), no_re, engine = "glmnb", reporter = "report_glmm")
    },
    "lme4::lmer" = ,
    "lmerTest::lmer" = {
      # lmerTest adds Satterthwaite degrees of freedom, which is what makes a
      # mixed model reportable in APA form at all; lme4 alone gives no p-values.
      controls <- .retry_controls$lmer
      if (requireNamespace("lmerTest", quietly = TRUE)) {
        mixed("lmerTest::lmer", quote(lmerTest::lmer),
          engine = "lmer", reporter = "report_glmm", controls = controls
        )
      } else {
        .fit_need("lme4", "a linear mixed model")
        if (isTRUE(verbose)) {
          message(
            "Install 'lmerTest' for Satterthwaite degrees of freedom and p-values; ",
            "fitting with lme4 alone."
          )
        }
        mixed("lme4::lmer", quote(lme4::lmer),
          engine = "lmer", reporter = "report_glmm", controls = controls
        )
      }
    },
    "coin::cmh_test" = ,
    "coin::independence_test" = {
      .fit_need("coin", "the test of a nominal outcome within participants")
      # The shares of the answers of each participant and condition, NaN without an answer.
      shares <- proportions(table(data[[cluster]], data[[predictors]], data[[outcome]]), 1:2)
      compared <- apply(shares, 1L, function(x) sum(!is.nan(x[, 1L])) > 1L)
      changed <- apply(shares, 1L, function(x) any(apply(x, 2L, function(s) diff(range(s, na.rm = TRUE)) > 1e-8)))
      one_answer <- identical(rec$model_function, "coin::cmh_test")
      if (!any(changed)) {
        stop(
          "No `", cluster, "` has different ", if (!one_answer) "shares of the ", "values of `", outcome,
          "` at different levels of `", predictors, "`, so there is no difference to test.",
          call. = FALSE
        )
      }
      # An answer that only participants without any change gave has no variance. The degrees
      # of freedom come from the rank of the covariance matrix, so the test is right.
      test <- withCallingHandlers(
        eval(str2lang(rec$fit_call), list(your_data = data)),
        warning = function(w) if (grepl("zero diagonal elements", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning")
      )
      model <- structure(list(
        statistic = c("chi-squared" = as.numeric(coin::statistic(test))), parameter = c(df = test@statistic@df),
        p.value = as.numeric(coin::pvalue(test)), method = sub(" \\(strata: .*$", "", rec$recommendation),
        data.name = paste0(outcome, " by ", predictors, ", strata: ", cluster)
      ), class = "htest")
      unused <- c(
        if (!all(compared)) paste(sum(!compared), "with a single level of", paste0("`", predictors, "`")),
        if (any(compared & !changed)) {
          paste(sum(compared & !changed), "with the same", if (one_answer) "answer in all rows" else "shares of the answers at all levels")
        }
      )
      if (mean(compared) < 0.5) {
        .result_warning(
          "Only ", sum(compared), " of ", length(compared), " levels of `", cluster, "` have several levels of `", predictors,
          "`. The test does not use the others."
        )
      }
      result(model, "htest", NA_character_, rec$model_function, rec$fit_call,
        anova = .htest_rows(model, predictors),
        notes = c(
          paste0("The p-value comes from 99,999 random permutations within each `", cluster, "`."),
          if (length(unused) > 0L) {
            paste0(
              "The test uses the answers of ", sum(changed), " of ", length(changed), " levels of `", cluster,
              "`. The others have no information on the effect: ", .and_list(unused), "."
            )
          }
        )
      )
    },
    "ARTool::art" = {
      .fit_need("ARTool", "an aligned rank transform model")
      numeric_preds <- setdiff(predictors, cat_preds)
      if (length(numeric_preds) > 0) {
        stop(
          "The aligned rank transform accepts only categorical predictors, but ",
          paste0("`", numeric_preds, "`", collapse = ", "), " is numeric. Model a ",
          "covariate with a (mixed) linear model, or declare a column of condition ",
          "codes categorical with `factors`.",
          call. = FALSE
        )
      }
      if (!isTRUE(interaction) && length(predictors) > 1L) {
        stop(
          "The aligned rank transform removes all other effects from the outcome before it tests ",
          "an effect, so it needs the full factorial model. Use `interaction = TRUE`, or ",
          "`selection = \"prespecified\"` for a model without interactions.",
          call. = FALSE
        )
      }
      # Contrasts stored with a factor override the sum-to-zero contrasts that
      # ARTool sets for its Type III tests.
      for (v in predictors) attr(data[[v]], "contrasts") <- NULL
      # Complete repeated-measures design, one value per participant and cell:
      # a separate error term per within effect (Error(id/(W1*W2))), as in a
      # repeated-measures ANOVA, unless art_error = "mixed" asks for the 0.3.2
      # random intercept.
      strata <- !is.null(cluster) && isTRUE(rec$rm_design$complete) && !identical(rec$art_error, "mixed")
      rm_w <- rec$rm_design$within
      fml <- .fit_formula(outcome, predictors, cluster, random = if (strata) .rm_error_term(cluster, rm_w))
      r <- .fit_eval(quote(ARTool::art), fml, data)
      # Simple effects (ART-C contrasts of cells) come from the random-intercept
      # ART model that ART-C was validated on (Elkin et al., 2021). On the
      # Error() strata model, ARTool <= 0.11.2 returns invalid cell contrasts
      # (the combined factor is fitted with the original error strata), and no
      # version can estimate cell comparisons across between-subjects levels
      # of a mixed design (emmeans' intra-block estimates of a factor spanning
      # strata are wrong). For within-subjects designs a fixed ARTool gives the
      # same estimates, t and df as this model, so nothing depends on the
      # installed version. Main-effect contrasts use the strata model: each
      # within effect is tested against its own error term, as in the omnibus.
      con_model <- if (strata) {
        .fit_eval(quote(ARTool::art), .fit_formula(outcome, predictors, cluster), data)$model
      }
      # report_art() reports an ANOVA table, not the art object -- its first act
      # is to look for a "Pr(>F)" column. Keep the art fit in $model (art.con()
      # needs it) and hand the reporter the table.
      # anova() refits ARTool's per-effect models; their lme4 chatter is about
      # those internal aligned-rank fits, not the user's model.
      tab <- suppressMessages(stats::anova(r$model))
      # ARTool's alignment check lives in summary.art(): it stops if the aligned
      # responses do not sum to ~0 and warns if the F values of the effects not
      # of interest are not ~0. Either means ART is not valid for this model.
      chk <- tryCatch(
        {
          .art_alignment_check(r$model)
          NULL
        },
        error = identity, warning = identity
      )
      art_notes <- character(0)
      if (inherits(chk, "error")) {
        stop(
          "ARTool's alignment check failed, so the aligned rank transform is not valid ",
          "for this model: ", conditionMessage(chk),
          call. = FALSE
        )
      }
      if (inherits(chk, "warning")) {
        art_notes <- paste0(
          "ARTool's alignment check warned: ", conditionMessage(chk),
          " The aligned rank transform may not be valid for this model."
        )
        r$warnings <- c(r$warnings, conditionMessage(chk))
      } else {
        art_notes <- paste0(
          "ARTool's alignment check passed (aligned responses sum to approximately 0; ",
          "F values of the effects not of interest are approximately 0)."
        )
      }
      if (strata) {
        art_notes <- c(art_notes, paste0(
          "The aligned rank transform used the error term `", gsub("`", "", .rm_error_term(cluster, rm_w)),
          "`, a separate error stratum for each within-subject effect, as in a ",
          "repeated-measures ANOVA."
        ))
      }
      result(
        r$model, "art", "report_art", "ARTool::art",
        .call_string("ARTool::art", fml),
        report_object = tab, anova = .anova_rows(tab),
        random = if (!is.null(cluster) && !strata) paste0("(1 | ", .bt(cluster), ")") else NULL,
        warnings = r$warnings, messages = r$messages,
        notes = art_notes, art_error = if (strata) "strata" else if (!is.null(cluster)) "mixed" else NULL,
        rm_within = if (strata) rm_w, con_model = con_model
      )
    },
    "nparLD::nparLD" = {
      .fit_need("nparLD", "a rank-based repeated-measures model")
      if (length(predictors) != 1L || is.null(cluster) || !isTRUE(rec$within[predictors])) {
        stop(
          "nparLD needs exactly one within-subject factor -- a predictor that varies ",
          "within `cluster` -- and the cluster column. A between-subjects factor with ",
          "repeated rows per cluster needs a mixed model or ARTool::art() with a ",
          "random intercept instead.",
          call. = FALSE
        )
      }
      # nparLD refuses a participant missing a condition ("Some subjects are
      # missing subplot levels"). As in every paired analysis here, it is fitted on
      # the participants observed in all conditions (.complete_within()).
      data <- .complete_within(
        data, cluster, predictors, outcome,
        context = if (isTRUE(verbose)) paste0("nparLD analysis of '", outcome, "': ") else NULL
      )$data
      data <- .drop_unused_levels(data, c(predictors, cluster))
      f <- .fit_formula(outcome, predictors)
      # nparLD before 2.3.0 prints a description of the design to stdout and
      # offers no argument to turn it off, so it is captured rather than passed.
      model <- NULL
      invisible(utils::capture.output(
        model <- nparLD::nparLD(f, data = data, subject = cluster)
      ))
      result(
        model, "nparld", "report_nparld", "nparLD::nparLD",
        paste0(
          "nparLD::nparLD(", .bt(outcome), " ~ ", .bt(predictors), ", subject = \"",
          cluster, "\", data = your_data)"
        )
      )
    },
    "stats::aov" = {
      r <- single("stats::aov", quote(stats::aov), no_re, engine = "aov", reporter = NA_character_)
      r$anova <- .anova_rows(summary(r$model)[[1]])
      r
    },
    "afex::aov_car" = if (!is.null(cluster)) {
      .fit_need("afex", "a repeated-measures ANOVA")
      rm_w <- rec$rm_design$within
      # Fit on unambiguous names of the levels and keep the way back, so that tables and
      # sentences name the conditions as the data do.
      level_map <- .afex_levels(data, rm_w, c(cluster, setdiff(predictors, rm_w)))
      for (v in rm_w) {
        data[[v]] <- factor(data[[v]], levels = level_map[[v]], labels = names(level_map[[v]]))
      }
      fml <- .fit_formula(outcome, predictors, random = .rm_error_term(cluster, rm_w))
      # Without `type` and `return`, 'afex' takes them from the options of the user.
      r <- .fit_eval(quote(afex::aov_car), fml, data, type = 3, return = "afex_aov",
        anova_table = list(correction = "GG", es = "ges")
      )
      gg <- .gg_table(r$model)
      tab <- gg$table
      omni <- .anova_rows(tab)
      omni$epsilon <- unname(gg$epsilon[omni$term])
      # Between-subjects terms of a mixed design are ordinary F tests (no epsilon).
      omni$method <- ifelse(is.na(omni$epsilon), "F", "GG")
      omni <- .add_ges(omni, tab[omni$term, "ges"])
      result(
        r$model, "afex_rm", NA_character_, "afex::aov_car",
        paste0(
          "afex::aov_car(", .bt(outcome), " ~ ", paste(.bt(predictors), collapse = " * "),
          " + ", .rm_error_term(cluster, rm_w),
          ", data = your_data, type = 3, anova_table = list(correction = \"GG\", es = \"ges\"))"
        ),
        report_object = tab, anova = omni,
        warnings = r$warnings, messages = r$messages, rm_within = rm_w, level_map = level_map,
        notes = paste0(
          "Degrees of freedom are Greenhouse-Geisser corrected (the epsilon is reported with each ",
          "test) and the effect size is generalized eta squared (Olejnik & Algina, 2003).",
          if (length(gg$left_out) > 0L) {
            paste0(
              " 'afex' leaves out the correction of ", .and_list(gg$left_out), ", because the error matrix is ",
              "singular (too few participants, or conditions with equal values). It was added with the same formula."
            )
          },
          if (length(rec$rm_design$clash) > 0L) {
            paste0(
              " The levels of ", .and_list(rm_w), " were renamed for the fit, because 'afex' gives wrong results ",
              "when a level has the name of another variable (", .and_list(rec$rm_design$clash), ")."
            )
          }
        )
      )
    } else {
      # Type III sums of squares with sum-to-zero contrasts: in an unbalanced
      # factorial design the sequential (Type I) tests of stats::aov() depend on
      # the order in which the predictors are listed.
      cc <- stats::complete.cases(data[, c(outcome, predictors), drop = FALSE])
      d <- data[cc, , drop = FALSE]
      if (requireNamespace("afex", quietly = TRUE)) {
        id <- ".colley_row"
        while (id %in% names(d)) id <- paste0(id, "_")
        d[[id]] <- factor(seq_len(nrow(d)))
        fixed <- paste(.bt(predictors), collapse = if (interaction) " * " else " + ")
        fml <- stats::as.formula(paste(.bt(outcome), "~", fixed, "+ Error(", .bt(id), ")"))
        r <- .fit_eval(quote(afex::aov_car), fml, d, type = 3, return = "afex_aov")
        result(
          r$model, "afex", NA_character_, "afex::aov_car",
          paste0(
            "afex::aov_car(", .bt(outcome), " ~ ", fixed,
            " + Error(row_id), data = ", .your_data_with_row_id, ", type = 3)"
          ),
          report_object = r$model$anova_table,
          anova = .anova_rows(r$model$anova_table),
          warnings = r$warnings, messages = r$messages
        )
      } else {
        .fit_need("car", "a Type III factorial ANOVA (or install 'afex')")
        ctr <- stats::setNames(rep(list("contr.sum"), length(cat_preds)), cat_preds)
        r <- .fit_eval(quote(stats::lm), no_re, d, contrasts = ctr)
        tab <- car::Anova(r$model, type = 3)
        result(
          r$model, "anova3", NA_character_, "car::Anova",
          paste0(
            "car::Anova(", .call_string("stats::lm", no_re, paste0(
              "contrasts = list(", paste0(.bt(cat_preds), " = \"contr.sum\"", collapse = ", "), ")"
            )), ", type = 3)"
          ),
          report_object = tab, anova = .anova_rows(tab),
          warnings = r$warnings, messages = r$messages
        )
      }
    },
    "car::Anova" = {
      .fit_need("car", "a heteroscedasticity-robust (HC3) factorial ANOVA")
      ctr <- stats::setNames(rep(list("contr.sum"), length(cat_preds)), cat_preds)
      # Without interactions, the residuals of a constant cell vary.
      full <- if (interaction) .vary_constant_cells(data, outcome, cat_preds) else list(data = data, call = "your_data")
      r <- .fit_eval(quote(stats::lm), no_re, full$data, contrasts = ctr)
      if (any(full$rows)) {
        X <- stats::model.matrix(r$model)
        labels <- attr(stats::terms(r$model), "term.labels")
        none <- vapply(seq_along(labels), function(k) {
          .no_hc3_test(r$model, full$rows, diag(ncol(X))[attr(X, "assign") == k, , drop = FALSE])
        }, logical(1))
        if (any(none)) {
          stop(
            "The test of ", .and_list(paste0("`", gsub("`", "", labels[none]), "`")), " is not defined, because ",
            "several groups are constant with different values: ", .and_list(full$cells),
            ". Use `interaction = FALSE`, or leave these groups out.",
            call. = FALSE
          )
        }
      }
      # car announces "Coefficient covariances computed by hccm()"; the call
      # string and the methods text already say so.
      tab <- suppressMessages(car::Anova(r$model, type = 3, white.adjust = "hc3"))
      out <- result(
        r$model, "lm_hc3", NA_character_, "car::Anova",
        sub("your_data", full$call, fixed = TRUE, paste0(
          "car::Anova(", .call_string("stats::lm", no_re, paste0(
            "contrasts = list(", paste0(.bt(cat_preds), " = \"contr.sum\"", collapse = ", "), ")"
          )), ", type = 3, white.adjust = \"hc3\")"
        )),
        report_object = tab, anova = .tag_method(.anova_rows(tab), "HC3"),
        warnings = r$warnings, messages = r$messages, notes = constant_note(full$cells)
      )
      c(out, list(constant = full$rows))
    },
    "stats::oneway.test" = {
      groups <- .vary_constant_cells(data, outcome, cat_preds)
      if (groups$values > 1L) {
        stop(
          "Welch's test is not defined when several groups are constant with different values: ",
          .and_list(groups$cells), ". Leave these groups out, or use a rank-based test such as ",
          "`stats::kruskal.test()`.",
          call. = FALSE
        )
      }
      out <- classical(
        stats::oneway.test(one_way, data = groups$data, var.equal = FALSE),
        "stats::oneway.test", "var.equal = FALSE",
        notes = constant_note(groups$cells)
      )
      out$call_str <- sub("your_data", groups$call, out$call_str, fixed = TRUE)
      out
    },
    "stats::kruskal.test" = classical(
      stats::kruskal.test(one_way, data = data), "stats::kruskal.test"
    ),
    "stats::wilcox.test" = classical(
      stats::wilcox.test(one_way, data = data), "stats::wilcox.test"
    ),
    "stats::lm" = single("stats::lm", quote(stats::lm), no_re, engine = "lm", reporter = "report_glmm"),
    "nnet::multinom" = {
      .fit_need("nnet", "a multinomial logistic regression")
      r <- .fit_eval(quote(nnet::multinom), no_re_scaled, data, trace = FALSE, maxit = 1000)
      mf <- stats::model.frame(no_re_scaled, data, drop.unused.levels = TRUE)
      c(result(
        r$model, "multinom", NA_character_, "nnet::multinom", .call_string("nnet::multinom", no_re_scaled, "maxit = 1000"),
        warnings = r$warnings, messages = r$messages, scaled = scaled
      ), list(separation = names(.missing_categories(mf, outcome)$rows)))
    },
    stop(
      "fit_recommended() cannot yet fit '", rec$model_function,
      "'. Fit it yourself with:\n  ", rec$fit_call,
      call. = FALSE
    )
  )
}


# Internal: fit .nominal_mixed() with the independent variables of a recommendation.
.fit_nominal_mixed <- function(rec, data, numeric, interaction) {
  y <- rec$outcome
  run <- function(zero = FALSE, reml = TRUE) {
    spec <- .nominal_mixed(
      y, rec$predictors, rec$cluster, length(unique(data[[y]])), numeric, interaction, rec$random$slopes,
      isTRUE(rec$random$slope_interaction) && isTRUE(interaction), zero, reml
    )
    counts <- droplevels(as.data.frame(eval(str2lang(spec$counts), list(your_data = data))))
    # A coefficient is infinite when a category is missing in a condition.
    if (reml && length(.cells_where(counts, spec$fixed, function(i) all(counts$.n[i] == 0))) > 0L) {
      return(run(reml = FALSE))
    }
    c(spec, do.call(.fit_eval, c(list(quote(glmmTMB::glmmTMB), spec$formula, counts), spec$args)))
  }
  has_se <- function(fit) isTRUE(fit$model$sdr$pdHess) && !anyNA(.fixed_vcov(fit$model))
  fit <- tryCatch(
    {
      fit <- tryCatch(run(), error = function(e) run(reml = FALSE))
      if (fit$args$REML && !has_se(fit)) {
        # The likelihood is flat in the direction of an SD that is almost zero.
        zero <- unname(fit$model$fit$par < log(0.01))
        if (any(zero) && !all(zero)) fit <- run(zero)
        if (!has_se(fit)) fit <- run(reml = FALSE)
      }
      fit
    },
    error = function(e) {
      n <- sort(table(data[[y]]))
      stop(
        "The multinomial mixed model could not be fitted: ", conditionMessage(e),
        ". The rarest category of `", y, "` is '", names(n)[[1L]], "' (n = ", n[[1L]],
        "). Merge rare categories or leave them out.",
        call. = FALSE
      )
    }
  )
  fit$separation <- .separation(fit$model, response = y)
  if (is.null(fit$separation) && !fit$args$REML) {
    fit$separation <- structure(character(0), why = "With REML, this model has no standard errors, so Wald tests are not possible.")
  }
  # Likelihood-ratio tests need no standard errors.
  fit$converged <- (has_se(fit) || !is.null(fit$separation)) && fit$model$fit$convergence == 0
  fit
}


# Internal: Type III omnibus tests of a multinomial model. The test of a term covers
# its coefficients in all comparisons with the reference category.
#   * nnet::multinom(): likelihood-ratio tests. They need sum-to-zero contrasts. scale()
#     centres the covariates.
#   * .nominal_mixed(): the tests of the interactions with the outcome.
.omnibus_nominal <- function(fit, rec, data, lrt) {
  if (identical(fit$engine, "multinom_mixed")) {
    if (!lrt && anyNA(.fixed_vcov(fit$model))) {
      stop("the coefficients of the model have no standard errors. A category of `", rec$outcome, "` may be too rare.", call. = FALSE)
    }
    tab <- .omnibus_table(fit$model, response = rec$outcome, lrt = lrt)
    return(if (nrow(tab) > 0L) tab)
  }
  for (v in setdiff(rec$predictors, fit$scaled)) stats::contrasts(data[[v]]) <- "contr.sum"
  tab <- .lrt_multinom(stats::model.frame(stats::formula(fit$model), data, drop.unused.levels = TRUE), rec$outcome)
  tab$term <- .unscaled_terms(tab$term)
  tab
}


# Internal: the SDs of the random effects of .nominal_mixed(), one sentence per effect with
# the SD for each category of the outcome.
.nominal_random_sentences <- function(fit, categories) {
  # "(1 | id) + (0 + scale(x) | id)"
  effects <- strsplit(sub("^\\((.*)\\)$", "\\1", fit$random), ") + (", fixed = TRUE)[[1L]]
  effects <- strsplit(effects, " | ", fixed = TRUE)
  sds <- glmmTMB::VarCorr(fit$model)$cond[-1L] # without the intercept of each combination
  tex <- function(x) paste0("\\textit{", latex_escape(strsplit(x, ":", fixed = TRUE)[[1L]]), "}", collapse = " $\\times$ ")
  unlist(Map(function(effect, sd) {
    slope <- .unscaled_terms(sub("^0 \\+ ", "", effect[[1L]]))
    paste0(
      "The random ", if (slope == "1") "intercepts of " else paste0("slopes of ", tex(slope), " (per SD) by "),
      tex(effect[[2L]]), " had SD = ",
      .and_list(paste0(.fmt_num(attr(sd, "stddev")), " (", latex_escape(categories), ")")), "."
    )
  }, effects, sds), use.names = FALSE)
}


# Internal: the two levels that each pairwise contrast compares, as a character
# matrix (first, second) with one row per contrast. They are read from the
# contrast coefficients (+1 on the first level, -1 on the second), because the
# labels cannot be split reliably: emmeans writes "A / B" for ratios, puts
# parentheses around "Head-Up", prefixes numeric levels with the factor name, and
# a level such as "low - fast" contains the separator itself.
.contrast_level_pairs <- function(con, column = 1L) {
  cc <- con@misc$con.coef
  lev <- as.character(con@misc$orig.grid[[column]])
  if (!is.matrix(cc) || ncol(cc) != length(lev)) {
    return(matrix(NA_character_, nrow(con@grid), 2L))
  }
  side <- function(sign) {
    vapply(seq_len(nrow(cc)), function(i) {
      j <- which(sign * cc[i, ] > 0)
      if (length(j) == 1L) lev[[j]] else NA_character_
    }, character(1))
  }
  cbind(side(1), side(-1))
}


# Internal: a contrast summary in one standard shape, whatever produced it.
# `pairs` holds the two levels each row compares (.contrast_level_pairs()).
.std_contrasts <- function(s, term, by, adjust, pairs) {
  pick <- function(cands) {
    x <- intersect(cands, names(s))
    if (length(x)) s[[x[[1]]]] else rep(NA_real_, nrow(s))
  }
  est_name <- intersect(c("estimate", "odds.ratio", "ratio", "difference"), names(s))[[1]]
  by_lab <- if (!is.null(s$.by)) {
    s$.by
  } else if (length(by) && all(by %in% names(s))) {
    apply(s[by], 1, function(r) paste0(by, " = ", trimws(r), collapse = ", "))
  } else {
    rep(NA_character_, nrow(s))
  }
  scale <- switch(est_name,
    odds.ratio = "odds ratio",
    ratio = "ratio",
    "difference"
  )
  data.frame(
    term = rep(term, nrow(s)), by = by_lab,
    contrast = ifelse(is.na(pairs[, 1L]) | is.na(pairs[, 2L]), as.character(s$contrast),
      paste(pairs[, 1L], if (identical(scale, "difference")) "-" else "/", pairs[, 2L])
    ),
    level1 = pairs[, 1L], level2 = pairs[, 2L],
    estimate = s[[est_name]], scale = rep(scale, nrow(s)),
    SE = pick("SE"), df = pick("df"),
    lower.CL = pick(c("lower.CL", "asymp.LCL")), upper.CL = pick(c("upper.CL", "asymp.UCL")),
    statistic = pick(c("t.ratio", "z.ratio")), p.value = s$p.value,
    adjust = rep(adjust, nrow(s)), stringsAsFactors = FALSE, row.names = NULL
  )
}


# Internal: for each contrast of an ART-C interaction term, the two cells it
# compares, as list(first, second) of per-factor levels (NULL where it cannot be
# told). ART-C pastes the factors of the term into one with "," between the
# levels ("b,1,x"), and emmeans parenthesises labels holding "-" -- so splitting
# the contrast labels on " - " and "," misreads level names such as "low - fast"
# or "b,1". The cells are instead read from the contrast coefficients (+1 on the
# first cell, -1 on the second) and looked up among the real combinations of
# the factor levels; a combination that two different cells would spell the
# same way is an error rather than a guess.
.art_con_cell_pairs <- function(con, data, vars) {
  cc <- con@misc$con.coef
  og <- con@misc$orig.grid
  if (!is.matrix(cc) || !is.data.frame(og) || ncol(og) != 1L) {
    stop("ART-C contrasts of an interaction have an unexpected layout.", call. = FALSE)
  }
  combos <- expand.grid(
    lapply(vars, function(v) levels(droplevels(as.factor(data[[v]])))),
    stringsAsFactors = FALSE
  )
  key <- do.call(paste, c(unname(as.list(combos)), sep = ","))
  if (anyDuplicated(key)) {
    stop("Level names containing \",\" make the ART-C cells of `",
         paste(vars, collapse = ":"), "` ambiguous; rename those levels.", call. = FALSE)
  }
  cell <- function(lbl) {
    r <- match(lbl, key)
    if (is.na(r)) NULL else unname(unlist(combos[r, ]))
  }
  og_lab <- as.character(og[[1]])
  lapply(seq_len(nrow(cc)), function(i) {
    pos <- which(cc[i, ] > 0)
    neg <- which(cc[i, ] < 0)
    if (length(pos) != 1L || length(neg) != 1L) {
      return(NULL)
    }
    a <- cell(og_lab[pos])
    b <- cell(og_lab[neg])
    if (is.null(a) || is.null(b)) NULL else list(a, b)
  })
}


# Internal: an emmeans grid with other levels, and with the names of the data for the
# variables in `map`. When the levels change, update() forgets how the grid was built.
.relabel_grid <- function(em, levels, map = character(0)) {
  vars <- function(v) if (length(v)) .restore_names(v, map)
  names(levels) <- vars(names(levels))
  stats::update(em,
    levels = levels, by.vars = vars(em@misc$by.vars), avgd.over = vars(em@misc$avgd.over),
    famSize = em@misc$famSize
  )
}


# Internal: one family of pairwise contrasts -- the levels of `f`, averaged over
# the other factors (by = NULL), or compared within each level of `by` (simple
# effects). Returns list(grid, table).
.contrast_family <- function(fit, f, by, adjust, rec, data) {
  term <- if (length(by)) paste0(f, " | ", paste(by, collapse = ", ")) else f
  if (identical(fit$engine, "art")) {
    if (!length(by)) {
      con <- ARTool::art.con(fit$model, f, adjust = adjust)
      tab <- .std_contrasts(as.data.frame(con), term, NULL, adjust, .contrast_level_pairs(con))
      tab$scale <- "aligned ranks"
      return(list(grid = con, table = .art_contrast_effect_sizes(tab, f, NULL, rec, data)))
    }
    # ART-C has no `by`: compare the cells of the interaction term and keep the
    # pairs that share the levels of `by`, adjusting within each of its levels.
    vars <- rec$predictors[rec$predictors %in% c(f, by)]
    mod <- if (!is.null(fit$con_model)) fit$con_model else fit$model
    con <- ARTool::art.con(mod, paste(vars, collapse = ":"), adjust = "none")
    s <- as.data.frame(con)
    lv <- .art_con_cell_pairs(con, mod$data, vars)
    fi <- match(f, vars)
    bi <- match(by, vars)
    keep <- vapply(lv, function(z) {
      !is.null(z) && identical(z[[1]][bi], z[[2]][bi]) && !identical(z[[1]][fi], z[[2]][fi])
    }, logical(1))
    s <- s[keep, , drop = FALSE]
    lv <- lv[keep]
    at <- do.call(rbind, lapply(lv, function(z) stats::setNames(z[[1]][bi], by)))
    s$.by <- vapply(lv, function(z) paste0(by, " = ", z[[1]][bi], collapse = ", "), character(1))
    pairs <- t(vapply(lv, function(z) c(z[[1]][fi], z[[2]][fi]), character(2)))
    method <- if (adjust %in% stats::p.adjust.methods) adjust else "holm"
    s$p.value <- stats::ave(s$p.value, s$.by, FUN = function(p) stats::p.adjust(p, method = method))
    tab <- .std_contrasts(s, term, by, method, pairs)
    tab$scale <- "aligned ranks"
    return(list(grid = con, table = .art_contrast_effect_sizes(tab, f, at, rec, data)))
  }

  args <- list(fit$model, specs = f, cov.keep = 0)
  if (length(by)) args$by <- by
  if (identical(fit$engine, "lm_hc3")) args$vcov. <- car::hccm(fit$model, type = "hc3")
  # A separate error term per contrast: no sphericity assumption.
  if (identical(fit$engine, "afex_rm")) args$model <- "multivariate"
  # Same degrees of freedom as the omnibus test (Satterthwaite); emmeans'
  # default for lmer fits is Kenward-Roger, and beyond `lmerTest.limit` rows
  # (3000) it uses z-tests. emmeans' own messages (e.g. that results may be
  # misleading because of involvement in interactions) are passed on, not
  # swallowed.
  if (identical(fit$engine, "lmer") && requireNamespace("lmerTest", quietly = TRUE)) {
    args$lmer.df <- "satterthwaite"
    args$lmerTest.limit <- nrow(data)
  }
  if (!is.null(fit$separation)) {
    V <- .fixed_vcov(fit$model)
    args$vcov. <- if (anyNA(V)) diag(nrow(V)) else V
  }
  em <- do.call(emmeans::emmeans, args)
  if (identical(fit$engine, "afex_rm")) {
    levels <- lapply(stats::setNames(nm = names(em@levels)), function(v) {
      lev <- as.character(em@levels[[v]])
      if (is.null(fit$level_map[[v]])) lev else unname(fit$level_map[[v]][lev])
    })
    em <- .relabel_grid(em, levels)
  }
  con <- emmeans::contrast(em, method = "pairwise", adjust = adjust)
  sum_args <- list(con, infer = c(TRUE, TRUE))
  if (fit$engine %in% c("glm", "glmer", "glmmtmb", "glmnb")) sum_args$type <- "response"
  sm <- suppressMessages(do.call(summary, sum_args))
  s <- as.data.frame(sm)
  # For ratios the summary replaces " - " by " / ", also inside these levels.
  if (length(by)) s[by] <- con@grid[by]
  tab <- .std_contrasts(s, term, by, adjust, .contrast_level_pairs(con, f))
  # emmeans cannot invert step-down p adjustments (Holm, Hochberg, FDR) into
  # intervals and Bonferroni-adjusts the CIs instead; record what was applied.
  ci_msg <- grep("^Conf-level adjustment: ", attr(sm, "mesg"), value = TRUE)
  tab$ci_adjust <- if (length(ci_msg)) sub("^Conf-level adjustment: (\\S+) .*$", "\\1", ci_msg[[1]]) else "none"
  # Cumulative link contrasts are differences on the latent (log-odds) scale.
  if (fit$engine %in% c("clmm", "clm")) tab$scale[tab$scale == "difference"] <- "log odds (latent)"
  if (!is.null(fit$separation)) tab <- .lrt_contrasts(tab, con, fit$model, adjust)
  none <- if (any(fit$constant)) {
    apply(con@linfct, 1L, function(l) .no_hc3_test(fit$model, fit$constant, t(l)))
  } else if (identical(fit$engine, "afex_rm")) {
    # Rounding errors can make this standard error larger than zero.
    is.finite(tab$SE) & tab$SE < 1e-8 * stats::sd(data[[rec$outcome]])
  }
  if (any(none)) {
    tab[none, c("SE", "df", "lower.CL", "upper.CL", "statistic", "p.value")] <- NA_real_
    .result_warning(
      "There is no test for ", .and_list(paste0(tab$contrast, ifelse(is.na(tab$by), "", paste0(" (", tab$by, ")")))[none]),
      if (identical(fit$engine, "afex_rm")) {
        ": the difference is the same for all participants."
      } else {
        ": all values are equal in each of the compared groups, but not between them."
      }
    )
  }
  list(grid = em, table = tab, con = con)
}


# Internal: post-hoc contrasts by whatever route the engine supports. Each
# categorical predictor gets its own family of pairwise comparisons of the
# marginal means (averaged over the other factors) -- not every cell against
# every other cell, which for a 2 x 3 design is 15 tests answering no
# particular question. Simple effects (one factor within the levels of the
# others) are added only for interactions that are in the model and
# significant in the omnibus test. ART must go through ARTool's own contrast
# machinery (ART-C) -- emmeans on the aligned-rank fit compares the wrong
# quantity. Failures are reported, never swallowed.
.fit_contrasts <- function(fit, rec, data, adjust = "holm", omnibus = NULL,
                           interaction = TRUE, verbose = TRUE, alpha = 0.05) {
  say <- function(...) if (isTRUE(verbose)) message(...)
  predictors <- rec$predictors
  categorical <- rec$categorical
  if (is.null(categorical)) categorical <- .categorical_predictors(data, predictors, rec$cluster)
  cat_preds <- names(categorical)[categorical]
  if (length(cat_preds) == 0) {
    return(NULL)
  }
  if (identical(fit$fun, "stats::kruskal.test")) {
    return(.dunn_contrasts(rec, data, adjust, say))
  }
  if (identical(fit$fun, "stats::oneway.test")) {
    return(.welch_contrasts(rec, data, adjust, say))
  }
  # The other classical tests of two groups are the pairwise comparison.
  if (identical(fit$engine, "htest")) {
    if (nlevels(droplevels(data[[rec$predictors]])) > 2L) {
      say(
        "No pairwise post-hoc comparisons are computed for this test of a nominal outcome. Follow a significant ",
        "effect up with the same test for each pair of conditions, and adjust the p-values."
      )
    }
    return(NULL)
  }
  no_posthoc <- c(
    nparld = "nparLD", multinom = "multinomial", multinom_mixed = "multinomial mixed"
  )
  if (fit$engine %in% names(no_posthoc)) {
    say(
      "No pairwise post-hoc contrasts are computed for ", no_posthoc[[fit$engine]],
      " fits; follow a significant effect up with a test made for that design",
      if (identical(fit$engine, "nparld")) " (e.g. Holm-adjusted Wilcoxon signed-rank tests)", "."
    )
    return(NULL)
  }
  if (!requireNamespace("emmeans", quietly = TRUE)) {
    warning("Post hoc contrasts could not be computed: the 'emmeans' package is not installed.", call. = FALSE)
    return(NULL)
  }

  # The variables of each significant interaction, named by its term
  sig <- list()
  if (isTRUE(interaction) && !is.null(omnibus)) {
    sig <- stats::setNames(strsplit(omnibus$term, ":", fixed = TRUE), omnibus$term)
    sig <- sig[lengths(sig) > 1L & !is.na(omnibus$p) & omnibus$p < alpha]
  }

  grids <- list()
  cons <- list()
  tables <- list()
  involved <- list()
  run <- function(f, by) {
    key <- if (length(by)) paste0(f, " | ", paste(by, collapse = ", ")) else f
    involved[[key]] <<- c(f, by)
    res <- tryCatch(
      withCallingHandlers(
        .contrast_family(fit, f, by, adjust, rec, data),
        warning = function(w) if (!inherits(w, "colleyRstats_result")) invokeRestart("muffleWarning"),
        message = function(m) {
          if (grepl("misleading due to involvement in interactions", conditionMessage(m), fixed = TRUE)) {
            say("Post-hoc contrasts for `", key, "`: ", trimws(conditionMessage(m)))
          }
          invokeRestart("muffleMessage")
        }
      ),
      error = function(e) {
        warning("Post hoc contrasts for `", key, "` could not be computed: ", conditionMessage(e), call. = FALSE)
        NULL
      }
    )
    if (!is.null(res)) {
      grids[[key]] <<- res$grid
      cons[[key]] <<- res$con
      tables[[key]] <<- res$table
    }
    !is.null(res)
  }
  for (f in cat_preds) run(f, NULL)
  # An interaction is described as followed up only if every one of its
  # simple-effect families was actually computed; the methods text must not
  # claim comparisons that are missing from $contrasts.
  simple <- character(0)
  for (t in names(sig)) {
    vars <- sig[[t]]
    if (!all(vars %in% cat_preds)) next
    ok <- vapply(vars, function(f) run(f, setdiff(vars, f)), logical(1))
    if (all(ok)) simple <- c(simple, t)
  }
  if (length(tables) == 0) {
    return(NULL)
  }
  tab <- do.call(rbind, unname(tables))
  rownames(tab) <- NULL
  # A comparison of the levels of f that is averaged over a variable with which f
  # interacts describes no condition that exists. It is flagged when there are simple
  # effects of f with more variables held constant, which carry the follow-up.
  # Otherwise it is the only comparison, and its sentence says what it averages.
  tab$note <- NA_character_
  tab$averaged <- NA_character_
  for (key in names(tables)) {
    v <- involved[[key]]
    hit <- Filter(function(vars) v[[1L]] %in% vars && !all(vars %in% v), sig)
    if (length(hit) == 0L) next
    finer <- any(vapply(involved[names(tables)], function(w) {
      w[[1L]] == v[[1L]] && length(w) > length(v) && all(v %in% w)
    }, logical(1)))
    if (finer) {
      tab$note[tab$term == key] <- paste0(
        "averaged over the significant ", .and_list(gsub(":", " x ", names(hit), fixed = TRUE)),
        " interaction", if (length(hit) > 1L) "s", "; interpret the simple effects instead"
      )
    } else {
      over <- setdiff(predictors[predictors %in% unlist(hit)], v)
      covariate <- over[!over %in% cat_preds]
      tab$averaged[tab$term == key] <- paste(c(
        if (length(covariate) < length(over)) paste("averaged over", .and_list(setdiff(over, covariate))),
        # 'emmeans' holds covariates at their mean.
        vapply(covariate, function(x) {
          paste0("with ", x, " at its mean of ", .fmt_num(mean(data[[x]]), .decimals(stats::sd(data[[x]]))))
        }, character(1))
      ), collapse = ", ")
    }
  }
  # ART-C simple effects are adjusted with p.adjust(), which knows no Tukey,
  # Sidak, Scheffe or multivariate-t; those fall back to Holm, and the methods
  # text has to name what was actually applied.
  simple_adjust <- unique(tab$adjust[grepl(" | ", tab$term, fixed = TRUE)])
  list(emmeans = grids, contrast_grids = cons, contrasts = tab, simple = simple,
       simple_adjust = if (length(simple_adjust) == 1L) simple_adjust else adjust)
}


# Internal: rank-biserial correlations with two-sided 95% CIs for ART-C
# contrasts, whose estimates are differences in aligned ranks and have no
# meaning on the outcome scale. Computed on the raw outcome with the helper of
# reportArtCon(): matched pairs on per-participant means for a within factor,
# independent groups otherwise; a simple effect uses the rows at its `by`
# levels (`at`: a character matrix with one row per contrast and one named
# column per `by` factor, or NULL). The sign follows the contrast's t statistic.
.art_contrast_effect_sizes <- function(tab, f, at, rec, data) {
  tab[c("r_rb", "r_rb_low", "r_rb_high")] <- NA_real_
  y <- rec$outcome
  id <- rec$cluster
  paired <- !is.null(id) && isTRUE(rec$within[[f]])
  for (i in seq_len(nrow(tab))) {
    es <- tryCatch({
      d <- data
      for (v in colnames(at)) d <- d[as.character(d[[v]]) == at[i, v], , drop = FALSE]
      d[[f]] <- as.character(d[[f]])
      if (!paired && !is.null(id)) {
        # A between-subjects factor of a clustered design: one value per
        # participant (the mean over the other conditions), not one per row.
        d <- stats::aggregate(d[y], d[c(id, f)], mean)
      }
      .art_con_effect_size(d, f, y, tab$level1[[i]], tab$level2[[i]],
        paired = paired, id = if (paired) id
      )
    }, error = function(e) NULL)
    if (is.null(es)) next
    sgn <- if (isTRUE(tab$statistic[[i]] < 0)) -1 else 1
    lims <- if (sgn < 0) -c(es$high, es$low) else c(es$low, es$high)
    tab$r_rb[[i]] <- sgn * es$r
    tab$r_rb_low[[i]] <- lims[[1]]
    tab$r_rb_high[[i]] <- lims[[2]]
  }
  tab
}


# Internal: "\textit{A} vs.\ \textit{B}" for one row of a contrast table.
.contrast_tex <- function(r) {
  if (anyNA(c(r$level1, r$level2))) {
    return(paste0("\\textit{", latex_escape(r$contrast), "}"))
  }
  paste0("\\textit{", latex_escape(r$level1), "} vs.\\ \\textit{", latex_escape(r$level2), "}")
}


# Internal: where a row of a contrast table compares the levels, e.g.
# " (at b = b1, averaged over c)"
.contrast_at <- function(r) {
  at <- c(if (!is.na(r$by)) paste("at", r$by), if (!is.null(r$averaged) && !is.na(r$averaged)) r$averaged)
  if (length(at) == 0L) "" else paste0(" (", latex_escape(paste(at, collapse = ", ")), ")")
}


# Internal: one sentence per post-hoc contrast, from the adjusted `$contrasts`
# table (multiplicity-adjusted p, CIs on the table's scale). Used for mixed-model
# reports in place of the unadjusted treatment-coded coefficient sentences.
.contrast_sentences <- function(con, dv, alpha = 0.05, conf_level = 0.95, ratio_label = "ratio") {
  if (is.null(con) || nrow(con) == 0L) {
    return(character(0))
  }
  dv_tex <- latex_escape(dv)
  # Comparisons flagged as averaged over a significant interaction are not
  # written out; the simple effects carry the follow-up.
  if (!is.null(con$note)) con <- con[is.na(con$note), , drop = FALSE]
  if (nrow(con) == 0L) {
    return(character(0))
  }
  vapply(seq_len(nrow(con)), function(i) {
    r <- con[i, ]
    vars <- strsplit(r$term, " | ", fixed = TRUE)[[1]]
    contrast <- .contrast_tex(r)
    at <- .contrast_at(r)
    lab <- switch(r$scale,
      `odds ratio` = "OR", ratio = ratio_label,
      `log odds (latent)` = "b_{\\mathrm{logit}}", "b"
    )
    # Latent-scale log odds differences are also given as odds ratios.
    or_txt <- if (identical(r$scale, "log odds (latent)") && !is.na(r$estimate)) {
      paste0(" ($OR = ", .fmt_or(exp(r$estimate)), "$)")
    } else {
      ""
    }
    lrt <- identical(r$test, "LRT")
    stat <- if (is.na(r$statistic)) {
      ""
    } else if (lrt) {
      paste0(", ", .fmt_stat("chisq", r$statistic, r$df))
    } else if (!is.na(r$df) && is.finite(r$df)) {
      paste0(", ", .fmt_stat("t", r$statistic, r$df))
    } else {
      paste0(", ", .fmt_stat("z", r$statistic))
    }
    adj <- if (.adjustment_is_none(r$adjust)) "" else paste0(", ", .adjust_label(r$adjust), "-adjusted")
    p_na <- is.na(r$p.value)
    padj <- if (.adjustment_is_none(r$adjust)) c("p", "pminor") else c("padj", "padjminor")
    verdict <- if (p_na) "could not be assessed" else if (r$p.value < alpha) "was significant" else "was not significant"
    p_txt <- if (p_na) "$p$ = NA" else .fmt_p_macro(r$p.value, padj[[1]], padj[[2]])
    values <- .fmt_estimate(c(r$estimate, r$lower.CL, r$upper.CL))
    if (identical(r$scale, "aligned ranks")) {
      # The ART-C estimate is a difference in aligned ranks: report the test
      # and the rank-biserial correlation on the raw outcome instead.
      es <- if (!is.null(r$r_rb)) .es_clause("r_{rb}", r$r_rb, r$r_rb_low, r$r_rb_high) else ""
      return(paste0(
        "The ART-C contrast ", contrast, " of \\textit{", latex_escape(vars[[1]]), "}", at, " on ", dv_tex, " ",
        verdict, " (", sub("^, ", "", stat), if (nzchar(stat)) ", " else "", p_txt, adj, es, ")."
      ))
    }
    if (identical(r$scale, "mean rank")) {
      return(paste0(
        "Dunn's test of ", contrast, " of \\textit{", latex_escape(vars[[1]]), "} on ", dv_tex, " ",
        verdict, " (", sub("^, ", "", stat), ", ", p_txt, adj, ")."
      ))
    }
    head <- paste0("The contrast ", contrast, " of \\textit{", latex_escape(vars[[1]]), "}", at, " on ", dv_tex, " ", verdict)
    if (p_na && !lrt && identical(r$scale, "difference") && is.na(r$SE) && !is.na(r$estimate)) {
      return(paste0(head, ", because the difference does not vary ($", lab, " = ", values[[1L]], "$)."))
    }
    if (lrt && anyNA(r[c("estimate", "lower.CL", "upper.CL")])) {
      # Infinite, or between two conditions with the same single value: no interval
      est <- if (!is.na(r$estimate)) paste0("$", lab, " = ", .fmt_or(r$estimate), "$", or_txt)
      return(paste0(head, " (", paste(c(est, if (nzchar(stat)) sub("^, ", "", stat), p_txt), collapse = ", "), adj, ")."))
    }
    paste0(
      head, " ($", lab, " = ", values[[1L]], "$", or_txt, ", ",
      if (!is.null(r$ci_adjust) && !is.na(r$ci_adjust) && !.adjustment_is_none(r$ci_adjust)) {
        paste0(.adjust_label(r$ci_adjust), "-adjusted ")
      } else {
        ""
      },
      .fmt_percent(conf_level), "\\% CI $[",
      values[[2L]], ", ", values[[3L]], "]$", stat, ", ", p_txt, adj, ")."
    )
  }, character(1))
}


# Internal: Dunn's test as the follow-up of the Kruskal-Wallis route, which
# recommend_test() labels "Kruskal-Wallis + Dunn's test": without it, the methods
# sentence would claim a post-hoc test that was never run. FSA::dunnTest() knows
# the p.adjust() corrections except Hommel; anything else falls back to Holm,
# and the table records what was applied.
.dunn_contrasts <- function(rec, data, adjust, say) {
  if (!requireNamespace("FSA", quietly = TRUE)) {
    warning("Dunn's test could not be computed: the 'FSA' package is not installed.", call. = FALSE)
    return(NULL)
  }
  pred <- rec$predictors[[1]]
  method <- tolower(adjust)
  if (identical(method, "fdr")) method <- "bh"
  if (!method %in% c("holm", "bonferroni", "sidak", "hs", "hochberg", "bh", "by", "none")) {
    say("Dunn's test does not support adjust = \"", adjust, "\"; the comparisons are Holm-adjusted.")
    method <- "holm"
  }
  d <- data[stats::complete.cases(data[c(rec$outcome, pred)]), , drop = FALSE]
  dt <- NULL
  # FSA::dunnTest() prints the omnibus test as a side effect.
  invisible(utils::capture.output(
    dt <- FSA::dunnTest(d[[rec$outcome]], droplevels(as.factor(d[[pred]])), method = method)
  ))
  res <- .dunn_res(dt)
  lookup <- .contrast_pair_lookup(.iv_levels(d, pred))
  pairs <- t(vapply(as.character(res$Comparison), function(l) {
    p <- .match_contrast_pair(l, lookup = lookup)
    if (is.null(p)) c(NA_character_, NA_character_) else p
  }, character(2)))
  tab <- data.frame(
    term = pred, by = NA_character_, contrast = as.character(res$Comparison),
    level1 = pairs[, 1L], level2 = pairs[, 2L],
    estimate = NA_real_, scale = "mean rank", SE = NA_real_, df = NA_real_,
    lower.CL = NA_real_, upper.CL = NA_real_, statistic = res$Z, p.value = res$P.adj,
    adjust = method, note = NA_character_, stringsAsFactors = FALSE, row.names = NULL
  )
  list(emmeans = list(dunn = dt), contrasts = tab, simple = character(0),
       simple_adjust = method, engine = "dunn")
}


# Internal: pairwise Welch t-tests as the follow-up of Welch's ANOVA. Each pair
# has its own standard error and degrees of freedom, so the follow-up does not
# assume the equal variances that the omnibus test avoids. The p-values take the
# requested p.adjust() correction (Holm for the ones it does not know, as for the
# ART-C simple effects) and the intervals Bonferroni, as emmeans does for the
# other routes. NULL for two groups: there the omnibus test is the comparison.
.welch_contrasts <- function(rec, data, adjust, say) {
  pred <- rec$predictors[[1]]
  y <- .vary_constant_cells(data, rec$outcome, pred)$data[[rec$outcome]]
  g <- droplevels(as.factor(data[[pred]]))
  if (nlevels(g) < 3L) {
    return(NULL)
  }
  method <- if (adjust %in% stats::p.adjust.methods) adjust else "holm"
  if (!identical(method, adjust)) {
    say("Welch's t-tests do not support adjust = \"", adjust, "\"; the comparisons are Holm-adjusted.")
  }
  pairs <- t(utils::combn(levels(g), 2L))
  adjusted <- !.adjustment_is_none(method)
  level <- if (adjusted) 1 - 0.05 / nrow(pairs) else 0.95
  rows <- lapply(seq_len(nrow(pairs)), function(i) {
    tt <- tryCatch(
      stats::t.test(y[g == pairs[i, 1L]], y[g == pairs[i, 2L]], conf.level = level),
      error = function(e) {
        warning(
          "The comparison ", pairs[i, 1L], " - ", pairs[i, 2L], " could not be computed: ",
          conditionMessage(e), call. = FALSE
        )
        NULL
      }
    )
    if (is.null(tt)) {
      return(rep(NA_real_, 7L))
    }
    c(tt$estimate[[1]] - tt$estimate[[2]], tt$stderr, tt$parameter, tt$conf.int, tt$statistic, tt$p.value)
  })
  v <- do.call(rbind, rows)
  tab <- data.frame(
    term = pred, by = NA_character_, contrast = paste(pairs[, 1L], "-", pairs[, 2L]),
    level1 = pairs[, 1L], level2 = pairs[, 2L],
    estimate = v[, 1L], scale = "difference", SE = v[, 2L], df = v[, 3L],
    lower.CL = v[, 4L], upper.CL = v[, 5L], statistic = v[, 6L],
    p.value = stats::p.adjust(v[, 7L], method = method), adjust = method,
    ci_adjust = if (adjusted) "bonferroni" else "none", note = NA_character_,
    stringsAsFactors = FALSE, row.names = NULL
  )
  list(contrasts = tab, simple = character(0), simple_adjust = method, engine = "welch")
}


# Internal: the methods sentence describing the post-hoc comparisons.
.contrasts_methods_text <- function(engine, adjust, simple, simple_adjust = adjust, flagged = FALSE) {
  # The one-way follow-ups have one family; name the correction actually applied.
  if (engine %in% c("dunn", "welch")) adjust <- simple_adjust
  how <- if (identical(engine, "dunn")) {
    "Pairwise post-hoc comparisons (Dunn's test, `FSA::dunnTest`)"
  } else if (identical(engine, "welch")) {
    "Pairwise post-hoc comparisons (Welch's t-tests, `stats::t.test`)"
  } else if (identical(engine, "art")) {
    "Pairwise post-hoc comparisons (ART-C contrasts, `ARTool::art.con`)"
  } else if (identical(engine, "lm_hc3")) {
    "Pairwise post-hoc comparisons of the estimated marginal means (`emmeans`, with HC3 standard errors)"
  } else if (identical(engine, "afex_rm")) {
    "Pairwise post-hoc comparisons of the estimated marginal means (`emmeans` with `model = \"multivariate\"`, a separate error term per contrast)"
  } else if (identical(engine, "lmer")) {
    "Pairwise post-hoc comparisons of the estimated marginal means (`emmeans`, Satterthwaite degrees of freedom)"
  } else if (identical(engine, "lrt")) {
    "Pairwise post-hoc comparisons of the estimated marginal means (`emmeans`, likelihood-ratio tests)"
  } else {
    "Pairwise post-hoc comparisons of the estimated marginal means (`emmeans`)"
  }
  adj <- if (identical(tolower(adjust), "none")) {
    " were not adjusted for multiplicity"
  } else {
    paste0(" were ", .adjust_label(adjust), "-adjusted within each factor")
  }
  s <- paste0(how, adj)
  if (length(simple) > 0) {
    s <- paste0(
      s, "; for the significant ",
      paste0("`", gsub(":", "` x `", simple, fixed = TRUE), "`", collapse = " and "),
      " interaction", if (length(simple) > 1) "s" else "",
      ", simple effects of each factor were compared within the levels of the other factor",
      if (any(lengths(strsplit(simple, ":", fixed = TRUE)) > 2L)) "s" else "",
      if (!identical(tolower(simple_adjust), "none")) {
        paste0(", ", .adjust_label(simple_adjust), "-adjusted within each level")
      } else {
        ""
      }
    )
  }
  s <- paste0(s, ".")
  if (isTRUE(flagged)) {
    s <- paste0(
      s, " Comparisons that are averaged over a significant interaction are flagged in ",
      "the `note` column of `$contrasts` and not written out as sentences."
    )
  }
  s
}


#' Fit the model that the data call for, and report it
#'
#' Runs [recommend_test()] to choose an analysis, then actually fits it: coerces
#' the outcome and predictors into the classes that model family needs, builds
#' the random-effect structure for a repeated-measures design, fits, computes
#' post-hoc contrasts with the matching machinery, and produces the APA/LaTeX
#' sentence via this package's reporter for that model family.
#'
#' The point is that the test you justify in the methods section and the model
#' you actually ran are produced by the same call, from the same data, and
#' therefore cannot drift apart -- the failure mode of a pipeline where
#' `recommend_test()` prints advice that someone then re-types by hand.
#'
#' @section What it can fit:
#' Cumulative link models with and without random effects
#' (\pkg{ordinal}), generalized and linear mixed models (\pkg{lme4},
#' \pkg{lmerTest}, \pkg{glmmTMB} for negative-binomial counts), Poisson,
#' negative-binomial (\pkg{MASS}) and logistic GLMs, Type III factorial ANOVA
#' (\pkg{afex}, or \pkg{car}), heteroscedasticity-robust (HC3) factorial ANOVA
#' (\pkg{car}), the aligned rank transform (\pkg{ARTool}), rank-based repeated
#' measures (\pkg{nparLD}), multinomial regression (\pkg{nnet}) and its mixed
#' counterpart (\pkg{glmmTMB}), and the classical one-way ANOVA / Welch /
#' Kruskal-Wallis / Wilcoxon tests. Model packages live in \code{Suggests}: a
#' branch you use needs its package installed, and says which one if it is
#' not.
#'
#' @section Random effects:
#' A repeated-measures model starts from the maximal random-effects structure
#' the design supports (Barr et al., 2013): by-cluster random slopes for every
#' within-cluster factor with repeated rows per cluster and level, numeric
#' covariates with enough repeated observations to estimate a slope, and the
#' interaction slope when there are several trials per cluster and cell. For a binary or
#' nominal outcome with one answer per cell, a slope needs at least three answers per level.
#' The slopes of a binary, count or ordinal outcome are uncorrelated when there are fewer than
#' five clusters per random coefficient, e.g. fewer than 20 participants with four conditions.
#' Such a model assumes that the effects of all conditions vary equally between participants.
#' In simulated counts with 24 participants, six conditions and no effect on average, 7% of
#' the tests were significant when this was true. It was 12% when the largest standard
#' deviation of these effects was 3 times the smallest one, and 15% to 24% when it was 20
#' times the smallest one. Correlated slopes did not have lower rates.
#'
#' When a fit is singular or does not converge, the structure is simplified step
#' by step down to random intercepts; what was dropped, and why, is announced
#' and written into \code{$methods}. A singular final fit is flagged in
#' \code{$singular}.
#'
#' @section Numeric predictors:
#' Mixed, ordinal and multinomial models are fitted by numerical optimization. They
#' get each numeric predictor as \code{scale(x)}, so that its unit does not decide
#' whether the model converges. The coefficients of \code{$model} are therefore per
#' standard deviation. The result sentences give each slope per unit of the data.
#' With interactions, they name the levels and means of the other predictors at which
#' the slope was computed. The test of a factor is taken at the mean of the numeric
#' predictors. \code{re_reduction = "legacy"} fits the numeric predictors of mixed
#' models as they are.
#'
#' @section Post-hoc contrasts:
#' Each categorical predictor gets its own family of pairwise comparisons of
#' its marginal means (averaged over the other factors), adjusted with
#' \code{adjust} within that family. Simple effects -- one factor compared
#' within each level of the others -- are added only for interactions that
#' are in the model and significant in the Type III omnibus test.
#'
#' A comparison that averages over a variable with which the factor interacts
#' significantly describes no existing condition. If there are simple effects with
#' more variables held constant, \code{$contrasts$note} flags the comparison and it
#' is not written out. Otherwise the sentence names what it averages over, e.g.
#' "(at b = b1, averaged over c)". Numeric predictors are held at their mean.
#'
#' Welch's ANOVA is followed up with pairwise Welch t-tests
#' (\code{stats::t.test()}), which do not assume equal variances either, and
#' the Kruskal-Wallis test with Dunn's test (\code{FSA::dunnTest()}). Both take
#' the corrections of [stats::p.adjust()] and use Holm for any other. A test of
#' two groups is the comparison itself, so it has no \code{$contrasts}.
#'
#' Every contrast is written out as a result sentence for the mixed models,
#' the ANOVA routes (\code{aov}, \code{afex}, HC3, Welch and repeated-measures
#' ANOVA), the Kruskal-Wallis test and the aligned rank transform. The
#' sentences name the adjustment of
#' the p-value and of the confidence interval; \pkg{emmeans} cannot invert
#' step-down adjustments such as Holm into intervals and Bonferroni-adjusts
#' those intervals. ART-C contrasts are differences in aligned ranks, so their
#' sentences give the t test and a rank-biserial correlation with a two-sided
#' 95% CI on the raw outcome instead of the estimate. A correlation of 1 or -1
#' has no interval. When the omnibus ART
#' uses \code{Error()} strata, main-effect ART-C contrasts use those strata
#' (each within effect against its own error term), and simple effects come
#' from the random-intercept ART model: ART-C on the strata model cannot
#' estimate cell comparisons across between-subjects levels, and
#' \pkg{ARTool} up to 0.11.2 returns invalid cell contrasts for it.
#'
#' @section Conditions in which all values are equal:
#' Welch's test and the HC3 tests have a limit when the variance of one group goes
#' to zero, e.g. because nobody made an error there. They are computed with a tiny
#' variance in this group, and \code{$methods} says so. For two groups the result
#' is the one of [stats::t.test()]. Every group needs at least two observations. The
#' comparison of two groups with the same single value has p = 1. Two groups with
#' different single values have no test: their comparison is \code{NA}, and an omnibus
#' test that depends on such a comparison is an error. In a repeated-measures ANOVA,
#' two conditions have no test when their difference is the same for all participants.
#'
#' In a model of a binary, count or ordinal outcome, a coefficient is infinite when a
#' condition has only the lowest or only the highest value (separation). A Wald test
#' is then not significant, however large the effect is (Hauck & Donner, 1977). All
#' tests of such a model are likelihood-ratio tests, and \code{$methods} names the
#' condition. An infinite ratio is \code{Inf} or 0 in \code{$contrasts} and has no
#' confidence interval. With fewer than 10 successes or fewer than 10 failures, these
#' tests can find effects too often, and \code{$methods} says so. In simulated data of two
#' factors without an effect, 25% of the tests of the main effects were significant with 3
#' or 4 successes, and 10% with 5 to 8. For a nominal outcome with a \code{cluster}, it was
#' 11% to 15% with 3 to 14 answers in the rarest category, and 29% when this category never
#' occurred in a condition. Without a cluster, it was 10% with fewer than five such answers per
#' coefficient, and 7% with more. Combine rare categories if this makes sense for your question.
#'
#' In a model with interactions, a main effect is an average over all conditions. When
#' all levels of the factor have the same single value in one condition, their
#' difference is not defined there, so this main effect has no test (\code{NA}), and a
#' warning says so. The slope of a numeric predictor is not defined in such a condition,
#' either. Use \code{interaction = FALSE} or leave this condition out. The interaction is
#' tested with the other conditions and has fewer degrees of freedom.
#' The same happens in a model of a nominal outcome when a category never occurs in a
#' condition.
#'
#' @section Quadrature:
#' The likelihood of a mixed model for a binary, count or ordinal outcome is an integral
#' over the random effects. The default of the fitting functions is the Laplace
#' approximation, which is far off when a participant has few binary answers. A model with
#' one random intercept in \code{lme4::glmer()} or \code{ordinal::clmm()} is fitted with
#' adaptive Gauss-Hermite quadrature: \code{nAGQ = 20}, or 50 when the SD of the random
#' intercepts is above 5. These functions have no quadrature for several random effects,
#' and \code{glmmTMB::glmmTMB()} has none at all.
#'
#' The optimizer for \code{lme4::glmer()} is \code{bobyqa}. The default of \pkg{lme4} often
#' stops below the maximum of the likelihood without a message. In simulated yes/no data
#' with several random effects, this changed p-values by up to .065. The tolerance is
#' \code{tolPwrss = 1e-10}. With the default, \pkg{lme4} can return standard errors that are
#' far too small, in 2 of 1460 simulated models.
#'
#' @section Participants who differ extremely:
#' Some participants give almost the same answer in all trials of a condition. The random
#' effects of a model for yes/no answers or ratings then have a very large SD, and its
#' p-values can be far too small. \code{fit_recommended()} compares one value per cluster and
#' combination of the predictors instead: the share of successes, the mean rating or the mean
#' count. A warning and \code{$methods} say so, and \code{recommendation$outcome_type} is
#' \code{"continuous"}. In simulated data without an effect, 3% to 5% of these tests were
#' significant. With the mixed model, it was up to 83%.
#'
#' This happens when a model with several random terms has an SD above 10 (ratings: above 5)
#' on the scale of the linear predictor, or a model with one random intercept an SD above 20.
#' It also happens when a model cannot be estimated with one of its random terms, although
#' no variance is zero.
#'
#' With one random intercept and an SD above 5, the standard errors of
#' \code{ordinal::clmm()} are not reliable. All tests of such a model are
#' likelihood-ratio tests, and its estimates have no confidence interval.
#'
#' With few trials per condition, a model with correlated random slopes can have a huge SD
#' and p-values that are far too small. Above 5, uncorrelated components replace the
#' slopes, e.g. \code{(1 | id) + (1 | id:cond)}. In simulated yes/no data with 2 or 3 trials
#' and an effect that differs much between participants, but is zero on average, 16% of the
#' tests with correlated slopes were significant, and 5% of those with uncorrelated
#' components.
#'
#' @section Nominal outcomes:
#' A multinomial model compares each category with a reference category, and the
#' test of a predictor covers all of these comparisons. Independent observations
#' get Type III likelihood-ratio tests. An outcome with two categories is binary.
#'
#' When the only predictor is a condition that varies within participants, a permutation test
#' compares the answers of each participant. With one answer per condition, this is the
#' generalized Cochran-Mantel-Haenszel test (\code{coin::cmh_test()}; Agresti, 2013). With
#' several answers, the same test compares the shares of the answers
#' (\code{coin::independence_test()}; Hothorn et al., 2006). The p-value comes from 99,999
#' random permutations with a fixed seed. Participants who always give the
#' same answer or who have only one condition have no information about the effect.
#'
#' In simulations with 16 participants, three conditions and no effect, 5% of these tests
#' were significant. With one answer per condition, it was 16% for a mixed model. The
#' conditions should have similar numbers of answers: with 1, 10 and 10 answers, 7% to 9% of
#' the tests were significant.
#' \code{random_slopes} requests the mixed model, with random intercepts per participant
#' (\code{character(0)}) and also per participant and condition (the name of the predictor).
#'
#' All other designs with a \code{cluster} get a mixed model. With one answer per combination
#' of conditions, it often cannot be estimated: the SD of a random effect becomes larger than
#' 20. Its likelihood-ratio tests are missing then, and a warning says so. Test one predictor
#' at a time, or combine predictors that vary within participants, e.g. with
#' \code{interaction(data$a, data$b)}.
#'
#' The mixed model has independent random effects for each category: an intercept per
#' cluster and, when trials repeat, one per cluster and condition, e.g.
#' \code{(1 | id) + (1 | id:cond)}. A numeric predictor gets an uncorrelated random slope.
#' \code{glmmTMB::glmmTMB()} fits it with REML as the equivalent Poisson model of the
#' number of rows with each category (Chen & Kuo, 2001), and \code{$model} is this Poisson
#' model. Its tests are the Type III Wald tests of the interactions with the outcome. They
#' do not depend on the choice of the reference category. Likelihood-ratio tests
#' (\code{omnibus_test = "LRT"}) use maximum likelihood. Pairwise contrasts are not
#' computed.
#'
#' @param data The data frame. Column names can contain any character. The model is
#'   fitted on syntactic versions of names such as \code{Time (s)} or
#'   \code{estimate} (a column of the \pkg{emmeans} tables). \code{$model} shows
#'   these versions, and \code{$emmeans} shows them for names that \pkg{emmeans}
#'   uses itself. All other results have the names of the data.
#' @param outcome The dependent variable (column name as string).
#' @param predictors Character vector of independent variable column names. Each
#'   column needs at least two different values. A time difference keeps its
#'   unit, and dates count from the first one, in days or seconds.
#' @param cluster Optional column identifying the subject or cluster for
#'   repeated-measures data -- the random-effect grouping factor.
#' @param design One of \code{"auto"} (default; clustered when some
#'   \code{cluster} has several rows), \code{"between"}, or \code{"within"}.
#' @param outcome_type \code{"auto"} (default; use [classify_outcome()]) or an
#'   explicit \code{"continuous"}, \code{"ordinal"}, \code{"binary"},
#'   \code{"count"}, \code{"nominal"} to override the classification. Pass it
#'   when the automatic choice is wrong -- a 1-7 Likert item and a small count
#'   are genuinely ambiguous from the data alone.
#' @param ordinal_max_levels Passed to [classify_outcome()]. Default 11.
#' @param interaction Logical. With more than one predictor, fit the full
#'   factorial model (\code{TRUE}, default) or main effects only
#'   (\code{FALSE}). The aligned rank transform always needs the full model, so
#'   \code{FALSE} is refused on that route. A design without observations in one
#'   of the cells is refused with \code{TRUE}, because its main effects are not
#'   defined in a model with interactions.
#' @param contrasts Logical. Compute post-hoc contrasts between the levels of
#'   the categorical predictors. Default \code{TRUE}.
#' @param adjust Multiplicity adjustment for those contrasts, passed to
#'   \pkg{emmeans} or \pkg{ARTool}. Default \code{"holm"}.
#' @param sink_to Optional path of a \code{.tex} file; the methods sentence and
#'   the result sentence are written there (LaTeX-escaped) so a manuscript can
#'   \code{\\input{}} them.
#' @param verbose Logical. If \code{TRUE} (default), report every coercion, the
#'   model being fitted, and every simplification of the random effects.
#' @param factors Optional character vector naming the numeric predictors that
#'   are categorical (condition codes); see [recommend_test()]. \code{NULL}
#'   (default) decides from the data, and every resulting coercion is
#'   announced.
#' @param random_slopes Optional character vector of by-cluster random-slope
#'   predictor names; \code{NULL} selects slopes from the design and
#'   \code{character(0)} requests random intercepts only. See [recommend_test()].
#' @param alpha Significance level used in the result sentences ("was
#'   significant") and to decide which interactions get simple-effect
#'   follow-ups. Default 0.05. The ART and nparLD reporters
#'   ([reportART()], [reportNparLD()]) have their own fixed level.
#' @param selection \code{"prespecified"} (default) chooses the analysis of a
#'   continuous outcome from the measurement scale and the design only
#'   (Welch's test for independent groups, Type III HC3 tests for factorial
#'   between-subjects designs, a linear mixed model or repeated-measures ANOVA
#'   for clustered data); no rank-based test is chosen, and the Shapiro-Wilk
#'   and Brown-Forsythe results are stored in
#'   \code{recommendation$assumptions} as diagnostics only. \code{"pretest"}
#'   reproduces the routing of colleyRstats 0.3.2 and earlier (a residual
#'   Shapiro-Wilk test chooses between parametric and rank-based tests). Known
#'   problem of \code{"pretest"}: normal but heteroscedastic data are routed to
#'   rank tests, which do not protect against unequal variances. See
#'   [recommend_test()].
#' @param rm_method \code{"anova"} (default): a complete repeated-measures
#'   design (within factors only, or mixed with between-subjects factors) with
#'   a continuous outcome, one value per participant and within cell, and
#'   either a within factor with more than two levels or several within
#'   factors is analysed with a repeated-measures ANOVA
#'   (\code{afex::aov_car()}, \code{Error(id/(W1*W2))}, Greenhouse-Geisser
#'   corrected degrees of freedom, generalized eta squared) and post hoc
#'   contrasts from \code{emmeans} with \code{model = "multivariate"} (a
#'   separate error term per contrast). \code{"lmm"} fits the 0.3.2 model,
#'   \code{lmer(y ~ cond + (1 | id))}, which assumes compound symmetry. A
#'   main-effects-only model (\code{interaction = FALSE}) is always a mixed
#'   model. See [recommend_test()].
#' @param art_error Error term of the aligned rank transform in a complete
#'   repeated-measures design with one value per participant and within cell:
#'   \code{"strata"} (default, \code{Error(id/(W1*W2))} over the within
#'   factors) or \code{"mixed"} (the
#'   0.3.2 random intercept \code{(1 | id)}). The result sentences name the
#'   error term.
#'
#' @param re_reduction How the random-effects structure of a mixed model is reduced
#'   when the full structure fails. \code{"stepwise"} (default) fits the full
#'   structure with correlated random slopes first. Each fit of an \pkg{lme4}
#'   model that is singular, almost singular or does not converge is repeated with two
#'   other optimizers, and the converged fit with the
#'   highest likelihood is used. A singular fit is preferred to another one with the
#'   same likelihood. If the full structure is still singular or does not
#'   converge, uncorrelated variance components replace the random slopes. For a
#'   factor this is a random intercept per combination of cluster and level, e.g.
#'   \code{(1 | id) + (1 | id:a)} (complex random intercepts; Scandola & Tidoni,
#'   2024). For a numeric predictor it is \code{(0 + scale(x) | id)}. With more than
#'   two levels, \code{(1 | id:a)} assumes that all differences between levels vary
#'   equally between participants (sphericity). A binary, count or ordinal outcome with
#'   fewer than five clusters per random coefficient gets these components from the
#'   start, because its tests with correlated slopes find effects too often. Components
#'   that are practically zero are then removed one at a time, the smallest first.
#'   The random intercept of the cluster is removed only when its variance is zero and
#'   another component stays. This does not change the model, but the standard errors
#'   of \pkg{lme4} are less accurate with a variance of zero. Every step is recorded in
#'   \code{$random_effects_steps} and \code{$methods}. A fit counts as singular when
#'   a component of the random effects has a standard deviation below 1% of the
#'   residual one, or below 0.01 on the scale of the linear predictor in a
#'   generalized or cumulative link model. For correlated slopes this is the
#'   smallest principal component of their contribution to the linear predictor,
#'   which depends neither on the order of the factor levels nor on the unit of a
#'   numeric predictor. In a generalized or cumulative link model, correlated slopes
#'   whose random effects have a standard deviation above 5 count as singular, too,
#'   see "Participants who differ extremely".
#'   \code{"legacy"} is the 0.3.2 rule: full structure,
#'   main-effect slopes only, then intercepts only. It drops every slope when one
#'   variance component is degenerate, which inflates the type I error of the
#'   corresponding fixed effects (Barr et al., 2013).
#'
#' @param omnibus_test Test of the terms in a model of a binary, count, ordinal or
#'   nominal outcome: \code{"Wald"} (default) or \code{"LRT"}. \code{"LRT"} gives Type
#'   III likelihood-ratio tests, for which the model is refitted under the null
#'   hypothesis of each term. This takes longer. Wald chi-square tests of mixed
#'   models are liberal with few clusters (Bolker et al., 2009). The sentences and
#'   \code{$methods} name the test. The tests of continuous outcomes do not change, and
#'   a nominal outcome without a \code{cluster} always gets likelihood-ratio tests.
#'
#' @param equivalence_bounds \code{NULL} (default) or equivalence bounds in raw
#'   units of the outcome: one positive number (symmetric, \eqn{\pm\Delta}) or
#'   \code{c(lower, upper)}. A non-significant contrast cannot show that there is
#'   no effect (Lakens, 2017); with bounds, each contrast is also tested for
#'   equivalence with two one-sided tests (TOST), stored in \code{$equivalence}
#'   and written as a sentence for every non-significant contrast. Contrasts
#'   from \pkg{emmeans} use \code{emmeans::test(side = "equivalence")} with the
#'   same \code{adjust}; this accepts one symmetric \code{delta} only, so
#'   asymmetric bounds there are an error. The Welch and Wilcoxon routes (no
#'   \pkg{emmeans} contrasts) use \code{TOSTER::t_TOST()} for each pair of
#'   groups or \code{TOSTER::wilcox_TOST()}, which also take asymmetric bounds.
#'   Only outcomes analysed on the raw scale (linear and rank-free continuous
#'   routes) are supported; the package \pkg{TOSTER} is needed for the
#'   Welch and Wilcoxon routes. Bayes factors are not provided.
#'
#' @return An object of class \code{"colley_fit"}: a list with
#'   \code{recommendation} (the [recommend_test()] object, updated to record
#'   the function, call and random effects actually used), \code{formula},
#'   \code{model} (the fitted object), \code{data} (the final analyzed data,
#'   with model coercions and any incomplete-participant exclusions applied),
#'   \code{engine}, \code{model_function} (the function actually called, e.g.
#'   \code{"lmerTest::lmer"}),
#'   \code{random} (the random-effects terms kept), \code{random_effects_steps}
#'   (a data frame with one row per random-effects fit tried: \code{step},
#'   \code{formula}, \code{random}, \code{singular}, \code{converged};
#'   \code{NULL} for other routes), \code{singular} and
#'   \code{converged} (flags), \code{separation} (if a coefficient is infinite, the
#'   conditions with only one outcome value or without a category of a nominal
#'   outcome; an empty vector with the attribute \code{why} if the standard errors
#'   are not valid for another reason; otherwise \code{NULL}),
#'   \code{anova} (the omnibus table: term, df1, df2,
#'   statistic, stat_name, p, method; \code{NULL} for \pkg{nparLD}, whose tests are in
#'   \code{model} and \code{text}), \code{emmeans} (a named list of the estimated
#'   marginal means grids) and \code{contrasts} (a data frame with one row per
#'   comparison: \code{term}, \code{by}, \code{contrast}, \code{level1} and
#'   \code{level2} (the two levels compared, named as in the data),
#'   \code{estimate}, \code{scale}, \code{SE}, \code{df}, confidence limits,
#'   \code{statistic}, \code{p.value}, \code{adjust}, \code{ci_adjust} for
#'   \pkg{emmeans} contrasts and Welch t-tests, \code{r_rb}, \code{r_rb_low},
#'   \code{r_rb_high} for ART-C contrasts, \code{test} (\code{"LRT"}) if
#'   likelihood-ratio tests replace Wald tests, \code{note} and \code{averaged}, see
#'   "Post-hoc contrasts"; or \code{NULL}), \code{equivalence} (a data frame with one
#'   row per equivalence test, or \code{NULL}), \code{proportional_odds} (for
#'   cumulative link models: \code{note}, the tables \code{nominal} and
#'   \code{scale}, and \code{violated}, which is \code{NA} when no test was significant
#'   and at least one could not be computed), \code{warnings} (those of the fitting
#'   functions), \code{methods} (plain
#'   text), \code{methods_tex} (LaTeX-escaped), \code{text} (result sentences,
#'   LaTeX), and \code{sentences} (\code{methods_tex} and \code{text}, in
#'   manuscript order -- what \code{sink_to} writes). A \code{print} method
#'   summarises it.
#' @export
#' @seealso [recommend_test()] for the choice alone, [plot_fit()] for a figure
#'   using this model's tests, [analyze_and_report()] for the figure-plus-sentence
#'   path through \pkg{ggstatsplot}.
#' @references Agresti, A. (2013). \emph{Categorical data analysis} (3rd ed.). Wiley.
#'
#'   Barr, D. J., Levy, R., Scheepers, C., & Tily, H. J. (2013).
#'   Random effects structure for confirmatory hypothesis testing: Keep it
#'   maximal. \emph{Journal of Memory and Language, 68}(3), 255--278.
#'
#'   Bates, D., Kliegl, R., Vasishth, S., & Baayen, H. (2015). Parsimonious mixed
#'   models. \doi{10.48550/arXiv.1506.04967}
#'
#'   Chen, Z., & Kuo, L. (2001). A note on the estimation of the multinomial logit model
#'   with random effects. \emph{The American Statistician, 55}(2), 89--95.
#'   \doi{10.1198/000313001750358545}
#'
#'   Hauck, W. W., & Donner, A. (1977). Wald's test as applied to hypotheses in logit
#'   analysis. \emph{Journal of the American Statistical Association, 72}(360a),
#'   851--853. \doi{10.1080/01621459.1977.10479969}
#'
#'   Hothorn, T., Hornik, K., van de Wiel, M. A., & Zeileis, A. (2006). A Lego system for
#'   conditional inference. \emph{The American Statistician, 60}(3), 257--263.
#'   \doi{10.1198/000313006X118430}
#'
#'   Matuschek, H., Kliegl, R., Vasishth, S., Baayen, H., & Bates, D. (2017).
#'   Balancing Type I error and power in linear mixed models. \emph{Journal of
#'   Memory and Language, 94}, 305--315.
#'
#'   Scandola, M., & Tidoni, E. (2024). Reliability and feasibility of linear mixed
#'   models in fully crossed experimental designs. \emph{Advances in Methods and
#'   Practices in Psychological Science, 7}(1). \doi{10.1177/25152459231214454}
#'
#' @examples
#' \donttest{
#' set.seed(1)
#' d <- data.frame(
#'   id = factor(rep(1:20, each = 3)),
#'   cond = factor(rep(c("A", "B", "C"), times = 20)),
#'   score = rnorm(60)
#' )
#' if (requireNamespace("lme4", quietly = TRUE)) {
#'   fit <- fit_recommended(d, outcome = "score", predictors = "cond", cluster = "id")
#'   fit
#' }
#' }
fit_recommended <- function(data, outcome, predictors = NULL, cluster = NULL,
                            design = c("auto", "between", "within"),
                            outcome_type = c(
                              "auto", "continuous", "ordinal",
                              "binary", "count", "nominal"
                            ),
                            ordinal_max_levels = 11L,
                            interaction = TRUE, contrasts = TRUE,
                            adjust = "holm", sink_to = NULL, verbose = TRUE,
                            factors = NULL, random_slopes = NULL, alpha = 0.05,
                            selection = c("prespecified", "pretest"),
                            rm_method = c("anova", "lmm"), art_error = c("strata", "mixed"),
                            re_reduction = c("stepwise", "legacy"),
                            omnibus_test = c("Wald", "LRT"), equivalence_bounds = NULL) {
  not_empty(data)
  not_empty(outcome)
  .check_alpha(alpha)
  design <- match.arg(design)
  outcome_type <- match.arg(outcome_type)
  selection <- match.arg(selection)
  rm_method <- match.arg(rm_method)
  art_error <- match.arg(art_error)
  re_reduction <- match.arg(re_reduction)
  omnibus_test <- match.arg(omnibus_test)
  eq_bounds <- .check_equivalence_bounds(equivalence_bounds)
  .check_columns(data, c(outcome, predictors, cluster))
  if (identical(outcome_type, "auto") && .is_time(data[[outcome]])) outcome_type <- "continuous"
  data <- as.data.frame(data)

  map <- .safe_names(data, c(outcome, predictors, cluster))
  if (length(map) > 0L) {
    new <- function(x) {
      hit <- which(x %in% names(map))
      replace(x, hit, map[x[hit]])
    }
    names(data) <- new(names(data))
    fit <- .with_data_names(map = map, fit_recommended(
      data, new(outcome), new(predictors), new(cluster),
      design = design, outcome_type = outcome_type, ordinal_max_levels = ordinal_max_levels,
      interaction = interaction, contrasts = contrasts, adjust = adjust, verbose = verbose,
      factors = new(factors), random_slopes = new(random_slopes), alpha = alpha,
      selection = selection, rm_method = rm_method, art_error = art_error,
      re_reduction = re_reduction, omnibus_test = omnibus_test, equivalence_bounds = equivalence_bounds
    ))
    if (!is.null(sink_to)) .write_tex(fit$sentences, sink_to)
    return(fit)
  }

  # recommend_test() accepts this combination and writes a `cluster_id`
  # placeholder into its fit_call string, but there is nothing to fit a random
  # effect on, so the model would fail deep inside lme4 with "object cluster_id
  # not found".
  if (identical(design, "within") && is.null(cluster)) {
    stop(
      "`design = \"within\"` means repeated measures, so `cluster` must name the ",
      "column identifying the subject each measurement came from.",
      call. = FALSE
    )
  }

  raw <- data
  data <- .plain_numbers(raw, c(outcome, predictors), dates = TRUE, verbose = isTRUE(verbose))
  recommend <- function(type = outcome_type, slopes = random_slopes) {
    recommend_test(
      data,
      outcome = outcome, predictors = predictors, cluster = cluster, design = design,
      outcome_type = type, ordinal_max_levels = ordinal_max_levels, factors = factors,
      random_slopes = slopes, selection = selection, rm_method = rm_method, art_error = art_error
    )
  }
  rec <- recommend()
  # The old reduction can drop all random slopes. The model then takes differences between
  # participants in the effect of a condition as over-dispersion, and so does this check.
  if (identical(re_reduction, "legacy") && identical(rec$outcome_type, "count") &&
      length(rec$random$slopes) > 0L && !isTRUE(rec$dispersion$overdispersed)) {
    random <- rec$random
    rec <- recommend(slopes = character(0))
    rec$random <- random
  }
  # A repeated-measures ANOVA is the full factorial model; a main-effects-only
  # model is a mixed model.
  if (!isTRUE(interaction) && length(predictors) > 1L &&
      identical(rec$model_function, "afex::aov_car") && isTRUE(rec$clustered)) {
    if (isTRUE(verbose)) {
      message("`interaction = FALSE` cannot be fitted as a repeated-measures ANOVA; using a linear mixed model (rm_method = \"lmm\").")
    }
    rm_method <- "lmm"
    rec <- recommend()
  }

  if (length(predictors) == 0 && !isTRUE(rec$clustered)) {
    stop(
      "fit_recommended() compares conditions, but no predictor was given. ",
      "Pass `predictors`, or model the outcome directly.",
      call. = FALSE
    )
  }

  # Every engine fits the complete cases that recommend_test() judged. ARTool and
  # nparLD refuse a missing value outright ("cannot be performed when fixed effects
  # have missing data"), and the others would each drop their own rows silently.
  analysed <- c(outcome, predictors, cluster)
  complete <- stats::complete.cases(data[analysed])
  if (!all(complete)) {
    if (isTRUE(verbose)) {
      message(
        "Dropped ", sum(!complete), " row", if (sum(!complete) == 1L) "" else "s",
        " with a missing value in ", paste0("`", analysed, "`", collapse = ", "), "."
      )
    }
    data <- data[complete, , drop = FALSE]
  }
  data <- .drop_unused_levels(data, c(predictors, cluster))

  # nparLD needs complete participants rather than merely complete rows. Apply
  # this exclusion before the final recommendation, so its assumptions and
  # manuscript sample counts describe exactly the observations fitted below.
  # The residuals of these participants can look normal. The linear model would then
  # use all participants again, and their residuals are not, so nparLD stays.
  excluded <- NULL
  if (identical(rec$model_function, "nparLD::nparLD")) {
    completed <- .complete_within(
      data, cluster, predictors, outcome,
      context = if (isTRUE(verbose)) paste0("nparLD analysis of '", outcome, "': ") else NULL
    )
    n_excluded <- length(completed$dropped_subjects)
    if (n_excluded > 0L) {
      data <- .drop_unused_levels(completed$data, c(predictors, cluster))
      again <- recommend(type = rec$outcome_type)
      same <- identical(again$model_function, rec$model_function)
      if (same) rec <- again else rec[c("n_obs", "n_clusters")] <- again[c("n_obs", "n_clusters")]
      excluded <- paste0(
        "nparLD needs a value in every condition, so ", n_excluded, " of ", n_excluded + completed$n_subjects,
        " levels of `", cluster, "` were excluded.",
        if (!same) " The test of normality includes them."
      )
    }
  }

  data <- .fit_coerce(
    data, outcome, predictors, cluster,
    outcome_type = rec$outcome_type, categorical = rec$categorical, verbose = verbose
  )
  if (isTRUE(interaction)) {
    .check_cells(data, names(which(rec$categorical)), rank_based = grepl("rank-based", rec$family, fixed = TRUE))
  }
  .check_fixed_effects(rec, data, interaction)

  fit <- .fit_dispatch(rec, data, interaction = interaction, verbose = verbose, re_reduction = re_reduction)

  invalid <- .invalid_tests(fit, outcome)
  if (!is.null(invalid)) {
    invalid <- paste0("A ", rec$recommendation, " (`", fit$fun, "`) is not reliable for these data. ", invalid)
    if (identical(re_reduction, "stepwise")) {
      if (!is.null(eq_bounds)) .check_equivalence_supported(fit, rec, eq_bounds)
      means <- .cell_means(raw, rec)
      out <- tryCatch(fit_recommended(
        eval(str2lang(means$call), list(your_data = raw)), outcome, predictors, cluster,
        outcome_type = "continuous", interaction = interaction, contrasts = contrasts,
        adjust = adjust, verbose = FALSE, factors = names(which(rec$categorical)), alpha = alpha,
        selection = selection, rm_method = rm_method, art_error = art_error
      ), error = identity)
      if (!inherits(out, "error")) {
        if (identical(omnibus_test, "LRT") && isTRUE(verbose)) .say_no_lrt(out$recommendation$recommendation)
        return(.instead(out, paste0(invalid, " The analysis uses ", means$what, " instead."), means, sink_to, verbose))
      }
      invalid <- paste0(invalid, " An analysis of ", means$what, " is not possible: ", conditionMessage(out))
    }
    fit$warnings <- c(fit$warnings, invalid)
  }
  fit$call_str <- .raw_data_call(fit$call_str, raw, utils::modifyList(rec, list(random = list(term = fit$random))))
  if (isTRUE(verbose)) {
    message("Fitted: ", rec$recommendation, " -- ", fit$call_str)
  }

  # With an infinite coefficient, all tests are likelihood-ratio tests.
  nominal <- fit$engine %in% c("multinom", "multinom_mixed")
  by_likelihood <- fit$engine %in% c("glm", "glmnb", "clm", "glmer", "glmmtmb", "clmm", "multinom_mixed")
  if (by_likelihood && !nominal) fit$separation <- .separation(fit$model)
  separated <- !is.null(fit$separation)
  lrt <- identical(fit$engine, "multinom") || (by_likelihood && (separated || identical(omnibus_test, "LRT")))
  few_events <- if (lrt) .few_events_text(fit$model, outcome, if (nominal) data[[outcome]])
  if (identical(omnibus_test, "LRT") && !lrt && isTRUE(verbose)) .say_no_lrt(rec$recommendation)
  if (separated && isTRUE(verbose)) {
    message(.separation_text(fit$separation, outcome, nominal), " All tests are likelihood-ratio tests.",
      if (!is.null(few_events)) paste0(" ", few_events))
  }
  if (separated && !nominal && !adjust %in% stats::p.adjust.methods) {
    if (isTRUE(verbose)) message("Likelihood-ratio tests cannot be ", .adjust_label(adjust), "-adjusted, so Holm's method is used.")
    adjust <- "holm"
  }

  # The normality check describes the fitted model. Where it chose the test, or the
  # test has no such residuals, the text names the model that was checked.
  nt <- rec$assumptions$normality
  if (!is.null(nt$formula)) {
    if (identical(selection, "prespecified") && inherits(fit$model, c("lm", "merMod"))) {
      nt <- .normality_of(fit$model, nt$model, stats::formula(fit$model), fit[c("converged", "singular", "warnings")])
      nt$probe$formula <- nt$formula
    } else {
      nt$tested <- paste0(nt$tested, " `", gsub("`", "", nt$formula, fixed = TRUE), "`")
    }
    rec$assumptions$normality <- nt
    rec$assumptions$normal <- nt$normal
    rec$assumptions$probe$normality <- nt$probe
  }

  # Say what the final model's fitting produced. Singular-fit chatter is
  # replaced by the explicit flag and note below; warnings are passed on.
  if (isTRUE(verbose) && !is.null(fit$dropped)) {
    message(
      "The random-effects structure was simplified to ", fit$random, " because the ",
      "richer fit was ", fit$dropped, "."
    )
  }
  for (w in unique(fit$warnings)) warning(w, call. = FALSE)
  if (isTRUE(verbose)) {
    for (m in unique(fit$messages)) {
      if (!grepl("singular", m, ignore.case = TRUE)) message(trimws(m))
    }
  }

  # A result that could not be computed is a warning whatever `verbose` says,
  # and is kept in $warnings. The omnibus test and a comparison can have the same reason.
  record <- function(w) {
    if (conditionMessage(w) %in% fit$warnings) invokeRestart("muffleWarning")
    fit$warnings <<- c(fit$warnings, conditionMessage(w))
  }

  # Type III omnibus tests: from the fitted ANOVA table where the engine has
  # one, otherwise computed from the model.
  omni <- fit$anova
  if (is.null(omni) && (nominal || fit$reporter %in% c("report_glmm", "report_clmm"))) {
    omni <- withCallingHandlers(
      tryCatch(if (nominal) .omnibus_nominal(fit, rec, data, lrt) else .omnibus_table(fit$model, lrt = lrt), error = function(e) {
        warning("Type III omnibus tests could not be computed: ", conditionMessage(e), call. = FALSE)
        NULL
      }),
      warning = record
    )
  }

  # Wald chi-square tests of mixed models are liberal with few clusters (Bolker et
  # al., 2009), so likelihood-ratio tests can be requested.
  lrt_note <- if (lrt && identical(fit$engine, "multinom_mixed") && !is.null(omni) && all(is.na(omni$p))) {
    "The terms of this model have no tests, because its random effects are too large for a reliable likelihood (SD above 20)."
  } else if (lrt) {
    paste0(
      if (separated) paste0(.separation_text(fit$separation, outcome, nominal), " "),
      "The omnibus tests", if (separated && !nominal) " and the comparisons",
      " are likelihood-ratio tests: the model was refitted under each null hypothesis, and twice the ",
      "log-likelihood difference was referred to a chi-square distribution.",
      if (!is.null(few_events)) paste0(" ", few_events)
    )
  }

  if (!is.null(eq_bounds)) .check_equivalence_supported(fit, rec, eq_bounds)

  con <- NULL
  emm <- NULL
  cgrids <- NULL
  simple <- character(0)
  simple_adjust <- adjust
  posthoc_engine <- if (separated) "lrt" else fit$engine
  if (isTRUE(contrasts)) {
    cres <- withCallingHandlers(
      .fit_contrasts(fit, rec, data,
        adjust = adjust, omnibus = omni,
        interaction = interaction, verbose = verbose, alpha = alpha
      ),
      warning = record
    )
    if (!is.null(cres)) {
      emm <- cres$emmeans
      cgrids <- cres$contrast_grids
      con <- cres$contrasts
      simple <- cres$simple
      simple_adjust <- cres$simple_adjust
      if (!is.null(cres$engine)) posthoc_engine <- cres$engine
    }
  }
  # The Kruskal-Wallis route is labelled "Kruskal-Wallis + Dunn's test"; the
  # methods sentence may say so only if Dunn's test was actually run.
  if (identical(fit$fun, "stats::kruskal.test") && !identical(posthoc_engine, "dunn")) {
    rec$recommendation <- "Kruskal-Wallis test"
  }

  # The reporters both message() their sentences and return them invisibly.
  # Take the return value and suppress the duplicate chatter: print.colley_fit()
  # shows them, and they are in $text either way.
  text <- NULL
  if (!is.na(fit$reporter)) {
    # Most reporters take the fitted model; ART's takes its ANOVA table.
    report_object <- if (is.null(fit$report_object)) fit$model else fit$report_object
    # Names as plain text, as in every other sentence fit_recommended() writes:
    # $sentences and sink_to are standalone LaTeX with no \providecommand stubs,
    # so a name macro such as \B{} would be an undefined control sequence.
    op <- options(colleyRstats.name_macros = FALSE)
    text <- withCallingHandlers(tryCatch(
      suppressMessages(if (fit$reporter %in% c("report_glmm", "report_clmm")) {
        # The omnibus tests and the slopes only. The pairwise sentences come from the
        # Holm-adjusted $contrasts below, not from unadjusted treatment-coded
        # coefficient tests.
        .report_mixed(report_object,
          dv = outcome, omnibus = if (is.null(omni)) FALSE else omni,
          coefficients = FALSE, alpha = alpha, data_units = TRUE
        )
      } else {
        do.call(fit$reporter, list(report_object, dv = outcome))
      }),
      error = function(e) {
        warning("The result sentences could not be written: ", conditionMessage(e), call. = FALSE)
        NULL
      },
      finally = options(op)
    ), warning = record)
    if (!is.null(text) && identical(fit$engine, "art") && !is.null(fit$art_error)) {
      err_tex <- if (identical(fit$art_error, "strata")) {
        paste0(
          "the error term \\texttt{Error(", latex_escape(cluster), "/(",
          paste(latex_escape(fit$rm_within), collapse = "*"), "))}, a separate error stratum for each within-subject effect"
        )
      } else {
        paste0("a random intercept for \\textit{", latex_escape(cluster), "}")
      }
      text <- c(paste0("The aligned rank transform of ", latex_escape(outcome), " used ", err_tex, "."), text)
    }
    if (!is.null(text) && identical(fit$engine, "art")) {
      text <- c(text, .contrast_sentences(con, outcome, alpha))
    }
    if (!is.null(text) && fit$reporter %in% c("report_glmm", "report_clmm")) {
      ratio_label <- tryCatch(.mixed_model_info(fit$model)$effect_label, error = function(e) "ratio")
      text <- c(text, .contrast_sentences(con, outcome, alpha, ratio_label = ratio_label))
    }
  } else if (nominal && !is.null(omni)) {
    clustered <- identical(fit$engine, "multinom_mixed")
    kind <- if (clustered) "multinomial logistic mixed model" else "multinomial logistic regression"
    text <- c(
      .report_intro(list(kind = kind), latex_escape(outcome), omni, ci_method = NULL, coefficients = FALSE),
      if (clustered) .nominal_random_sentences(fit, levels(droplevels(data[[outcome]]))),
      .omnibus_sentences(omni, latex_escape(outcome), alpha)
    )
  } else if (identical(fit$engine, "htest")) {
    text <- c(
      .htest_sentence(fit$model, outcome, predictors, data, alpha),
      .contrast_sentences(con, outcome, alpha)
    )
  } else if (fit$engine %in% c("aov", "afex", "afex_rm", "anova3", "lm_hc3") && !is.null(omni)) {
    dv_tex <- latex_escape(outcome)
    intro <- switch(fit$engine,
      aov = paste0(
        "A one-way ANOVA",
        if (length(predictors) == 1L && nlevels(droplevels(data[[predictors]])) == 2L) {
          " (equivalent to Student's $t$-test)"
        } else {
          ""
        },
        " was fitted for ", dv_tex, "."
      ),
      lm_hc3 = paste0(
        "A factorial ANOVA with Type III tests based on heteroscedasticity-consistent ",
        "(HC3) standard errors was fitted for ", dv_tex, "."
      ),
      afex_rm = {
        btw <- setdiff(predictors, fit$rm_within)
        paste0(
          if (length(btw)) "A mixed-design ANOVA (between-subjects: " else "A repeated-measures ANOVA",
          if (length(btw)) paste0(paste0("\\textit{", latex_escape(btw), "}", collapse = ", "),
            "; within-subjects: ", paste0("\\textit{", latex_escape(fit$rm_within), "}", collapse = ", "), ")"),
          " with Greenhouse--Geisser corrected degrees of freedom",
          if (length(btw)) " for the within-subjects effects" else "",
          " was fitted for ", dv_tex, "."
        )
      },
      paste0(
        "A factorial ANOVA with Type III sums of squares (sum-to-zero contrasts) was ",
        "fitted for ", dv_tex, "."
      )
    )
    text <- c(intro, .omnibus_sentences(omni, dv_tex, alpha))
    # The adjusted emmeans contrasts are written out, as for the mixed models
    # (multivariate for the repeated-measures ANOVA, HC3 for lm_hc3).
    text <- c(text, .contrast_sentences(con, outcome, alpha))
  }

  # Equivalence tests (TOST) for the non-significant contrasts.
  equivalence <- NULL
  if (!is.null(eq_bounds)) {
    equivalence <- if (identical(fit$engine, "htest")) {
      .equivalence_toster(fit, rec, data, con, eq_bounds, alpha)
    } else if (!is.null(con)) {
      .equivalence_emmeans(cgrids, con, eq_bounds, adjust)
    } else {
      NULL
    }
    if (is.null(equivalence)) {
      warning("`equivalence_bounds` were given, but no contrasts are available to test.", call. = FALSE)
    } else {
      text <- c(text, .equivalence_sentences(equivalence, con, outcome, alpha, eq_bounds))
    }
  }

  # Record what was actually fitted: the function (lmerTest::lmer, not
  # lme4::lmer), the call with its family and random effects, and the random
  # structure kept -- so $recommendation cannot describe a different model from
  # $model. recommend_test() writes the full-factorial fit_call, while
  # interaction = FALSE fits main effects only.
  rec$fitted_function <- fit$fun
  rec$fit_call <- fit$call_str
  if (!is.null(rec$random) && !is.null(fit$random)) {
    tried <- rec$random$slopes
    # Without the fixed interaction there is no interaction slope either.
    rec$random$slope_interaction <- isTRUE(rec$random$slope_interaction) && isTRUE(interaction)
    rec$random$term <- fit$random
    rec$random$uncorrelated <- isTRUE(grepl("^uncorrelated components", fit$re_steps$step[1L]))
    if (!is.null(fit$dropped)) {
      rec$random$dropped <- list(
        slopes = tried, slope_interaction = rec$random$slope_interaction, reason = fit$dropped
      )
      if (!is.null(fit$slopes)) {
        rec$random$slopes <- tried[.bt(tried) %in% fit$slopes]
        rec$random$slope_interaction <- any(grepl(":", fit$slopes, fixed = TRUE))
      } else {
        rec$random$slope_interaction <- grepl("*", fit$random, fixed = TRUE)
        if (identical(fit$random, utils::tail(rec$random$candidates, 1))) rec$random$slopes <- character(0)
      }
    }
  }
  rec$methods_text <- .recommendation_methods_text(rec)
  rec$methods_tex <- .methods_tex(rec$methods_text)

  scaled_note <- if (length(fit$scaled) > 0L) {
    several <- length(fit$scaled) > 1L
    paste0(
      "The numeric predictor", if (several) "s", " ", .and_list(paste0("`", fit$scaled, "`")),
      if (several) " were" else " was", " standardized for the fit (`scale()`).",
      if (!nominal) paste0(" ", if (several) "Their slopes are" else "Its slope is", " reported per unit of the data.")
    )
  }
  notes <- c(scaled_note, excluded, fit$notes, lrt_note, if (!is.null(equivalence)) paste0(
    "Equivalence was tested with two one-sided tests (TOST; Lakens, 2017) against bounds of ",
    .eq_bounds_txt(eq_bounds), " in raw units of `", outcome, "`",
    if (.adjustment_is_none(equivalence$adjust[[1]])) {
      ""
    } else {
      paste0(", ", .adjust_label(equivalence$adjust[[1]]), "-adjusted within the same families as the contrasts")
    }, "."
  ))
  if (!is.null(fit$re_steps) && nrow(fit$re_steps) > 1L) {
    notes <- c(notes, .re_steps_text(fit$re_steps,
      residual = identical(fit$engine, "lmer"),
      separated = separated && is.null(attr(fit$separation, "why"))
    ))
  }
  po <- NULL
  if (fit$engine %in% c("clmm", "clm")) {
    po <- tryCatch(
      .po_check(data, outcome, predictors, interaction, cluster, alpha),
      error = function(e) {
        list(violated = NA, note = paste0(
          "The proportional-odds assumption could not be checked: ", conditionMessage(e), "."
        ))
      }
    )
    if (!is.null(po)) {
      notes <- c(notes, po$note)
      if (isTRUE(po$violated) && isTRUE(verbose)) message(po$note)
    }
  }
  if (isTRUE(fit$singular)) {
    notes <- c(notes, paste0(
      "The final random-effects structure `", gsub("`", "", fit$random, fixed = TRUE),
      "` is singular: a variance ",
      "component was estimated at (or near) zero, so that random effect does not ",
      "contribute to the model."
    ))
  }
  if (!isTRUE(fit$converged)) {
    notes <- c(notes, "The model did not converge cleanly, so its estimates should be interpreted with caution.")
    warning("The ", rec$recommendation, " did not converge cleanly; see $methods.", call. = FALSE)
  }
  notes <- c(notes, invalid)
  if (!is.null(con)) {
    notes <- c(notes, .contrasts_methods_text(
      posthoc_engine, adjust, simple, simple_adjust,
      flagged = !is.null(con$note) && any(!is.na(con$note))
    ))
    if (!is.null(fit$con_model)) {
      notes <- c(notes, paste0(
        "Main-effect ART-C contrasts used the error strata of the omnibus model; simple-effect ART-C ",
        "contrasts were computed on an aligned rank transform with a random intercept for `", rec$cluster, "`."
      ))
    }
    if (identical(fit$engine, "art") && !is.null(con$r_rb)) {
      notes <- c(notes, paste0(
        "Effect sizes of the ART-C contrasts are rank-biserial correlations with two-sided 95% confidence ",
        "intervals on the raw outcome (matched pairs of per-participant means for within-subjects factors, ",
        "per-participant means for between-subjects factors)."
      ))
    }
  }
  methods <- paste(c(rec$methods_text, notes), collapse = " ")
  methods_tex <- .methods_tex(methods)

  fitted_formula <- if (identical(fit$engine, "multinom_mixed")) {
    # not that of the Poisson model
    .fit_formula(outcome, predictors, cluster, interaction, random = fit$random, scaled = fit$scaled)
  } else {
    tryCatch(stats::formula(fit$model), error = function(e) NULL)
  }

  out <- list(
    recommendation = rec,
    data = data,
    formula = fitted_formula,
    model = fit$model,
    engine = fit$engine,
    model_function = fit$fun,
    reporter = fit$reporter,
    random = fit$random,
    random_effects_steps = fit$re_steps,
    equivalence = equivalence,
    singular = isTRUE(fit$singular),
    converged = isTRUE(fit$converged),
    separation = fit$separation,
    anova = omni,
    emmeans = emm,
    contrasts = con,
    methods = methods,
    methods_tex = methods_tex,
    warnings = unique(fit$warnings),
    proportional_odds = po,
    text = text,
    sentences = c(methods_tex, text)
  )
  class(out) <- "colley_fit"

  if (!is.null(sink_to)) {
    .write_tex(out$sentences, sink_to)
  }
  out
}


#' @export
print.colley_fit <- function(x, ...) {
  cat("<colleyRstats fitted analysis>\n")
  cat("  Outcome     : ", .outcome_label(x$recommendation),
    " (", x$recommendation$outcome_type, ")\n",
    sep = ""
  )
  cat("  Model       : ", x$recommendation$recommendation,
    " [", x$engine, "]\n",
    sep = ""
  )
  cat("  Fitted with : ", x$recommendation$fit_call, "\n", sep = "")
  if (!is.null(x$random)) {
    cat("  Random      : ", x$random, if (isTRUE(x$singular)) "  (singular fit)" else "", "\n", sep = "")
  }
  if (!is.null(x$contrasts)) {
    cat("  Contrasts   : ", nrow(x$contrasts), " comparison(s) in $contrasts\n", sep = "")
  }
  if (!is.null(x$separation)) {
    cat("  Tests       : likelihood-ratio tests. The Wald tests of the model summary are not valid, see $methods.\n")
  }
  for (w in x$warnings) cat("  Warning     : ", w, "\n", sep = "")
  if (!is.null(x$text)) {
    cat("  Reported as :\n")
    cat(paste0("    ", x$text, collapse = "\n"), "\n", sep = "")
  } else {
    cat("  Report with : summary(fit$model)\n")
  }
  cat("\n")
  if (!is.null(x$anova) && nrow(x$anova) > 0) {
    a <- x$anova
    cat("Omnibus tests:\n")
    print(data.frame(
      term = a$term, df1 = round(a$df1, 2), df2 = round(a$df2, 2),
      statistic = paste0(ifelse(a$stat_name == "chisq", "Chisq", a$stat_name), " = ", .fmt_num(a$statistic)),
      p = signif(a$p, 3), stringsAsFactors = FALSE
    ), row.names = FALSE)
    cat("\n")
  }
  # summary() of an htest is a structure table ("Length Class Mode"), not a
  # result; the object prints itself properly.
  if (inherits(x$model, c("htest", "afex_aov"))) {
    print(x$model)
  } else {
    print(summary(x$model))
  }
  invisible(x)
}
