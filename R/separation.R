# Likelihood-ratio tests, and models with an infinite coefficient (separation)
#
# When a condition has only the lowest or only the highest outcome value, e.g. because
# nobody made an error there, a coefficient of a model for a binary, count or ordinal
# outcome is infinite. The fit stops at a large value with a huge standard error, and a
# Wald test is not significant, however large the effect is (Hauck & Donner, 1977). The
# likelihood has a limit, so likelihood-ratio tests are valid. They also replace the Wald
# tests of a clmm() whose participants differ extremely, see .unreliable_se().


# Internal: the functions that fit these models by maximum likelihood, by the class of the
# model. Models of other classes can have finite estimates for the same data, e.g. those
# with a penalized likelihood ('brglm2', 'blme').
.ml_functions <- list(
  glm = quote(stats::glm), negbin = quote(MASS::glm.nb), glmerMod = quote(lme4::glmer),
  glmmTMB = quote(glmmTMB::glmmTMB), clm = quote(ordinal::clm), clmm = quote(ordinal::clmm)
)
.ml_function <- function(model) {
  if (!is.null(stats::getCall(model)$priors)) {
    return(NULL)
  }
  # lme4::glmer.nb() returns a model of lme4::glmer() with the estimated dispersion.
  if (isS4(model) && startsWith(stats::family(model)$family, "Negative Binomial")) quote(lme4::glmer.nb) else .ml_functions[[class(model)[[1L]]]]
}


# Internal: is a coefficient of a model for a binary, count or ordinal outcome infinite?
# The value is NULL if not. Otherwise it has the conditions with one outcome value
# ("`ui` = gaze"), or none when a numeric predictor or several factors together separate
# the outcome.
#
# Only the standard error shows the second case. For the linear predictor it is about
# 1 / sqrt(expected events). With 10, the model expects 0.01 events. Without separation,
# it expects at least one.
#
# The value has the attribute "why" if standard errors are not valid for another reason,
# see .unreliable_se(). `response` is the outcome of a .nominal_mixed(), whose other
# coefficients describe the number of rows.
.separation <- function(model, info = .mixed_model_info(model), response = NULL) {
  if (!info$link %in% c("logit", "probit", "cloglog", "loglog", "cauchit", "log") ||
      !grepl("^(quasi|beta)?binomial|^(quasi|truncated_)?poisson|^negative binomial|^(truncated_)?(nbinom|genpois|compois)|^tweedie|^cumulative", info$family)) {
    return(NULL)
  }
  tryCatch({
    cells <- names(.constant_conditions(model)$rows)
    if (length(cells) > 0L && (!is.null(.ml_function(model)) || inherits(model, "clmm2"))) return(cells)
    if (.unreliable_se(model)) {
      sd <- .intercept_sd(model)
      return(structure(character(0), why = paste0(
        "The random intercepts of `", names(sd), "` have SD = ", .fmt_num(sd, 1), ". The standard errors of ",
        "`ordinal::clmm()` are not reliable for such large differences, so Wald tests are not valid."
      )))
    }
    X <- .fixed_matrix(model)
    if (!is.null(response)) {
      terms <- attr(insight::get_modelmatrix(model), "assign")[match(colnames(X), colnames(insight::get_modelmatrix(model)))]
      X <- X[, attr(.fixed_terms(model), "factors")[.bt(response), terms] > 0, drop = FALSE]
    }
    V <- .fixed_vcov(model)[colnames(X), colnames(X)]
    X <- scale(X, scale = FALSE)
    se <- suppressWarnings(sqrt(rowSums((X %*% V) * X)))
    if (!anyNA(se) && max(se) > 10) as.character(cells)
  }, error = function(e) NULL)
}


# Internal: the conditions `cells` as a part of a sentence. With more than five of them, the
# first four are named.
.name_cells <- function(cells, nominal) {
  if (length(cells) > 5L) cells <- c(cells[1:4], paste(length(cells) - 4L, "other combinations"))
  paste(cells, collapse = if (nominal) ", and none with " else ", and also with ")
}


# Internal: why the tests of a model are likelihood-ratio tests, for $methods and the
# reports. `cells` is the value of .separation().
.separation_text <- function(cells, outcome, nominal = FALSE) {
  if (!is.null(attr(cells, "why"))) {
    return(attr(cells, "why"))
  }
  paste0(
    if (length(cells) > 0L && nominal) {
      paste0(
        "There is no observation with ", .name_cells(cells, nominal),
        ", so a coefficient of the model is infinite (separation). "
      )
    } else if (length(cells) > 0L) {
      paste0(
        "With ", .name_cells(cells, nominal), ", `", outcome,
        "` has only one value, so a coefficient of the model is infinite (separation). "
      )
    } else {
      "A coefficient of the model is infinite or almost infinite (separation). "
    },
    "Wald tests are not valid then (Hauck & Donner, 1977)."
  )
}


# Internal: a sentence about likelihood-ratio tests of a binary outcome with few successes or
# few failures, or NULL. In simulated data without an effect (independent observations, two
# factors), 25% of the tests of the main effects were significant with 3 or 4 successes, 10%
# with 5 to 8, and 6% with 9 or more. The score test would be better, but mixed models have
# none.
#
# For the model of a clustered nominal outcome, `categories` has the values of the outcome. In
# 1301 simulated data sets without an effect (12 to 24 participants, 2 x 3 conditions, three
# categories), 11% to 15% of the tests of the factor with three levels and of the interaction
# were significant with 3 to 14 answers in the rarest category, and 7% to 9% with more. When
# this category never occurred with one level of the factor, it was 29% (115 data sets).
# For independent observations, the limit is five answers per coefficient of a category. In
# simulated data without an effect (60 to 144 observations, two or three predictors), 10% of
# the tests were significant with fewer answers and 7% with more.
.few_events_text <- function(model, outcome, categories = NULL) {
  often <- function(n, limit) {
    paste0(
      " occurs only ", if (n == 1) "once" else paste(n, "times"), ". With fewer than ", limit,
      " such values, likelihood-ratio tests can find effects too often."
    )
  }
  if (!is.null(categories)) {
    limit <- if (inherits(model, "multinom")) 5 * ncol(stats::coef(model)) else 15
    n <- sort(table(droplevels(categories)))[1L]
    return(if (n < limit) paste0("The value `", names(n), "` of `", outcome, "`", often(n[[1L]], limit)))
  }
  if (!grepl("^(quasi|beta)?binomial", .mixed_model_info(model)$family)) {
    return(NULL)
  }
  mf <- .model_frame(model)
  y <- mf[[1L]]
  if (!is.matrix(y)) {
    if (is.factor(y)) y <- y != levels(y)[[1L]]
    y <- cbind(y, 1 - y) * if (is.null(stats::model.weights(mf))) 1 else stats::model.weights(mf)
  }
  n <- round(min(colSums(y)))
  if (n < 10) paste0("The rarer value of `", outcome, "`", often(n, 10))
}


# Internal: the conditions of a model in which the outcome has only its lowest or only
# its highest value: the `rows` of the model frame for each of them, and the direction `D`
# in which the coefficients grow (one column per condition). For counts, only the lowest
# value is such a value. A condition without a coefficient of its own is left out.
.constant_conditions <- function(model) {
  info <- .mixed_model_info(model)
  truncated <- startsWith(info$family, "truncated")
  # A hurdle model has another part for the zeros, so no row has the probability one.
  if (truncated && !identical(deparse(model$modelInfo$allForm$ziformula), "~0")) {
    return(NULL)
  }
  mf <- .model_frame(model)
  y <- mf[[1L]]
  if (is.matrix(y)) {
    low <- y[, 1L] == 0
    high <- y[, 2L] == 0
  } else {
    # The first level of a factor is the failure in a binomial model.
    if (is.factor(y)) y <- if (info$is_cumulative) as.integer(droplevels(y)) - 1L else y != levels(y)[[1L]]
    low <- y == if (truncated) 1 else 0
    high <- y == if (info$is_cumulative) max(y) else 1
  }
  if (identical(info$link, "log")) high <- FALSE
  side <- high - low
  rows <- .cells_where(mf, .fixed_terms(model), function(i) side[i[[1L]]] != 0 && length(unique(side[i])) == 1L)
  if (length(rows) == 0L) {
    return(NULL)
  }
  X <- .design(model)
  inside <- vapply(rows, function(i) as.numeric(seq_len(nrow(X)) %in% i), numeric(nrow(X)))
  D <- qr.coef(qr(X), inside)
  D[is.na(D)] <- 0
  free <- colSums(abs(X %*% D - inside)) < 1e-6
  signs <- vapply(rows, function(i) side[i[[1L]]], numeric(1))
  list(rows = rows[free], D = sweep(D, 2L, signs, `*`)[, free, drop = FALSE])
}


# Internal: the conditions for which `test` is TRUE, as a list with the rows of the model
# frame `mf` and names such as "`ui` = gaze and `size` = small". A model has free
# parameters for each combination of the factor levels in its largest terms, so these
# combinations are the conditions. `test` gets their rows.
.cells_where <- function(mf, terms, test) {
  used <- attr(terms, "factors") > 0
  used <- used[rowSums(used) > 0, , drop = FALSE] # without the outcome
  rownames(used) <- gsub("^`|`$", "", rownames(used))
  used <- used[!vapply(mf[rownames(used)], is.numeric, logical(1)), , drop = FALSE]
  sets <- unique(lapply(seq_len(ncol(used)), function(j) rownames(used)[used[, j]]))
  largest <- vapply(sets, function(s) {
    length(s) > 0L && sum(vapply(sets, function(o) all(s %in% o), logical(1))) == 1L
  }, logical(1))
  unlist(lapply(sets[largest], function(s) {
    cell <- interaction(lapply(mf[s], as.character), drop = TRUE, sep = "\r")
    rows <- Filter(test, split(seq_along(cell), cell))
    if (length(rows) > 0L) stats::setNames(rows, .cell_labels(mf, s, cell, names(rows)))
  }), recursive = FALSE)
}


# Internal: cells of a design as text, e.g. "`ui` = gaze and `size` = small". `cell`
# has the cell of each row of `data`.
.cell_labels <- function(data, factors, cell, cells) {
  rows <- data[match(cells, cell), factors, drop = FALSE]
  unname(apply(rows, 1L, function(v) paste0("`", factors, "` = ", v, collapse = " and ")))
}


# Internal: the design matrix of the fixed effects without the intercept and without
# coefficients that the model does not estimate because of collinear predictors.
.fixed_matrix <- function(model) {
  X <- if (inherits(model, "clmm2")) {
    stats::model.matrix(.fixed_terms(model), .model_frame(model))
  } else {
    insight::get_modelmatrix(model)
  }
  if (is.list(X)) X <- X$X # ordinal::clm()
  X[, !colnames(X) %in% c("(Intercept)", .dropped_coefs(model)), drop = FALSE]
}


# Internal: the names of the fixed effects that the fitting function dropped, because
# their columns of the model matrix follow from other columns.
.dropped_coefs <- function(model) {
  if (inherits(model, "clmm")) { # coef() leaves them out
    columns <- setdiff(colnames(insight::get_modelmatrix(model)), "(Intercept)")
    return(if (length(columns) > length(model$beta)) setdiff(columns, names(model$beta)))
  }
  b <- if (inherits(model, "merMod")) lme4::fixef(model, add.dropped = TRUE) else .fixed_coef(model)
  names(b)[is.na(b)]
}


# Internal: the fixed-effect coefficients. Those of ordinal models include the thresholds.
.fixed_coef <- function(model) {
  if (inherits(model, "merMod")) {
    lme4::fixef(model)
  } else if (inherits(model, "glmmTMB")) {
    glmmTMB::fixef(model)$cond
  } else {
    stats::coef(model)
  }
}


# Internal: the design matrix with the intercept, for models that have one. The thresholds
# of ordinal models take its place. The columns are divided by their `norm`.
.design <- function(model) {
  X <- .fixed_matrix(model)
  if (inherits(model, c("clm", "clmm", "clmm2")) || attr(.fixed_terms(model), "intercept") > 0) X <- cbind("(Intercept)" = 1, X)
  norm <- sqrt(colSums(X^2))
  norm[norm == 0] <- 1
  structure(sweep(X, 2L, norm, `/`), norm = norm)
}


# Internal: linear hypotheses about the coefficients of a model, for the columns of
# .design(). `L` has one row per constraint and the names of the coefficients.
.hypothesis <- function(L, X) {
  H <- matrix(0, nrow(L), ncol(X), dimnames = list(NULL, colnames(X)))
  b <- intersect(colnames(X), colnames(L))
  H[, b] <- L[, b]
  sweep(H, 2L, attr(X, "norm"), `/`)
}


# Internal: the covariance matrix of the fixed effects. ordinal::clm() and clmm()
# have none when a coefficient is infinite, because the likelihood is flat in its
# direction. With a tiny curvature there, the inverse of the Hessian has a huge
# variance for this coefficient and the usual ones for all others.
.fixed_vcov <- function(model) {
  if (inherits(model, "clmm")) model <- .without_flat_directions(model)
  V <- tryCatch(suppressWarnings(stats::vcov(model)), error = function(e) NULL)
  if (is.list(V)) V <- V$cond # glmmTMB::glmmTMB()
  if (inherits(model, c("clm", "clmm"))) {
    if (is.null(V) || anyNA(V)) {
      e <- eigen(model$Hessian, symmetric = TRUE)
      V <- e$vectors %*% (t(e$vectors) / pmax(e$values, 1e-10 * max(e$values)))
      dimnames(V) <- dimnames(model$Hessian)
    }
    V <- V[names(stats::coef(model)), names(stats::coef(model))]
  }
  as.matrix(V)
}


# Internal: does this clmm() or glmer() with one random intercept have fewer quadrature
# points than it needs? The default is one point, the Laplace approximation of the
# likelihood. With few binary observations per participant, it is far off. In an example
# with three trials per participant, the likelihood-ratio test of a condition without errors
# was 2.09 instead of 12.51.
#
# The standard errors of such a clmm() can be wrong, so that p is 0 without any effect.
# ordinal 2026.7-26 stops the inner iterations before it updates the curvature, so the
# log-likelihood jumps between neighbouring points. The standard errors come from finite
# differences, which turn a tiny jump into a huge curvature.
#
# Standard errors that differed by more than 25% from the exact ones of 'glmmTMB', in
# simulated data by the SD of the participants:
#   default:   2% (SD 0), 3% (SD 1), 15% (SD 3), 43% (SD 6)
#   20 points: 0 of 248 data sets up to an estimated SD of 5
# Above, they can be wrong with any number of points, see .unreliable_se(). With several
# random terms, clmm() uses other code. 0 of 1500 data sets had this error.
.is_coarse <- function(model) .has_one_intercept(model) && .n_points(model) < .points(model)


# Internal: does this model have one random intercept and no other random effect?
.has_one_intercept <- function(model) {
  if (inherits(model, "clmm")) {
    length(model$ST) == 1L && length(model$ST[[1L]]) == 1L
  } else if (inherits(model, "glmerMod")) {
    identical(unname(lme4::getME(model, "cnms")), list("(Intercept)"))
  } else {
    .is_glmer_model(model)
  }
}


# Internal: the number of quadrature points that such a model has, and that it needs.
.n_points <- function(model) {
  as.numeric(if (isS4(model)) model@devcomp$dims[["nAGQ"]] else if (inherits(model, "clmm")) model$nAGQ else 1)
}
.points <- function(model) if (.intercept_sd(model) > 5) 50 else 20


# Internal: is this a model of 'glmmTMB' that lme4::glmer() can fit with quadrature?
# 'glmmTMB' has only the Laplace approximation.
.is_glmer_model <- function(model) {
  if (!inherits(model, "glmmTMB")) {
    return(FALSE)
  }
  parts <- model$modelInfo
  stats::family(model)$family %in% c("binomial", "poisson") &&
    identical(deparse(parts$allForm$ziformula), "~0") && is.null(parts$map) &&
    identical(unname(parts$reTrms$cond$cnms), list("(Intercept)")) &&
    identical(names(parts$reStruc$condReStruc[[1L]]$blockCode), "us") && requireNamespace("lme4", quietly = TRUE)
}


# Internal: the largest SD of random intercepts, with the name of its grouping factor.
.intercept_sd <- function(model) {
  vc <- if (isS4(model)) {
    lme4::VarCorr(model)
  } else if (inherits(model, "glmmTMB")) {
    glmmTMB::VarCorr(model)$cond
  } else if (inherits(model, "clmm")) {
    ordinal::VarCorr(model)
  }
  sds <- vapply(vc, function(v) max(attr(v, "stddev")["(Intercept)"], 0, na.rm = TRUE), numeric(1))
  if (length(sds) > 0L) sds[which.max(sds)] else 0
}


# Internal: with a large SD of the random intercepts, more quadrature points do not help.
# With 50 points and an SD from 5 to 10, the standard errors were missing or far too small
# in 3 of 156 data sets (p = 1e-95). The log-likelihood was right in all of them.
# Significant tests in simulated data without an effect, by the estimated SD:
#                 10 to 15   15 to 20   20 to 30   above 30
#   clmm()  Wald       9%        22%        42%        72%
#            LRT       7%        10%         6%        18%
#   glmer() Wald       1%         3%         1%        21%
#            LRT       1%        10%         4%        18%
# The same for a between-participants factor (1390 data sets):
#   glmer() Wald       1%         0%        12%         9%
#            LRT       3%         2%        13%         7%
# Without quadrature, 31%, 51%, 54% and 33% of these Wald tests were significant.
.unreliable_se <- function(model) inherits(model, "clmm") && .intercept_sd(model) > 5


# Internal: the SD of the random effects of a model for yes/no answers or ratings when it is
# so large that the tests are not valid, or NULL. The outcome then hardly varies within a
# participant and condition. The limit is 20 for one random intercept with quadrature, see
# the tables above. The approximation of the likelihood without quadrature fails earlier, and
# the limit depends on the link. Significant tests of a between-participants factor in
# simulated yes/no data without an effect (at least 1200 data sets for each link):
#                                limit   up to the limit   above it
#   logit                           10                6%        56%
#   probit                           3               10%        47%
#   cloglog (also for loglog)        1               17%        26%
#   cauchit                          1               14%        47%
# Significant tests in simulated yes/no data without an effect, for uncorrelated components
# like (1 | id) + (1 | id:a), by the SD of their sum:
#                            up to 10   10 to 15   15 to 20   20 to 30
#   2 conditions                   2%        44%        44%        69%
#   3 conditions                   3%        56%        77%        83%
#   3 conditions, 2 groups         4%        33%        64%        58%
#   2 x 2 conditions               5%        26%        49%        62%
# For ratings (3 conditions), 7% of the tests were significant with an SD from 5 to 7, 2%
# had p < .001, and 7% had no result. From 7 to 10, 33% had no result. So the limit is 5.
# It is also 5 for correlated slopes, see .re_sds().
.laplace_limits <- c(logit = 10, probit = 3, cloglog = 1, loglog = 1, cauchit = 1)
.extreme_sd <- function(model, info = .mixed_model_info(model)) {
  mixed <- isS4(model) || inherits(model, c("glmmTMB", "clmm"))
  if (!mixed || !info$link %in% names(.laplace_limits)) {
    return(NULL)
  }
  terms <- .re_covariances(model)
  if (length(terms) == 0L) return(NULL) # a glmmTMB() without random effects
  correlated <- any(vapply(terms, function(v) any(v[upper.tri(v)] != 0), logical(1)))
  ordinal <- inherits(model, "clmm")
  # The likelihood-ratio tests of a clmm() with one random intercept always use quadrature.
  quadrature <- .has_one_intercept(model) && (ordinal || .n_points(model) >= 20)
  limit <- if (quadrature) 20 else min(.laplace_limits[[info$link]], if (correlated || ordinal) .re_extreme_sd)
  sd <- tryCatch(.re_sds(model)[["sum"]], error = function(e) NA)
  if (isTRUE(sd > limit)) sd
}


# Internal: the warning of the reporters for such a model.
.warn_extreme_sd <- function(model) {
  sd <- .extreme_sd(model)
  if (!is.null(sd)) {
    warning(
      "The SD of the random effects of this model is ", .fmt_num(sd, if (sd < 10) 1 else 0), " on the scale of the linear predictor. The ",
      "p-values can be far too small then. ",
      if (.is_coarse(model)) {
        paste0("Fit it with `", if (inherits(model, "clmm")) "ordinal::clmm" else "lme4::glmer", "(..., nAGQ = 50)`.")
      } else {
        paste(
          "Compare one value per participant and condition instead, for example the share of successes or the mean",
          "rating. `fit_recommended()` does this when it is necessary."
        )
      },
      call. = FALSE
    )
  }
}


# Internal: the standard errors of a glmer().
.glmer_se <- function(model, ...) sqrt(diag(as.matrix(suppressWarnings(stats::vcov(model, ...)))))


# Internal: stop for a model with `autoscale = TRUE`. lme4 2.1-0 standardizes the predictors
# for the fit then, and it does not convert all results into the units of the data. The
# estimate of an only predictor is wrong (issue 1077 of 'lme4'), all estimates when lme4
# drops a column of the model matrix, a model without an intercept, the degrees of freedom of
# lmerTest 3.2-1 (issue 65 of 'lmerTest'), and the R squared of insight 1.8.0.
.check_autoscale <- function(model) {
  if (!inherits(model, "merMod")) {
    return(invisible())
  }
  X <- model@pp$X
  data <- stats::model.matrix(stats::terms(model), model@frame, contrasts.arg = attr(X, "contrasts"))
  if (!isTRUE(all.equal(as.matrix(X), data[, colnames(X), drop = FALSE], check.attributes = FALSE))) {
    stop(
      "This model was fitted with `autoscale = TRUE`. 'lme4' and other packages do not convert all of its results into the ",
      "units of the data. Standardize numeric predictors with `scale()` instead, and fit the model without `autoscale`.",
      call. = FALSE
    )
  }
}


# Internal: `model` with other second derivatives `H` of the deviance. vcov() inverts them.
.with_hessian <- function(model, H) {
  model@optinfo$derivs$Hessian <- H
  model
}


# Internal: can the values of a predictor lead to numerical errors? `X` is a .design(). lme4
# and clmm() compute second derivatives with steps of 1e-4 for all coefficients, and glmmTMB
# with steps of 1e-3. For a predictor x, the relative error of a step h grows with
# h * mean(x^2) / sd(x), so with large values and with a mean far from zero. Examples are
# times in milliseconds and a year. In 600 simulated data sets without an effect (20
# participants, the years 2016 to 2025), 74% of the Wald tests of the year in a logistic
# glmer() were significant, 58% in a Poisson model, and 3% and 5% after scale(). Rounding
# errors dominate for very small values, when the standard error is above about 10. lm(),
# glm(), clm() and lmer() have no such errors, and linear models of glmmTMB only for an SD of
# 1e-6.
#
# With these limits, .check_estimates() found 99% of 1409 wrong fits in simulated data (17
# types of models, 25 combinations of mean and SD). It stopped none of 3227 right ones.
.extreme_units <- function(X) {
  norm <- attr(X, "norm")
  centered <- norm * sqrt(colSums(scale(X, scale = FALSE)^2))
  any(centered > 0 & (centered < 0.15 | norm^2 / sqrt(nrow(X)) > 500 * centered))
}


# Internal: stop when the results of a generalized mixed model are wrong. The right ones come
# from a second fit, whose predictors are uncorrelated and have the same size. It is
# necessary in three cases:
# (1) The units of the predictors lead to numerical errors, see .extreme_units().
# (2) The standard errors of a glmer() are smaller than those for known variances of the
#     random effects. lme4 gets them from finite differences between the likelihood at the
#     end of the optimization and new values next to it. Both have small numerical errors,
#     and these can dominate the differences. In lme4 2.1-0, this happened in 2 of 1460
#     simulated binary models with the default tolerance, and in none with that of
#     .glmer_control.
# (3) A clmm() has one random intercept and too few quadrature points, see .is_coarse().
.check_estimates <- function(model, info) {
  if (!inherits(model, c("glmerMod", "glmmTMB", "clmm")) || isTRUE(info$gaussian)) {
    return(invisible())
  }
  glmer <- inherits(model, "glmerMod")
  if (glmer && model@devcomp$dims[["useSc"]] == 1L) {
    return(invisible()) # see .corrected_glmer()
  }
  X <- .design(model)
  units <- .extreme_units(X)
  coarse <- inherits(model, "clmm") && .is_coarse(model)
  noise <- glmer && !isTRUE(model@devcomp$cmp[["tolPwrss"]] <= 1e-10) && is.null(.extreme_sd(model)) &&
    any(.glmer_se(model) < 0.9 * .glmer_se(model, use.hessian = FALSE))
  if (!units && (!(coarse || noise) || !is.null(.separation(model, info)))) {
    return(invisible())
  }

  names <- intersect(colnames(X), names(.fixed_coef(model)))
  right <- if (length(names) > 0L && !is.null(.ml_function(model))) {
    tryCatch({
      fit <- .refit(model, X, seq_len(nrow(X)), same = !coarse)
      if (coarse) fit$model <- .without_flat_directions(fit$model)
      if (!.has_standard_errors(fit$model)) stop("no standard errors")
      G <- qr.solve(X, fit$B)
      est <- .fixed_estimates(fit$model, colnames(G))
      cbind(b = drop(G %*% est$b), se = sqrt(rowSums((G %*% est$V) * G)))[names, , drop = FALSE] / attr(X, "norm")[names]
    }, error = function(e) NULL)
  }
  package <- if (glmer) "lme4" else if (inherits(model, "glmmTMB")) "glmmTMB" else "ordinal"
  if (is.null(right) || anyNA(right)) {
    if (units && length(names) > 0L) {
      warning(
        "The results of this model can be wrong. '", package, "' has numerical errors when a predictor has very large or very ",
        "small values. Standardize numeric predictors with `scale()`, and fit the model again.",
        call. = FALSE
      )
    }
    return(invisible())
  }

  found <- cbind(b = .fixed_coef(model)[names], se = sqrt(diag(.fixed_vcov(model)))[names])
  off <- cbind(b = abs(found[, "b"] - right[, "b"]) / right[, "se"], se = abs(log(found[, "se"] / right[, "se"])))
  if (!units && coarse) off[, "b"] <- 0 # Quadrature changes the estimates, too.
  off[is.na(off)] <- Inf
  wrong <- rowSums(off > log(1.25)) > 0
  if (!any(wrong)) {
    return(invisible())
  }
  # An example, if possible of a predictor
  predictors <- names != "(Intercept)"
  if (any(wrong[predictors])) off[!predictors, ] <- 0
  i <- arrayInd(which.max(off), dim(off))
  settings <- c(
    if (units || noise) "Standardize numeric predictors with `scale()`, and fit the model ",
    if (!units && !noise) "Fit the model ",
    if (noise) "with `control = lme4::glmerControl(optimizer = \"bobyqa\", tolPwrss = 1e-10)`." else
      if (coarse) paste0("with `nAGQ = ", .points(model), "`.") else "again."
  )
  stop(
    "The ", if (i[[2L]] == 1L) "estimates" else "standard errors", " of this `", c(lme4 = "glmer", glmmTMB = "glmmTMB", ordinal = "clmm")[[package]],
    "()` model are wrong, for example ", signif(found[i], 2), " instead of ", signif(right[i], 2), " for `", names[[i[[1L]]]],
    "`, so its tests are not valid. This numerical error of '", package, "' can occur with ",
    if (units) "very large or very small values of a predictor" else if (noise) "the default tolerance" else "one random intercept",
    ". ", settings,
    call. = FALSE
  )
}


# Internal: a glmer() with an estimated dispersion (Gamma, inverse Gaussian) and the standard
# errors for known variances of the random effects, when those of lme4 are wrong; otherwise
# NULL. lme4 2.1-0 returns wrong ones in two cases:
# (1) The standard error is far from the steps of 1e-4, with which lme4 computes the second
#     derivatives of the likelihood. Rounding errors dominate for large ones, for example for
#     times in milliseconds with an identity link. In simulated data, the errors were below
#     10% for standard errors up to 7, and up to 65% for standard errors from 14 to 23. The
#     steps are too long for a predictor with very large values, see .extreme_units().
# (2) lme4 did not compute these derivatives: a variance of zero, at least 10,000
#     observations, `nAGQ = 0` or `calc.derivs = FALSE`. It multiplies the covariance matrix
#     by the dispersion, which the working weights contain already (issue 1071 of 'lme4').
# Significant Wald tests in simulated times in milliseconds without an effect:
#                                                     lme4   this function   glmmTMB
#   Gamma, identity link (753 models)                  24%              4%        5%
#   inverse Gaussian, identity link (753 models)       37%              8%
#   Gamma, log link, a variance of zero (174 models)   23%              1%        1%
.corrected_glmer <- function(model) {
  if (!inherits(model, "glmerMod") || model@devcomp$dims[["useSc"]] == 0L) {
    return(NULL)
  }
  phi <- tryCatch(model@resp$phi(), error = function(e) 1) # older versions have other weights
  known <- stats::sigma(model)^2 / phi * as.matrix(model@pp$unsc())
  right <- sqrt(diag(known))
  off <- abs(log(.glmer_se(model) / right))
  no_derivatives <- isTRUE(all.equal(.glmer_se(model), .glmer_se(model, use.hessian = FALSE)))
  if (anyNA(off) || !(no_derivatives || max(right) > 10 || .extreme_units(.design(model))) || max(off) < log(1.1)) {
    return(NULL)
  }
  new <- .with_hessian(model, tryCatch(
    as.matrix(Matrix::bdiag(diag(length(model@theta)), 2 * solve(known))),
    error = function(e) NULL
  ))
  # The inversion can fail when the units of the predictors differ very much.
  if (!isTRUE(max(abs(.glmer_se(new) / right - 1)) < 0.01)) {
    stop(
      "'lme4' returns wrong standard errors for this `glmer()` model, and the report cannot correct them, because the units ",
      "of the predictors differ too much. Standardize numeric predictors with `scale()`, and fit the model again.",
      call. = FALSE
    )
  }
  i <- which.max(off)
  warning(
    "'lme4' returns wrong standard errors for this `glmer()` model, for example ", signif(.glmer_se(model)[[i]], 2), " instead of ",
    signif(right[[i]], 2), " for `", names(lme4::fixef(model))[[i]], "`. The report uses the right ones, but `summary()` and ",
    "'emmeans' do not.",
    call. = FALSE
  )
  new
}


# Internal: the likelihood does not change with the standard deviation of a random effect
# when it is zero, and vcov() stops. The other standard errors exist. They are those of the
# model without this random effect.
.without_flat_directions <- function(model) {
  H <- model$Hessian
  random <- seq_len(nrow(H)) > length(model$alpha) + length(model$beta)
  flat <- random & apply(abs(H), 1L, max) < 1e-4 * max(abs(H))
  if (any(flat)) {
    H[flat, ] <- H[, flat] <- 0
    diag(H)[flat] <- 1
    model$Hessian <- H
  }
  model
}


# Internal: the estimates `b` and covariance matrix `V` of the coefficients `names`. A
# coefficient that the model does not have is zero.
.fixed_estimates <- function(model, names) {
  coefs <- .fixed_coef(model)
  vcov <- .fixed_vcov(model)
  b <- stats::setNames(numeric(length(names)), names)
  V <- matrix(0, length(b), length(b), dimnames = list(names, names))
  k <- Reduce(intersect, list(names, names(coefs)[!is.na(coefs)], colnames(vcov)))
  b[k] <- coefs[k]
  V[k, k] <- vcov[k, k]
  list(b = b, V = V)
}


# Internal: the maximized log-likelihood. logLik() is NA for a model of 'glmmTMB' whose
# likelihood is flat in one direction, e.g. because a variance is zero.
.loglik <- function(model) {
  if (inherits(model, "glmmTMB")) -model$fit$objective else as.numeric(stats::logLik(model))
}


# Internal: without over-dispersion in the data, the over-dispersion parameter of a model
# has no finite estimate, and the optimizer of 'glmmTMB' can stop with an error or at a
# meaningless value, such as a positive log-likelihood of a beta-binomial model. The
# maximum is that of the binomial or Poisson model then. The value is this family for the
# refit `fit` of `model`, or NULL if the optimizer did not fail.
.plain_family <- function(model, fit = model) {
  failed <- inherits(fit, "error") || (inherits(fit, "glmmTMB") && fit$fit$convergence != 0)
  if (!failed || !inherits(model, "glmmTMB") || !identical(deparse(model$modelInfo$allForm$dispformula), "~1")) {
    return(NULL)
  }
  link <- stats::family(model)$link
  switch(stats::family(model)$family,
    betabinomial = stats::binomial(link),
    nbinom1 = , nbinom2 = stats::poisson(link),
    truncated_nbinom1 = , truncated_nbinom2 = glmmTMB::truncated_poisson(link)
  )
}


# Internal: an orthonormal basis of the space of the columns of `W`, for rows of .design()
# or combinations of its columns.
.basis <- function(W) {
  if (length(W) == 0L) {
    return(matrix(0, nrow(W), 0L))
  }
  s <- svd(W, nv = 0L)
  s$u[, s$d > 1e-8, drop = FALSE]
}


# Internal: a model with another design matrix `W` for its fixed effects, fitted to the rows
# `keep` of its model frame. The other parts of the model stay the same. All variables come
# from the model frame, because the data can have changed since the fit, and a function that
# fitted the model has taken its data with it. The likelihood is computed with quadrature if
# the model needs it, or in the `same` way. Returns the `model`, its `loglik` and its design
# matrix `B` with the intercept.
.refit <- function(model, W, keep, same = FALSE) {
  fun <- if (.is_glmer_model(model)) quote(lme4::glmer) else .ml_function(model)
  by_lme4 <- identical(fun[[2L]], quote(lme4))
  ordinal <- inherits(model, c("clm", "clmm"))
  f <- stats::formula(model)
  outside <- if (is.null(environment(f))) globalenv() else environment(f)

  # An orthogonal basis of the columns of `W`, next to the intercept if they contain it
  W <- W[keep, , drop = FALSE]
  one <- rep(1, length(keep))
  U <- .basis(W)
  intercept <- ordinal || sum((one - U %*% crossprod(U, one))^2) < 1e-8 * length(keep)
  if (intercept) U <- .basis(scale(W, scale = FALSE))
  Z <- U * sqrt(length(keep))
  colnames(Z) <- sprintf(".x%d", seq_len(ncol(Z)))

  # The model frame with short names. The variables in the random effects and in the other
  # formulas of the model get these names. A factor with one level is a constant there.
  mf <- .model_frame(model)
  if (inherits(model, "glmmTMB")) mf[["(offset)"]] <- NULL # It is in the formula, too.
  offset <- stats::model.offset(mf)
  data <- mf[keep, , drop = FALSE]
  attr(data, "terms") <- NULL
  new <- stats::setNames(sprintf(".v%d", seq_along(data)), names(data))
  names(data) <- new
  constant <- character(0)
  for (v in new) {
    if (is.character(data[[v]]) || is.logical(data[[v]]) && v != new[[1L]]) data[[v]] <- factor(data[[v]])
    if (is.factor(data[[v]])) data[[v]] <- droplevels(data[[v]])
    if (is.factor(data[[v]]) && nlevels(data[[v]]) < 2L) constant <- c(constant, v)
  }
  data$.one <- 1
  data[colnames(Z)] <- as.data.frame(Z)
  rename <- function(e, grouping = FALSE) {
    key <- if (is.name(e)) as.character(e) else paste(deparse(e, width.cutoff = 500L), collapse = " ")
    if (key %in% names(new)) {
      return(as.name(if (!grouping && new[[key]] %in% constant) ".one" else new[[key]]))
    }
    if (is.call(e)) {
      bar <- identical(e[[1L]], as.name("|")) || identical(e[[1L]], as.name("||"))
      for (i in seq_along(e)[-1L]) e[[i]] <- rename(e[[i]], grouping || (bar && i == 3L))
    }
    e
  }
  random <- lapply(.bar_terms(f[[length(f)]]), rename)

  # The other arguments. Those that change the likelihood come from the model, because the
  # variables in its call can be gone with the function that fitted it.
  original <- stats::getCall(model)
  value <- function(a) tryCatch(eval(original[[a]], outside), error = function(e) NULL)
  cl <- list(control = if (!by_lme4 || isS4(model)) value("control"))
  if (by_lme4 && (same || is.null(cl$control))) cl$control <- eval(.glmer_control)
  if (by_lme4 || inherits(model, "clmm")) cl$nAGQ <- if (.is_coarse(model) && !same) .points(model) else .n_points(model)
  if (ordinal) {
    cl <- c(cl, model[c("link", "threshold")], model$formulas[c("nominal", "scale")])
  } else if (identical(fun, quote(glmmTMB::glmmTMB))) {
    # Parameters with a given value, e.g. an SD. The coefficients are different here.
    given <- list(start = value("start"), map = model$modelInfo$map)
    if (!is.null(given$map) && is.null(given$start) && !is.null(original$start)) stop("the values of `start` are not available")
    cl <- c(cl, list(family = stats::family(model)), model$modelInfo$allForm[c("ziformula", "dispformula")])
    cl <- c(cl, lapply(given, function(values) values[setdiff(names(values), "beta")]))
  } else if (inherits(model, "negbin")) {
    cl$link <- stats::family(model)$link
  } else if (!identical(fun, quote(lme4::glmer.nb))) {
    cl$family <- stats::family(model)
  }
  cl <- lapply(Filter(Negate(is.null), cl), function(a) if (inherits(a, "formula")) rename(a) else a)
  if (!is.null(offset)) {
    data$.offset <- offset[keep]
    random <- c(random, quote(offset(.offset)))
  }
  if (!is.null(stats::model.weights(mf))) {
    data$.weights <- stats::model.weights(mf)[keep]
    cl$weights <- quote(.weights)
  }

  env <- new.env(parent = outside)
  assign("data", data, envir = env)
  rhs <- Reduce(function(a, b) call("+", a, b), c(list(as.numeric(intercept)), lapply(colnames(Z), as.name), random))
  formula <- stats::as.formula(call("~", quote(.v1), rhs), env = env)
  fit <- function(control = cl$control) {
    cl$control <- control
    tryCatch(
      suppressWarnings(suppressMessages(eval(as.call(c(list(fun, formula = formula, data = quote(data)), cl)), env))),
      error = identity
    )
  }
  best <- fit()
  # The random intercepts can differ more under the null hypothesis.
  if (.is_coarse(best) && !same) {
    cl$nAGQ <- .points(best)
    best <- fit()
  }
  # The optimizer can stop with an error, or below the maximum.
  if (by_lme4 && (inherits(best, "error") || length(best@optinfo$conv$lme4$messages) > 0L)) {
    for (control in .retry_controls$glmer) {
      other <- fit(control)
      if (!inherits(other, "error") && (inherits(best, "error") || .loglik(other) > .loglik(best))) best <- other
    }
  }
  plain <- .plain_family(model, best)
  if (!is.null(plain)) {
    cl$family <- plain
    best <- fit()
  }
  if (inherits(best, "error")) stop(best)
  list(model = best, loglik = .loglik(best), B = cbind("(Intercept)" = if (intercept) one, Z))
}


# Internal: the limit of a model with an infinite coefficient. The rows of a condition with
# one outcome value have the probability one there, whatever the other coefficients are. So
# the fit without these rows has the same maximum of the likelihood and the same estimates
# and standard errors of everything that is finite, and its likelihood is not flat.
#
# The value has the design matrix `X`, the maximum `loglik`, `rows` and `D` of
# .constant_conditions(), and the estimates `b` and covariance matrix `V` of the finite
# part. `G` turns a hypothesis about the columns of `X` into one about `b`, if the
# hypothesis is in the `space` of the remaining rows. Without such a condition, `b` and `V`
# are those of the model.
.limit_model <- function(model) {
  X <- .design(model)
  # Structured thresholds depend on the outcome values that are left out.
  flexible <- !inherits(model, c("clm", "clmm")) || identical(model$threshold, "flexible")
  cells <- if (flexible) .constant_conditions(model)
  out <- list(X = X, rows = cells$rows, D = if (is.null(cells)) matrix(0, ncol(X), 0L) else cells$D)
  rest <- setdiff(seq_len(nrow(X)), unlist(out$rows))
  # .refit() uses maximum likelihood, and quadrature for a model that needs it.
  by_ml <- (isS4(model) || !isTRUE(model$modelInfo$REML)) && !.is_coarse(model) && is.null(.plain_family(model))
  fit <- if ((length(out$rows) > 0L || !by_ml) && length(rest) > 0L) {
    tryCatch(.refit(model, X, rest), error = function(e) NULL)
  }
  if (is.null(fit)) {
    est <- .fixed_estimates(model, colnames(X))
    norm <- attr(X, "norm")
    out <- c(out, list(b = est$b * norm, V = est$V * outer(norm, norm), G = diag(ncol(X))))
    out$space <- if (length(rest) > 0L) diag(ncol(X)) else matrix(0, ncol(X), ncol(X))
  } else {
    s <- svd(X[rest, , drop = FALSE])
    r <- s$d > 1e-8 * s$d[[1L]]
    v <- s$v[, r, drop = FALSE]
    G <- v %*% (t(s$u[, r, drop = FALSE]) / s$d[r]) %*% fit$B
    out <- c(out, .fixed_estimates(fit$model, colnames(G)), list(G = G, space = tcrossprod(v)))
  }
  out$loglik <- suppressWarnings(max(if (by_ml) .loglik(model), fit$loglik, if (length(rest) == 0L) 0, na.rm = TRUE))
  out
}


# Internal: likelihood-ratio tests of linear hypotheses about the fixed effects.
# `hypotheses` is a list of matrices with one row per constraint and one column per
# coefficient, as emmeans gives them. A null model has the columns of X %*% N in place
# of the design matrix X, where N spans the coefficients that fulfil the constraints.
# Conditions with one outcome value whose coefficient is infinite under the null
# hypothesis, too, are left out. They have no information on it, so the degrees of freedom
# are the constraints on the other rows. Without such a constraint, there is no test: when
# nobody succeeds in condition c, the effect of `h` in c is a difference of two infinite
# values, and so is its average over all conditions.
.lrt <- function(model, hypotheses, limit = .limit_model(model)) {
  if (is.null(.ml_function(model)) || !is.finite(limit$loglik)) {
    stop("likelihood-ratio tests need a maximum likelihood fit of `glm()`, `glm.nb()`, `glmer()`, ",
      "`glmer.nb()`, `glmmTMB()`, `clm()` or `clmm()`",
      call. = FALSE
    )
  }
  X <- limit$X
  rank <- function(M) ncol(.basis(M))
  do.call(rbind, lapply(hypotheses, function(L) {
    L <- .hypothesis(L, X)
    q <- qr(t(L))
    N <- qr.Q(q, complete = TRUE)[, -seq_len(q$rank), drop = FALSE]
    cells <- limit$rows[.can_cancel(L, limit$D)]
    keep <- setdiff(seq_len(nrow(X)), unlist(cells))
    W <- X %*% N
    df <- rank(X[keep, , drop = FALSE]) - rank(W[keep, , drop = FALSE])
    constant <- X[unlist(cells), , drop = FALSE]
    chisq <- if (df > 0L) {
      tryCatch({
        null <- .refit(model, W, keep)
        if (max(.nominal_sd(model), .nominal_sd(null$model)) > 20) {
          stop(
            "the SD of a random effect is estimated above 20, so the likelihood of this multinomial mixed model is not ",
            "reliable. `fit_recommended()` has another test for a single condition that varies within clusters. Test one ",
            "such condition at a time, or combine them, for example with `interaction(data$a, data$b)`."
          )
        }
        max(0, 2 * (limit$loglik - null$loglik))
      }, error = function(e) {
        .result_warning("A likelihood-ratio test could not be computed: ", conditionMessage(e))
        NA_real_
      })
    } else if (rank(rbind(constant, L)) == rank(constant)) {
      0 # It compares only conditions with the same single value.
    } else {
      .result_warning(.undefined_text(names(cells), .is_nominal_mixed(model)))
      NA_real_
    }
    if (df == 0L) df <- q$rank
    data.frame(chisq = chisq, df = df, p = stats::pchisq(chisq, df, lower.tail = FALSE))
  }))
}


# Internal: why an effect has no test. `cells` are conditions with one value, or conditions
# and categories of a nominal outcome without an observation.
.undefined_text <- function(cells, nominal = FALSE) {
  paste0(
    if (nominal) "There is no observation with " else "All values are equal with ", .name_cells(cells, nominal),
    ", so the effects of other variables are not defined there. An average or comparison that includes them ",
    "has no test. ", if (nominal) "Combine categories, or leave" else "Leave",
    " out the interaction (`interaction = FALSE`) or these conditions."
  )
}


# Internal: the conditions in which a category of a nominal outcome never occurs: the `rows` of
# the model frame `mf` for each of them, with names such as "`choice` = left and `ui` = gaze",
# and the number of the `category`.
.missing_categories <- function(mf, outcome) {
  y <- mf[[1L]]
  rows <- lapply(levels(y), function(v) {
    cells <- .cells_where(mf, attr(mf, "terms"), function(i) all(y[i] != v))
    if (length(cells) > 0L) stats::setNames(cells, sprintf("`%s` = %s and %s", outcome, v, names(cells)))
  })
  list(rows = unlist(rows, recursive = FALSE), category = rep(seq_along(rows), lengths(rows)))
}


# Internal: Type III likelihood-ratio tests of a multinomial regression for independent
# observations. All factors in the model frame `mf` have sum-to-zero contrasts. car::Anova()
# has these tests, too, but
#   * car 3.1-5 stops the fits under the null hypotheses after 100 iterations. In simulated
#     designs in which a category was missing in a condition, chi-squared was up to 3.1 too
#     large. Without such a condition, the p-values were right.
#   * When a category never occurs in a condition, the effects of other variables on it are
#     not defined there. car counts them in the degrees of freedom, so p is too large, and 1
#     if nothing else is left.
# The degrees of freedom are those of .lrt(). They agree with those of the equivalent Poisson
# model that has one parameter per observation.
.lrt_multinom <- function(mf, outcome) {
  X <- stats::model.matrix(attr(mf, "terms"), mf)
  term <- attr(X, "assign")
  y <- mf[[1L]]
  k <- nlevels(y)
  deviance <- function(use) {
    stats::deviance(nnet::multinom(y ~ 0 + X[, use, drop = FALSE], trace = FALSE, maxit = 1e4, reltol = 1e-12))
  }
  # The coefficients of all categories stand one after the other. Where a category never
  # occurs, its linear predictor goes to minus infinity, in the direction `D`.
  none <- .missing_categories(mf, outcome)
  inverse <- qr(X)
  D <- vapply(seq_along(none$rows), function(j) {
    d <- qr.coef(inverse, as.numeric(seq_along(y) %in% none$rows[[j]]))
    as.numeric(outer(-d, seq_len(k) == none$category[[j]]))
  }, numeric(k * ncol(X)))
  # One row for each observation and each category that was not observed: the difference
  # between the linear predictors of the two categories
  pair <- which(outer(as.integer(y), seq_len(k), `!=`), arr.ind = TRUE)
  sign <- diag(k)[pair[, 2L], ] - diag(k)[as.integer(y)[pair[, 1L]], ]
  rank <- function(use, keep) {
    x <- X[pair[keep, 1L], use, drop = FALSE]
    qr(x[, rep(seq_len(ncol(x)), k)] * sign[keep, rep(seq_len(k), each = ncol(x))])$rank
  }
  full <- deviance(TRUE)
  do.call(rbind, lapply(seq_len(max(term)), function(t) {
    # Under the null hypothesis, all categories have the same coefficients of this term.
    L <- kronecker(cbind(-1, diag(k - 1L)), diag(ncol(X))[term == t, , drop = FALSE])
    left_out <- which(.can_cancel(L, D))
    keep <- rep(TRUE, nrow(pair))
    for (j in left_out) keep[pair[, 1L] %in% none$rows[[j]] & pair[, 2L] == none$category[[j]]] <- FALSE
    df <- rank(TRUE, keep) - rank(term != t, keep)
    chisq <- if (df > 0L) max(0, deviance(term != t) - full) else NA_real_
    if (df == 0L) {
      .result_warning(.undefined_text(names(none$rows)[left_out], nominal = TRUE))
      df <- nrow(L)
    }
    data.frame(
      term = attr(attr(mf, "terms"), "term.labels")[[t]], df1 = df, df2 = Inf, statistic = chisq,
      stat_name = "chisq", p = stats::pchisq(chisq, df, lower.tail = FALSE), method = "LRT", stringsAsFactors = FALSE
    )
  }))
}


# Internal: is this the Poisson model of a clustered nominal outcome, see .nominal_mixed()?
.is_nominal_mixed <- function(model) inherits(model, "glmmTMB") && !is.null(model$modelInfo$map$theta)


# Internal: the largest SD of the random effects in a .nominal_mixed(), 0 for other models.
# The first random effect has a fixed SD of 1000. With one answer per cluster and combination
# of conditions, the estimated SDs were often above 100, and the approximation of the
# likelihood is worthless then: chisq(2) = 100 in data without an effect. In simulations
# with two predictors, 29% of 191 tests with an SD above 20 were significant. With repeated
# trials, 1 of 148 data sets had such an SD, and 1% of the 98 tests with an SD from 5 to 20
# were significant.
.nominal_sd <- function(model) {
  if (!.is_nominal_mixed(model)) {
    return(0)
  }
  max(0, unlist(lapply(glmmTMB::VarCorr(model)$cond[-1L], attr, "stddev")))
}


# Internal: which columns of M = L %*% D are part of a sum with positive weights that is
# zero? These are the conditions whose coefficients can be infinite although the hypothesis
# L is true. For column j, this is the smallest sum of squares of M %*% w with w[j] = 1 and
# no negative weight. In 3000 simulated designs, it was below 1e-14 for these columns and
# above 0.08 for all others. The columns have length one.
.can_cancel <- function(L, D) {
  M <- L %*% D
  size <- sqrt(colSums(M^2))
  # The zeros of M have rounding errors. All columns are zero when L has only the slopes of a
  # numeric predictor, so the scale comes from L and D.
  out <- size <= 1e-8 * max(abs(L), 1e-8) * max(abs(D), 1e-8)
  A <- crossprod(sweep(M[, !out, drop = FALSE], 2L, size[!out], `/`))
  out[!out] <- vapply(seq_len(ncol(A)), function(j) {
    one <- as.numeric(seq_len(ncol(A)) == j)
    stats::optim(one, function(w) sum(w * (A %*% w)), function(w) 2 * drop(A %*% w),
      method = "L-BFGS-B", lower = one, upper = ifelse(one == 1, 1, Inf), control = list(factr = 10, maxit = 1e4)
    )$value < 1e-8
  }, logical(1))
  out
}


# Internal: the estimates of hypotheses with one constraint each (the rows of `L`), with
# their standard errors and tests. A difference is infinite when only one side of it is,
# or when both sides are infinite in opposite directions. It is NA between two conditions
# that both have only the lowest or only the highest value. The tests are NA for a model
# without likelihood-ratio tests.
.limit_tests <- function(model, L) {
  limit <- .limit_model(model)
  out <- tryCatch(
    .lrt(model, lapply(seq_len(nrow(L)), function(i) L[i, , drop = FALSE]), limit),
    error = function(e) data.frame(chisq = rep(NA_real_, nrow(L)), df = 1, p = NA_real_)
  )
  L <- .hypothesis(L, limit$X)
  G <- L %*% limit$G
  est <- drop(G %*% limit$b)
  se <- suppressWarnings(sqrt(rowSums((G %*% limit$V) * G)))
  if (.unreliable_se(model)) {
    se[] <- NA
  } else {
    # Separation by a numeric predictor shows in the standard error only.
    flat <- which(se > 10 | (is.na(se) & abs(est) > 5))
    est[flat] <- ifelse(is.na(out$chisq[flat]) | out$chisq[flat] > 1e-3, sign(est[flat]) * Inf, NA)
  }
  M <- L %*% limit$D
  up <- rowSums(M > 1e-8) > 0
  down <- rowSums(M < -1e-8) > 0
  est[up] <- Inf
  est[down] <- -Inf
  est[(up & down) | (!up & !down & rowSums(abs(L %*% limit$space - L)) > 1e-6)] <- NA
  se[!is.finite(est)] <- NA
  cbind(out, est = est, se = se)
}


# Internal: a contrast table with likelihood-ratio tests, for a model with an infinite
# coefficient. An infinite difference has no standard error and no confidence interval.
.lrt_contrasts <- function(tab, con, model, adjust) {
  tests <- .limit_tests(model, con@linfct)
  family <- ifelse(is.na(tab$by), "", tab$by)
  m <- if (identical(tab$ci_adjust[[1L]], "none")) 1 else stats::ave(tests$est, family, FUN = length)
  half <- stats::qnorm(1 - 0.05 / 2 / m) * tests$se
  ratio <- all(tab$scale %in% c("odds ratio", "ratio"))
  back <- if (ratio) exp else identity
  tab$estimate <- back(tests$est)
  tab$SE <- tests$se * if (ratio) tab$estimate else 1
  tab$lower.CL <- back(tests$est - half)
  tab$upper.CL <- back(tests$est + half)
  tab$statistic <- tests$chisq
  tab$df <- tests$df
  tab$p.value <- stats::ave(tests$p, family, FUN = function(p) stats::p.adjust(p, adjust, n = length(p)))
  tab$test <- "LRT"
  tab
}


# Internal: the rows of .mixed_fixed_effects() with likelihood-ratio tests, for a model
# with an infinite coefficient. The thresholds of ordinal models have none. Some models
# have no such tests, e.g. those with a quasi-likelihood. Their finite coefficients keep
# the Wald tests, and the infinite ones have no test.
.lrt_coefficients <- function(eff, model, exponentiate, conf_level) {
  plain <- function(x) gsub("`", "", x, fixed = TRUE)
  b <- colnames(.design(model))
  j <- match(plain(eff$Parameter), plain(b))
  i <- which(!is.na(j))
  if (length(i) > 0L) {
    L <- diag(length(b))[j[i], , drop = FALSE]
    colnames(L) <- b
    tests <- .limit_tests(model, L)
    if (all(is.na(tests$chisq))) {
      i <- i[!is.finite(tests$est)]
      tests <- tests[!is.finite(tests$est), ]
    }
    half <- stats::qnorm((1 + conf_level) / 2) * tests$se
    back <- if (exponentiate) exp else identity
    eff$Coefficient[i] <- back(tests$est)
    eff$CI_low[i] <- back(tests$est - half)
    eff$CI_high[i] <- back(tests$est + half)
    eff$p[i] <- tests$p
    eff$.stat[i] <- tests$chisq
    eff$.stat_name[i] <- ifelse(is.na(tests$chisq), NA, "chisq")
    eff$df_error[i] <- tests$df
  }
  se <- suppressWarnings(sqrt(diag(.fixed_vcov(model))))
  se <- se[match(plain(eff$Parameter), plain(names(se)))]
  eff[is.na(j) & (is.na(se) | se > 10), c("Coefficient", "CI_low", "CI_high", "p", ".stat")] <- NA_real_
  eff
}
