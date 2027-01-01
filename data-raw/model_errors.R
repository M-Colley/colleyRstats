# False positives of mixed models that 'lme4', 'glmmTMB' and 'ordinal' cannot handle.
#
# The help pages of reportGLMM() and reportCLMM() and NEWS.md name such error rates. This
# script repeats the simulations. No predictor has an effect, so about 5% of the tests should be significant.
# Each model is fitted to the raw values (`raw`) and with the advice of the help page
# (`advice`). `report` has the tests of reportGLMM() for the raw model. It stops for models
# with wrong results and for all models of clmm2(), and it corrects the standard errors of
# Gamma and inverse Gaussian models.
#
#   Rscript data-raw/model_errors.R [data sets per design] [workers] [designs ...]
#
# The defaults are 1000 data sets, 4 workers and all designs, which takes about an hour. The
# script uses the installed version of colleyRstats.

arguments <- commandArgs(TRUE)
runs <- if (length(arguments) > 0) as.integer(arguments[1]) else 1000L
workers <- if (length(arguments) > 1) as.integer(arguments[2]) else 4L

# 20 participants and 10 trials, one trial per year or day
trials <- function(first, step) {
  d <- expand.grid(trial = 0:9, id = factor(1:20))
  d$x <- first + step * d$trial
  d$z <- as.numeric(scale(d$x))
  d
}
# A rating whose change over time differs between participants
slopes <- function(first, step) {
  d <- trials(first, step)
  d$y <- 50 + 7 * rnorm(20)[d$id] + 4 * rnorm(20)[d$id] * d$z + rnorm(200, 0, 10)
  d
}
# Times of two groups in milliseconds and in seconds
groups <- function() {
  d <- trials(0, 1)
  d$group <- c("a", "b")[as.integer(d$id) %% 2 + 1]
  d$ms <- 800 + 150 * rnorm(20)[d$id] + 250 * rnorm(200)
  d$s <- d$ms / 1000
  d
}
# Times of 24 participants in two conditions with a positive distribution
positive <- function(draw) {
  d <- expand.grid(trial = 1:4, ui = c("a", "b"), id = factor(1:24))
  d$ms <- draw(pmax(700 * (1 + 0.2 * rnorm(24)[d$id] + 0.1 * rnorm(48)[interaction(d$id, d$ui)]), 50))
  d
}
# One rating of 40 participants in three conditions. The ratings vary more in c.
ratings <- function() {
  d <- expand.grid(ui = factor(c("a", "b", "c")), id = factor(1:40))
  latent <- rnorm(40)[d$id] + rlogis(120) * c(1, 1, 2.5)[d$ui]
  d$y <- cut(latent, c(-Inf, -2, -0.7, 0.7, 2, Inf), ordered_result = TRUE)
  d
}
inverse_gaussian <- function(mu, shape = 4) { # Michael, Schucany and Haas (1976)
  a <- mu * rnorm(length(mu))^2 / shape
  x <- mu * (1 + (a - sqrt(4 * a * mu + a^2)) / (2 * mu))
  ifelse(runif(length(mu)) <= mu / (mu + x), x, mu^2 / x)
}

# The data, the model as it is often written, and the model of the help page
designs <- list(
  logistic_year = list(
    function() transform(trials(2016, 1), y = rbinom(200, 1, plogis(rnorm(20)[id]))),
    quote(lme4::glmer(y ~ x + (1 | id), d, binomial())), quote(lme4::glmer(y ~ z + (1 | id), d, binomial()))
  ),
  lmer_slope_year = list(
    function() slopes(2016, 1),
    quote(lme4::lmer(y ~ x + (x | id), d)), quote(lme4::lmer(y ~ z + (z | id), d))
  ),
  lmer_slope_day = list(
    function() slopes(20600, 1),
    quote(lme4::lmer(y ~ x + (x | id), d)), quote(lme4::lmer(y ~ z + (z | id), d))
  ),
  reml_slope_year = list(
    function() slopes(2016, 1),
    quote(glmmTMB::glmmTMB(y ~ x + (x | id), d, REML = TRUE)), quote(glmmTMB::glmmTMB(y ~ z + (z | id), d, REML = TRUE))
  ),
  time_ms = list(groups, quote(glmmTMB::glmmTMB(ms ~ group + (1 | id), d)), quote(glmmTMB::glmmTMB(s ~ group + (1 | id), d))),
  time_ms_reml = list(
    groups,
    quote(glmmTMB::glmmTMB(ms ~ group + (1 | id), d, REML = TRUE)), quote(glmmTMB::glmmTMB(s ~ group + (1 | id), d, REML = TRUE))
  ),
  gamma_identity = list(
    function() positive(function(mu) rgamma(length(mu), 4, 4 / mu)),
    quote(lme4::glmer(ms ~ ui + (1 | id) + (1 | id:ui), d, Gamma("identity"))), NULL
  ),
  inverse_gaussian_identity = list(
    function() positive(inverse_gaussian),
    quote(lme4::glmer(ms ~ ui + (1 | id) + (1 | id:ui), d, inverse.gaussian("identity"))), NULL
  ),
  clmm2_scale = list(
    ratings,
    quote(withr::with_package("ordinal", clmm2(y ~ ui, scale = ~ui, random = id, data = d, Hess = TRUE))), NULL
  )
)

# The p-value of the second coefficient, with Satterthwaite's degrees of freedom for lmer()
p_value <- function(m) {
  if (inherits(m, "lmerMod")) return(coef(summary(lmerTest::as_lmerModLmerTest(m)))[2, 5])
  if (inherits(m, "clmm2")) return(coef(summary(m))["uib", 4])
  b <- if (isS4(m)) lme4::fixef(m) else glmmTMB::fixef(m)$cond
  V <- if (isS4(m)) vcov(m) else vcov(m)$cond
  2 * pnorm(-abs(b[[2]] / sqrt(V[2, 2])))
}
one <- function(seed, design) {
  set.seed(seed)
  quiet <- function(e) tryCatch(suppressWarnings(suppressMessages(e)), error = function(e) NULL)
  d <- design[[1]]()
  p <- function(m) if (is.null(m) || is.null(p <- quiet(p_value(m)))) NA else p
  m <- quiet(eval(design[[2]]))
  if (is.null(m) || is.null(quiet(colleyRstats::reportGLMM(m, "y")))) {
    report <- NA
  } else {
    corrected <- quiet(colleyRstats:::.corrected_glmer(m))
    report <- p(if (is.null(corrected)) m else corrected)
  }
  c(raw = p(m), advice = p(quiet(eval(design[[3]]))), report = report)
}

chosen <- if (length(arguments) > 2) arguments[-(1:2)] else names(designs)
stopifnot("Unknown design" = chosen %in% names(designs))
cluster <- parallel::makePSOCKcluster(workers)
invisible(parallel::clusterCall(cluster, function(paths) .libPaths(paths), .libPaths()))
parallel::clusterExport(cluster, c("trials", "slopes", "groups", "positive", "ratings", "inverse_gaussian", "p_value"))
versions <- c("colleyRstats", "lme4", "glmmTMB", "ordinal")
cat(paste(versions, vapply(versions, function(v) format(utils::packageVersion(v)), "")), sep = ", ")
cat("\nShares of p < .05 with a 95% confidence interval\n")
for (name in chosen) {
  p <- do.call(rbind, parallel::parLapplyLB(cluster, seq_len(runs), one, design = designs[[name]], chunk.size = 1))
  share <- function(p) {
    if (all(is.na(p))) return("none")
    test <- stats::binom.test(sum(p < 0.05, na.rm = TRUE), sum(!is.na(p)))
    sprintf("%.3f [%.3f, %.3f] of %d", test$estimate, test$conf.int[1], test$conf.int[2], sum(!is.na(p)))
  }
  cat(sprintf("%-26s raw: %s | advice: %s | report: %s\n", name, share(p[, "raw"]), share(p[, "advice"]), share(p[, "report"])))
}
parallel::stopCluster(cluster)
