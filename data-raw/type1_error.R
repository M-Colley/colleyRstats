# Type I error of fit_recommended() in simulated user studies without an effect.
#
# NEWS.md and some comments in R/ name such error rates. This script repeats the
# simulations. About 5% of the tests of each term should be significant.
#
#   Rscript data-raw/type1_error.R [data sets per design] [workers] [designs ...]
#
# The defaults are 200 data sets, 4 workers and all designs. With 2 workers, this takes
# about 20 minutes. The script uses the installed version of colleyRstats, so it can also
# describe an older version. The rates of binary_rare and count_unequal are above 5%, see
# .few_events_text() and .few_clusters().

arguments <- commandArgs(TRUE)
runs <- if (length(arguments) > 0) as.integer(arguments[1]) else 200L
workers <- if (length(arguments) > 1) as.integer(arguments[2]) else 4L

pick <- function(...) sample(c(...), 1)
crossed <- function(n, ...) expand.grid(id = factor(seq_len(n)), ...)
levels_of <- function(k) factor(letters[seq_len(k)])

# Each function returns the data, the names of the predictors and the outcome type.
designs <- list(
  # Six levels, four trials. Participants differ in their trend over the levels.
  linear = function() {
    d <- crossed(20, a = factor(1:6), trial = 1:4)
    d$y <- rnorm(20, 0, 0.7)[d$id] + rnorm(20, 0, 0.2)[d$id] * as.integer(d$a) + rnorm(nrow(d))
    list(d, "a", "continuous")
  },
  # Another number of trials in each condition. Participants differ in the effect.
  linear_unequal = function() {
    d <- crossed(16, a = levels_of(3))
    d <- d[rep(seq_len(nrow(d)), c(1, 1, pick(2, 6))[d$a]), ]
    d$y <- rnorm(16)[d$id] + rnorm(48)[interaction(d$id, d$a)] + rnorm(nrow(d))
    list(d, "a", "continuous")
  },
  # Counts, four levels, four trials. Participants differ in the effect of the levels.
  count_slopes = function() {
    d <- crossed(16, a = factor(1:4), trial = 1:4)
    eta <- 1.5 + rnorm(16, 0, 0.5)[d$id] + rnorm(64, 0, 0.35)[interaction(d$id, d$a)]
    d$y <- rnbinom(nrow(d), mu = exp(eta), size = 2)
    list(d, "a", "count")
  },
  # Counts, six levels, three trials. There are fewer than five participants per level. The
  # effects of all levels vary equally between participants, or up to 20 times as much.
  count_many_levels = function() six_levels(rep(1, 6)),
  count_unequal = function() six_levels(20^(0:5 / 5)),
  # Over-dispersed counts, two levels, one count per level.
  count_single = function() {
    d <- crossed(20, a = factor(1:2))
    d$y <- rnbinom(nrow(d), mu = exp(log(3) + rnorm(20, 0, 0.4)[d$id]), size = 3)
    list(d, "a", "count")
  },
  # Two or three trials per condition. Participants differ much in the effect.
  binary_slopes = function() {
    d <- crossed(pick(12, 20, 36), a = levels_of(pick(2, 3)), trial = seq_len(pick(2, 3)))
    n <- nlevels(d$id)
    eta <- qlogis(pick(0.05, 0.2, 0.5)) + rnorm(n, 0, pick(0.5, 1, 2))[d$id] +
      rnorm(3 * n, 0, pick(2, 3))[interaction(d$id, d$a)]
    d$y <- rbinom(nrow(d), 1, plogis(eta))
    list(d, "a", "binary")
  },
  # Two factors and one answer per combination, with at least 10 successes and failures.
  binary_single = function() {
    d <- crossed(pick(12, 16, 24, 32), a = levels_of(2), b = levels_of(pick(2, 3)))
    eta <- qlogis(pick(0.1, 0.2, 0.35, 0.5)) + rnorm(nlevels(d$id), 0, pick(0, 1, 2))[d$id]
    d$y <- rbinom(nrow(d), 1, plogis(eta))
    if (min(table(factor(d$y, 0:1))) >= 10) list(d, c("a", "b"), "binary")
  },
  # Participants who give almost the same answer in all trials of a condition.
  binary_extreme = function() {
    d <- crossed(pick(12, 20, 40), a = levels_of(3), trial = seq_len(pick(2:5)))
    d$y <- rbinom(nrow(d), 1, plogis(extreme(d)))
    list(d, "a", "binary")
  },
  ordinal_extreme = function() {
    d <- crossed(pick(12, 20, 40), a = levels_of(3), trial = seq_len(pick(2:5)))
    d$y <- factor(findInterval(extreme(d) + rlogis(nrow(d)), c(-4, -1.5, 1.5, 4)) + 1, ordered = TRUE)
    list(d, "a", "ordinal")
  },
  # Independent observations with three to eight successes.
  binary_rare = function() {
    d <- crossed(pick(8, 12, 20), a = levels_of(2), b = levels_of(pick(2, 3)))
    d$y <- rbinom(nrow(d), 1, pick(0.02, 0.05, 0.1, 0.2))
    d$id <- NULL
    if (sum(d$y) %in% 3:8) list(d, c("a", "b"), "binary")
  },
  # One rating per combination of two factors.
  ordinal_single = function() {
    d <- crossed(pick(12, 16, 24, 30), a = levels_of(2), b = levels_of(2))
    latent <- rnorm(nlevels(d$id), 0, pick(0, 1, 2))[d$id] + rlogis(nrow(d))
    d$y <- factor(findInterval(latent, c(-1.5, -0.5, 0.5, 1.5)) + 1, ordered = TRUE)
    list(d, c("a", "b"), "ordinal")
  },
  # One of three categories: one answer per condition, another number of answers in each
  # condition, and one answer per combination of two factors.
  nominal_single = function() nominal(crossed(pick(12, 16, 24, 36), a = levels_of(3)), "a"),
  nominal_repeated = function() {
    d <- crossed(pick(12, 16, 24, 36), a = levels_of(3))
    nominal(d[rep(seq_len(nrow(d)), c(1, 1, pick(1, 3, 6))[d$a]), ], "a")
  },
  nominal_factorial = function() {
    nominal(crossed(pick(12, 16, 24, 36), a = levels_of(2), b = levels_of(pick(2, 3))), c("a", "b"))
  }
)
six_levels <- function(sd) {
  d <- crossed(24, a = factor(1:6), trial = 1:3)
  effects <- rnorm(144, 0, rep(sd / sqrt(mean(sd^2)), each = 24))
  d$y <- rpois(nrow(d), exp(1 + 0.6 * (rnorm(24)[d$id] + effects[interaction(d$id, d$a)])))
  list(d, "a", "count")
}
extreme <- function(d) {
  rnorm(nlevels(d$id), 0, pick(1, 3, 6))[d$id] + rnorm(3 * nlevels(d$id), 0, pick(3, 6, 10))[interaction(d$id, d$a)]
}
# Participants differ in their preferences and in the effect of `a`.
nominal <- function(d, predictors) {
  differ <- function(g, sd) rnorm(nlevels(g), 0, sd)[g]
  sd <- pick(0, 0.7, 1.5)
  rare <- pick(0.05, 0.1, 0.2, 0.33)
  utility <- log(c(0.6 * (1 - rare), 0.4 * (1 - rare), rare)) +
    t(replicate(3, differ(d$id, sd) + differ(interaction(d$id, d$a), sd)))
  gumbel <- -log(-log(runif(3 * nrow(d))))
  d$y <- c("x", "y", "z")[max.col(t(utility) + gumbel)]
  if (length(unique(d$y)) == 3) list(d, predictors, "nominal")
}

one <- function(seed, design) {
  set.seed(seed)
  while (is.null(x <- designs[[design]]())) next
  fit <- tryCatch(suppressWarnings(suppressMessages(colleyRstats::fit_recommended(
    x[[1]], "y", x[[2]], cluster = if ("id" %in% names(x[[1]])) "id", outcome_type = x[[3]],
    contrasts = FALSE, verbose = FALSE
  ))), error = function(e) NULL)
  if (is.null(fit$anova)) data.frame(design, term = "no test", p = NA) else data.frame(design, term = fit$anova$term, p = fit$anova$p)
}

chosen <- if (length(arguments) > 2) arguments[-(1:2)] else names(designs)
stopifnot("Unknown design" = chosen %in% names(designs))
cluster <- parallel::makePSOCKcluster(workers)
invisible(parallel::clusterCall(cluster, function(paths) .libPaths(paths), .libPaths()))
parallel::clusterExport(cluster, c("pick", "crossed", "levels_of", "designs", "six_levels", "extreme", "nominal", "one"))
cat("colleyRstats", format(utils::packageVersion("colleyRstats")), "\n")
for (design in chosen) {
  results <- do.call(rbind, parallel::parLapplyLB(cluster, seq_len(runs), one, design = design, chunk.size = 1))
  for (term in unique(results$term)) {
    p <- results$p[results$term == term]
    test <- if (all(is.na(p))) NULL else stats::binom.test(sum(p < 0.05, na.rm = TRUE), sum(!is.na(p)))
    cat(sprintf("%-17s %-8s %4d data sets", design, term, length(p)),
      if (!is.null(test)) sprintf("%.3f [%.3f, %.3f]", test$estimate, test$conf.int[1], test$conf.int[2]), "\n")
  }
}
parallel::stopCluster(cluster)
