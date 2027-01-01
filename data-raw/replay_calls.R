# Do the printed calls of fit_recommended() give the reported results?
#
# `$recommendation$fit_call` has to work with the raw data of the user. This script fits random
# designs, evaluates each printed call with the raw data and compares the results. Run it after
# an update of a package that fits models.
#
#   Rscript data-raw/replay_calls.R [first seed] [last seed] [outcome type]
#
# The defaults are the seeds 1 to 100 and all outcome types, which takes about four minutes.
# The script uses the installed version of colleyRstats and prints each call that fails or
# gives another result. A difference is possible when participants differ extremely, because
# the optimizer then stops at different values. An example is seed 15040 with the type
# nominal. The SD is 41 there, and fit_recommended() reports no p-values.

library(colleyRstats)
arguments <- commandArgs(TRUE)
seeds <- if (length(arguments) > 1) seq(as.integer(arguments[1]), as.integer(arguments[2])) else 1:100
types <- if (length(arguments) > 2) arguments[3] else c("continuous", "ordinal", "binary", "count", "nominal")

pick <- function(...) {
  values <- list(...)
  values[[sample(length(values), 1)]]
}
chance <- function(p) stats::runif(1) < p

# Up to three predictors, with codes, missing values, unused levels, constant conditions and
# column names as in real data
random_design <- function(type) {
  n <- pick(12, 18, 24)
  levels_a <- pick(2, 3, 4)
  levels_b <- pick(1, 1, 2, 3)
  trials <- pick(1, 1, 2, 3)
  between <- levels_b > 1 && chance(0.4)
  d <- expand.grid(trial = seq_len(trials), a = seq_len(levels_a), b = seq_len(if (between) 1 else levels_b), id = seq_len(n))
  if (between) d$b <- d$id %% levels_b + 1
  if (chance(0.2)) d <- d[-sample(nrow(d), nrow(d) %/% 20 + 1), ]

  rows <- nrow(d)
  eta <- rnorm(n)[d$id] + 0.5 * d$a + rnorm(n * levels_a, 0, 0.5)[(d$id - 1) * levels_a + d$a]
  d$y <- switch(type,
    continuous = if (chance(0.5)) eta + rnorm(rows) else exp(eta + 1.5 * rnorm(rows)),
    ordinal = findInterval(eta + rlogis(rows), c(-1, 0, 1, 2.5)) + 1,
    binary = rbinom(rows, 1, plogis(eta - 1)),
    count = rnbinom(rows, mu = exp(eta / 2 + 0.5), size = pick(1, 5, 100)),
    nominal = max.col(cbind(eta, rnorm(n)[d$id], 0) - log(-log(matrix(runif(3 * rows), rows))))
  )
  labels <- switch(type, binary = c("no", "yes"), nominal = c("left", "right", "none"))
  if (!is.null(labels) && chance(0.4)) d$y <- labels[d$y + (type == "binary")]
  if (type == "binary" && is.numeric(d$y) && chance(0.4)) d$y <- d$y + 1
  if (type == "ordinal" && chance(0.3)) d$y <- factor(d$y, ordered = TRUE)

  coded <- function(x) pick(x, c(10, 20, 30, 40)[x], factor(letters[x]), paste("level", x))
  d$a <- coded(d$a)
  d$b <- coded(d$b)
  d$x <- rnorm(rows, 50, 20)
  for (v in c("a", "b", "y")) {
    if (is.factor(d[[v]]) && chance(0.3)) levels(d[[v]]) <- c(levels(d[[v]]), "unused")
  }
  if (chance(0.3)) d$y[sample(rows, 3)] <- NA
  if (chance(0.2)) d$x[sample(rows, 2)] <- NA
  if (chance(0.3)) d$id <- factor(d$id)
  if (chance(0.3)) d <- subset(d, as.integer(id) > 2)
  if (type == "continuous" && chance(0.2)) d$y <- as.difftime(d$y, units = "mins")
  if (type == "continuous" && chance(0.2)) d$y[d$a == d$a[1]] <- 0
  if (chance(0.2)) d$x <- as.Date("2027-01-01") + round(d$x)

  names <- pick(
    c(y = "y", a = "a", b = "b", x = "x", id = "id"),
    c(y = "score %", a = "UI (type)", b = "b-2", x = "time (s)", id = "P ID")
  )
  factors <- unname(names[c("a", if (levels_b > 1) "b")])
  predictors <- c(factors, if (chance(0.3)) names[["x"]])
  cluster <- if (chance(0.75)) names[["id"]]
  if (is.null(cluster)) d <- d[d$trial == 1, ]
  names(d)[match(names(names), names(d))] <- names
  if (chance(0.3)) d <- dplyr::group_by(dplyr::as_tibble(d), .data[[names[["id"]]]])
  list(data = d, outcome = names[["y"]], predictors = predictors, cluster = cluster, factors = factors)
}

# Numbers that identify a result: p-values, or the log-likelihood of a model
numbers <- function(x) {
  if (inherits(x, "htest")) {
    x$p.value
  } else if (inherits(x, c("nparld_fit", "nparLD"))) {
    colleyRstats:::.nparld_anova_table(x)$`p-value`
  } else if (isS4(x) && !inherits(x, "merMod")) {
    as.numeric(coin::pvalue(x))
  } else {
    as.numeric(stats::logLik(x))
  }
}
p_values <- function(tab) tab$`Pr(>F)`[!rownames(tab) %in% c("(Intercept)", "Residuals")]

results <- character()
for (seed in seeds) {
  set.seed(seed)
  type <- types[[sample(length(types), 1)]]
  design <- random_design(type)
  fit <- tryCatch(suppressWarnings(suppressMessages(fit_recommended(
    design$data, design$outcome, design$predictors, design$cluster,
    factors = design$factors, outcome_type = type, contrasts = FALSE, verbose = FALSE,
    interaction = chance(0.8), random_slopes = if (chance(0.15)) character(0),
    selection = pick("prespecified", "prespecified", "pretest"),
    rm_method = pick("anova", "lmm"), art_error = pick("strata", "mixed")
  ))), error = function(e) paste("no fit:", conditionMessage(e)))
  if (is.character(fit)) {
    results <- c(results, fit)
    next
  }
  your_data <- design$data
  call <- fit$recommendation$fit_call
  utils::capture.output(again <- tryCatch(
    suppressWarnings(suppressMessages(eval(str2lang(call)))),
    error = function(e) conditionMessage(e)
  ))
  same <- if (is.character(again)) {
    again
  } else if (inherits(again, c("anova", "afex_aov", "art"))) {
    tab <- if (inherits(again, "afex_aov")) again$anova_table else if (inherits(again, "art")) stats::anova(again) else again
    all.equal(p_values(tab), fit$anova$p, tolerance = 1e-3)
  } else {
    all.equal(numbers(again), numbers(fit$model), tolerance = 1e-3)
  }
  if (!isTRUE(same)) cat("Seed", seed, "\n ", call, "\n ", same, "\n")
  results <- c(results, paste(fit$model_function, if (isTRUE(same)) "same result" else "ANOTHER RESULT"))
}
designs <- sort(table(results), decreasing = TRUE)
cat(sprintf("%4d  %s\n", designs, names(designs)), sep = "")
