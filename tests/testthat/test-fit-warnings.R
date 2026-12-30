# What fit_recommended() says about results that it could not compute. The study
# pipelines call it with verbose = FALSE, so a message would be lost there.

# Pretend that `packages` are not installed.
local_missing <- function(packages, env = parent.frame()) {
  installed <- base::requireNamespace
  testthat::local_mocked_bindings(
    requireNamespace = function(package, ..., quietly = FALSE) {
      !package %in% packages && installed(package, ..., quietly = quietly)
    },
    .package = "base", .env = env
  )
}

test_that("a missing 'emmeans' is a warning, kept in $warnings", {
  skip_if_not_installed("ordinal")
  skip_if_not_installed("parameters")
  local_missing("emmeans")
  set.seed(2)
  d <- data.frame(id = factor(rep(1:20, each = 3)), cond = factor(rep(c("a", "b", "c"), 20)))
  d$rating <- pmin(5, pmax(1, round(2 + as.integer(d$cond) / 2 + rnorm(20)[d$id] + rnorm(60))))
  w <- testthat::capture_warnings(
    f <- fit_recommended(d, "rating", "cond", cluster = "id", verbose = FALSE)
  )
  expect_match(w, "Type III omnibus tests could not be computed", all = FALSE)
  expect_match(w, "Post hoc contrasts could not be computed: the 'emmeans' package", all = FALSE)
  expect_true(all(w %in% f$warnings))
  expect_null(f$contrasts)
})

test_that("a missing 'FSA' is a warning, and the methods text does not claim Dunn's test", {
  local_missing("FSA")
  set.seed(1)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), each = 15)), y = rexp(45)^2)
  w <- testthat::capture_warnings(
    f <- fit_recommended(d, "y", "g", selection = "pretest", verbose = FALSE)
  )
  expect_match(w, "Dunn's test could not be computed: the 'FSA' package", all = FALSE)
  expect_match(f$warnings, "'FSA'", fixed = TRUE, all = FALSE)
  expect_identical(f$recommendation$recommendation, "Kruskal-Wallis test")
  expect_no_match(f$methods, "Dunn")
})

test_that("a report sentence that cannot be written is a warning", {
  skip_if_not_installed("lme4")
  testthat::local_mocked_bindings(reportGLMM = function(...) stop("no sentence"), .package = "colleyRstats")
  testthat::local_mocked_bindings(report_glmm = function(...) stop("no sentence"), .package = "colleyRstats")
  set.seed(3)
  d <- data.frame(x = rnorm(30))
  d$y <- d$x + rnorm(30)
  expect_warning(
    f <- fit_recommended(d, "y", "x", verbose = FALSE),
    "The result sentences could not be written: no sentence"
  )
  expect_match(f$warnings, "could not be written", all = FALSE)
})

test_that("a comparison of two constant groups is a warning, not a result", {
  set.seed(1)
  d <- data.frame(g = factor(rep(c("a", "b", "c"), each = 10)), y = c(rep(1.5, 10), rep(2.5, 10), rnorm(10, 2)))
  w <- testthat::capture_warnings(f <- fit_recommended(d, "y", "g", verbose = FALSE))
  expect_match(w, "The comparison a - b could not be computed", all = FALSE)
  expect_match(f$warnings, "The comparison a - b could not be computed", all = FALSE)
  expect_identical(is.na(f$contrasts$p.value), c(TRUE, FALSE, FALSE))
  expect_match(f$text, "\\textit{a} vs.\\ \\textit{b} of \\textit{g} on y could not be assessed", fixed = TRUE, all = FALSE)
})
