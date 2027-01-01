# The help pages as a reader sees them.

test_that("no help page loses the text after a percent sign", {
  skip_on_cran() # slow
  skip_if(system.file("help", package = "colleyRstats") == "", "the package is not installed")
  # roxygen2 escapes "%" itself, so "100\%" in a comment becomes "100\\%" in the
  # page: a backslash, and the rest of the line is an Rd comment.
  pages <- tools::Rd_db("colleyRstats")
  lost <- vapply(pages, function(page) {
    text <- utils::capture.output(tools::Rd2txt(page, options = list(underline_titles = FALSE)))
    any(grepl("[0-9]\\\\(\\s|$)", text))
  }, logical(1))
  expect_gt(length(pages), 50)
  expect_identical(names(pages)[lost], character(0))
})
