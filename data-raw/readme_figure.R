# Draws the example of plot_within_stats_asterisk() in README.md with simulated data.
#
# Requires an installed version of this package. Run from the package root:
#   Rscript data-raw/readme_figure.R

stopifnot(file.exists("DESCRIPTION"))
library(colleyRstats)
ggplot2::theme_set(colley_theme())

set.seed(2)
n <- 24
main_df <- data.frame(
  Participant = factor(rep(seq_len(n), times = 3)),
  ConditionID = factor(rep(c("A", "B", "C"), each = n))
)
main_df$tlx_mental <- 5 * round(
  8 + c(0, 2, 4.5)[main_df$ConditionID] + rnorm(n, sd = 2)[main_df$Participant] + rnorm(3 * n, sd = 2.5)
)

p <- plot_within_stats_asterisk(main_df, x = "ConditionID", y = "tlx_mental",
                                ylab = "Mental Demand", xlabels = c("A", "B", "C"),
                                subject = "Participant")
save_paper_figure(p, "man/figures/ggwithinstatsWithPriorNormalityCheckAsterisk.png", columns = 2, height = 3.5)
