# Plot breast cancer deaths per 1,000 women by whether a woman would accept an
# invitation, for invited women and for usual care.
#
# `women` is the table of the trial.
# `result` comes from effect_in_screened().
# nolint start: object_usage_linter. Columns named inside aes().
plot_would_come <- function(women, result) {
  declined <- 1000 * women["declined", "breast_cancer"] /
    women["declined", "women"]
  types <- c("Would come", "Would decline")
  data <- data.frame(
    type = factor(rep(types, each = 2), levels = rev(types)),
    group = rep(c("Invited", "Usual care"), 2),
    rate = c(result$screened_rate, result$would_come_rate, declined, declined)
  )
  ggplot2::ggplot(data) +
    ggplot2::aes(x = rate, y = type, color = group, shape = group) +
    ggplot2::geom_point(
      size = 3, position = ggplot2::position_dodge(width = 0.4)
    ) +
    ggplot2::scale_color_manual(values = c("#0072B2", "#D55E00")) +
    ggplot2::expand_limits(x = 0) +
    ggplot2::labs(
      x = "Breast cancer deaths per 1,000 women in five years",
      y = NULL, color = NULL, shape = NULL
    ) +
    ggplot2::theme_bw()
}
# nolint end
