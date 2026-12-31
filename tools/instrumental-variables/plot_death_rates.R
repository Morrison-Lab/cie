# Plot deaths per 1,000 women in each group, one panel per type of death.
#
# `per_1000` has rows "screened", "declined", and "usual_care", and columns
# `breast_cancer` and `other`.
# nolint start: object_usage_linter. Columns named inside aes().
plot_death_rates <- function(per_1000) {
  groups <- c("Invited, screened", "Invited, declined", "Usual care")
  types <- c("Breast cancer", "Other causes")
  data <- data.frame(
    group = factor(rep(groups, 2), levels = rev(groups)),
    type = rep(types, each = 3),
    rate = c(per_1000$breast_cancer, per_1000$other)
  )
  ggplot2::ggplot(data) +
    ggplot2::aes(x = rate, y = group) +
    ggplot2::geom_point(size = 3) +
    ggplot2::facet_wrap(ggplot2::vars(type), scales = "free_x") +
    ggplot2::expand_limits(x = 0) +
    ggplot2::labs(x = "Deaths per 1,000 women in five years", y = NULL) +
    ggplot2::theme_bw()
}
# nolint end
