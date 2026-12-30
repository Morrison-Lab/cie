# Draw a small causal diagram that marks what the analysis conditions on.
#
# `nodes` has one row per variable: `name`, `label`, `x` and `y`.
# `edges` has one row per arrow: `from`, `to`, and `noncausal`, which is TRUE
# for an arrow on the noncausal path that the diagram is about.
# `selected` names the variable that the analysis conditions on, drawn in a
# box. The default draws no box.
# nolint start: object_usage_linter.
draw_selection_dag <- function(nodes, edges, selected = character()) {
  stopifnot(
    all(c(edges$from, edges$to, selected) %in% nodes$name)
  )
  starts <- nodes[match(edges$from, nodes$name), ]
  ends <- nodes[match(edges$to, nodes$name), ]
  arrows <- data.frame(
    x = starts$x, y = starts$y, xend = ends$x, yend = ends$y,
    path = ifelse(edges$noncausal, "Noncausal path", "Other arrows")
  )
  cap <- ggraph::rectangle(28, 15, "mm", "mm")
  dag_plot <- ggplot2::ggplot(nodes) +
    ggplot2::aes(x = x, y = y) +
    ggdag::geom_dag_edges_link(
      data = arrows,
      mapping = ggplot2::aes(
        x = x, y = y, xend = xend, yend = yend,
        edge_colour = path, edge_linetype = path
      ),
      start_cap = cap, end_cap = cap
    ) +
    ggplot2::geom_text(ggplot2::aes(label = label), size = 4) +
    ggplot2::geom_label(
      data = nodes[nodes$name %in% selected, ],
      mapping = ggplot2::aes(label = label), size = 4, fill = "white"
    ) +
    ggraph::scale_edge_colour_manual(
      values = c("Noncausal path" = "#D55E00", "Other arrows" = "gray30"),
      name = NULL
    ) +
    ggraph::scale_edge_linetype_manual(
      values = c("Noncausal path" = "longdash", "Other arrows" = "solid"),
      name = NULL
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(add = 0.4)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(add = 0.35)) +
    ggdag::theme_dag() +
    ggplot2::theme(legend.position = "bottom")
  return(dag_plot)
}
# nolint end
