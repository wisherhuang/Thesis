genetic_2ex <- (p1 | p18) +
  plot_layout(heights = c(6, 6)) +
  plot_annotation(
    tag_levels = "a",
    tag_prefix = "(",
    tag_suffix = ")",
  ) &
  theme(
    plot.tag = element_text(size = 14, face = "bold"),
    plot.tag.position = "topleft",
    legend.position = "right"
  )