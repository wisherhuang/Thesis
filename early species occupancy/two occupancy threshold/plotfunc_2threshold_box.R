###occupancy threshold 0.3
test <- all_ratio_bind %>% filter(ratio <= 0.3) %>% group_by(model, replicates) %>% summarise(time_wanted = min(time), .groups = "drop")


library(ggpubr)
comparisons <- list(
  c("null model", "stronger feedback\n model"),
  c("null model", "weaker feedback\n model"),
  c("stronger feedback\n model", "weaker feedback\n model")
)

a <- ggplot(test, aes(x = model, y = time_wanted, fill = model))+
  geom_boxplot()+
  scale_fill_manual(values = c("null model" = "#5D9E00", 
                               "stronger feedback\n model" = "#56B4E9", 
                               "weaker feedback\n model" = "#D55E00")) +
  stat_compare_means(
    comparisons = comparisons,
    method = "wilcox.test",
    label = "p.signif"
  ) +
  labs(x = "Model", y = "Timestep",
       title = "Time required to reach early-successional species\n occupancy ratio ≤ 0.3") +
  theme_minimal()+
  theme(legend.position = "none",
        plot.title = element_text(
          hjust = 0.5,
          size = 12,
          face = "bold")
  )




###occupancy threshold < 0.5 
critical_point_0.5 <- all_ratio_bind %>% filter(ratio <= 0.5) %>% group_by(model, replicates) %>% summarise(time_wanted = min(time), .groups = "drop")

df_medians_0.5 <- critical_point_0.5 %>%
  group_by(model) %>%
  summarize(MedianTime = median(time_wanted, na.rm = TRUE))

b <- ggplot(critical_point_0.5, aes(x = model, y = time_wanted, fill = model))+
  geom_boxplot()+
  scale_fill_manual(values = c("null model" = "#5D9E00", 
                               "stronger feedback\n model" = "#56B4E9", 
                               "weaker feedback\n model" = "#D55E00")) +
  stat_compare_means(
    comparisons = comparisons,
    method = "wilcox.test",
    label = "p.signif"
  ) +
  labs(x = "Model", y = "Timestep",
       title = "Time required to reach early-successional species\n occupancy ratio ≤ 0.5") +
  theme_minimal()+
  theme(legend.position = "none",
        plot.title = element_text(
          hjust = 0.5,
          size = 12,
          face = "bold")
  )


combined_occu <- (b | a) +
  plot_layout(heights = c(6, 6), guides = "collect") +
  plot_annotation(
    tag_levels = "a",
    tag_prefix = "(",
    tag_suffix = ")",
  ) &
  theme(
    plot.tag = element_text(size = 14, face = "bold"),
    plot.tag.position = "topleft",
    legend.position = "bottom"
  )

combined_occu