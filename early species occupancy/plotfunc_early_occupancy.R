all_ratio_bind <- do.call(rbind, c(null_ratio, stronger_ratio, weaker_ratio))


summary_ratio <- all_ratio_bind %>%
  group_by(model, time) %>%
  summarise(
    median_ratio = median(ratio, na.rm = TRUE),
    q25 = quantile(ratio, 0.25, na.rm = TRUE),
    q75 = quantile(ratio, 0.75, na.rm = TRUE),
    .groups = "drop"
  )

ggplot(summary_ratio, aes(x = time, y = median_ratio, color = model, fill = model)) +
  geom_ribbon(aes(ymin = q25, ymax = q75), alpha = 0.2, color = NA) +
  geom_line(linewidth = 0.8) +
  scale_color_manual(values = c("null model" = "#5D9E00", "stronger feedback\n model" = "#56B4E9", "weaker feedback\n model" = "#D55E00"))+
  scale_fill_manual(values = c("null model" = "#5D9E00", "stronger feedback\n model" = "#56B4E9", "weaker feedback\n model" = "#D55E00"))+
  scale_x_log10()+
  labs(x = "Timestep (log10)", y = "Proportion of early-succession species (median)",
       title = "Early-successional species occupancy dynamics across models"
  ) +
  theme_minimal(base_size = 14)+
  theme(legend.position = "bottom",
        plot.title = element_text(
          hjust = 0.5,
          size = 18,
          face = "bold"))