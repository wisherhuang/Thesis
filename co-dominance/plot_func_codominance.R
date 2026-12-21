null_codomi_data <- data.frame(model = "null model", value = null_cd$median, time = c(1:2000))

old_within_codomi_data <- data.frame(model = "stronger feedback\n model", value = stronger_cd$median, time = c(1:2000))

new_within_codomi_data <- data.frame(model = "weaker feedback\n model", value = weaker_cd$median, time = c(1:2000))



combined_codomi <- rbind(null_codomi_data, old_within_codomi_data, new_within_codomi_data)

#plot 
main <-  ggplot(combined_codomi, aes(x = time, y = value, colour = model))+
  geom_line()+
  geom_vline(data = df_medians_0.5, aes(xintercept = MedianTime, color = model), linetype = "dashed", size = 0.5)+
  scale_color_manual(values = c("null model" = "#5D9E00", "stronger feedback\n model" = "#56B4E9", "weaker feedback\n model" = "#D55E00")) +
  labs(
    title = "Degree of co-dominance over time",
    x = "Time",
    y = "Co-dominance index"
  )+
  xlim(0, 500)+
  theme_classic()+
  theme(legend.position = "none", legend.title = element_blank())


bottom_box <- ggplot(critical_point_0.5, aes(x = time_wanted, y = model, color = model, fill = model)) +
  geom_boxplot(alpha = 0.5, outlier.size = 0.8) +
  scale_color_manual(values = c("null model" = "#5D9E00", 
                                "stronger feedback\n model" = "#56B4E9", 
                                "weaker feedback\n model" = "#D55E00")) +
  scale_fill_manual(values = c("null model" = "#5D9E00", 
                               "stronger feedback\n model" = "#56B4E9", 
                               "weaker feedback\n model" = "#D55E00")) +
  coord_cartesian(xlim = c(0, 500))  + 
  theme_void() +
  theme(legend.position = "right", legend.title = element_blank())


#patchwork
library(patchwork)
main/bottom_box + 
  plot_layout(heights = c(5, 1), guides = "collect")+
  plot_annotation(
    caption = "Boxes show median and interquartile range of required time to reach the occupancy threshold for each model.",
    theme = theme(
      plot.caption = element_text(
        hjust = 0.3,       
        size = 9,
        color = "grey30",
        margin = margin(t = 10)  
      )
    )
  )
