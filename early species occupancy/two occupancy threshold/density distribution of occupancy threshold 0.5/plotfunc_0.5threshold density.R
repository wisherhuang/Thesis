ggplot(data = critical_point_0.5, aes(x = time_wanted, fill = model, color = model)) +
  

  geom_density(size = 1.2, alpha = 0.15, position = "identity") +
  
  
  geom_vline(data = df_medians_0.5, aes(xintercept = MedianTime, color = model), linetype = "dashed", size = 1)  +
  

  scale_fill_manual(
    values = c("null model" = "#5D9E00", 
               
               "stronger feedback\n model" = "#0072b2", 
               "weaker feedback\n model" = "#D55E00"
               
    )
  ) +
  scale_color_manual(
    values = c("null model" = "#5D9E00", 
               
               "stronger feedback\n model" = "#0072b2", 
               "weaker feedback\n model" = "#D55E00"
               
    )
  ) +
  

  scale_x_log10(breaks = c(1, 10, 50, 100, 500, 1000, 2000),
                labels = c("1", "10", "50", "100", "500", "1000", "2000")) +
  
  

  labs(x = "Time Steps (log10) ", 
       y = "Density", 
       title = "Distribution of required time to reach threshold (<= 0.5)"
  ) +
  
  
 
  theme_bw(base_size = 18) + 
  theme(
    plot.title = element_text(face = "bold", size = 20, hjust = 0.5, margin = margin(b = 15)),
    axis.title = element_text(face = "bold", size = 18),
    axis.text = element_text(size = 14, color = "black"),
    

    legend.position = "bottom", 
    legend.title = element_text(face = "bold", size = 16),
    legend.text = element_text(size = 14),
    

    panel.grid.minor = element_blank()
  ) +
  
 
  guides(fill = guide_legend(override.aes = list(linetype = 0)),
         color = "none")
