ggplot(data = all_models_data, aes(x = Species_ID, y = Frequency, fill = Model)) +

  geom_bar(stat = "identity", width = 0.7) +
  

  facet_wrap(~Model, ncol = 3, scales = "fixed") + 
  
  scale_fill_manual(values = c("stronger feedback model" = "#56B4E9"
                               ,"null Model" = "#5D9E00",  
                               "weaker feedback model" = "#D55E00" 
  )) +   
  

  scale_x_continuous(breaks = seq(1, 30, by = 1)) +
  
  labs(x = "Winner species ID", 
       y = "Frequency ", 
       title = "Final observed winner distribution") +
  
  theme_bw(base_size = 14) +
  theme(

    plot.margin = margin(t = 20, r = 20, b = 20, l = 30, unit = "pt"),
    

    plot.title = element_text(face = "bold", size = 18, hjust = 0.5, margin = margin(b = 15)),
    

    axis.title.x = element_text(face = "bold", size = 16, margin = margin(t = 10)),
    axis.title.y = element_text(face = "bold", size = 16, margin = margin(r = 10)),
    axis.text.x = element_text(size = 11, color = "black", vjust = 0.5),
    axis.text.y = element_text(size = 11, color = "black"),
    

    strip.text = element_text(face = "bold", size = 14, color = "white"),
    strip.background = element_rect(fill = "#333333"), 
    

    legend.position = "none",
    

    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )
