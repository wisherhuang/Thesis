all_turnover_data <- rbind(turnover_time_redundant_null, 
                           
                           turnover_time_old_within, 
                           turnover_time_new_within)


med_all_data <- all_turnover_data %>% group_by(Model) %>% summarize(m = median(Time))


#plot them together
p_f <- ggplot(all_turnover_data, aes(x = Time, fill = Model, colour = Model)) +
  geom_vline(data = med_all_data, aes(xintercept = m, color = Model), linetype = "dashed", size = 1) +
  geom_density(size = 1.2, alpha = 0.2) +
  scale_x_log10(breaks = c(1, 10, 50, 100, 500, 1000, 2000),
                labels = c("1", "10", "50", "100", "500", "1000", "2000"))+
  #  scale_y_continuous(expand = c(0, 0))+
  
  scale_fill_manual(values = c( "null model" = "#5D9E00", "weaker feedback model" = "#D55E00", "stronger feedback model" = "#0072B2")) +
  scale_color_manual(values = c( "null model" = "#5D9E00", "weaker feedback model" = "#D55E00", "stronger feedback model" = "#0072B2")) +
  
  labs(x = "Time Steps (log10)", 
       y = "Density", 
       title = "Last species turnover time distribution ") +
  

  guides(fill = guide_legend(override.aes = list(linetype = 0)),
         color = "none")+ 
  
  theme_bw(base_size = 18) + 
  theme(
    plot.title = element_text(face = "bold", size = 22, hjust = 0.5),
    axis.title = element_text(face = "bold", size = 20),
    axis.text = element_text(size = 14, color = "black"),
    
    

    legend.position = "bottom", 
    legend.title = element_text(face = "bold", size = 16),
    legend.text = element_text(size = 13, lineheight = 1.1), 
    
    panel.grid.minor = element_blank() 
    
    
  )