#mean(or median) & CI
library(tidyverse)
highdomi_data_null <- data.frame(
  time_metric = c(0,1),
  median = sapply(null_highdomi, median, na.rm = TRUE),
  Q1 = sapply(null_highdomi, quantile, probs = 0.25, na.rm = TRUE),
  Q3 = sapply(null_highdomi, quantile, probs = 0.75, na.rm = TRUE)
) %>%
  mutate(scenario = "null model")

highdomi_data_stronger <- data.frame(
  time_metric = c(0,1),
  median = sapply(stronger_highdomi, median, na.rm = TRUE),
  Q1 = sapply(stronger_highdomi, quantile, probs = 0.25, na.rm = TRUE),
  Q3 = sapply(stronger_highdomi, quantile, probs = 0.75, na.rm = TRUE)
  
) %>%
  mutate(scenario = "stronger\n feedback\n model")

highdomi_data_weaker<- data.frame(
  time_metric = c(0,1),
  median = sapply(weaker_highdomi, median, na.rm = TRUE),
  Q1 = sapply(weaker_highdomi, quantile, probs = 0.25, na.rm = TRUE),
  Q3 = sapply(weaker_highdomi, quantile, probs = 0.75, na.rm = TRUE)
) %>%
  mutate(scenario = "weaker\n feedback\n model")

highdomi_data_median <- rbind(highdomi_data_null, highdomi_data_stronger, highdomi_data_weaker)


#plot
pd <- position_dodge(width = 0.03)

p_highdomi_10 <- ggplot(data = highdomi_data_median, aes(x = time_metric , y = median, color = scenario))+
  geom_line( linewidth = 0.8,
             position = pd)+
  
  scale_color_manual(
    values = c(
      "null model" = "#5D9E00",
      
      "stronger\n feedback\n model" = "#56B4E9", 
      "weaker\n feedback\n model" = "#D55E00"
    )
  ) +
  geom_point(position = pd) +
  geom_errorbar( aes(ymin = Q1, ymax = Q3),
                 width = 0.02,
                 position = pd)+
  
  coord_cartesian(ylim = c(1, 4))+
  scale_x_continuous(
    breaks = c(0, 1),
    labels = c("First", "Last")
  )+
  
  labs(x = "Relative position within dominance period", 
       y = "Effective number of genotypes (Inverse simpson)", 
       title = "Genetic diversity within dominance period across models (median)") +
  

  theme_classic(base_size = 14) + 
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5, margin = margin(b = 15)),
    axis.title = element_text(face = "bold", size = 12),
    
    axis.text.y = element_text(face = "bold", size = 12, color = "black", lineheight = 1.1, hjust = 1),
    axis.text.x = element_text(size = 12, color = "black"),
    
    legend.position = "bottom", 
    legend.title = element_blank(),
    
  )