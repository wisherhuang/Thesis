freq_list_true_ac <- list("null model" = null_last_true_ac, "stronger model" = stronger_last_true_ac, "weaker model" = weaker_last_true_ac) 

df_long <- freq_list_true_ac %>%
  imap_dfr(~ tibble(group = .y, value = .x))

#plot
ggplot(df_long, aes(x = value, fill = group)) +
  geom_histogram(bins = 30, color = "white") +
  scale_x_log10() +
  scale_fill_manual(values = c(
    "null model" = "#5D9E00", 
    "stronger model" = "#56B4E9", 
    "weaker model" = "#D55E00"
  )) +
  facet_wrap(~ group, scales = "fixed") +
  labs(x = "Time (log10 scale)", y = "Frequency", title = "Duration of every meaningful dominance events") +
  theme_minimal(base_size = 16) +
  theme(legend.position = "none",
        plot.title = element_text(
          hjust = 0.5,
          size = 12,
          face = "bold") ) 
