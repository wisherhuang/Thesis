# prepare plot data for 100% stack bar
all_rep <- rbind(turn_num_null$replicate_data, turn_num_weaker$replicate_data, turn_num_stronger$replicate_data)

all_rep_af <- rbind(turn_num_null_af$replicate_data, turn_num_weaker_af$replicate_data, turn_num_stronger_af$replicate_data)

all_rep <- all_rep %>%
  mutate(
    turnover_class = case_when(
      whole == 0 ~ "No turnover",
      whole > 0 & fake == 0 ~ "Only non-reversal turnover",
      fake > 0 ~ "Turnover with dominance reversals"
    )
  )

plot_data <- all_rep %>%
  count(Model, turnover_class) %>%
  group_by(Model) %>%
  mutate(Proportion = n / sum(n))


stack <- ggplot(plot_data,
                aes(x = Model,
                    y = Proportion,
                    fill = turnover_class)) +
  geom_col() +
  
  scale_fill_manual(
    values = c(
      "No turnover" = "grey80",
      "Only non-reversal turnover" = "#DDEBFA",
      "Turnover with dominance reversals" = "mistyrose"
    )
  ) +
  
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = NULL,
    y = "Proportion of replicates",
    title = "Early succession",
    fill = "Turnover pattern"
  ) +
  theme_classic(base_size = 16)+
  theme( plot.title = element_text(
    hjust = 0.5,
    size = 18,
    face = "bold"))


all_rep_af <- all_rep_af %>%
  mutate(
    turnover_class = case_when(
      whole == 0 ~ "No turnover",
      whole > 0 & fake == 0 ~ "Only non-reversal turnover",
      fake > 0 ~ "Turnover with dominance reversals"
    )
  )

plot_data_af <- all_rep_af %>%
  count(Model, turnover_class) %>%
  group_by(Model) %>%
  mutate(Proportion = n / sum(n))


stack_af <- ggplot(plot_data_af,
                   aes(x = Model,
                       y = Proportion,
                       fill = turnover_class)) +
  geom_col() +
  
  scale_fill_manual(
    values = c(
      "No turnover" = "grey80",
      "Only non-reversal turnover" = "#DDEBFA",
      "Turnover with dominance reversals" = "mistyrose"
    )
  ) +
  
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = NULL,
    y = "Proportion of replicates",
    title = "Late succession",
    fill = "Turnover pattern"
  ) +
  theme_classic(base_size = 16)+
  theme( plot.title = element_text(
    hjust = 0.5,
    size = 18,
    face = "bold"))



###------------------------------------------


###100% stack bar chi-square test
# Early succession
tab_early <- table(all_rep$Model, all_rep$turnover_class)

chi_early <- chisq.test(tab_early)

tab_early
chi_early


# Late succession
tab_late <- table(all_rep_af$Model, all_rep_af$turnover_class)

chi_late <- chisq.test(tab_late)

tab_late
chi_late


chi_early$expected
chi_late$expected



pairwise_chisq <- function(tab) {
  
  pairs <- combn(rownames(tab), 2, simplify = FALSE)
  
  results <- lapply(pairs, function(pair) {
    
    sub_tab <- tab[pair, , drop = FALSE]
    

    sub_tab <- sub_tab[, colSums(sub_tab) > 0, drop = FALSE]
    
    test <- chisq.test(
      sub_tab,
      simulate.p.value = TRUE,
      B = 99999
    )
    
    data.frame(
      Model1 = pair[1],
      Model2 = pair[2],
      p_value = test$p.value
    )
  })
  
  results <- do.call(rbind, results)
  
  results$p_adj <- p.adjust(
    results$p_value,
    method = "holm"
  )
  
  return(results)
}

set.seed(123)

pairwise_early <- pairwise_chisq(tab_early)
pairwise_late <- pairwise_chisq(tab_late)

pairwise_early
pairwise_late




library(multcompView)

get_letters <- function(results) {
  
  p <- results$p_adj
  
  names(p) <- paste(
    results$Model1,
    results$Model2,
    sep = "-"
  )
  
  letters <- multcompLetters(p)$Letters
  
  data.frame(
    Model = names(letters),
    label = unname(letters)
  )
}

letters_early <- get_letters(pairwise_early)
letters_late <- get_letters(pairwise_late)



stack <- stack +
  geom_text(
    data = letters_early,
    aes(x = Model, y = 1.04, label = label),
    inherit.aes = FALSE,
    size = 5
  ) +
  scale_y_continuous(
    labels = scales::percent,
    breaks = seq(0, 1, 0.25),
    expand = expansion(mult = c(0, 0.1))
  )

stack_af <- stack_af +
  geom_text(
    data = letters_late,
    aes(x = Model, y = 1.04, label = label),
    inherit.aes = FALSE,
    size = 5
  ) +
  scale_y_continuous(
    labels = scales::percent,
    breaks = seq(0, 1, 0.25),
    expand = expansion(mult = c(0, 0.1))
  )




###plot
combined_stack <- (stack | stack_af) +
  plot_layout(heights = c(6, 6), guides = "collect") +
  plot_annotation(
    tag_levels = "a",
    tag_prefix = "(",
    tag_suffix = ")"
  ) &
  theme(
    plot.tag = element_text(size = 14, face = "bold"),
    plot.tag.position = "topleft",
    legend.position = "bottom"
  )

combined_stack
