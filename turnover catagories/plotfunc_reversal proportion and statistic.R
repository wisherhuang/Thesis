###proportion of dominance reversal in whole turnover number
library(dplyr)
library(ggplot2)
library(rstatix)
library(ggpubr)
library(patchwork)

### Calculate proportion of dominance reversal

all_rep <- all_rep %>%
  mutate(
    fake_prop = ifelse(whole == 0, NA, fake / whole),
    Model = factor(Model, levels = c("null", "stronger", "weaker"))
  )

all_rep_af <- all_rep_af %>%
  mutate(
    fake_prop = ifelse(whole == 0, NA, fake / whole),
    Model = factor(Model, levels = c("null", "stronger", "weaker"))
  )


### Summary statistics

summary_prop <- function(data) {
  data %>%
    group_by(Model) %>%
    summarise(
      n = sum(!is.na(fake_prop)),
      median = median(fake_prop, na.rm = TRUE),
      mean = mean(fake_prop, na.rm = TRUE),
      Q1 = quantile(fake_prop, 0.25, na.rm = TRUE),
      Q3 = quantile(fake_prop, 0.75, na.rm = TRUE),
      .groups = "drop"
    )
}

summary_prop(all_rep)
summary_prop(all_rep_af)


### Pairwise Wilcoxon rank-sum tests

stat_early <- all_rep %>%
  filter(!is.na(fake_prop)) %>%
  pairwise_wilcox_test(
    fake_prop ~ Model,
    p.adjust.method = "holm",
    exact = FALSE
  )

stat_late <- all_rep_af %>%
  filter(!is.na(fake_prop)) %>%
  pairwise_wilcox_test(
    fake_prop ~ Model,
    p.adjust.method = "holm",
    exact = FALSE
  )

stat_early
stat_late


### Set significance bracket positions

set_bracket_position <- function(stat) {
  stat %>%
    mutate(
      y.position = case_when(
        group1 == "null" & group2 == "stronger" ~ 1.04,
        group1 == "stronger" & group2 == "weaker" ~ 1.11,
        group1 == "null" & group2 == "weaker" ~ 1.18
      )
    )
}

stat_early <- set_bracket_position(stat_early)
stat_late <- set_bracket_position(stat_late)


### Plotting function

plot_prop <- function(data, stat, plot_title) {
  
  ggplot(
    data %>% filter(!is.na(fake_prop)),
    aes(x = Model, y = fake_prop, fill = Model)
  ) +
    
    geom_boxplot(
      outlier.shape = NA,
      width = 0.5
    ) +
    
    geom_jitter(
      width = 0.15,
      height = 0,
      alpha = 0.25,
      size = 1
    ) +
    
    scale_fill_manual(
      values = c(
        "null" = "#5D9E00",
        "stronger" = "#56B4E9",
        "weaker" = "#D55E00"
      )
    ) +
    
    stat_pvalue_manual(
      stat,
      label = "p.adj.signif",
      hide.ns = FALSE,
      tip.length = 0.01,
      bracket.size = 0.4,
      size = 4,
      inherit.aes = FALSE
    ) +
    
    scale_y_continuous(
      labels = scales::percent,
      breaks = seq(0, 1, 0.25),
      limits = c(0, 1.25),
      expand = expansion(mult = c(0.02, 0.02))
    ) +
    
    labs(
      x = NULL,
      y = "Proportion of dominance reversals",
      title = plot_title
    ) +
    
    theme_classic(base_size = 14) +
    
    theme(
      legend.position = "none",
      plot.title = element_text(
        hjust = 0.5,
        size = 12,
        face = "bold"
      ),
      axis.text.x = element_text(size = 10),
      axis.title.y = element_text(size = 12)
    )
}


### Create plots

prop <- plot_prop(
  all_rep,
  stat_early,
  "Early succession"
)

prop_af <- plot_prop(
  all_rep_af,
  stat_late,
  "Late succession"
)


### Combine plots

combined_prop <- (prop | prop_af) +
  plot_layout(widths = c(1, 1)) +
  plot_annotation(
    tag_levels = "a",
    tag_prefix = "(",
    tag_suffix = ")"
  ) &
  theme(
    plot.tag = element_text(size = 14, face = "bold"),
    plot.tag.position = "topleft",
    legend.position = "none"
  )

combined_prop