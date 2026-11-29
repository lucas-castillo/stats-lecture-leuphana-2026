library(tidyverse)
library(svglite)
df1 <- read_csv("data/plot_data/high_det_seqs_exp1.csv")
df2 <- read_csv("data/plot_data/high_det_seqs_exp2.csv")

plot_high_det <- function(df){
  unit_annot <- df %>% 
    distinct(uuid, condition, seq_unit)
  df %>% 
    mutate(condition = ifelse(condition == "RR", "Random Generation", "Comes-to-Mind")) %>% 
    mutate(condition = factor(condition, levels=c("Random Generation", "Comes-to-Mind"))) %>% 
    mutate(uuid = factor(uuid, levels=sort(unique(uuid)))) %>% 
    ggplot(aes(idx, m_value)) + 
    geom_point(shape=21, fill="grey", color="black", alpha = .5) + 
    geom_line() + 
    facet_grid(cols=vars(condition), vars(uuid), scales="free_y") + 
    scale_x_continuous(minor_breaks = NULL) + 
    scale_y_continuous(minor_breaks = NULL, expand=c(.2, 0)) + 
    ylab("Value") + 
    theme_minimal(22) + 
    theme(
      # axis.text = element_blank(), 
      axis.title.x = element_blank(),
      axis.title.y = element_text(face="bold"),
      strip.text = element_text(face="bold"),
      panel.grid = element_line(colour="grey", linetype = "dashed"),
      panel.background = element_rect(fill = alpha("#bfd5ff", .3))
    ) 
  
}


# I remove empty panels manually in svg editor
plot_high_det(df1)
ggsave(filename = "output/plots/excluded_sequences1.svg",
  width = 10.5, height = 7.74, dpi = "retina"
)

plot_high_det(df2)
ggsave(filename = "output/plots/excluded_sequences2.svg",
       width = 10.5, height = 7.74, dpi = "retina"
)
