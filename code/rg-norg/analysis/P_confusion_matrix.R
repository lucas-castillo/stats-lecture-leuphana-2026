library(tidyverse)
source("src/formatting.R")
source("src/models.R")

cm_df <- read_csv("data/plot_data/confusion_matrix.csv")
cm_df %>% 
  nest_by(true_model) %>% 
  mutate(true_model = factor(true_model, levels=model_features$model_name)) %>% 
  arrange(true_model) %>% 
  bind_cols(model_features %>% select(-model_name)) %>% 
  rename(replicas_true = "replicas", gradients_true = "gradients", autoc_true = "autoc_proposals") %>% 
  unnest(data) %>% ungroup %>% 
  nest_by(estim) %>% 
  mutate(estim = factor(estim, levels=model_features$model_name)) %>% 
  arrange(estim) %>% 
  bind_cols(model_features %>% select(-model_name)) %>% 
  rename(replicas_estim = "replicas", gradients_estim = "gradients", autoc_estim = "autoc_proposals") %>% 
  unnest(data) %>% 
  select(-tolerance, -sum_set, -plabel) %>% 
  arrange(true_model) %>% 
  group_by(autoc_true, autoc_estim) %>% 
  summarise(p = sum(p2)) %>% 
  ungroup %>% 
  mutate(p2 = p / sum(p))



p1 <- cm_df %>%
  mutate(plabel = ifelse(p2 < .005, " <.01", str_remove(round(p2, 2), "0"))) %>% 
  mutate(plabel = str_pad(plabel, 3, "right", 0)) %>% 
  mutate(true_model = factor(true_model, levels=c(model_names))) %>% 
  mutate(estim = factor(estim, levels=c(model_names))) %>% 
  ggplot(aes(estim, true_model, fill=p2)) + 
  geom_raster() +
  geom_label(aes(label=plabel), fill="white", size=4) +
  # facet_wrap(vars(sum_set, tolerance)) + 
  scale_fill_distiller(palette="Blues", direction = 1, minor_breaks= seq(0, 1, .2)) + 
  ylab("True Model") + 
  xlab("Predicted Model") + 
  theme_minimal(18) +
  guides(fill=guide_legend(title = "Posterior", )) + 
  labs(title = "Sequence Allocation")
p1
ggsave("output/plots/confusion_matrix.pdf", p1, width = 10, height = 5)

cm_df2 <- read_csv("data/plot_data/confusion_matrix2.csv")
p2 <- cm_df2 %>%
  mutate(plabel = ifelse(p2 < 1 & p2 > 0, str_remove(plabel, "0"), plabel)) %>% 
  mutate(true_model = factor(true_model, levels=c(model_names))) %>% 
  mutate(estim = factor(estim, levels=c(model_names))) %>% 
  ggplot(aes(estim, true_model, fill=p2)) + 
  geom_raster() +
  geom_label(aes(label=plabel), fill="white", size=4) +
  # facet_wrap(vars(sum_set, tolerance)) + 
  scale_fill_distiller(palette="Greens", direction = 1) + 
  ylab("True Model") + 
  xlab("Predicted Model") + 
  theme_minimal(18) +
  guides(fill=guide_legend(title = "Posterior")) + 
  labs(title = "Group Allocation")
ggsave("output/plots/confusion_matrix2.pdf", p2, width = 10, height = 5)

library(patchwork)
p1 + p2 &
  theme_minimal(12) +
  theme(axis.text.x = element_text(angle = -30, vjust = -1)) &
  # patchwork::plot_layout(design = "AAAB") & 
  theme(legend.position = "none")

ggsave("output/plots/confusion_matrix_both.pdf", width = 10, height = 5)
