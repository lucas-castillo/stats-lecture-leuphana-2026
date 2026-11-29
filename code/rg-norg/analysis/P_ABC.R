library(tidyverse)
library(glue)
source("src/models.R")

# SETUP ABC needs this info but won't be used...
source("src/utils.R")
experiment <- which_experiment()
data_path <- glue("data/exp_{experiment}")
# ---
source("S3. setup_ABC.R")

library(patchwork)
theme_set(theme_bw(18))
use_high_det <- F ## Swap to T for appendix plots
# MD ----------------------------------------------------------------------
posterior <- readRDS("output/abc_posterior.rds")
models_keep <- model_names[model_names %in% c("MCHMC", "MC3", "RECMC3", "RECHMC", "MCREC")]
colours <- c(RColorBrewer::brewer.pal(8, "Set2")[c(1:4,7)], "grey")
names(colours) <- c(models_keep, "Other")

posterior <- posterior %>% 
  mutate(model = ifelse(model %in% models_keep, as.character(model), "Other")) %>% 
  mutate(model = factor(model, levels=c("Other", models_keep)))

A1 <- posterior %>%
  filter(exp == 1) %>% 
  filter(high_det_uuid == (use_high_det)) %>%
  group_by(uuid, condition, sequence) %>% 
  filter(p == max(p)) %>% 
  mutate(y=1) %>% 
  mutate(condition = ifelse(condition == "RR", "RG", "CTM")) %>%
  ggplot(aes(condition, y)) + 
  geom_col(aes(fill=model), color="black") + 
  scale_fill_manual(values=colours) + 
  scale_y_continuous(minor_breaks = NULL) +
  labs(title = "Allocation (Exp. 1)") + 
  theme(legend.position="none") + 
  xlab("Condition") + 
  theme(
    axis.title = element_text(face="bold"), 
    strip.background = element_blank(), 
    strip.text = element_text(size=17, face="italic"), 
    panel.spacing = unit(2, "lines")
  ) + 
  ylab("N Participants")

A2 <- posterior %>%
  filter(exp == 2) %>% 
  filter(high_det_uuid == (use_high_det)) %>%
  group_by(uuid, condition, sequence) %>% 
  filter(p == max(p)) %>% 
  mutate(y=1) %>% 
  mutate(condition = ifelse(condition == "RR", "RG", "CTM")) %>%
  ggplot(aes(condition, y)) + 
  geom_col(aes(fill=model), color="black") + 
  scale_fill_manual(values=colours) + 
  scale_y_continuous(minor_breaks = NULL) +
  labs(title = "Allocation (Exp. 2)") + 
  theme(legend.position="none") + 
  xlab("Condition") + 
  theme(
    axis.title = element_text(face="bold"), 
    strip.background = element_blank(), 
    strip.text = element_text(size=17, face="italic"), 
    panel.spacing = unit(2, "lines")
  ) + 
  ylab("N Participants")
ranks1 <- posterior %>% 
  filter(exp == 1) %>% 
  filter(condition == "RR") %>% 
  mutate(mcrec_p = ifelse(model == "MCREC", p, 0)) %>% 
  group_by(uuid) %>% 
  summarise(mcrec_p = sum(mcrec_p)) %>% 
  mutate(rank=rank(mcrec_p)) %>% 
  distinct(uuid, rank)
ranks2 <- posterior %>% 
  filter(exp == 2) %>% 
  filter(condition == "RR") %>% 
  mutate(mcrec_p = ifelse(model == "MCREC", p, 0)) %>% 
  group_by(uuid) %>% 
  summarise(mcrec_p = sum(mcrec_p)) %>% 
  mutate(rank=rank(mcrec_p)) %>% 
  distinct(uuid, rank)

B1 <- posterior %>% 
  filter(exp == 1) %>% 
  filter(high_det_uuid == use_high_det) %>% 
  nest(.by=uuid) %>% 
  rowwise() %>% 
  mutate(rank = ifelse(length(ranks1$rank[ranks1$uuid == uuid]) != 0, ranks1$rank[ranks1$uuid == uuid], 0)) %>% 
  unnest(data) %>% 
  mutate(condition = ifelse(condition == "RR", "RG", "CTM")) %>%
  ggplot(aes(forcats::fct_reorder(uuid, rank), p)) + 
  geom_col(aes(fill=model), position = "stack") + 
  geom_hline(yintercept = .5, linetype="dashed", linewidth = 1.2) +
  facet_grid(vars(condition)) + 
  scale_fill_manual(values=colours) + 
  scale_y_continuous(breaks = c(0, .5, 1), expand = c(0,0)) +
  theme(
    axis.text.x = element_blank(), 
    axis.ticks.x = element_blank()
  ) + 
  theme(
    axis.title = element_text(face="bold"), 
    strip.background = element_blank(), 
    strip.text = element_text(size=17, face="italic"), 
    panel.spacing = unit(2, "lines")
  ) + 
  labs(title = "Posterior (Exp. 1)") + 
  xlab("Participants") +
  ylab("Posterior Probability") +
  guides(fill = guide_legend(title = "Model", override.aes = list(color="black")))

B2 <- posterior %>% 
  filter(exp == 2) %>% 
  filter(high_det_uuid == use_high_det) %>% 
  nest(.by=uuid) %>% 
  rowwise() %>% 
  mutate(rank = ifelse(length(ranks2$rank[ranks2$uuid == uuid]) != 0, ranks2$rank[ranks2$uuid == uuid], 0)) %>% 
  unnest(data) %>% 
  mutate(condition = ifelse(condition == "RR", "RG", "CTM")) %>%
  ggplot(aes(forcats::fct_reorder(uuid, rank), p)) + 
  geom_col(aes(fill=model), position = "stack") + 
  geom_hline(yintercept = .5, linetype="dashed", linewidth = 1.2) +
  facet_grid(vars(condition)) + 
  scale_fill_manual(values=colours) + 
  scale_y_continuous(breaks = c(0, .5, 1), expand = c(0,0)) +
  theme(
    axis.text.x = element_blank(), 
    axis.ticks.x = element_blank()
  ) + 
  theme(
    axis.title = element_text(face="bold"), 
    strip.background = element_blank(), 
    strip.text = element_text(size=17, face="italic"), 
    panel.spacing = unit(2, "lines")
  ) + 
  labs(title = "Posterior (Exp. 2)") + 
  xlab("Participants") +
  ylab("Posterior Probability") +
  guides(fill = guide_legend(title = "Model", override.aes = list(color="black")))

A1 + B1 + A2 + B2 + patchwork::plot_layout(
    design = 'ABBB
              CDDD', 
    guides = "collect"
)

ggsave(glue("output/plots/MD_results{if (use_high_det) '.hd' else ''}.pdf"), width = 13, height = 8)

# PE ----------------------------------------------------------------------
condition_differences1 <- readRDS(glue("output/modelling/abc/exp_1/pe/condition_differences{if(use_high_det) '_HD' else ''}.rds"))
condition_differences2 <- readRDS(glue("output/modelling/abc/exp_2/pe/condition_differences{if(use_high_det) '_HD' else ''}.rds"))
M1 <- readRDS(glue("output/modelling/abc/exp_1/pe/accepted_draws{if(use_high_det) '' else ''}.rds"))
M2 <- readRDS(glue("output/modelling/abc/exp_2/pe/accepted_draws{if(use_high_det) '_RECHMC' else ''}.rds"))

estimates1 <- M1 %>% 
  group_by(sequence) %>% 
  summarise(across(all_of(interesting_params), mean))

## Add relevant info
M1 <- M1 %>% 
  nest(.by=sequence) %>% 
  arrange(sequence) %>% 
  rowwise() %>% 
  bind_cols(
    readRDS("data/exp_1/rdata/rg_wide.rds") %>% arrange(sequence) %>% select(-sequence)
  ) %>% 
  unnest(data)

estimates1 <- estimates1 %>% 
  arrange(sequence) %>% 
  rowwise() %>% 
  bind_cols(
    readRDS("data/exp_1/rdata/rg_wide.rds") %>% arrange(sequence) %>% select(-sequence)
  )

estimates2 <- M2 %>% 
  group_by(sequence) %>% 
  summarise(across(all_of(interesting_params), mean))

## Add relevant info
M2 <- M2 %>% 
  nest(.by=sequence) %>% 
  arrange(sequence) %>% 
  rowwise() %>% 
  bind_cols(
    readRDS("data/exp_2/rdata/rg_wide.rds") %>% arrange(sequence) %>% select(-sequence)
  ) %>% 
  unnest(data)

estimates2 <- estimates2 %>% 
  arrange(sequence) %>% 
  rowwise() %>% 
  bind_cols(
    readRDS("data/exp_2/rdata/rg_wide.rds") %>% arrange(sequence) %>% select(-sequence)
  )


CD1 <- condition_differences1 %>% 
  pivot_wider(names_from = test, values_from = c(E, SE), id_cols = param)

CD1b <- CD1 %>% 
  mutate(
    NR = E_Intercept + -1 * E_Slope,
    RR = E_Intercept + E_Slope
  ) %>% 
  pivot_longer(NR:RR, names_to = "condition") %>% 
  mutate(x = ifelse(str_detect(condition, "RR"), 1, -1)) %>% 
  mutate(
    lb = value - qnorm(0.975) * E_Slope,
    ub = value + qnorm(0.975) * E_Slope,
  ) %>% 
  rename(name = "param")

CD2 <- condition_differences2 %>% 
  pivot_wider(names_from = test, values_from = c(E, SE), id_cols = param)

CD2b <- CD2 %>% 
  mutate(
    NR = E_Intercept + -1 * E_Slope,
    RR = E_Intercept + E_Slope
  ) %>% 
  pivot_longer(NR:RR, names_to = "condition") %>% 
  mutate(x = ifelse(str_detect(condition, "RR"), 1, -1)) %>% 
  mutate(
    lb = value - qnorm(0.975) * E_Slope,
    ub = value + qnorm(0.975) * E_Slope,
  ) %>% 
  rename(name = "param")
green <- RColorBrewer::brewer.pal(3, "Set2")[if (use_high_det) 2 else 1]

A <- estimates1 %>% 
  filter(high_det_uuid == use_high_det) %>%
  pivot_longer(c(L, alpha)) %>% 
  separate(sequence, into=c("uuid", "C"), sep="_", remove = F) %>% 
  mutate(x = rnorm(n(), sd = .05) + ifelse(condition == "RR", 1, -1)) %>% 
  ggplot(aes(x, value)) + 
  geom_point(shape=21, size=3, fill=green) + 
  geom_line(aes(group=uuid), color=green, linewidth=.8, alpha=.5) + 
  geom_line(
    data = CD1b, linewidth = 2, color=green
  ) +
  geom_ribbon(
    data = CD1b, 
    aes(ymin = lb, ymax = ub), 
    fill=green, alpha=.2
  ) + 
  facet_wrap(
    vars(name), 
    scales="free", 
    labeller=as_labeller(c(alpha=sprintf('Recycling Factor (\u03B1)'), L='Trajectory Length (L)'))
  ) + 
  scale_x_continuous(limits = c(-1.25, 1.25), breaks = c(-1, 1), labels = c("CTM", "RG")) + 
  ylab("Value") + 
  theme(
    axis.title = element_text(face="bold"),
    axis.title.x = element_blank(),
    axis.ticks.x = element_blank(),
    # axis.text.x = element_blank(), 
    strip.text = element_text(face="italic"),
    strip.background = element_blank()
  )

B <- estimates1 %>% 
  filter(high_det_uuid == use_high_det) %>% 
  pivot_longer(c(L, alpha)) %>% 
  pivot_wider(names_from = condition, values_from = value, id_cols = c("name", "uuid")) %>% 
  drop_na() %>% 
  ggplot(aes(NR, RR)) + 
  geom_point(shape=21, size=3, fill=green) + 
  geom_smooth(method="lm", color=green, fill=green, alpha=.3) +   
  xlab("Comes-to-Mind") + 
  ylab("Random Generation") +
  facet_wrap(
    vars(name), 
    scales="free", 
    labeller=as_labeller(c(alpha=sprintf('Recycling Factor (\u03B1)'), L='Trajectory Length (L)'))
  ) +
  theme(
    axis.title = element_text(face="bold"),
    # axis.title.x = element_blank(),
    # axis.ticks.x = element_blank(),
    # axis.text.x = element_blank(), 
    strip.text = element_text(face="italic"),
    strip.background = element_blank()
  )

C <- estimates2 %>% 
  filter(high_det_uuid == use_high_det) %>%
  pivot_longer(c(L, alpha)) %>% 
  separate(sequence, into=c("uuid", "C"), sep="_", remove = F) %>% 
  mutate(x = rnorm(n(), sd = .05) + ifelse(condition == "RR", 1, -1)) %>% 
  ggplot(aes(x, value)) + 
  geom_point(shape=21, size=3, fill=green) + 
  geom_line(aes(group=uuid), color=green, linewidth=.8, alpha=.5) + 
  geom_line(
    data = CD2b, linewidth = 2, color=green
  ) +
  geom_ribbon(
    data = CD2b, 
    aes(ymin = lb, ymax = ub), 
    fill=green, alpha=.2
  ) + 
  facet_wrap(
    vars(name), 
    scales="free", 
    labeller=as_labeller(c(alpha=sprintf('Recycling Factor (\u03B1)'), L='Trajectory Length (L)'))
  ) + 
  scale_x_continuous(limits = c(-1.25, 1.25), breaks = c(-1, 1), labels = c("CTM", "RG")) + 
  ylab("Value") + 
  theme(
    axis.title = element_text(face="bold"),
    axis.title.x = element_blank(),
    axis.ticks.x = element_blank(),
    # axis.text.x = element_blank(), 
    strip.text = element_text(face="italic"),
    strip.background = element_blank()
  )

D <- estimates2 %>% 
  filter(high_det_uuid == use_high_det) %>% 
  pivot_longer(c(L, alpha)) %>% 
  pivot_wider(names_from = condition, values_from = value, id_cols = c("name", "uuid")) %>% 
  drop_na() %>% 
  ggplot(aes(NR, RR)) + 
  geom_point(shape=21, size=3, fill=green) + 
  geom_smooth(method="lm", color=green, fill=green, alpha=.3) +   
  xlab("Comes-to-Mind") + 
  ylab("Random Generation") +
  facet_wrap(
    vars(name), 
    scales="free", 
    labeller=as_labeller(c(alpha=sprintf('Recycling Factor (\u03B1)'), L='Trajectory Length (L)'))
  ) +
  theme(
    axis.title = element_text(face="bold"),
    # axis.title.x = element_blank(),
    # axis.ticks.x = element_blank(),
    # axis.text.x = element_blank(), 
    strip.text = element_text(face="italic"),
    strip.background = element_blank()
  )

top <- (A + labs(title = "Experiment 1") + B) 
bottom <- (C + labs(title = "Experiment 2") + D) 
top / bottom
ggsave(glue("output/plots/PE_results{if(use_high_det) '_HD' else ''}.pdf"), width = 10.5, height = 6)

A <- estimates %>% 
  # filter(high_det_uuid == use_high_det) %>%
  pivot_longer(c(L, alpha)) %>% 
  separate(sequence, into=c("uuid", "C"), sep="_", remove = F) %>% 
  mutate(x = rnorm(n(), sd = .05) + ifelse(condition == "RR", 1, -1)) %>% 
  ggplot(aes(x, value, fill=high_det_uuid, color=high_det_uuid)) + 
  geom_point(shape=21, size=3) + 
  geom_line(aes(group=uuid), linewidth=.8, alpha=.5) + 
  # geom_line(
  #   data = CD2, linewidth = 2
  # ) +
  # geom_ribbon(
  #   data = CD2, 
  #   aes(ymin = lb, ymax = ub), 
  #   fill=green, alpha=.2
  # ) + 
  facet_wrap(
    vars(name), 
    scales="free", 
    labeller=as_labeller(c(alpha=sprintf('Recycling Factor (\u03B1)'), L='Trajectory Length (L)'))
  ) + 
  scale_x_continuous(limits = c(-1.25, 1.25), breaks = c(-1, 1), labels = c("CTM", "RG")) + 
  ylab("Value") + 
  theme(
    axis.title = element_text(face="bold"),
    axis.title.x = element_blank(),
    axis.ticks.x = element_blank(),
    # axis.text.x = element_blank(), 
    strip.text = element_text(face="italic"),
    strip.background = element_blank()
  )

B <- estimates %>% 
  # filter(high_det_uuid == use_high_det) %>% 
  pivot_longer(c(L, alpha)) %>% 
  pivot_wider(names_from = condition, values_from = value, id_cols = c("name", "uuid", "high_det_uuid")) %>% 
  drop_na() %>% 
  ggplot(aes(NR, RR)) + 
  geom_point(aes(fill=high_det_uuid), shape=21, size=3) + 
  geom_smooth(method="lm", alpha=.3) +   
  xlab("Comes-to-Mind") + 
  ylab("Random Generation") +
  facet_wrap(
    vars(name), 
    scales="free", 
    labeller=as_labeller(c(alpha=sprintf('Recycling Factor (\u03B1)'), L='Trajectory Length (L)'))
  ) +
  theme(
    axis.title = element_text(face="bold"),
    # axis.title.x = element_blank(),
    # axis.ticks.x = element_blank(),
    # axis.text.x = element_blank(), 
    strip.text = element_text(face="italic"),
    strip.background = element_blank()
  )

A + B + plot_annotation(tag_levels = "A") & theme(legend.position = "none")


# Parameter prior ---------------------------------------------------------
fancy_names <- c(
  "R"="Repetitions",
  "A"="Adjacencies",
  "TPC"="Turn. Points",
  "D"="Distances",
  # "S"="Shape",
  "RNG"="RNG",
  "SWLZ_ER"="Entropy Rate",
  "gzip"="gzip Size",
  "lz76"="lz76 Size",
  "rep_gap"="Rep. Gap",
  "Phi_2"="Phi 2",
  "Phi_3"="Phi 3",
  "Phi_4"="Phi 4",
  "Phi_5"="Phi 5",
  "Phi_6"="Phi 6",
  "Phi_7"="Phi 7"
)
DF <- bind_cols(
  sim_summaries %>% arrange(idx) %>% filter(model == "MCREC"),
  params %>% arrange(idx) %>% filter(model == "MCREC") %>% select(-idx, -model)
)


DF %>% 
  filter(L > 5) %>% 
  select(c(any_of(names(fancy_names)), L, alpha)) %>% 
  pivot_longer(all_of(names(fancy_names))) %>% 
  filter(name %in% names(fancy_names)) %>% 
  nest_by(name) %>% 
  mutate(name = factor(fancy_names[name], levels=fancy_names)) %>% 
  unnest(data) %>% 
  ungroup %>% 
  mutate(alpha = cut(alpha, 30), L = cut(L, 30)) %>% 
  group_by(name, alpha, L) %>% 
  summarise(value = mean(value)) %>% 
  filter(name == first(name)) %>% 
  mutate(value = as.vector(datawizard::normalize(value))) %>% 
  ggplot(aes(L, alpha, fill=value)) + 
  geom_tile() + 
  facet_wrap(vars(name), ncol=5) + 
  xlab(latex2exp::TeX("Trajectory Length ($$L$$)")) +
  ylab(latex2exp::TeX("Recyling Factor ($$\\alpha$$)")) +
  scale_fill_distiller(type="div", breaks=c(0, 1) ) + 
  theme_bw(18) + 
  theme(legend.position = "bottom") + 
  theme(
    axis.title = element_text(face="bold"), 
    strip.background = element_blank(), 
    strip.text = element_text(size=17, face="italic"),
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    legend.margin=margin(0,0,0,0),
    legend.box.margin=margin(-10,-10,-5,-10)
  ) + 
  guides(fill = guide_colorbar(title="Normalized Value", ticks=F))

ggsave("output/plots/prior_params.pdf", width = 10, height = 6)
