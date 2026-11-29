# This one can be quite time consuming!
library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")
library(latex2exp)
source("src/models.R")
source("S3. setup_ABC.R")
params <- vroom::vroom("output/modelling/params_exp_1.csv")
summaries <- vroom::vroom("output/modelling/sim_summaries_exp_1.csv")

measure_names <- c(
  'R', 'A', 'TPC', 'D', 'S',
  'RNG', 'SWLZ_ER', 'gzip', 'lz76',
  'rep_gap', str_c("Phi_", 2:7)
)
logit_measures <- c("R", "A", "TPC")
wide_measures <- c('RNG', 'SWLZ_ER', 'gzip', 'lz76', 'rep_gap', str_c("Phi_", 2:7))

fancy_names <- c(
  "R"="Repetitions",
  "A"="Adjacencies",
  "TPC"="Turn. Points",
  "D"="Distances",
  "S"="Shape",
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

df <- bind_cols(
  params %>% arrange(idx), 
  summaries %>% arrange(idx) %>% select(-idx, -model)
)


plot_df <- df %>% 
  filter(L > 5) %>% 
  filter(model == "MCREC") %>% 
  drop_na() %>% 
  select(-sigma) %>% 
  pivot_longer(R:Phi_7) %>% 
  filter(name != "TPF" & name != "S") %>% 
  group_by(name) %>% 
  mutate(value = as.vector(datawizard::normalize(value))) %>% 
  ungroup %>% 
  mutate(name = factor(fancy_names[name], levels=fancy_names)) %>% 
  mutate(L = cut_number(L, 25)) %>% 
  mutate(alpha = cut_number(alpha, 25)) %>% 
  group_by(L, alpha, name, model) %>% 
  summarise(across(where(is.numeric), median)) 

plot_df %>% 
  ggplot(aes(L, alpha)) + 
  geom_raster(aes(fill=value)) +
  # geom_point(aes(fill=value), alpha=.1, shape=21) + 
  facet_wrap(vars(name), scales="free", ncol=5) + 
  guides(fill=guide_colorbar(title = "Value (Normalized)")) +
  scale_fill_distiller(type = "div") + 
  theme(
    axis.title = element_text(face="bold"), 
    # axis.text = element_blank(),
    axis.ticks =element_blank(),
    panel.grid = element_blank(),
    strip.background = element_blank(), 
    strip.text = element_text(size=12, face="italic"),
    legend.position = "bottom"
  ) + 
  xlab("Trajectory Length (L)") + 
  ylab(TeX("Recycling Factor ($$\\alpha$$)")) + 
  scale_x_discrete(labels=c(5, rep("", length.out=length(unique(plot_df$L)) -2), 100)) +
  scale_y_discrete(labels=c(0, rep("", length.out=length(unique(plot_df$alpha)) -2), 1))

ggsave("output/plots/prior_pred.jpg", width = 10.5, height=4)



# Hist --------------------------------------------------------------------
library(ggridges)
library(ggnewscale)
obs_summaries1 <- read_csv("output/modelling/obs_summaries_exp_1.csv")
obs_summaries2 <- read_csv("output/modelling/obs_summaries_exp_2.csv")
rg_wide1 <- readRDS("data/exp_1/rdata/rg_wide.rds")
rg_wide2 <- readRDS("data/exp_2/rdata/rg_wide.rds")

HD <- bind_rows(
  rg_wide1,
  rg_wide2
) %>% 
  filter(high_det_uuid == T) %>% 
  pull(uuid)


ref <- bind_rows(
  obs_summaries1 %>% mutate(exp = "Exp. 1") %>% filter(!uuid %in% HD),
  obs_summaries2 %>% mutate(exp = "Exp. 2") %>% filter(!uuid %in% HD)
) %>% 
  select(c(R:Phi_7, exp)) %>% 
  select(-S, -TPF) %>% 
  pivot_longer(c(everything(), -exp)) %>% 
  group_by(exp, name) %>% 
  summarise(M = mean(value), SD = sd(value), N = n()) %>% 
  mutate(value = M) %>% 
  mutate(name = factor(fancy_names[name], levels=fancy_names)) %>% 
  mutate(SE = SD / sqrt(N)) %>% 
  mutate(
    lb = M - qnorm(1 - .5 * .05) * SE,
    ub = M + qnorm(1 - .5 * .05) * SE
  )

ref <- ref %>% 
  expand_grid(model = factor(model_names, levels=model_names)) %>% 
  rename(`Participant Values` = "exp") %>% 
  rename(Model = "model")


plot_df <- summaries %>% 
  as_tibble %>% 
  select(R:Phi_7) %>% 
  select(-S, -TPF) %>% 
  mutate(model = factor(params$model, levels=model_names)) %>% 
  drop_na() %>% 
  pivot_longer(c(everything(), -model)) %>% 
  mutate(name = factor(fancy_names[name], levels=fancy_names)) %>% 
  group_by(name, model) %>% 
  filter(value < quantile(value, .975) & value > quantile(value, .025)) %>% 
  rename(Model = "model")

suit_names <- c(
  "MH" = "MH",
  "RECMH" = "RECMH \\spadesuit",
  "HMC" = "HMC \\diamondsuit",
  "RECHMC" = "RECHMC \\diamondsuit \\spadesuit",
  "MC3" = "MC3 \\clubsuit",
  "RECMC3" = "RECMC3 \\clubsuit \\spadesuit",
  "MCHMC" = "MCHMC \\clubsuit \\diamondsuit",
  "MCREC" = "MCREC \\clubsuit \\diamondsuit \\spadesuit"
)


p <- plot_df %>% 
  ggplot(aes(value)) + 
  ggridges::geom_density_ridges(
    aes(y=Model, fill=Model), 
    stat="binline"
  ) +
  scale_fill_manual(
    labels=TeX(suit_names),
    values=RColorBrewer::brewer.pal(8, "Set2")[c(6,5,8,1,2,3,4,7)]
  ) +
  guides(fill=guide_legend(nrow=3, byrow=T)) +
  new_scale_fill() +
  geom_vline(
    data = ref,
    aes(xintercept = M, color=`Participant Values`)
  ) +
  geom_rect(
    data = ref,
    aes(xmin = lb, xmax = ub, fill=`Participant Values`),
    ymin = -Inf, ymax = Inf,
    alpha = .05, 
  ) +
  facet_wrap(vars(name), scales="free", ncol=6) + 
  theme_bw(18) + 
  xlab("Value") + 
  scale_y_discrete(limits=rev, expand = c(0, 0)) + 
  theme(
    strip.text = element_text(size = 15, face = "bold"),
    strip.background = element_blank(),
    axis.title.y = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.x = element_text(size = 10),
    legend.text = element_text(size = 12.5)
  ) + 
  scale_color_manual(values=RColorBrewer::brewer.pal(3, "Set1")[1:2]) + 
  theme(legend.direction = "horizontal")
gp <- ggplotGrob(p)
facet.panels <- grep("^panel", gp[["layout"]][["name"]])
empty.facet.panels <- sapply(facet.panels, function(i) "zeroGrob" %in% class(gp[["grobs"]][[i]]))
empty.facet.panels <- facet.panels[empty.facet.panels]

# establish name of empty panels
empty.facet.panels <- gp[["layout"]][empty.facet.panels, ]
names <- empty.facet.panels$name
# example of names:
#[1] "panel-3-2" "panel-3-3"

# now we just need a simple call to reposition the legend
p <- lemon::reposition_legend(p, 'center', panel=names)
ggsave(plot = p, filename = "output/plots/prior_pred_models.pdf", width = 11.5, height=6.5)



