library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")
library(lmerTest)
library(rstanarm)
source("src/utils.R")

rg_wide <- readRDS(glue("{data_path}/rdata/rg_wide.rds")) %>% 
  # S too small, rescale for good fitting
  mutate(S = S * 1e4)
rg_values <- readRDS(glue("{data_path}/rdata/rg_values.rds"))


# Shape analyses ----------------------------------------------------------
model.f <- rg_wide %>% 
  lmer(S ~ condition + (1|uuid), data = .)
summary(model.f)
effect_size(model.f)
model.b <- rg_wide %>% 
  stan_glmer(S ~ condition + (condition + 1|uuid), data = .)
model.b_bf <- bayestestR::bayesfactor_parameters(model.b)

# Correspondence ----------------------------------------------------------
male <- c(176.4, 7.02)
female <- c(163.6, 6.03)

distr <- rg_values %>% 
  nest_by(target_gender) %>% 
  mutate(
    target_mean = ifelse(target_gender == "male", male[1], female[1]),
    target_sd = ifelse(target_gender == "male", male[2], female[2])
  ) %>% 
  unnest(data) %>% ungroup %>% 
  group_by(uuid, condition, target_gender, high_det_uuid) %>% 
  filter(!is.na(value)) %>% 
  summarise(
    M=mean(value), S=sd(value), target_mean=mean(target_mean), target_sd=mean(target_sd)
  )

distr %>% 
  ungroup %>% 
  summarise(across(M:target_sd, mean))
# mean
formula <- formula((M - target_mean)~ (1|uuid))
mod.f <- lmer(formula, data = distr)
summary(mod.f)
mod.b <- stan_glmer(formula, data = distr)
effectsize::interpret_bf(
  bayestestR::bayesfactor_parameters(mod.b)$log_BF,
  log = T, include_value = T
)

formula <- formula((S - target_sd)~ (1|uuid))
mod.f <- lmer(formula, data = distr)
summary(mod.f)
mod.b <- stan_glmer(formula, data = distr)
effectsize::interpret_bf(
  bayestestR::bayesfactor_parameters(mod.b)$log_BF,
  log = T, include_value = T
)


# Histograms --------------------------------------------------------------
rg_values %>% 
  mutate(condition = ifelse(condition == "RR", "RG", "CTM")) %>% 
  group_by(uuid) %>% 
  mutate(S = mean(S, na.rm=T)) %>% 
  ungroup %>% 
  mutate(uuid = fct_reorder(uuid, S)) %>% 
  ggplot(aes(value)) + 
  geom_histogram(
    aes(fill=condition), position = "identity", alpha=.5
  ) +
  facet_wrap(vars(uuid), scales="free_y") + 
  xlab("Value (in cm)") +
  scale_x_continuous(breaks = c(100, 200, 300)) + 
  guides(
    fill = guide_legend(title=c("Condition"))
  ) + 
  theme_bw(18) + 
  theme(legend.position = "bottom") + 
  theme(
    axis.title = element_text(face="bold"), 
    axis.title.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.y = element_blank(),
    strip.background = element_blank(), 
    strip.text = element_text(size=17, face="italic"),
    legend.margin=margin(0,0,0,0),
    legend.box.margin=margin(-10,-10,-5,-10)
  )

ggsave(glue("output/plots/histograms_exp_{experiment}.pdf"), width=10, height=9)
