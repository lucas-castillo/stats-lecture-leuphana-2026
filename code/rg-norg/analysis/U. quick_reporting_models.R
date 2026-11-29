## This file to run after 2a.prepare_descriptive_analyses
library(tidyverse)
library(glue)
source("src/utils.R")
source("src/formatting.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")

library(lmerTest)
library(rstanarm)
library(bayestestR)
library(effectsize)
options(mc.cores=1)

odds <- function(p){return(p / (1-p))}
print_BF <- function(){bayesfactor_parameters(mod.b)}
# load prepared data
rg_wide <- read_rds(glue("{data_path}/rdata/rg_wide.rds"))
rg_tpc <- read_rds(glue("{data_path}/rdata/rg_tpc.rds"))
rg_values <- read_rds(glue("{data_path}/rdata/rg_values.rds"))



# Most frequent unit ------------------------------------------------------
rg_values %>% 
  distinct(uuid, seq_unit) %>% 
  group_by(seq_unit) %>% 
  tally %>% 
  mutate(p = n/sum(n))

# High-DET ~ Order --------------------------------------------------------
# High Determinism participant not a function of task order
# Exclude sequences based on DET ----------------------------------------------------
options(contrasts = c("contr.sum", "contr.poly"))

model <- rg_wide %>% 
  group_by(uuid) %>% 
  distinct(high_det_uuid, randomFirst) %>% 
  mutate(high_det_uuid = as.logical(high_det_uuid)) %>% 
  glm(high_det_uuid ~ randomFirst, data = ., family="binomial")

summary(model)
effectsize::eta_squared(model, partial = F)


mod.b <- rg_wide %>% 
  group_by(uuid) %>% 
  distinct(high_det_uuid, randomFirst) %>% 
  mutate(high_det_uuid = as.logical(high_det_uuid)) %>% 
  stan_glm(high_det_uuid ~ randomFirst, data = ., family="binomial")

print_BF()

# Number of high-determinsim participants ---------------------------------
rg_wide %>% 
  group_by(uuid) %>% 
  distinct(high_det_uuid) %>% 
  group_by(high_det_uuid) %>% 
  tally %>% 
  mutate(p = n/sum(n))


# Number of items per condition -------------------------------------------
rg_values %>% 
  group_by(uuid, condition, sequence) %>% 
  tally %>%
  group_by(condition) %>%
  summarise(mean(n), )

model <- rg_values %>% 
  group_by(uuid, condition, sequence) %>% 
  tally %>% 
  lmer(I(n - 150) ~ (1|uuid), data = .) 
summary(model)

mod.b <- rg_values %>% 
  group_by(uuid, condition, sequence) %>% 
  tally %>% 
  stan_glmer(I(n - 150) ~ (1|uuid), data = .)

print_BF()
model <- rg_values %>% 
  group_by(uuid, condition, sequence) %>% 
  tally %>% 
  lmer(I(n - 150) ~ condition + (1|uuid), data = .) 

effect_size(model)

mod.b <- rg_values %>% 
  group_by(uuid, condition, sequence) %>% 
  tally %>% 
  stan_glmer(I(n - 150) ~ condition + (1|uuid), data = .)
print_BF()

# Number of unique items --------------------------------------------------
uniques <- rg_values %>% 
  group_by(uuid, condition) %>% 
  distinct(m_value) %>% 
  tally %>% 
  ungroup

model <- lmer(n ~ condition + (1|uuid), data=uniques)
summary(model)
effect_size(model)


mod <- stan_glmer(n ~ condition + (1|uuid), data=uniques)
effectsize::interpret_bf(bayesfactor_parameters(mod)$log_BF, log = T, include_value = T)

uniques %>%  
  summarise(M=mean(n), SD=sd(n))


# Shape -------------------------------------------------------------------
model <- rg_values %>%
  filter(high_det_uuid == F) %>%
  lmer(S ~ condition + (1 + condition|uuid), data = .)
summary(model)
effect_size(model)

rg_values %>%
  filter(high_det_uuid == F) %>%
  lmer(S ~ (1 |uuid), data = .) %>%
  summary()


rg_values %>%
  filter(high_det_uuid == F) %>%
  group_by(uuid) %>%
  do(
    tibble(
      n_value = as.vector(datawizard::normalize(.$m_value)),
      condition = .$condition,
      randomFirst = .$randomFirst
    )
  ) %>%
  ggplot(aes(n_value)) +
  geom_histogram(aes(fill=condition), position="identity", alpha=.4) +
  facet_wrap(vars(uuid))
  

rg_wide %>% 
  filter(high_det_uuid == F)
  lmer(S ~ condition + (1|uuid), data = .) %>% 
  summary

