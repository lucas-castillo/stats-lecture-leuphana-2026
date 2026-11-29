library(tidyverse)
library(lmerTest)
library(rstanarm)
source("src/models.R")
posterior1 <- readRDS("output/abc_posterior_exp_1.rds") %>% mutate(exp=1)
posterior2 <- readRDS("output/abc_posterior_exp_2.rds") %>% mutate(exp=2)

posterior <- bind_rows(posterior1, posterior2)
saveRDS(posterior, "output/abc_posterior.rds")


# likelihood
posterior %>% 
  group_by(exp, high_det_uuid, model) %>% 
  summarise(p = sum(log(p))) %>% 
  arrange(p) %>% 
  mutate(BF = exp(p - nth(p, 7))) %>% 
  arrange(exp, high_det_uuid, p) %>% 
  filter(p > nth(p, 6))

# Model Allocations
(
props <- posterior %>% 
  group_by(exp, uuid, condition, sequence) %>% 
  filter(p == max(p)) %>% 
  group_by(exp, high_det_uuid, condition, model ) %>% 
  tally %>% 
  mutate(N = sum(n)) %>% 
  mutate(p = n/N) %>% 
  arrange(exp, high_det_uuid, condition, desc(p)) %>% 
  filter(p == max(p))
)

posterior %>% 
    group_by(exp, uuid, condition, sequence) %>% 
    filter(p == max(p)) %>% 
    group_by(exp, high_det_uuid, condition, model ) %>% 
    tally %>% 
    mutate(N = sum(n)) %>% 
    mutate(p = n/N) %>% 
    arrange(exp, high_det_uuid, condition, desc(p)) %>% 
    filter(high_det_uuid == F) %>%
    filter(exp == 2 & condition == "RR")
  



binom_df <- posterior %>% 
  group_by(exp, uuid, high_det_uuid, condition) %>% 
  filter(p == max(p)) %>% 
  mutate(success = model == "MCREC") %>% 
  select(exp, uuid, high_det_uuid, condition, success)

binom_df <- binom_df %>% 
  mutate(exp = factor(exp))

contrasts(binom_df$exp) <- c(-1, 1)
contrasts(binom_df$condition) <- c(-1, 1)
model.f <- glmer(
  success ~ exp * condition + (1|uuid), 
  data = binom_df %>% filter(high_det_uuid == F), 
  family = "binomial"
)
model.b <- stan_glmer(
  success ~ exp * condition + (1|uuid), 
  data = binom_df %>% filter(high_det_uuid == F), 
  family = "binomial"
)

effectsize::interpret_bf(bayestestR::bayesfactor_parameters(model.b)$log_BF, log=T, include_value = T)
summary(model.f)
effect_size(model.f)

posterior %>% 
  filter(high_det_uuid == F) %>% 
  group_by(exp, uuid, condition, sequence) %>% 
  filter(p == max(p)) %>% 
  pivot_wider(names_from = condition, values_from = model, id_cols = c(uuid, exp)) %>% 
  mutate(same = NR == RR) %>% 
  group_by(exp) %>% 
  drop_na() %>% 
  summarise(
    n = sum(same), N = n(), p = mean(same)
  ) %>% 
  rowwise() %>% 
  mutate(
    prop_test = (prop.test(n, N, 1/7))$p.value,
    BF = exp((BayesFactor::proportionBF(n,N,1/7))@bayesFactor$bf)
  )
  

BF_inc <- function(name, experiment){
  posterior %>% 
    filter(exp == experiment) %>% 
    filter(high_det_uuid == T) %>% # change to T as appropriate
    group_by(model) %>% 
    summarise(p = exp(sum(log(p)))) %>% 
    mutate(model = factor(model, level=model_names)) %>% 
    arrange(model) %>% 
    bind_cols(model_features) %>% 
    group_by({{name}}) %>% 
    summarise(p = sum(p)) %>% 
    mutate(BF = p / min(p)) %>% 
    mutate(BF = format(BF, scientific=T))
}
BF_inc(replicas, 1)
BF_inc(gradients, 1)
BF_inc(autoc_proposals, 1)

BF_inc(replicas, 2)
BF_inc(gradients, 2)
BF_inc(autoc_proposals, 2)

