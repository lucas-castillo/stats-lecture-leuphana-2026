library(tidyverse)
library(lmerTest)
library(rstanarm)
library(bmsR)
experiment <- 2
source("src/models.R")

posterior1 <- readRDS("output/abc_posterior_exp_1.rds") %>% mutate(exp=1)
posterior2 <- readRDS("output/abc_posterior_exp_2.rds") %>% mutate(exp=2)

posterior <- bind_rows(posterior1, posterior2)

pxp <- posterior %>% 
  pivot_wider(names_from = model, values_from = p, id_cols = c(uuid, condition, exp)) %>% 
  group_by(exp) %>%
  do({
    result <- select(., MH:MCREC) %>%
      as.matrix %>% 
      log %>% 
      VB_bms()
    
    tibble(model = model_names, bor = result$bor, pxp = result$pxp)
  })
  
pxp %>% 
  mutate(BF = (1 - bor) / bor)
