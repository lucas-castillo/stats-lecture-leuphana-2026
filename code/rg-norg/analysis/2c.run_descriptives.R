################################################################################ 
# This file runs descriptive analyses for each of the diagnostic measures applied
# to sequences. 
# It does so via 'meta-programming': The code used to run the models is itself written via code

# Lines inside glue() will be the code: e.g. glue("formula_{measure} <- {measure} ~ condition")
# would become "formula_R <- R ~ condition" when measure == R
# and then that text is evaluated as code: 
# The expression `eval(parse(text=x))` means "run the text in x as if it was code"

# In short, for each type of analysis we loop over measures, and for each measure
# we create a formula, run a frequentist model, run a bayesian equivalent with rstanarm
# and compute bayes factors, saving at the end. 

# A source of complexity is that some measures need a logit link (in the logit_measures vector),
# for some we only have one value per sequence instead of one per item (in the wide_measures vector),
# and for TPC the dataframe is a different one. 
# For this reason the meta-code will need to make models with logit/identity link, drawing from
# three possible dataframes depending on the measure (rg_values [the standard], rg_wide, or rg_tpc)

# However, I decided to program it like this hoping this would minimize the 
# chance of a typo (compared to copy-pasting), and be easier to extend if new
# measures end up in the mix. 
###############################################################################

rm(list=ls())
library(tidyverse)
library(glue)
set.seed(35183218)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")

library(lmerTest)
library(rstanarm)
library(bayestestR)
library(effectsize)
odds <- function(p){return(p / (1-p))}

options(mc.cores=parallel::detectCores() - 1)
min_iter <- 4000 # useful to have this here so while debugging it can be set low

dir.create(glue("output/descriptives/exp_{experiment}"), showWarnings = F, recursive = T)

# load prepared data
rg_wide <- read_rds(glue("{data_path}/rdata/rg_wide.rds"))
rg_tpc <- read_rds(glue("{data_path}/rdata/rg_tpc.rds"))
rg_values <- read_rds(glue("{data_path}/rdata/rg_values.rds"))
rbeliefs <- read_rds(glue("{data_path}/rdata/rbeliefs.rds"))
# add rbeliefs
rg_wide <- rg_wide %>% 
  nest_by(uuid) %>% 
  mutate(rscore = rbeliefs$score[rbeliefs$uuid == uuid]) %>% 
  unnest(data)
rg_tpc <- rg_tpc %>% 
  nest_by(uuid) %>% 
  mutate(rscore = rbeliefs$score[rbeliefs$uuid == uuid]) %>% 
  unnest(data)
rg_values <- rg_values %>% 
  nest_by(uuid) %>% 
  mutate(rscore = rbeliefs$score[rbeliefs$uuid == uuid]) %>% 
  unnest(data)

measure_names <- c(
  'R', 'A', 'TPC', 'D', 'S',
  'RNG', 'SWLZ_ER', 'gzip', 'lz76',
  'rep_gap', str_c("Phi_", 2:7)
)
logit_measures <- c("R", "A", "TPC")
wide_measures <- c('RNG', 'SWLZ_ER', 'gzip', 'lz76', 'rep_gap', str_c("Phi_", 2:7))

# Do expectations depend on condition? ------------------------------------
expectations <- rg_values %>% 
  distinct(uuid:condition, sequence, .keep_all = T)

expectations <- expectations %>% 
  mutate(across(
    all_of(str_c("boot_", measure_names)),
    \(x){ifelse(x==1, x-1e-8, ifelse(x==0, 1e-8, x))}
    ))


saved_object_names <- c()
for (measure in measure_names){
  if (measure %in% logit_measures){
    eval(parse(text=glue("formula_{measure} <- I(boot::logit(boot_{measure})) ~ condition + (1|uuid)")))
  } else {
    eval(parse(text=glue("formula_{measure} <- boot_{measure} ~ condition + (1|uuid)")))
  }
  # make frequentist model
  eval(parse(text=glue("mod{measure} <- lmer(formula_{measure}, data = expectations)")))
  # Make bayesian model
  eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = expectations, iter = min_iter)")))
  # get bf
  eval(parse(text=glue("mod{measure}.bf <- bayesfactor_parameters(mod{measure}.b, null = 0)")))
  # add objects to list to save
  saved_object_names <- c(
    saved_object_names, 
    glue("mod{measure}"),
    glue("mod{measure}.b"),
    glue("mod{measure}.bf")
  )
}
# save to file  
save(
  list=saved_object_names,
  file = glue("output/descriptives/exp_{experiment}/expectations.RData")
)

# People in random sequence vs bootstrapped sequence (Intercept) -----------------------------
saved_object_names <- c()
for (measure in measure_names[!measure_names == "S"]){
  data <- if (measure == "TPC") rg_tpc else rg_values
  
  # Make formula for models
  if (measure %in% logit_measures){
    eval(parse(text=glue("formula_{measure} <- {measure} ~ offset(log(odds(boot_{measure}))) + (1|uuid)")))
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("formula_{measure} <- I({measure} - boot_{measure}) ~ 1")))
  } else {
    eval(parse(text=glue("formula_{measure} <- I({measure} - boot_{measure}) ~ (1|uuid)")))
  }
  # make frequentist model
  if (measure %in% logit_measures){
    if (experiment == 2 & measure == "R"){
      modR <- lmer(I(R - boot_R) ~ (1|uuid), data = rg_wide)
    } else{
      eval(parse(text=glue("mod{measure} <- glmer(formula_{measure}, data = data[data$condition == 'RR',], family='binomial')")))
    }
    
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("mod{measure} <- lm(formula_{measure}, data = rg_wide[rg_wide$condition == 'RR',])")))
  } else {
    eval(parse(text=glue("mod{measure} <- lmer(formula_{measure}, data = rg_values[rg_values$condition == 'RR',])")))
  }
  # Make bayesian model
  if (measure %in% logit_measures){
    if (experiment == 2 & measure == "R"){
      modR.b <- stan_glmer(I(R - boot_R) ~ (1|uuid), data = rg_wide, iter=min_iter)
    } else{
      eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = data[data$condition == 'RR',], family='binomial', iter=min_iter)")))
    }
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("mod{measure}.b <- stan_glm(formula_{measure}, data = rg_wide[rg_wide$condition == 'RR',], iter=min_iter)")))
  } else {
    eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = rg_values[rg_values$condition == 'RR',], iter=min_iter)")))
  }
  # get bf
  eval(parse(text=glue("mod{measure}.bf <- bayesfactor_parameters(mod{measure}.b, null = 0)")))
  # add objects to list to save
  saved_object_names <- c(
    saved_object_names, 
    glue("mod{measure}"),
    glue("mod{measure}.b"),
    glue("mod{measure}.bf")
  )
}
# save to file  
save(
  list=saved_object_names,
  file = glue("output/descriptives/exp_{experiment}/intercept.RData")
)

# People in random sequence vs bootstrapped sequence + randomness score -----------------------------
saved_object_names <- c()
for (measure in measure_names[!measure_names == "S"]){
  data <- if (measure == "TPC") rg_tpc else rg_values
  
  # Make formula for models
  if (measure %in% logit_measures){
    eval(parse(text=glue("formula_{measure} <- {measure} ~ offset(log(odds(boot_{measure}))) + rscore + (1|uuid)")))
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("formula_{measure} <- I({measure} - boot_{measure}) ~ rscore")))
  } else {
    eval(parse(text=glue("formula_{measure} <- I({measure} - boot_{measure}) ~ rscore + (1|uuid)")))
  }
  # make frequentist model
  if (measure %in% logit_measures){
    if (experiment == 2 & measure == "R"){
      modR <- lmer(I(R - boot_R) ~ rscore + (1|uuid), data = rg_wide)
    } else{
      eval(parse(text=glue("mod{measure} <- glmer(formula_{measure}, data = data[data$condition == 'RR',], family='binomial')")))
    }
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("mod{measure} <- lm(formula_{measure}, data = rg_wide[rg_wide$condition == 'RR',])")))
  } else {
    eval(parse(text=glue("mod{measure} <- lmer(formula_{measure}, data = rg_values[rg_values$condition == 'RR',])")))
  }
  # Make bayesian model
  if (measure %in% logit_measures){
    if (experiment == 2 & measure == "R"){
      modR.b <- stan_glmer(I(R - boot_R) ~ rscore + (1|uuid), data = rg_wide, iter=min_iter)
    } else {
      eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = data[data$condition == 'RR',], family='binomial', iter=min_iter)")))
    }
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("mod{measure}.b <- stan_glm(formula_{measure}, data = rg_wide[rg_wide$condition == 'RR',], iter=min_iter)")))
  } else {
    eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = rg_values[rg_values$condition == 'RR',], iter=min_iter)")))
  }
  # get bf
  eval(parse(text=glue("mod{measure}.bf <- bayesfactor_parameters(mod{measure}.b, null = 0)")))
  # add objects to list to save
  saved_object_names <- c(
    saved_object_names, 
    glue("mod{measure}"),
    glue("mod{measure}.b"),
    glue("mod{measure}.bf")
  )
}
# save to file  
save(
  list=saved_object_names,
  file = glue("output/descriptives/exp_{experiment}/intercept_rscore.RData")
)
# Condition comparisons (slope and interactions with block/randomFirst) ---------
for (test in c("condition", "block_condition","randomFirst_condition")){
  test_in_formula <- stringr::str_replace(test, "_", " * ") # "condition", "block * condition", "randomFirst * condition"
  formula_text_itemwise <- glue(
    "formula_{measure} <- {measure} ~ $test_in_formula$ + (1 + condition|uuid)", 
    .open = "$", .close = "$"
  )
  formula_text_sequencewise <- glue(
    "formula_{measure} <- {measure} ~ $test_in_formula$ + (1|uuid)", 
    .open = "$", .close = "$"
  )
  saved_object_names <- c()
  for (measure in measure_names){
    data <- if (measure == "TPC") rg_tpc else rg_values
    # Make formula for models
    if (measure %in% wide_measures){
      eval(parse(text=glue(formula_text_sequencewise)))
    } else{
      eval(parse(text=glue(formula_text_itemwise)))
    }
    
    
    # make frequentist model
    if (measure %in% logit_measures){
      eval(parse(text=glue("mod{measure} <- glmer(formula_{measure}, data = data, family='binomial')")))
    } else if (measure %in% wide_measures) {
      eval(parse(text=glue("mod{measure} <- lmer(formula_{measure}, data = rg_wide)")))
    } else {
      eval(parse(text=glue("mod{measure} <- lmer(formula_{measure}, data = rg_values)")))
    }
    # Make bayesian model
    if (measure %in% logit_measures){
      eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = data, family='binomial', iter=min_iter)")))
    } else if (measure %in% wide_measures) {
      eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = rg_wide, iter=min_iter)")))
    } else {
      eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = rg_values, iter=min_iter)")))
    }
    # get bf
    eval(parse(text=glue("mod{measure}.bf <- bayesfactor_parameters(mod{measure}.b, null = 0)")))
    # add objects to list to save
    saved_object_names <- c(
      saved_object_names, 
      glue("mod{measure}"),
      glue("mod{measure}.b"),
      glue("mod{measure}.bf")
    )
  }
  # save to file  
  save(
    list=saved_object_names,
    file = glue("output/descriptives/exp_{experiment}/{test}.RData")
  )
}
