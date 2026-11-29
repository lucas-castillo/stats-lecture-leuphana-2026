rm(list=ls())
library(tidyverse)
library(glue)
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

dir.create(glue("output/descriptives/exp_{experiment}"), showWarnings = F)

# load prepared data
rg_wide <- read_rds(glue("{data_path}/rdata/rg_wide.rds"))
rg_tpc <- read_rds(glue("{data_path}/rdata/rg_tpc.rds"))
rg_values <- read_rds(glue("{data_path}/rdata/rg_values.rds"))

measure_names <- c(
  'R', 'A', 'TPC', 'D',
  'RNG', 'SWLZ_ER', 'gzip', 'lz76',
  'rep_gap', str_c("Phi_", 2:7)
)
logit_measures <- c("R", "A", "TPC")
wide_measures <- c('RNG', 'SWLZ_ER', 'gzip', 'lz76', 'rep_gap', str_c("Phi_", 2:7))


# Interaction high_det / condition ---------------------------------------
formula_text_itemwise <- glue(
  "formula_{measure} <- {measure} ~ condition * high_det_uuid + (1 + condition|uuid)", 
  .open = "$", .close = "$"
)
formula_text_sequencewise <- glue(
  "formula_{measure} <- {measure} ~ condition * high_det_uuid + (1|uuid)", 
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
  file = glue("output/descriptives/exp_{experiment}/high_det_uuid_condition.RData")
)


# condition, random second only ---------------------------------------
rg_values.rs <- rg_values %>% filter(randomFirst == F & high_det_uuid == F)
rg_tpc.rs <- rg_tpc %>% filter(randomFirst == F & high_det_uuid == F)
rg_wide.rs <- rg_wide %>% filter(randomFirst == F & high_det_uuid == F)

formula_text_itemwise <- glue(
  "formula_{measure} <- {measure} ~ condition + (1 + condition|uuid)", 
  .open = "$", .close = "$"
)
formula_text_sequencewise <- glue(
  "formula_{measure} <- {measure} ~ condition + (1|uuid)", 
  .open = "$", .close = "$"
)
saved_object_names <- c()
for (measure in measure_names){
  data <- if (measure == "TPC") rg_tpc.rs else rg_values.rs
  # Make formula for models
  if (measure %in% wide_measures){
    eval(parse(text=glue(formula_text_sequencewise)))
  } else{
    eval(parse(text=glue(formula_text_itemwise)))
  }
  
  # make frequentist model
  if (measure %in% logit_measures){
    if (experiment == 2 & measure == "R"){
      modR <- lmer(R ~ condition + (1|uuid), data = rg_wide.rs)
    } else{
      eval(parse(text=glue("mod{measure} <- glmer(formula_{measure}, data = data, family='binomial')")))}
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("mod{measure} <- lmer(formula_{measure}, data = rg_wide.rs)")))
  } else {
    eval(parse(text=glue("mod{measure} <- lmer(formula_{measure}, data = rg_values.rs)")))
  }
  # Make bayesian model
  if (measure %in% logit_measures){
    eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = data, family='binomial', iter=min_iter)")))
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = rg_wide.rs, iter=min_iter)")))
  } else {
    eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = rg_values.rs, iter=min_iter)")))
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
  file = glue("output/descriptives/exp_{experiment}/condition_random_second_only.RData")
)

# condition, random first only ---------------------------------------
rg_values.rf <- rg_values %>% filter(randomFirst == T & high_det_uuid == F)
rg_tpc.rf <- rg_tpc %>% filter(randomFirst == T & high_det_uuid == F)
rg_wide.rf <- rg_wide %>% filter(randomFirst == T & high_det_uuid == F)

formula_text_itemwise <- glue(
  "formula_{measure} <- {measure} ~ condition + (1 + condition|uuid)", 
  .open = "$", .close = "$"
)
formula_text_sequencewise <- glue(
  "formula_{measure} <- {measure} ~ condition + (1|uuid)", 
  .open = "$", .close = "$"
)
saved_object_names <- c()
for (measure in measure_names){
  data <- if (measure == "TPC") rg_tpc.rf else rg_values.rf
  # Make formula for models
  if (measure %in% wide_measures){
    eval(parse(text=glue(formula_text_sequencewise)))
  } else{
    eval(parse(text=glue(formula_text_itemwise)))
  }
  
  # make frequentist model
  if (measure %in% logit_measures){
    if (experiment == 2 & measure == "R"){
      modR <- lmer(R ~ condition + (1|uuid), data = rg_wide.rf)
    } else{
      eval(parse(text=glue("mod{measure} <- glmer(formula_{measure}, data = data, family='binomial')")))}
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("mod{measure} <- lmer(formula_{measure}, data = rg_wide.rf)")))
  } else {
    eval(parse(text=glue("mod{measure} <- lmer(formula_{measure}, data = rg_values.rf)")))
  }
  # Make bayesian model
  if (measure %in% logit_measures){
    eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = data, family='binomial', iter=min_iter)")))
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = rg_wide.rf, iter=min_iter)")))
  } else {
    eval(parse(text=glue("mod{measure}.b <- stan_glmer(formula_{measure}, data = rg_values.rf, iter=min_iter)")))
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
  file = glue("output/descriptives/exp_{experiment}/condition_random_first_only.RData")
)


# condition, between only (block 1) ---------------------------------------
rg_values.b <- rg_values %>% filter(block == 1 & high_det_uuid == F)
rg_tpc.b <- rg_tpc %>% filter(block == 1 & high_det_uuid == F)
rg_wide.b <- rg_wide %>% filter(block == 1 & high_det_uuid == F)

formula_text_itemwise <- glue(
  "formula_{measure} <- {measure} ~ condition + (1|uuid)", 
  .open = "$", .close = "$"
)
formula_text_sequencewise <- glue(
  "formula_{measure} <- {measure} ~ condition", 
  .open = "$", .close = "$"
)
saved_object_names <- c()
for (measure in measure_names){
  data <- if (measure == "TPC") rg_tpc.b else rg_values.b
  # Make formula for models
  if (measure %in% wide_measures){
    eval(parse(text=glue(formula_text_sequencewise)))
    mixed <- ""
  } else{
    eval(parse(text=glue(formula_text_itemwise)))
    mixed <- "er"
  }
  
  # make frequentist model
  if (measure %in% logit_measures){
    eval(parse(text=glue("mod{measure} <- glm{mixed}(formula_{measure}, data = data, family='binomial')")))
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("mod{measure} <- lm{mixed}(formula_{measure}, data = rg_wide.b)")))
  } else {
    eval(parse(text=glue("mod{measure} <- lm{mixed}(formula_{measure}, data = rg_values.b)")))
  }
  # Make bayesian model
  if (measure %in% logit_measures){
    eval(parse(text=glue("mod{measure}.b <- stan_glm{mixed}(formula_{measure}, data = data, family='binomial', iter=min_iter)")))
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("mod{measure}.b <- stan_glm{mixed}(formula_{measure}, data = rg_wide.b, iter=min_iter)")))
  } else {
    eval(parse(text=glue("mod{measure}.b <- stan_glm{mixed}(formula_{measure}, data = rg_values.b, iter=min_iter)")))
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
  file = glue("output/descriptives/exp_{experiment}/condition_between_only.RData")
)


# condition, between only (block 2) ---------------------------------------
rg_values.b <- rg_values %>% filter(block == 2 & high_det_uuid == F)
rg_tpc.b <- rg_tpc %>% filter(block == 2 & high_det_uuid == F)
rg_wide.b <- rg_wide %>% filter(block == 2 & high_det_uuid == F)

formula_text_itemwise <- glue(
  "formula_{measure} <- {measure} ~ condition + (1|uuid)", 
  .open = "$", .close = "$"
)
formula_text_sequencewise <- glue(
  "formula_{measure} <- {measure} ~ condition", 
  .open = "$", .close = "$"
)
saved_object_names <- c()
for (measure in measure_names){
  data <- if (measure == "TPC") rg_tpc.b else rg_values.b
  # Make formula for models
  if (measure %in% wide_measures){
    eval(parse(text=glue(formula_text_sequencewise)))
    mixed <- ""
  } else{
    eval(parse(text=glue(formula_text_itemwise)))
    mixed <- "er"
  }
  
  # make frequentist model
  if (measure %in% logit_measures){
    eval(parse(text=glue("mod{measure} <- glm{mixed}(formula_{measure}, data = data, family='binomial')")))
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("mod{measure} <- lm{mixed}(formula_{measure}, data = rg_wide.b)")))
  } else {
    eval(parse(text=glue("mod{measure} <- lm{mixed}(formula_{measure}, data = rg_values.b)")))
  }
  # Make bayesian model
  if (measure %in% logit_measures){
    eval(parse(text=glue("mod{measure}.b <- stan_glm{mixed}(formula_{measure}, data = data, family='binomial', iter=min_iter)")))
  } else if (measure %in% wide_measures) {
    eval(parse(text=glue("mod{measure}.b <- stan_glm{mixed}(formula_{measure}, data = rg_wide.b, iter=min_iter)")))
  } else {
    eval(parse(text=glue("mod{measure}.b <- stan_glm{mixed}(formula_{measure}, data = rg_values.b, iter=min_iter)")))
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
  file = glue("output/descriptives/exp_{experiment}/condition_between_only2.RData")
)
