library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")
library(foreach)
library(doParallel)
registerDoParallel(detectCores())  # use multicore, set to the number of our cores
set.seed(2024 + experiment)

# This file is actually used in two places - when doing the ABC step normally 
# and later to calculate model recovery from posterior parameters (see S8). 
# S8 makes a variable 'use_posterior_params' which is checked henceforth

if (!exists("use_posterior_params")){
  use_posterior_params <- F
}

if (!use_posterior_params){
  rg_values <- readRDS(glue("{data_path}/rdata/rg_values.rds"))
} else {
  rg_values <- bind_rows(
    readRDS(glue("data/exp_1/rdata/rg_values.rds")) %>% mutate(exp=1),
    readRDS(glue("data/exp_2/rdata/rg_values.rds")) %>% mutate(exp=2)
  )
}


# Fetch target params -----------------------------------------------------
# Participants typically used f_in
unit_frequency <- rg_values %>% 
  distinct(sequence, .keep_all = T) %>% 
  group_by(seq_unit) %>% 
  tally

unit_prior_p <- unit_frequency %>% pull(n)
unit_prior_p <- unit_prior_p / sum(unit_prior_p)
names(unit_prior_p) <- unit_frequency %>% pull(seq_unit)
# Get mean / sd of each target gender
target_params <- rg_values %>% 
  filter(!is.na(value)) %>% 
  group_by(uuid, target_gender, seq_unit, condition) %>% 
  summarise(M=mean(value), SD=sd(value))

target_params <- target_params %>% 
  group_by(target_gender) %>% 
  summarise(across(M:SD, mean)) %>% 
  mutate(across(M:SD, \(x){x}))

male_params <- target_params %>% 
  filter(target_gender == "male") %>% 
  select(M:SD) %>% 
  as_vector()
female_params <- target_params %>% 
  filter(target_gender == "female") %>% 
  select(M:SD) %>% 
  as_vector()
# Participant Lengths -----------------------------------------------------
lengths <- rg_values %>% 
  group_by(sequence) %>% 
  tally %>% 
  group_by(n) %>% 
  tally %>% 
  rename(length = "n", N = "nn") %>% 
  mutate(p = N / sum(N))

length_prior_p <- lengths %>% pull(p)
lengths <- lengths %>% pull(length)
# Simulate ----------------------------------------------------------------
source("src/models.R")
if (!use_posterior_params){
  dir.create(glue("output/modelling/simulations/exp_{experiment}"), recursive = T, showWarnings = F)
} else{
  dir.create(glue("output/modelling/simulations/posterior_params/"), recursive = T, showWarnings = F)
}

target_name <- "norm"

sample_start <- function(params){
  rnorm(1, params[1], params[2])
}

N_SIMS <- 1e5

if (!use_posterior_params){
  models <- rep(model_names, each=N_SIMS)
  params <- params_prior(length(models))
} else {
  models <- rep("MCREC", each=N_SIMS)
  posterior_params <- bind_rows(
    readRDS(glue("output/modelling/abc/exp_1/pe/accepted_draws.rds")),
    readRDS(glue("output/modelling/abc/exp_2/pe/accepted_draws.rds"))
    )
  
  params <- params_prior(length(models))
  for (p in colnames(params)[2:6]){
    params[,p] <- sample(pull(posterior_params, p), size = length(models), replace = T)  
  }
} 

target_gender <- sample(1:2, replace = T, size = nrow(params)) 
target_mean <- ifelse(target_gender == 1, male_params[1], female_params[1])
target_sd <- ifelse(target_gender == 1, male_params[2], female_params[2])

params <- cbind(
  params, 
  "target_gender"=target_gender,
  "target_mean"=target_mean,
  "target_sd"=target_sd,
  "unit_div" = sample(c(1, 2.54), replace = T, size = nrow(params), prob = c(unit_prior_p["cm"], unit_prior_p["f_in"])),
  "length" = sample(lengths, replace = T, size = nrow(params), prob = length_prior_p)
)

params <- round(params, 3)

n_batches <- 100

# Save setup (also saved later in each simulation, but better safe than sorry!)


cbind(
  tibble(idx=1:length(models)),
  tibble(model=models), 
  as_tibble(params)
) %>% 
  {
    if (!use_posterior_params) {
      write_csv(., glue("output/modelling/params_exp_{experiment}.csv"))    
    } else {
      write_csv(., glue("output/modelling/params_posterior.csv"))
    }
  }
  

tictoc::tic()
for (b in 1:n_batches){
  set.seed(b)
  batch_size <- length(models) / n_batches
  start <- (b-1) * batch_size + 1
  end <- start - 1 + batch_size
  range <- start:end
  X <- foreach(i=range, .combine="rbind", .packages = c("samplr")) %dopar%{
    model <- models[i]
    param <- params[i,]
    dparams <- c(param[["target_mean"]], param[["target_sd"]]) / param[["unit_div"]]
    
    
    result <- mcmc_sampler(
      model = model, 
      params = param, 
      start = sample_start(dparams), 
      dname = target_name, 
      dparams = dparams, 
      iter = param[["length"]],
      unit = if (param["unit_div"] == 2.54) "f_in" else "cm"
    )
    c(round(result), rep(NA, max(lengths) - length(result)))
    
  }
  if (!use_posterior_params) {
    as_tibble(round(X), .name_repair = \(x){str_c("V", as.character(1:max(lengths)))}) %>% 
      write_rds(file = glue("output/modelling/simulations/exp_{experiment}/{b}.rds"))
    
    write(paste(start, "->", end), file = glue("output/modelling/simulations/exp_{experiment}/indices_{b}.txt"))
  } else {
    as_tibble(round(X), .name_repair = \(x){str_c("V", as.character(1:max(lengths)))}) %>% 
      write_rds(file = glue("output/modelling/simulations/posterior_params/{b}.rds"))
    
    write(paste(start, "->", end), file = glue("output/modelling/simulations/posterior_params/indices_{b}.txt"))
  }
}
yy <- tictoc::toc()

if (!use_posterior_params){
  write(yy$callback_msg, glue("output/modelling/simulations/time_elapsed_exp_{experiment}.txt"))
} else {
  write(yy$callback_msg, glue("output/modelling/simulations/time_elapsed_posterior_sims.txt"))
}

