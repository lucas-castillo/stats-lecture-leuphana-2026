rm(list=ls())
library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment(2) # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")
library(foreach)
library(doParallel)
registerDoParallel(detectCores())  # use multicore, set to the number of our cores
set.seed(2024 + experiment + 1)

rg_values <- readRDS(glue("{data_path}/rdata/rg_values.rds"))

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

lengths <- lengths * 2 # make sequences twice as long (we'll thin later)
# Simulate ----------------------------------------------------------------
source("src/models.R")
dir.create(glue("output/modelling/simulations/exp_{experiment}"), recursive = T, showWarnings = F)

target_name <- "norm"

sample_start <- function(params){
  rnorm(1, params[1], params[2])
}

N_SIMS <- 1e5
models <- rep(model_names, each=N_SIMS)
params <- params_prior(length(models))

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
  write_csv(glue("output/modelling/params_exp_{experiment}_skip.csv"))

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
    thinned_result <- result[seq(1, length(result), 2)]
    
    c(round(thinned_result), rep(NA, (max(lengths) / 2) - length(thinned_result)))
    
  }
  as_tibble(round(X), .name_repair = \(x){str_c("V", as.character(1:(max(lengths)/2)))}) %>% 
    write_rds(file = glue("output/modelling/simulations/exp_{experiment}/{b}_skip.rds"))
  
  write(paste(start, "->", end), file = glue("output/modelling/simulations/exp_{experiment}/indices_{b}_skip.txt"))
  
}
yy <- tictoc::toc()

write(yy$callback_msg, glue("output/modelling/simulations/time_elapsed_exp_{experiment}_skip.txt"))

