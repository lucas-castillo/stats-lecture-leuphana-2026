# Do not run directly. This file is sourced by S4 onwards.

sim_summaries <- read_csv(glue("output/modelling/sim_summaries_exp_{experiment}.csv"))
params <- read_csv(glue("output/modelling/params_exp_{experiment}.csv"))
obs_summaries <- read_csv(glue("output/modelling/obs_summaries_exp_{experiment}.csv"))
interesting_params <- params %>% select(L:alpha) %>% colnames
rg_values <- readRDS(glue("{data_path}/rdata/rg_values.rds"))
rg_wide <- readRDS(glue("{data_path}/rdata/rg_wide.rds"))

measure_names_big <- sim_summaries %>% 
  select(-idx, -model) %>% 
  colnames

measure_names_small <- measure_names_big %>% 
  magrittr::extract(!measure_names_big %in% c("TPC", "TPF", "S", str_c("LD", 1:7)))

# Correct for NA ----------------------------------------------------------
sim_summaries <- sim_summaries %>% 
  drop_na() %>% 
  group_by(model) %>% 
  mutate(
    i = 1:n(), max_i = n()
  ) %>% 
  ungroup %>% 
  filter(i <= min(max_i)) %>% 
  select(-i, -max_i)

params <- params %>% 
  filter(idx %in% sim_summaries$idx)
# Only relevant measures ---------------------
sim_summaries <- sim_summaries %>% 
  select(c(idx, model, all_of(measure_names_big)))
obs_summaries <- obs_summaries %>% 
  select(c(uuid:sequence, all_of(measure_names_big)))

# Final touches -----------------------------------------------------------
sim_summaries$model <- factor(sim_summaries$model, levels = model_names)
N_SIMS <- nrow(sim_summaries) / length(model_names)
models <- rep(model_names, each=N_SIMS)

model_labels <- as.character(sim_summaries$model)
summ_matrix <- sim_summaries %>% 
  select(-c(idx, model)) %>% 
  as.matrix()

seq_labels <- obs_summaries$sequence
obs_matrix <- obs_summaries %>% 
  select(-c(uuid:sequence)) %>% 
  as.matrix()

param_matrix <- params %>% 
  select(sigma:length) %>% 
  as.matrix()

# Create dirs -------------------------------------------------------------
dir.create(glue("output/modelling/abc/exp_{experiment}/md/cv"), recursive = T, showWarnings = F)
dir.create(glue("output/modelling/abc/exp_{experiment}/pe/cv"), recursive = T, showWarnings = F)


