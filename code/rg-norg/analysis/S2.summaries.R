########################################################################
# This file reads all sequences, simulated and observed, and produces
# two dataframes with summaries to be used in modelling inference
# 
# Each subsection can be run separately (but in order!)
########################################################################

###### Simulated Data #######

# These take quite some time so I've added some temporary 
# *_done.csv files to be able to start->stop->start-from-where-you-left
# if needed


# Setup -------------------------------------------------------------------
library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")
library(foreach)
library(doParallel)
registerDoParallel(detectCores() - 1)  # use multicore, set to the number of our cores
source("src/get_1D_summaries.R")
source("src/models.R")

# also called by S8 -- see S1 for more info
if (!exists("use_posterior_params")){
  use_posterior_params <- F
}

if (!use_posterior_params){
  rg_values <- readRDS(glue("{data_path}/rdata/rg_values.rds"))
} else{
  rg_values <- bind_rows(
    readRDS(glue("data/exp_1/rdata/rg_values.rds")) %>% mutate(exp=1),
    readRDS(glue("data/exp_2/rdata/rg_values.rds")) %>% mutate(exp=2)
  )
}

lengths <- rg_values %>% 
  group_by(sequence) %>% 
  tally %>% 
  pull(n)

if (!use_posterior_params){
  params <- vroom::vroom( # using vroom as large file
    file = glue("output/modelling/params_exp_{experiment}.csv"),
    col_types = paste(c("d", "c", rep("d", 10)), collapse="")
  )
} else {
  params <- vroom::vroom(
    file = "output/modelling/params_posterior.csv",
    col_types = paste(c("d", "c", rep("d", 10)), collapse="")
  )
}
N_SIMS <- nrow(params) / length(model_names)
rm(params)
if (!use_posterior_params){
  inpath <- glue("output/modelling/simulations/exp_{experiment}")
} else{
  inpath <- "output/modelling/simulations/posterior_params/"
}
outpath <- "output/modelling"

files <- str_c(1:100, ".rds")

## Get summaries ---------------------

# Do we need to write the colnames to the file? 
write_colnames <- T

# Make a summaries_done.csv file in the outpath folder 
# and only do summaries that haven't been done before
# so as not to repeat efforts
summaries_done_file <- if (!use_posterior_params) { 
  glue("summaries_done_exp_{experiment}.csv")
} else {
    "summaries_done_posterior.csv"
}
if (summaries_done_file %in% list.files(outpath)){
  write_colnames <- F
  done <- read_csv(glue("{outpath}/{summaries_done_file}"))$num
} else{
  done <- c()
}

size <- N_SIMS * length(model_names) / 100
out_suffix <- if(!use_posterior_params){glue("exp_{experiment}")} else "posterior"
for (f in files){
  num <- as.numeric(str_remove(f, ".rds"))
  idx <- (num - 1) * size + 1:size
  
  if (!(num %in% done)){ # Check if already done
    print(glue("{which(files == f)} / {length(files)}"))
    temp <- readRDS(glue("{inpath}/{f}"))
    var_names <- str_c("V", 1:max(lengths))
    summaries <- foreach(
      r=1:nrow(temp),
      .combine = "rbind",
      .packages = c("dplyr", "purrr", "randMeasures")
    ) %dopar% {
      sequence <- purrr::simplify(temp[r, var_names])
      dplyr::bind_cols("idx"=idx[r], all_measures(sequence[!is.na(sequence)]))
    }
        
    # Write
    
    if (write_colnames){
      write_csv(summaries, file = glue("{outpath}/summaries_temp_{out_suffix}.csv"), append = F)
      write_csv(data.frame(num), glue("{outpath}/summaries_done_{out_suffix}.csv"), append = F)
    } else{
      write_csv(summaries, file = glue("{outpath}/summaries_temp_{out_suffix}.csv"), append = T)
      write_csv(data.frame(num), glue("{outpath}/summaries_done_{out_suffix}.csv"), append = T)
    }
    if (write_colnames) write_colnames <- !write_colnames
  }
  rm(temp, summaries)
}


## Add LDA to summaries ----
sim_summaries <- read_csv(glue("{outpath}/summaries_temp_{out_suffix}.csv")) %>% 
  arrange(idx)
params <- vroom::vroom(glue("{outpath}/params_{out_suffix}.csv"))

if (use_posterior_params){
  # If using MCREC posterior params we use already-existing simulations from other models
  params1 <- vroom::vroom(glue("{outpath}/params_exp_1.csv")) %>% 
    filter(model != "MCREC")
  sim_summaries1 <- read_csv(glue("{outpath}/summaries_temp_exp_1.csv")) %>% 
    arrange(idx) %>% 
    filter(idx %in% params1$idx)
  
  sim_summaries <- sim_summaries %>% mutate(idx = idx + max(params1$idx))
  params <- params %>% mutate(idx = idx + max(params1$idx))
  
  sim_summaries <- bind_rows(
    sim_summaries1, sim_summaries
  ) %>% arrange(idx)
  params <- bind_rows(
    params1, params
  ) %>% arrange(idx)
}
  

if (all(params$idx == sim_summaries$idx)){
  ## Add LDA variables
  sim_summaries$model <- params$model
  LDA <- sim_summaries %>% 
    select(-idx) %>% 
    MASS::lda(model ~ ., data=.)
  write_rds(LDA, file = glue("{outpath}/lda_temp_{out_suffix}.rds"))
  
  
} else{
  stop("These ids are not the same!")
}

lda <- predict(object = LDA, newdata = sim_summaries)
# If there's NA in the summaries a warning is thrown
# and the LDA variables are also NAs
sim_summaries %>% 
  filter(!complete.cases(.))

cbind(
  sim_summaries,
  lda$x %>% as_tibble() %>% mutate(across(where(is.numeric), \(x){round(x, 3)}))
) %>% 
  write_csv(glue("{outpath}/sim_summaries_{out_suffix}.csv"))



# file.remove(glue("{outpath}/summaries_temp.csv"))
# file.remove(glue("{outpath}/summaries_done.csv"))


######### Observed Data ################
if(!use_posterior_params){
  # Don't need observed data for posterior md recovery
  source("src/get_1D_summaries.R")
  LDA <- readRDS(glue("output/modelling/lda_temp_{out_suffix}.rds"))
  dat <- readRDS(glue("{data_path}/rdata/rg_values.rds"))
  
  dat <- dat %>% 
    group_by(uuid, condition, sequence) %>% 
    do(all_measures(.$m_value))
  
  cbind(dat, predict(LDA, dat)$x) %>% 
    write_csv(glue("output/modelling/obs_summaries_exp_{experiment}.csv"))
}

