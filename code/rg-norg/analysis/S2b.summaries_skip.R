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
rm(list=ls())
library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment(2) # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")
library(foreach)
library(doParallel)
registerDoParallel(detectCores() - 1)  # use multicore, set to the number of our cores
source("src/get_1D_summaries.R")
source("src/models.R")

rg_values <- readRDS(glue("{data_path}/rdata/rg_values.rds"))
lengths <- rg_values %>% 
  group_by(sequence) %>% 
  tally %>% 
  pull(n)

params <- vroom::vroom( # using vroom as large file
  file = glue("output/modelling/params_exp_{experiment}_skip.csv"),
  col_types = paste(c("d", "c", rep("d", 10)), collapse="")
)
N_SIMS <- nrow(params) / length(model_names)
rm(params)
inpath <- glue("output/modelling/simulations/exp_{experiment}")
outpath <- "output/modelling"

files <- str_c(1:100, "_skip.rds")

## Get summaries ---------------------

# Do we need to write the colnames to the file? 
write_colnames <- T

# Make a summaries_done.csv file in the outpath folder 
# and only do summaries that haven't been done before
# so as not to repeat efforts
if (glue("summaries_done_exp_{experiment}_skip.csv") %in% list.files(outpath)){
  write_colnames <- F
  done <- read_csv(glue("{outpath}/summaries_done_exp_{experiment}_skip.csv"))$num
} else{
  done <- c()
}

size <- N_SIMS * length(model_names) / 100
for (f in files){
  num <- as.numeric(str_remove(f, "_skip.rds"))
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
      write_csv(summaries, file = glue("{outpath}/summaries_temp_exp_{experiment}_skip.csv"), append = F)
      write_csv(data.frame(num), glue("{outpath}/summaries_done_exp_{experiment}_skip.csv"), append = F)
    } else{
      write_csv(summaries, file = glue("{outpath}/summaries_temp_exp_{experiment}_skip.csv"), append = T)
      write_csv(data.frame(num), glue("{outpath}/summaries_done_exp_{experiment}_skip.csv"), append = T)
    }
    if (write_colnames) write_colnames <- !write_colnames
  }
  rm(temp, summaries)
}


## Add LDA to summaries ----


sim_summaries <- read_csv(glue("{outpath}/summaries_temp_exp_{experiment}_skip.csv")) %>% 
  arrange(idx)
params <- vroom::vroom(glue("{outpath}/params_exp_{experiment}_skip.csv"))
LDA <- read_rds(glue("{outpath}/lda_temp_exp_{experiment}.rds"))
# 
# if (all(params$idx == sim_summaries$idx)){
#   ## Add LDA variables
#   sim_summaries$model <- params$model
#   LDA <- sim_summaries %>% 
#     select(-idx) %>% 
#     MASS::lda(model ~ ., data=.)
#   write_rds(LDA, file = 
#   
#   
# } else{
#   stop("These ids are not the same!")
# }

lda <- predict(object = LDA, newdata = sim_summaries)
# If there's NA in the summaries a warning is thrown
# and the LDA variables are also NAs
sim_summaries %>% 
  filter(!complete.cases(.))

cbind(
  sim_summaries,
  lda$x %>% as_tibble() %>% mutate(across(where(is.numeric), \(x){round(x, 3)}))
) %>% 
  write_csv(glue("{outpath}/sim_summaries_exp_{experiment}_skip.csv"))

# file.remove(glue("{outpath}/summaries_temp.csv"))
# file.remove(glue("{outpath}/summaries_done.csv"))

