library(abc)
library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")

library(foreach)
library(doParallel)
doParallel::registerDoParallel(15)
library(lmerTest)
library(rstanarm)
library(bayestestR)
source("src/models.R")
source("S3. setup_ABC.R")
source("src/formatting.R")
# Inference ---------------------------------------------------------------
uber.rho <- readRDS(file = glue("output/modelling/abc/exp_{experiment}/pe/cv/uberrho.rds"))
tol <- uber.rho$tolerance[uber.rho$uber.rho == max(uber.rho$uber.rho)]
sum_set <- uber.rho$sum_set[uber.rho$uber.rho == max(uber.rho$uber.rho)]

# normal analysis
M <- foreach(
  i=1:nrow(obs_matrix),
  .combine="rbind",
  .packages=c("dplyr", "tidyr", "magrittr", "abc", "nnet")
  ) %dopar% {
  sum.use <- if (sum_set == "big") measure_names_big else measure_names_small
  sum.use <- sum.use[sum.use != "TPC"]
  parest <- abc(
    target = obs_matrix[i,sum.use], 
    param = param_matrix[model_labels == "MCREC", interesting_params],
    sumstat = summ_matrix[model_labels == "MCREC", sum.use], 
    tol=tol, 
    method="rejection"
  )  
  parest$unadj.values %>% 
    as_tibble() %>% 
    mutate(sequence = seq_labels[i])
  # 
  # plots[[i]] <- parest$unadj.values %>% 
  #   as_tibble() %>% 
  #   pivot_longer(everything()) %>% 
  #   ggplot(aes(value)) + 
  #   geom_histogram(aes(fill=name)) + 
  #   facet_wrap(vars(name), scales = "free")
  # save(parest, file = glue("img/abc/inference/params/parest_{seqs[i]}.RData"))
}
saveRDS(M, glue("output/modelling/abc/exp_{experiment}/pe/accepted_draws.rds"))
# appendix analysis using RECHMC
M2 <- foreach(
  i=1:nrow(obs_matrix),
  .combine="rbind",
  .packages=c("dplyr", "tidyr", "magrittr", "abc", "nnet")
) %dopar% {
  sum.use <- if (sum_set == "big") measure_names_big else measure_names_small
  sum.use <- sum.use[sum.use != "TPC"]
  parest <- abc(
    target = obs_matrix[i,sum.use], 
    param = param_matrix[model_labels == "RECHMC", interesting_params],
    sumstat = summ_matrix[model_labels == "RECHMC", sum.use], 
    tol=tol, 
    method="rejection"
  )  
  parest$unadj.values %>% 
    as_tibble() %>% 
    mutate(sequence = seq_labels[i])
  # 
  # plots[[i]] <- parest$unadj.values %>% 
  #   as_tibble() %>% 
  #   pivot_longer(everything()) %>% 
  #   ggplot(aes(value)) + 
  #   geom_histogram(aes(fill=name)) + 
  #   facet_wrap(vars(name), scales = "free")
  # save(parest, file = glue("img/abc/inference/params/parest_{seqs[i]}.RData"))
}
saveRDS(M2, glue("output/modelling/abc/exp_{experiment}/pe/accepted_draws_RECHMC.rds"))
