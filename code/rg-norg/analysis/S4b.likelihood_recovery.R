library(abc)
library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")
set.seed(123)

library(ggsci)
library(doParallel)
doParallel::registerDoParallel(parallel::detectCores())
select <- dplyr::select
source("src/models.R")
source("S3. setup_ABC.R")

## Inference -------------------------------------------------------
# winning hyperparameters
MSE_CV <- readRDS("output/modelling/abc/exp_1/md/cv/MSE.rds")
t <- MSE_CV$tolerance[MSE_CV$mse == min(MSE_CV$mse)]
ss <- MSE_CV$sum_set[MSE_CV$mse == min(MSE_CV$mse)]
sum_set <- if(ss=="small") measure_names_small else measure_names_big

dir.create("output/modelling/abc/recovery_likelihood", recursive = T, showWarnings = F)

M <- foreach (
  i=1:100,
  .combine="rbind",
  .packages = c("abc", "tibble", "nnet", "magrittr", "glue", "dplyr"),
  .export = c("seq_labels", "experiment")
) %dopar% {
  results <- tibble()
  for (m in model_names){
    indices <- c(
      sample(which(model_labels == m), 18),
      sample(which(model_labels != m), 12)
    )
    obs <- summ_matrix[indices, sum_set]
    sim <- summ_matrix[-indices, sum_set]
    
    for (o in 1:nrow(obs)){
      modsel <- postpr(
        target = obs[o,], 
        index = model_labels[-indices], 
        sumstat = sim, 
        tol=t, 
        method="mnlogistic", 
        trace = F
      )  
      results <- bind_rows(results, tibble(
        true_group=m, 
        true_i = model_labels[indices[o]], 
        o, 
        as_tibble(t(as.matrix(modsel$pred)))
      ))
    }
  }
  write_rds(results, glue("output/modelling/abc/recovery_likelihood/{i}.rds"))
}

results <- tibble()
for (f in list.files("output/modelling/abc/recovery_likelihood/")){
  r <- read_rds(glue("output/modelling/abc/recovery_likelihood/{f}"))
  r <- r %>% 
    mutate(I = rep(1:8, each=30) + (as.numeric(str_remove(f, ".rds")) - 1) * 8)
  results <- bind_rows(results, r)
}

DF <- results %>% 
  pivot_longer(HMC:RECMH) %>% 
  group_by(true_group, name, I) %>%
  summarise(p = sum(log(value))) %>% 
  group_by(I) %>% 
  filter(p == max(p)) %>% 
  mutate(acc = true_group == name) %>% 
  group_by(true_group, name) %>% 
  tally %>% 
  bind_rows(
    expand_grid(true_group = model_names, name = model_names, n=0)
  ) %>% 
  group_by(true_group, name) %>% 
  summarise(n = sum(n)) %>% 
  group_by(true_group) %>% 
  mutate(l = n / sum(n))

DF %>% 
  rename(true_model = "true_group", estim = "name", p2 = "n", plabel = "l") %>% 
  mutate(p2 = p2 / 100) %>% 
  mutate(tolerance = .1, sum_set = "big") %>% 
  write_csv("data/plot_data/confusion_matrix2.csv")

DF %>% 
  group_by(true_group == name) %>% 
  summarise(N = sum(n)) %>%
  mutate(p = N / sum(N))


DF %>% 
  ggplot(aes(true_group, name)) + 
  geom_raster(aes(fill=n)) + 
  geom_label(aes(label = n)) +
  scale_fill_distiller(direction = 1, palette = 10)

library(bmsR)
results %>% 
  filter(I < 3) %>% 
  group_by(true_group) %>%
  do({
    result <- select(., HMC:RECMH) %>%
      as.matrix %>% 
      log %>% 
      VB_bms()
    
    tibble(model = sort(model_names), bor = result$bor, pxp = result$pxp)
  })
