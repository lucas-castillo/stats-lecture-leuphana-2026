library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")

library(lmerTest)
library(rstanarm)
set.seed(2025)
rg_wide <- read_rds(glue("{data_path}/rdata/rg_wide.rds"))
rbeliefs <- read_csv(glue("{data_path}/clean/rbeliefs_table.csv"))

measure_names <- c(
  'R', 'A', 'TPC', 'D', 'S',
  'RNG', 'SWLZ_ER', 'gzip', 'lz76',
  'rep_gap', str_c("Phi_", 2:7)
)

answers <- list(
  "coin0" = "HHTHTHTHTTHTHTHTHTHHHTTHTTTTHTHHHTHHTHTHTHHHHTHHHH",
  "coin1" = "HTHTTHHTTTHHHTTHHHTHTHHTTHHHHHHTTTTTHTTTHTHTTTTTHH",
  "coin2" = "TTHTHTTHTHTTHTTHTTTTHTTTHHHHTTHTHTHTTHHTTHTTHHTTHT",
  "coin3" = "TTTHHTHHTHHHTTHTTTHTHHTTHHTHTTTTTHHTHTHTHTHTHHTTTH",
  "coin4" = "HHTHHHTTTTHTHTHHHTHHHHTHHTHTTHTTHTHHTTTTHHHHHTTTHH",
  "coin5" = "THHHHHHTTTTHTTHHHHHHTTTTTTHHHHHTHTHTTTTTTHHHTHHTTT",
  
  "rq0" = "each of the above have an equal probability of being selected",
  "rq1" = "Your chances of winning the jackpot are the same on both machines",
  "rq2" = "About the same likelihood as everyone else",
  "rq3" = "One place is as good as another",
  "rq4" = "Disagree",
  "rq5" = "4 times",
  "rq6" = "Betting all your money on a single bet",
  "rq7" = "None of the above",
  "rq8" = "Disagree",
  "rq9" = "50%"
)


rbeliefs_results <- rbeliefs %>% 
  pivot_longer(
    coin0:rq9, 
    names_to = "question", 
    values_to = "answer"
  ) %>% 
  rowwise() %>% 
  mutate(correct = answers[question] == answer) %>% 
  filter(question != "coin3") %>% 
  mutate(part = ifelse(str_detect(question, "coin"), "coin", "rq")) %>% 
  group_by(id, part) %>% 
  summarise(score = mean(correct)) %>% 
  rename(uuid = "id") %>% 
  pivot_wider(names_from = part, values_from = score) %>% 
  mutate(score = (coin + rq) / 2)

saveRDS(rbeliefs_results, glue("{data_path}/rdata/rbeliefs.rds"))



# Mahalanobis Distance to Randomness as a function of rscore --------------

## get MD ------
centres <- rg_wide %>% 
  filter(condition == "RR") %>% 
  select(c(uuid, contains("boot_"))) %>% 
  select(-boot_TPF)

# sort measures in same order 
centres <- centres %>% 
  pivot_longer(-uuid) %>% 
  mutate(name = str_remove(name, "boot_")) %>% 
  mutate(name = factor(name, measure_names)) %>% 
  arrange(name) %>% 
  pivot_wider() %>% 
  select(-S)

cov_mat <- rg_wide %>% 
  filter(condition == "RR") %>% 
  select(all_of(measure_names)) %>% 
  select(-S) %>% 
  as.matrix() %>% 
  var()

MDs <- tibble()

for (u in centres$uuid){
  centre_v <- centres %>% 
    filter(uuid == u) %>% 
    select(-uuid) %>% 
    as.vector %>% unlist
  obs_v <- rg_wide %>% 
    filter(uuid == u & condition == "RR") %>% 
    select(all_of(measure_names), -S) %>% 
    as.vector %>% unlist
  
  MDs <- rbind(
    MDs, 
    tibble(uuid = u, MD = mahalanobis(obs_v, centre_v, cov_mat))
  )
}

## Add MDs to tibble
result_df <- rg_wide %>% 
  filter(condition == "RR") %>% 
  rowwise() %>% 
  mutate(rq_score = rbeliefs_results$score[rbeliefs_results$uuid == uuid]) %>% 
  mutate(MD = MDs$MD[MDs$uuid == uuid])

model.f <- result_df %>% 
  lm(MD ~ rq_score, data = .)

model.b <- result_df %>% 
  stan_glm(MD ~ rq_score, data = .) 

summary(model.f)

effectsize::interpret_bf(bayestestR::bayesfactor_parameters(model.b)$log_BF, log = T, include_value = T)
effectsize::eta_squared(model.f)
