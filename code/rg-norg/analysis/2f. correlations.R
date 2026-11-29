library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")

source("src/get_1D_summaries.R") #all_measures function

compute_correlations <- function(summaries, condition_names = c("RR", "NR")){
  correlations <- tibble()
  for (n in unique(summaries$name)){
    temp <- summaries %>%
      # remove high-det participants
      # filter(high_det_uuid == F) %>%
      
      # look only at measure n
      filter(
        name == n
      )
    # freq corr test
    res <- cor.test(
      x=temp[[condition_names[1]]], 
      y=temp[[condition_names[2]]], 
      alternative = "two.sided", method="pearson"
    )
    # bayesian corr test
    res.bf <- BayesFactor::correlationBF(
      x=temp[[condition_names[1]]], 
      y=temp[[condition_names[2]]], 
      rscale = "medium"
    )
    
    # add to dataframe
    correlations <- correlations %>%
      rbind(
        tibble(
          measure = n,
          rho = res$estimate,
          t = res$statistic,
          df = res$parameter,
          p = res$p.value,
          lb = res$conf.int[1],
          ub = res$conf.int[2],
          BF = exp(res.bf@bayesFactor[["bf"]])
        )
      )
  }
  correlations
}

rg_wide <- read_rds(glue("{data_path}/rdata/rg_wide.rds"))

summaries <- rg_wide %>% 
  # one column per condition
  pivot_longer(R:Phi_7) %>%
  pivot_wider(
    names_from = condition,
    values_from = value,
    id_cols = c(uuid, name, high_det_uuid, randomFirst)
  ) %>%
  
  # remove measures we're not using
  filter(name != "TPF" & name != "S")
  

correlation_results <- rbind(
  compute_correlations(summaries) %>% 
    mutate(type="full"),
  compute_correlations(summaries %>% filter(high_det_uuid == F)) %>% 
    mutate(type="LD_only"),
  compute_correlations(summaries %>% filter(randomFirst == F & high_det_uuid == F)) %>% 
    mutate(type="random_second")
)

# Half-sequences ----------------------------------------------------------
rg_values <- read_rds(glue("{data_path}/rdata/rg_values.rds"))
half_summaries <- rg_values %>% 
  select(uuid, condition, block, randomFirst, sequence, high_det_uuid, m_value) %>% 
  group_by(uuid, condition) %>% 
  mutate(idx = 1:n()) %>% 
  mutate(half = ifelse(idx <= mean(idx), "FH", "SH")) %>% 
  
  # compute measures for each half
  group_by(across(c(everything(), -idx, -m_value))) %>% 
  do(
    all_measures(.$m_value)
  ) %>% 
  
  # one column per condition
  pivot_longer(R:Phi_7) %>%
  mutate(new_condition = str_c(condition, "_", half)) %>% 
  pivot_wider(
    names_from = new_condition,
    values_from = value,
    id_cols = c(uuid, name, high_det_uuid, randomFirst)
  ) %>% 
  
  # remove measures we're not using
  filter(name != "TPF" & name != "S")

half_summaries.f <- half_summaries
half_summaries <- half_summaries %>% filter(high_det_uuid == F)

correlation_results <- rbind(
  correlation_results,
  compute_correlations(half_summaries, c("NR_FH", "NR_SH")) %>% 
    mutate(type = "NR_within"),
  compute_correlations(half_summaries, c("RR_FH", "RR_SH")) %>% 
    mutate(type = "RR_within"),
  compute_correlations(half_summaries, c("NR_FH", "RR_SH")) %>% 
    mutate(type = "NR_between"),
  compute_correlations(half_summaries, c("RR_FH", "NR_SH")) %>% 
    mutate(type = "RR_between")
)

dir.create(glue("output/correlations/exp_{experiment}"), recursive = T, showWarnings = F)

write_rds(correlation_results, glue("output/correlations/exp_{experiment}/correlation_results.rds"))

summaries %>%
  write_csv(glue("data/plot_data/correlations_full_exp_{experiment}.csv"))

# Correlations btwn versus within -----------------------------------------
library(lmerTest)
library(rstanarm)
set.seed(123)

df <- correlation_results %>% 
  filter(type != "full" & type != "random_second" & type != "LD_only") %>% 
  separate(type, into = c("first_condition", "type"), sep="_")

options(contrasts = c("contr.sum", "contr.poly"))

model <- df %>% 
  lmer(rho ~ first_condition * type + (1|measure), data = .)

summary(model)

model.b <- df %>% 
  stan_glmer(rho ~ first_condition * type + (1|measure), data = ., iter=40000)
model.bf <- bayestestR::bayesfactor_parameters(model.b)
effectsize::interpret_bf(model.bf$log_BF, log = T, include_value = T)

df %>% 
  write_csv(glue("data/plot_data/correlations_between-within_exp_{experiment}.csv"))


# Correlation Halves w/ everyone ------------------------------------------
correlation_results <- rbind(
  compute_correlations(half_summaries.f, c("NR_FH", "NR_SH")) %>% 
    mutate(type = "NR_within"),
  compute_correlations(half_summaries.f, c("RR_FH", "RR_SH")) %>% 
    mutate(type = "RR_within"),
  compute_correlations(half_summaries.f, c("NR_FH", "RR_SH")) %>% 
    mutate(type = "NR_between"),
  compute_correlations(half_summaries.f, c("RR_FH", "NR_SH")) %>% 
    mutate(type = "RR_between")
)

df <- correlation_results %>% 
  filter(type != "full" & type != "random_second" & type != "LD_only") %>% 
  separate(type, into = c("first_condition", "type"), sep="_")

options(contrasts = c("contr.sum", "contr.poly"))

model <- df %>% 
  lmer(rho ~ first_condition * type + (1|measure), data = .)

summary(model)

model.b <- df %>% 
  stan_glmer(rho ~ first_condition * type + (1|measure), data = ., iter=40000)
model.bf <- bayestestR::bayesfactor_parameters(model.b)
effectsize::interpret_bf(model.bf$log_BF, log = T, include_value = T)

df %>% 
  write_csv(glue("data/plot_data/correlations_between-within.f_exp_{experiment}.csv"))
