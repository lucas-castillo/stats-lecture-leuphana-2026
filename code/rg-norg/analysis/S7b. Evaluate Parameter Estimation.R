library(abc)
library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment(2) # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")
rg_wide <- readRDS(glue("{data_path}/rdata/rg_wide.rds"))

library(lmerTest)
library(rstanarm)
library(bayestestR)
source("src/models.R")
source("S3. setup_ABC.R")
source("src/formatting.R")
# Evaluate ----------------------------------------------------------------
corr_coef <- function(df, a=NULL, b=NULL){
  if (!is.null(a)){
    df <- df %>%
      rename(RR = all_of(a), NR = all_of(b))
  }
  res <- cor.test(
    x=df$RR, 
    y=df$NR, 
    alternative = "two.sided", method="pearson"
  )
  res.bf <- BayesFactor::correlationBF(
    x=df$RR, 
    y=df$NR, 
    rscale = "medium"
  )
  tibble(
    rho = res$estimate,
    t = res$statistic,
    df = res$parameter,
    p = res$p.value,
    lb = res$conf.int[1],
    ub = res$conf.int[2],
    BF = exp(res.bf@bayesFactor[["bf"]])
    
  )
}
# Normal Analysis
M <- readRDS(glue("output/modelling/abc/exp_{experiment}/pe/accepted_draws.rds"))
estimates <- M %>% 
  group_by(sequence) %>% 
  summarise(across(all_of(interesting_params), mean))

## Add relevant info
M <- M %>% 
  nest(.by=sequence) %>% 
  arrange(sequence) %>% 
  rowwise() %>% 
  bind_cols(
    rg_wide %>% arrange(sequence) %>% select(-sequence)
  ) %>% 
  unnest(data)

estimates <- estimates %>% 
  arrange(sequence) %>% 
  rowwise() %>% 
  bind_cols(
    rg_wide %>% arrange(sequence) %>% select(-sequence)
  )

## condition differences
analyse_params <- c("L", "alpha")
set.seed(2025)
condition_differences <- tibble()
for (p_name in analyse_params){
  data <- estimates %>% 
    filter(high_det_uuid == F)
  formula <- eval(parse(text=paste(p_name, "~ condition + (1 | uuid)")))
  model <-  lmer(formula, data = data)
  model.b <- stan_glmer(formula, data = data, refresh=0)
  model.bf <- bayesfactor_parameters(model.b)$log_BF
  bf <- effectsize::interpret_bf(model.bf, log = T, include_value = T)
  condition_differences <- rbind(
    condition_differences,
    coefficients(summary(model)) %>% 
      as_tibble() %>% 
      magrittr::set_colnames(c("E", "SE", "df", "t", "p")) %>% 
      mutate(across(where(is.numeric), \(x){round(x, 4)})) %>% 
      mutate(test = c("Intercept", "Slope")) %>% 
      mutate(BF = bf) %>% 
      mutate(param = p_name) %>% 
      relocate(param, .before=everything())
  )
}
condition_differences
saveRDS(condition_differences, glue("output/modelling/abc/exp_{experiment}/pe/condition_differences.rds"))


# HD only analysis for appendix
M2 <- readRDS(glue("output/modelling/abc/exp_{experiment}/pe/accepted_draws{ifelse(experiment==2,'_RECHMC','')}.rds"))
estimates2 <- M2 %>% 
  group_by(sequence) %>% 
  summarise(across(all_of(interesting_params), mean))

## Add relevant info
M2 <- M2 %>% 
  nest(.by=sequence) %>% 
  arrange(sequence) %>% 
  rowwise() %>% 
  bind_cols(
    rg_wide %>% arrange(sequence) %>% select(-sequence)
  ) %>% 
  unnest(data)

estimates2 <- estimates2 %>% 
  arrange(sequence) %>% 
  rowwise() %>% 
  bind_cols(
    rg_wide %>% arrange(sequence) %>% select(-sequence)
  )

## condition differences
analyse_params <- c("L", "alpha")
set.seed(2025)
condition_differences2 <- tibble()
for (p_name in analyse_params){
  data <- estimates2 %>% 
    filter(high_det_uuid == T)
  formula <- eval(parse(text=paste(p_name, "~ condition + (1 | uuid)")))
  model <-  lmer(formula, data = data)
  model.b <- stan_glmer(formula, data = data, refresh=0)
  model.bf <- bayesfactor_parameters(model.b)$log_BF
  bf <- effectsize::interpret_bf(model.bf, log = T, include_value = T)
  condition_differences2 <- rbind(
    condition_differences2,
    coefficients(summary(model)) %>% 
      as_tibble() %>% 
      magrittr::set_colnames(c("E", "SE", "df", "t", "p")) %>% 
      mutate(across(where(is.numeric), \(x){round(x, 4)})) %>% 
      mutate(test = c("Intercept", "Slope")) %>% 
      mutate(BF = bf) %>% 
      mutate(param = p_name) %>% 
      relocate(param, .before=everything())
  )
}
condition_differences2
saveRDS(condition_differences2, glue("output/modelling/abc/exp_{experiment}/pe/condition_differences_HD.rds"))

# Normal Analysis
condition_differences <- readRDS(file = glue("output/modelling/abc/exp_{experiment}/pe/condition_differences.rds"))
# |param |      E|    SE|     df|      t|     p|test      |BF                                            |
# |:-----|------:|-----:|------:|------:|-----:|:---------|:---------------------------------------------|
# |L     | 56.043| 4.055| 30.014| 13.820| 0.000|Intercept |extreme evidence (BF = 4.05e+13) in favour of |
# |L     |  0.892| 0.919| 29.103|  0.971| 0.340|Slope     |very strong evidence (BF = 1/40.27) against   |
# |alpha |  0.445| 0.016| 30.307| 28.298| 0.000|Intercept |extreme evidence (BF = 2.11e+26) in favour of |
# |alpha | -0.008| 0.009| 29.806| -0.859| 0.398|Slope     |strong evidence (BF = 1/18.74) against        |


# sensitive to sequence differences
edp <- M %>% 
  filter(high_det_uuid == F) %>% 
  group_by(uuid) %>% 
  filter(length(unique(condition)) == 2) %>% 
  ungroup %>% 
  mutate(across(
    all_of(analyse_params), 
    \(x){as.numeric(datawizard::standardise(x))}
  )) %>% 
  pivot_longer(all_of(analyse_params), names_to="param") %>%
  group_by(uuid, condition, param) %>% 
  summarise(value = mean(value)) %>% 
  pivot_wider(names_from = condition, values_from = value, id_cols=c(uuid, param)) %>% 
  mutate(d = NR - RR) %>% 
  mutate(d2 = d ** 2) %>% 
  summarise(EDP = sqrt(sum(d2)))

eds <- obs_summaries %>% 
  filter(!sequence %in% rg_wide$sequence[rg_wide$high_det_uuid == T]) %>%
  # filter(sequence %in% mcrec_seqs) %>% 
  group_by(uuid) %>% 
  filter(length(unique(condition)) == 2) %>% 
  ungroup %>% 
  mutate(across(all_of(measure_names_big), \(x){as.numeric(datawizard::standardise(x))})) %>% 
  group_by(uuid) %>% 
  pivot_longer(all_of(measure_names_big)) %>% 
  pivot_wider(names_from = condition, values_from = value, id_cols=c(uuid, name)) %>%
  mutate(d = NR - RR) %>% 
  mutate(d2 = d ** 2) %>% 
  summarise(EDS = sqrt(sum(d2)))


EDP_df <- bind_cols(
  edp %>% arrange(uuid),  
  eds %>% arrange(uuid)  %>% select(-uuid)
) 

EDP_df <- EDP_df %>% 
  rowwise() %>% 
  mutate(randomFirst = rg_wide$randomFirst[rg_wide$uuid == uuid & rg_wide$condition == "RR"]) %>% 
  ungroup
EDP_df %>% 
  ggplot(aes(EDP, EDS)) + 
  geom_label(aes(label=uuid, color=randomFirst)) + 
  geom_smooth(method = "lm")

EDP_df %>% 
  filter(uuid != c("19eed3")) %>% 
  corr_coef("EDP", "EDS") %>% 
  knitr::kable(digits=3)
# |   rho|     t| df|     p|    lb|    ub|    BF|
# |-----:|-----:|--:|-----:|-----:|-----:|-----:|
# | 0.517| 3.194| 28| 0.003| 0.192| 0.739| 14.78|
## correlations between conditions
estimates_wide <- estimates %>% 
  filter(high_det_uuid ==F) %>% 
  pivot_wider(names_from = condition, values_from = all_of(interesting_params), id_cols = uuid) 

corrs <- tibble()
for (param in analyse_params){
  corrs <- rbind(
    corrs,
    corr_coef(estimates_wide, str_c(param, c("_RR", "_NR"))[1], str_c(param, c("_RR", "_NR"))[2]) %>% mutate(param)
  )
}
corrs %>% mutate(BF = sapply(BF, format_BF)) %>% mutate(p = round(p, 4)) %>% 
  knitr::kable(digits = 3)

estimates %>% 
  filter(high_det_uuid == F) %>% 
  pivot_wider(names_from = condition, values_from = c("L", "alpha")[2], id_cols=c(uuid, high_det_uuid)) %>% 
  ggplot(aes(NR, RR)) + 
  geom_point(aes(color=high_det_uuid)) + 
  geom_smooth(method = "lm")

# Contraction ---------------------------------------------------------
HDU <- rg_values %>% filter(high_det_uuid ==T) %>% pull(sequence) %>% unique

M %>% 
  filter(!sequence %in% HDU) %>% 
  group_by(sequence) %>% 
  summarize(post_L = var(L), post_alpha = var(alpha)) %>% 
  mutate(
    prior_L = 1/12 * (100 - 1)**2, # variance of uniform
    prior_alpha = 1/12 * (1 - 0)**2 # variance of uniform
  ) %>% 
  mutate(
    L_contr = post_L / prior_L,
    alpha_contr = post_alpha / prior_alpha,
  ) %>% 
  summarise(across(L_contr:alpha_contr, c("M"=mean, "SD"=sd))) %>% 
  knitr::kable(digits=3)

# | L_contr_M| L_contr_SD| alpha_contr_M| alpha_contr_SD|
# |---------:|----------:|-------------:|--------------:|
# |      0.28|      0.121|         0.773|          0.185|
