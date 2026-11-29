library(abc)
library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")
library(foreach)
library(doParallel)
registerDoParallel(parallel::detectCores() - 1)
source("src/models.R")
source("S3. setup_ABC.R")

set.seed(123)
## CV Setup
tolerance <- c(1, 1:10 *5) / 100
summary_set <- c("small", "big")
cv_options <- expand_grid(tolerance, summary_set)

# Obtain CV ---------------------------------------------------------------
CV_RESULTS <- foreach(
  i=1:nrow(cv_options), 
  .packages = c("abc"), 
  .export = c("measure_names_small", "measure_names_big")
) %dopar% {
  tol <- cv_options[[i, "tolerance"]]
  sum_set <- cv_options[[i, "summary_set"]]
  sum_names <- eval(parse(text=paste("measure_names", sum_set, sep = "_")))
  
  CVRES <- cv4abc(
    index = model_labels, 
    param = param_matrix[model_labels == "MCREC", interesting_params],
    sumstat = summ_matrix[model_labels == "MCREC", sum_names], 
    tol=tol, 
    method="rejection", 
    trace = F,
    nval = 1000, 
    statistic = "mean"
  )
  CVRES[["sum_set"]] <- sum_set
  CVRES
}
saveRDS(CV_RESULTS, file = glue("output/modelling/abc/exp_{experiment}/pe/cv/cv_results.rds"))


# Evaluate CV -------------------------------------------------------------
CV_RESULTS <- readRDS(file = glue("output/modelling/abc/exp_{experiment}/pe/cv/cv_results.rds"))

cv_results_df <- tibble()
for (i in 1:length(CV_RESULTS)){
  true <- CV_RESULTS[[i]]$true
  estim <- CV_RESULTS[[i]]$estim[[1]]
  
  estimates <- bind_rows(
    true %>% 
      as_tibble %>% 
      mutate(type="true") %>% 
      mutate(nval=1:n()),
    estim %>% 
      as_tibble %>% 
      mutate(type="estim") %>% 
      mutate(nval=1:n())
  ) %>% 
    mutate(
      tolerance = cv_options[[i, "tolerance"]],
      sum_set = cv_options[[i, "summary_set"]]
    ) %>% 
    pivot_longer(L:alpha, names_to = "parameter") %>% 
    pivot_wider(names_from=type)
  
  cv_results_df <- cv_results_df %>% 
    bind_rows(estimates)
}

## Which hyperparameters maximize R2?
(uber.rho <- cv_results_df %>% 
  group_by(tolerance, sum_set, parameter) %>% 
  do(
    lm(scale(true) ~ scale(estim), data= .) %>% 
      summary %>% 
      coefficients %>% 
      as_tibble %>% 
      filter(1:n() == n()) %>% 
      magrittr::set_colnames(c("rho", "SE", "t", "p"))
  ) %>% 
  group_by(tolerance, sum_set) %>% 
  mutate(uber.rho = mean(rho)) %>% 
  arrange(desc(uber.rho))
  
)
uber.rho <- uber.rho %>% 
  ungroup %>% 
  distinct(tolerance, sum_set, uber.rho)
saveRDS(uber.rho, file = glue("output/modelling/abc/exp_{experiment}/pe/cv/uberrho.rds"))


tol.w <- uber.rho$tolerance[uber.rho$uber.rho == max(uber.rho$uber.rho)]
sum_set.w <- uber.rho$sum_set[uber.rho$uber.rho == max(uber.rho$uber.rho)]

corr_results <- function(df) {
  f <- cor.test(df$true, df$estim) 
  m <- rstanarm::stan_glm(scale(true) ~ scale(estim), data = df, refresh=0)
  b <- bayestestR::bayesfactor_parameters(m)$log_BF[2]
  
  tibble(
    t=f$statistic,
    df=f$parameter, 
    p=f$p.value, 
    rho=f$estimate, 
    lb=f$conf.int[1],
    ub=f$conf.int[2],
    BF=exp(b)
  )
}

cv_results_df <- cv_results_df %>% 
  filter(tolerance == tol.w & sum_set == sum_set.w)

# pairwise correlations between parameters
cv_results_df_wide <- cv_results_df %>% 
  pivot_wider(
    names_from = parameter, 
    values_from = estim, 
    id_cols = c(nval, tolerance, sum_set)
  )
combinations <- t(combinat::combn(interesting_params, 2))

cross_param_corrs <- tibble()
for (row in 1:nrow(combinations)){
  cross_param_corrs <- bind_rows(
    cross_param_corrs, 
    cv_results_df_wide %>% 
      rename(true = combinations[row,1], estim = combinations[row,2]) %>% # trick to reuse function
      corr_results %>% 
      mutate(name = paste(combinations[row,], collapse = "_"))
  )      
}

cross_param_corrs

cv_results_df %>% 
  pivot_wider(names_from = parameter, values_from=estim, id_cols=c(nval)) %>% 
  select(all_of(interesting_params)) %>% 
  GGally::ggpairs(diag = list(continuous = "barDiag", discrete = "barDiag", na = "naDiag"))

# correlation between true and estimated params
cv_results_df %>% 
  group_by(parameter) %>% 
  do(corr_results(.)) %>% 
  arrange(desc(BF)) %>% 
  mutate(BF = format(BF, scientific=T))

# plot corr  
cv_results_df %>% 
  ggplot(aes(estim, true)) +
  geom_point() + 
  geom_smooth(method="lm") +
  facet_wrap(vars(parameter), scales="free")  +
  geom_function(fun = \(x){x}, linetype="dashed")

library(rstanarm)

get_corr_results <- function(param_name){
  temp <- cv_results_df %>% 
    filter(parameter %in% param_name)
  
  lm(true ~ estim, data = temp) %>% 
    summary() %>% 
    coefficients %>% 
    as_tibble %>% 
    # slice(2) %>% 
    magrittr::set_colnames(c("E", "SE", "t", "p"))
}

for (p in c("L", "alpha")){
  print(p)
  print(get_corr_results(p))
}

mod.b <- cv_results_df %>% 
  filter(parameter == "L") %>%
  stan_glm(true ~ estim, data = .)
bayestestR::bayesfactor_parameters(mod.b, null=1)

mod.b <- cv_results_df %>% 
  filter(parameter == "alpha") %>%
  stan_glm(true ~ estim, data = .)
bayestestR::bayesfactor_parameters(mod.b, null=1)

# Reporting quick calc ----------------------------------------------------
tibble(
  true = seq(0, 1, .01)
  # true = 1:100
) %>% 
  mutate(estim = -.209+1.43*true) %>%
  # mutate(estim = -6.12+1.08*true) %>%
  mutate(d = true - estim) %>% 
  arrange(abs(d))
