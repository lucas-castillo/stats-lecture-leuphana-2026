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
foreach(
  i=1:nrow(cv_options), .packages = c("abc", "glue"), .export="experiment"
) %dopar% {
  tol <- cv_options[[i, "tolerance"]]
  sum_set <- cv_options[[i, "summary_set"]]
  sum_names <- if (sum_set == "small") measure_names_small else measure_names_big
  
  CVRES <- cv4postpr(
    index = model_labels, 
    sumstat = summ_matrix[1:nrow(summ_matrix), sum_names], 
    tol=tol, 
    method="mnlogistic", 
    trace = F,
    nval = 250 # old number 500 is just too slow with more measures
  )
  CVRES[["sum_set"]] <- sum_set
  saveRDS(CVRES, file = glue("output/modelling/abc/exp_{experiment}/md/cv/cv_results_{i}.rds"))
}

# Merge CV ----------------------------------------------------------------
CV_RESULTS <- list()
for (i in 1:nrow(cv_options)){
  CV_RESULTS[[i]] <- readRDS(file = glue("output/modelling/abc/exp_{experiment}/md/cv/cv_results_{i}.rds"))
}
saveRDS(CV_RESULTS, file = glue("output/modelling/abc/exp_{experiment}/md/cv/cv_results.rds"))
# Evaluate CV -------------------------------------------------------------
CV_RESULTS <- readRDS(file = glue("output/modelling/abc/exp_{experiment}/md/cv/cv_results.rds"))

cv_results_df <- tibble()
for (i in 1:length(CV_RESULTS)){
  model_probs <- CV_RESULTS[[i]]$model.probs[[1]] %>% 
    as_tibble(rownames="true_model") %>% 
    group_by(true_model) %>% 
    mutate(nval = 1:n()) %>% 
    pivot_longer(
      c(everything(), -true_model, -nval),
      names_to = "estim", values_to = "p"
    ) %>% 
    mutate(
      tolerance = cv_options[[i, "tolerance"]],
      sum_set = cv_options[[i, "summary_set"]]
    ) %>% 
    select(tolerance, sum_set, true_model, nval, estim, p)
  cv_results_df <- cv_results_df %>% 
    bind_rows(model_probs)
}

cv_results_df <- cv_results_df %>% 
  mutate(across(c(true_model, estim), \(x){factor(x, levels=model_names)}))


## Which tolerance minimizes MSE?
(
  MSE <- cv_results_df %>% 
    filter(true_model == estim) %>%
    mutate(err = 1 - p) %>%
    group_by(tolerance, sum_set) %>% 
    summarise(mse=mean(err ** 2), err = mean(err)) %>% 
    arrange(mse)
)

saveRDS(MSE, file = glue("output/modelling/abc/exp_{experiment}/md/cv/MSE.rds"))

MSE %>% 
  ggplot(aes(tolerance, mse, color=sum_set)) + 
  geom_line()

source("src/formatting.R")
## Plot confusion matrix 
cm_df <- cv_results_df %>% 
  mutate(across(c(true_model, estim), \(x){factor(x, levels=model_names)})) %>% 
  group_by(across(c(tolerance:true_model, estim))) %>% 
  summarise(p2 = mean(p)) %>% 
  filter(tolerance == MSE$tolerance[MSE$mse == min(MSE$mse)]) %>%
  filter(sum_set == MSE$sum_set[MSE$mse == min(MSE$mse)]) %>%
  mutate(plabel = sapply(p2, format_p)) 

if (experiment == 1){
  write_csv(cm_df, "data/plot_data/confusion_matrix.csv")
}



cm_df %>% 
  rename("TM" = true_model, "E" = estim) %>% 
  ungroup %>% 
  mutate(id = 1:n()) %>% 
  pivot_longer(TM:E, names_to = "type", values_to = "name") %>% 
  ungroup %>% 
  nest(.by=name) %>% 
  bind_cols(model_features %>% select(-model_name)) %>% 
  unnest(data) %>% 
  group_by(id, tolerance, sum_set, p2, plabel) %>% 
  mutate(across(c(replicas, gradients, autoc_proposals), \(x){mean(x) == .5})) %>% 
  filter(type == "TM") %>% 
  mutate(how_away = replicas + gradients + autoc_proposals) %>% 
  group_by(tolerance, sum_set, how_away) %>% 
  summarise(p2 = sum(p2) / 8) %>% 
  mutate(cumsum(p2))


## bias towards complexity?
cm_df <- cm_df %>% 
  ungroup %>% 
  nest_by(true_model) %>% 
  mutate(
    true_replicas = model_features$replicas[model_features$model_name == true_model],
    true_gradients = model_features$gradients[model_features$model_name == true_model],
    true_autoc = model_features$autoc_proposals[model_features$model_name == true_model],
  ) %>% 
  unnest(data) %>% 
  ungroup %>% 
  nest_by(estim) %>% 
  mutate(
    estim_replicas = model_features$replicas[model_features$model_name == estim],
    estim_gradients = model_features$gradients[model_features$model_name == estim],
    estim_autoc = model_features$autoc_proposals[model_features$model_name == estim],
  ) %>% 
  unnest(data) %>% 
  ungroup

complexity_df <- cm_df %>% 
  mutate(
    n_true_features = true_replicas + true_gradients + true_autoc,
    n_estim_features = estim_replicas + estim_gradients + estim_autoc,
  ) %>% 
  select(estim, true_model, p2, n_true_features, n_estim_features) %>% 
  group_by(true_model, n_true_features, n_estim_features) %>% 
  summarise(p = sum(p2)) %>% 
  mutate(
    complexity = ifelse(n_estim_features > n_true_features, "complex", 
                 ifelse(n_estim_features == n_true_features, "equal", "simple"))
  ) %>% 
  group_by(true_model, n_true_features, complexity) %>% 
  summarise(p = sum(p)) %>% 
  filter(complexity != "equal") %>% 
  mutate(complexity = factor(complexity))

contrasts(complexity_df$complexity) <- c(1, -1)

model <- lm(p ~ complexity, complexity_df)
summary(model)
eta2_to_d(effectsize::eta_squared(model)$Eta2)

library(rstanarm)
mod.b <- stan_glm(p ~ complexity, data = complexity_df)
bayestestR::bayesfactor_parameters(mod.b)

