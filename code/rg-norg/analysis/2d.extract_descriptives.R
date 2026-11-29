library(tidyverse)
library(glue)
library(lmerTest)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")

measure_names <- c(
  'R', 'A', 'TPC', 'D',
  'RNG', 'SWLZ_ER', 'gzip', 'lz76',
  'rep_gap', str_c("Phi_", 2:7)
)
logit_measures <- c("R", "A", "TPC")
wide_measures <- c('RNG', 'SWLZ_ER', 'gzip', 'lz76', 'rep_gap', str_c("Phi_", 2:7))



print_results <- function(m, expectations=F, lmer=T, between=F, ES=T){
  f_model <- glue("mod{m}")
  bf <- glue("mod{m}.bf")
  singular_R <- c("intercept", "intercept_rscore", "condition_random_first_only", "condition_random_second_only")
  
  is_logit <- m %in% logit_measures & !(m == "R" & experiment == 2 & (analysis %in% singular_R))
  
  if (expectations | !is_logit){
    cnames <- c("beta", "SE", "df", "t", "p")
  } else {
    cnames <- c("beta", "SE", "Z", "p")
  }
  
  if (!lmer & !is_logit){
    if (between) df <- summary(get(f_model))$df[1] else df <- summary(get(f_model))$df[2] 
    
    f_table <- get(f_model) %>% 
      summary %>% 
      coefficients %>% 
      round(5) %>% 
      as_tibble() %>% 
      mutate(df = df) %>% 
      relocate(df, .before=`t value`) %>% 
      magrittr::set_colnames(cnames)  
  } else {
    f_table <- get(f_model) %>% 
      summary %>% 
      coefficients %>% 
      round(5) %>% 
      magrittr::set_colnames(cnames)  
  }
  
  b_table <- get(bf)$log_BF %>% 
    effectsize::interpret_bf(log=T, include_value = T) %>% 
    data.frame(bf = .)
  if (ES){
    ES_table <- effect_size(get(f_model), lmer)
    return(
      cbind(
        f_table,
        ES_table,
        b_table
      ) %>% 
        knitr::kable()
    )
  } else{
    return(
      cbind(
        f_table,
        b_table
      ) %>% 
        knitr::kable()
    )
  }
}
path <- glue("output/descriptives/exp_{experiment}")
dir.create(glue("{path}/results"), showWarnings = F)


analyses <- str_remove(list.files(path)[str_detect(list.files(path), ".RData")], ".RData")

for (analysis in analyses){
  # load results
  lf <- load(glue("{path}/{analysis}.RData"))
  # create file
  write("", glue("{path}/results/{analysis}.txt"), append = F)
  for (m in measure_names){
    print(analysis)
    print(m)
    write(glue("## {m} --------------"), glue("{path}/results/{analysis}.txt"), append = T)
    write(
      x = print_results(
        m, 
        expectations = analysis=="expectations", 
        lmer = str_detect(class(get(glue("mod{m}"))), "merMod"),
        between = analysis == "condition_between_only",
        ES = analysis != "intercept"
      ), 
      file = glue("{path}/results/{analysis}.txt"), 
      append = T
    )
    write("\n", glue("{path}/results/{analysis}.txt"), append = T)  
  }
  if (analysis == first(analyses)){
    data <- modR.b$data
    write("**Block**\n", glue("{path}/results/contrasts.txt"), append = F)
    write(knitr::kable(contrasts(data$block)), glue("{path}/results/contrasts.txt"), append = T)
    write("\n**Random First**\n", glue("{path}/results/contrasts.txt"), append = T)
    write(knitr::kable(contrasts(data$randomFirst)), glue("{path}/results/contrasts.txt"), append = T)
    write("\n**Condition**\n", glue("{path}/results/contrasts.txt"), append = T)
    write(knitr::kable(contrasts(data$condition)), glue("{path}/results/contrasts.txt"), append = T)
    write("\n", glue("{path}/results/contrasts.txt"), append = T)
  }
  rm(list=lf)
}
