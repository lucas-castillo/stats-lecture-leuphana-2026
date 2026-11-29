library(tidyverse)
library(glue)
source("src/utils.R")
source("src/formatting.R")
experiment <- 1 # switch to 2 if needed
measure_names <- c(
  'R', 'A', 'TPC', 'D', 'S',
  'RNG', 'SWLZ_ER', 'gzip', 'lz76',
  'rep_gap', str_c("Phi_", 2:7)
)
logit_measures <- c("R", "A", "TPC")
wide_measures <- c('RNG', 'SWLZ_ER', 'gzip', 'lz76', 'rep_gap', str_c("Phi_", 2:7))

fancy_names <- c(
  "R"="Repetitions",
  "A"="Adjacencies",
  "TPC"="Turn. Points",
  "D"="Distances",
  # "S"="Shape",
  "RNG"="RNG",
  "SWLZ_ER"="Entropy Rate",
  "gzip"="gzip Size",
  "lz76"="lz76 Size",
  "rep_gap"="Rep. Gap",
  "Phi_2"="Phi 2",
  "Phi_3"="Phi 3",
  "Phi_4"="Phi 4",
  "Phi_5"="Phi 5",
  "Phi_6"="Phi 6",
  "Phi_7"="Phi 7"
)

# High Det UUID Condition -------------------------------------------------
load(paste("output/descriptives/exp_", experiment, "/high_det_uuid_condition.RData", sep=""))



print_results <- function(m, expectations=F, lmer=T, between=F, skip_logit=F){
  f_model <- glue("mod{m}")
  bf <- glue("mod{m}.bf")
  is_logit <- m %in% logit_measures &!skip_logit
  # ES_table <- effect_size(get(f_model), lmer)  
  if (expectations | !is_logit){
    cnames <- c("beta", "SE", "df", "t", "p")
  } else {
    cnames <- c("beta", "SE", "Z", "p")
  }
  
  if (!lmer & !is_logit){
    df <- summary(get(f_model))$df[{if (between) 1 else 2}]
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
      magrittr::set_colnames(cnames)  %>% 
      as_tibble
  }
  
  b_table <- get(bf)$log_BF %>% 
    exp %>% 
    data.frame(bf = .)
  
  b_table <- b_table %>% 
    rowwise %>% 
    mutate(bf = format_BF(bf))
  
  f_table <- f_table %>% 
    rowwise() %>% 
    mutate(p = format_p(p))
  
  std_coef <- stdCoef.merMod(get(f_model))
  f_table$beta <- std_coef$stdcoef
  f_table$SE <- std_coef$stdse
  
  cbind(
    f_table,
    # ES_table,
    b_table
  ) %>% 
    mutate(across(where(is.numeric), \(x){round(x, 3)})) %>% 
    mutate(measure = m) %>% 
    relocate(measure, .before=everything()) %>% 
    mutate(across(c(everything(), -measure), \(x){str_c("$", x, "$")}))
}

rbind(
  print_results("R"),
  print_results("A"),
  print_results("TPC")
) %>% 
  mutate(test = rep(c("Intercept", "Condition", "High Det.", "Interaction"), 3)) %>% 
  filter(test != "Intercept") %>% 
  mutate(test = sapply(test, \(x){str_c("\\textit{", x, "}")})) %>% 
  relocate(test, .after=measure) %>% 
  rowwise() %>% 
  mutate(measure = fancy_names[measure]) %>% 
  knitr::kable(format="latex", escape = F, linesep = "", table.envir = "table") %>% 
  write(file = "clipboard")

rbind(
  print_results("D"),
  print_results("RNG"),
  print_results("SWLZ_ER"),
  print_results("gzip"),
  print_results("lz76"),
  print_results("rep_gap"),
  print_results("Phi_2"),
  print_results("Phi_3"),
  print_results("Phi_4"),
  print_results("Phi_5"),
  print_results("Phi_6"),
  print_results("Phi_7")
) %>% 
  mutate(test = rep(c("Intercept", "Condition", "High Det.", "Interaction"), 12)) %>% 
  filter(test != "Intercept") %>% 
  mutate(test = sapply(test, \(x){str_c("\\textit{", x, "}")})) %>% 
  relocate(test, .after=measure) %>% 
  rowwise() %>% 
  mutate(measure = fancy_names[measure]) %>% 
  relocate(t, .before=df) %>% 
  knitr::kable(format="latex", escape = F, linesep = "") %>% 
  write(file = "clipboard")


# 2nd RG only -------------------------------------------------------------
load(paste("output/descriptives/exp_", experiment, "/condition_random_second_only.RData", sep=""))

rbind(
  {if (experiment == 1) print_results("R") else tibble()},
  print_results("A"),
  print_results("TPC")
) %>% 
  mutate(test = rep(c("Intercept", "Condition"), {if (experiment == 1) 3 else 2})) %>% 
  filter(test == "Condition") %>% 
  mutate(test = sapply(test, \(x){str_c("\\textit{", x, "}")})) %>% 
  relocate(test, .after=measure) %>% 
  rowwise() %>% 
  select(-test) %>%
  mutate(measure = fancy_names[measure]) %>% 
  knitr::kable(format="latex", escape = F, linesep = "", table.envir = "table")

rbind(
  {if (experiment == 2) print_results("R", skip_logit = T) else tibble()},
  print_results("D"),
  print_results("RNG"),
  print_results("SWLZ_ER"),
  print_results("gzip"),
  print_results("lz76"),
  print_results("rep_gap"),
  print_results("Phi_2"),
  print_results("Phi_3"),
  print_results("Phi_4"),
  print_results("Phi_5"),
  print_results("Phi_6"),
  print_results("Phi_7")
) %>% 
  mutate(test = rep(c("Intercept", "Condition"), {if (experiment == 2) 13 else 12})) %>% 
  filter(test == "Condition") %>% 
  mutate(test = sapply(test, \(x){str_c("\\textit{", x, "}")})) %>% 
  relocate(test, .after=measure) %>% 
  rowwise() %>% 
  select(-test) %>%
  mutate(measure = fancy_names[measure]) %>% 
  knitr::kable(format="latex", escape = F, linesep = "", table.envir = "table")

