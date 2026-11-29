library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")

library(foreach)
source("src/formatting.R")

rg_wide <- read_rds(glue("{data_path}/rdata/rg_wide.rds")) %>% 
  select(uuid:high_det, high_det_uuid, randomFirst, R:Phi_4) %>% 
  select(-S, -TPF) %>% 
  select(-TPC) # doesn't correlate

rg_wide <- rg_wide %>%
  group_by(uuid) %>%
  filter(!is.na(sd(as.numeric(block)))) %>%
  ungroup

rg_wide <- rg_wide %>% 
  mutate(across(R:Phi_4, datawizard::standardise))

RR_condition <- rg_wide %>% 
  filter(condition == "RR")
NR_condition <- rg_wide %>% 
  filter(condition == "NR")

b2 <- NR_condition %>% pull(sequence)
measures <- NR_condition %>% 
  select(R:Phi_4) %>% 
  as.matrix

measures
results_df <- tibble()
for (r in 1:nrow(RR_condition)){
  name <- RR_condition[r,] %>% pull(sequence)
  temp <- RR_condition[r,] %>% 
    select(R:Phi_4) %>% 
    as_vector()
  
  results <- apply(measures, 1, \(r){
    dist(rbind(r, temp))
  })  
  
  results_df <- results_df %>% 
    rbind(
      tibble(
        b1 = name,
        b2 = b2, 
        results=results
      )  
    )
}


binom_results <- function(top, high_det=F, randomSecond=F, results_df=NULL, BF=T, full_results=F){
  hd <- as.character(unique(rg_wide$uuid[rg_wide$high_det_uuid == T]))
  rs <- as.character(unique(rg_wide$uuid[rg_wide$randomFirst == F]))
  
  full_results_df <- results_df %>% 
    separate(b1, into = c("uuid1", "c1"), sep="_") %>% 
    separate(b2, into = c("uuid2", "c2"), sep="_") %>% 
    rowwise() %>% 
    {if (!high_det) {filter(., !uuid1 %in% hd & !uuid2 %in% hd)} else filter(.)} %>%
    {if (randomSecond) {filter(., uuid1 %in% rs & uuid2 %in% rs)} else filter(.)} %>%
    arrange(results) %>% 
    group_by(uuid1) %>%
    filter(results <= nth(results, top)) %>% 
    arrange(uuid1) %>% 
    mutate(pass = uuid1 %in% uuid2) %>% 
    distinct(uuid1, pass) 
  
  if(full_results){
    return(full_results_df)
  }
  
  df <- full_results_df %>% 
    group_by(pass) %>% 
    tally %>% 
    mutate(N = sum(n)) %>% 
    mutate(p = n/N)
  
  
  N <- df$N[1]
  n_pass <- df$n[df$pass == T]
  if (length(n_pass) == 0){
    n_pass <- 0
  }

  k <- binom.test(x = n_pass, n = N, p = top/N)
  if (BF){
    k2 <- BayesFactor::proportionBF(n_pass, N, top/N)
  }
  
  tibble(
    top = top,
    n = n_pass,
    N = N,
    expected = k$null.value,
    observed = k$estimate,
    p = k$p.value,
    BF = ifelse(BF, exp(k2@bayesFactor[["bf"]]), NA)
  )
}

r <- foreach(top=1:5, .combine="rbind") %do% {
  binom_results(top=top, results_df = results_df)
}
r <- r %>% 
  rowwise() %>% 
  mutate(p = format_p(p), BF = format_BF(BF))

# with High Det -----------------------------------------------------------
r2 <- foreach(top=1:5, .combine="rbind") %do% {
  m <- binom_results(top, results_df = results_df, high_det = T)
  R <- binom_results(top, results_df = results_df, high_det = T, full_results = T) %>% 
    filter(uuid1 %in% rg_wide$uuid[rg_wide$high_det_uuid == T]) %>% 
    ungroup %>% 
    summarise(R = sum(pass)) %>% 
    pull(R)
  print(paste("TOP:", top, "RESULT:", as.character(R)))
  m
}
r2 <- r2 %>% 
  rowwise() %>% 
  mutate(p = format_p(p), BF = format_BF(BF))

# randomSecond only -------------------------------------------------------
r3 <- foreach(top=1:5, .combine="rbind") %do% {
  binom_results(top, results_df = results_df, randomSecond = T)
}
r3 <- r3 %>% 
  rowwise() %>% 
  mutate(p = format_p(p), BF = format_BF(BF))

View(r)
View(r2)
View(r3)

# Prior is correct = prob === top_x / total_N

if(F){
  doParallel::registerDoParallel(16)
  RES <- foreach(
    j = 1:500, 
    .packages=c("dplyr", "tidyr", "stringr", "foreach"),
    .combine = "rbind"
  ) %dopar% {
    ref <- matrix(rnorm(7 * 30), ncol=7)
    test <- matrix(rnorm(7 * 30), ncol=7)
    
    distances <- apply(test, 1, \(r){
      apply(ref, 1, \(rr){
        dist(rbind(r, rr))
      })
    })  
    colnames(distances) <- str_c(c(LETTERS, letters)[1:30], "_1")
    rownames(distances) <- str_c(c(LETTERS, letters)[1:30], "_2")
    
    temp <- distances %>% 
      as_tibble(rownames="b1") %>% 
      pivot_longer(c(everything(), -b1), names_to = "b2", values_to = "results")
    
    
    M <- foreach(top=1:29, .combine="rbind") %do% {
      binom_results(top=top, results_df = temp, BF=F)
    }  
    M %>% mutate(j=j)
  }
  
  RES %>% 
    mutate(
      expected = expected + rnorm(n(), sd = .01),
      observed = observed + rnorm(n(), sd = .01)
    ) %>% 
    ggplot(aes(top, observed)) + 
    geom_line(aes(group=j), linewidth=.5, alpha=.3) + 
    geom_line(data=r, linewidth=2, color="blue") +
    geom_line(
      data= tibble(top = 1:29) %>% mutate(observed = top/29), 
      linewidth=2, color="red", linetype="dashed"
    )
  ggsave("plots/top_x_over_n.png")
}
  
