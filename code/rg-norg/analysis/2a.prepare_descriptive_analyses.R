library(tidyverse)
library(glue)
set.seed(35183218)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")

library(foreach)
library(doParallel)
registerDoParallel(detectCores())  # use multicore, set to the number of our cores
source("src/get_1D_summaries.R")
n_bootstrap <- 1e4

dir.create(glue("{data_path}/rdata/processing/"), showWarnings = F, recursive = T)
rg_values <- read_csv(glue("{data_path}/clean/rg_values.csv"))

# Bootstrap Expectation ---------------------------------------------------
new_rg_values <- tibble()
for (s in unique(rg_values$sequence)){
  print(paste(
    which(unique(rg_values$sequence) == s), 
    "/", 
    length(unique(rg_values$sequence)), 
    sep=""
  ))
  
  
  temp <- rg_values[rg_values$sequence == s, ]
  M <- foreach(i=1:n_bootstrap, .combine = "rbind", .packages = "randMeasures") %dopar% {
    all_measures(sample(temp$m_value))
  }
    
  M <- M %>% 
    summarise(across(everything(), mean)) %>% 
    magrittr::set_colnames(str_c("boot_", colnames(M)))
  
  new_rg_values <- temp %>% 
    nest() %>% 
    bind_cols(
      M     
    ) %>% 
    unnest(data) %>% 
    rbind(new_rg_values)
}
rg_values <- new_rg_values
rm(new_rg_values)
# save because bootstrapping takes time..
saveRDS(rg_values, file = glue("{data_path}/rdata/processing/rg_values.rds"))
# Add actual values -------------------------------------------------------
rg_values <- readRDS(file = glue("{data_path}/rdata/processing/rg_values.rds"))
sequences <- unique(rg_values$sequence)
full_measures <- tibble()
tpc_measures <- tibble()
other_measures <- tibble()

for (sequence in sequences){
  print(paste(
    which(sequence == sequences), 
    "/", 
    length(sequences), 
    sep=""
  ))
  temp <- rg_values[rg_values$sequence == sequence,]
  
  seq <- temp$m_value
  measure_values <- all_measures_full(seq)
  full_measures <- rbind(full_measures, measure_values[[1]])
  
  uuid <- temp$uuid[1]
  condition <- temp$condition[1]
  block <- temp$block[1]
  target_gender <- temp$target_gender[1]
  high_det <- temp$high_det[1]
  
  boot_TPC <- temp$boot_TPC[1]
  
  tpc_measures <- rbind(
    tpc_measures,
    tibble(uuid, condition, target_gender, block, sequence, high_det, boot_TPC, measure_values[[2]])
  )
    
  other_measures <- rbind(
    other_measures,
    tibble(
      uuid, condition, block, sequence,
      temp %>% select(boot_RNG:boot_Phi_7) %>% filter(1:n() == 1), # Bootstrap
      measure_values[[3]], measure_values[[4]]
    )
  )
}

rg_values <- bind_cols(rg_values, full_measures)
rg_tpc <- tpc_measures
tpc_values <- rg_tpc %>% 
  group_by(sequence) %>% 
  summarise(TPC = mean(TPC))

rg_wide <- rg_values %>% 
  group_by(across(c(uuid:condition, sequence, high_det))) %>% 
  summarise(across(boot_R:S, \(x){mean(x, na.rm=T)})) %>% 
  ungroup %>% 
  arrange(as.character(sequence)) %>% 
  bind_cols(
    other_measures %>% 
      arrange(as.character(sequence)) %>% 
      rename(sequence2 = "sequence") %>% 
      select(sequence2, RNG:Phi_7)
  ) %>% 
  rowwise() %>% 
  mutate(TPC = tpc_values$TPC[tpc_values$sequence == sequence]) %>% 
  relocate(TPC, .after=A) %>% 
  ungroup

if(all(rg_wide$sequence == rg_wide$sequence2)){
  rg_wide <- rg_wide %>% select(-sequence2)
} else{
  stop("Sequences do not match!")
}

# Add randomFirst column --------------------------------------------------
which_first <- rg_wide %>% 
  distinct(uuid, .keep_all = T) %>% 
  select(uuid, block, condition) %>% 
  mutate(randomFirst = 
           (condition == "RR" & block == 1) | 
           (condition == "NR" & block == 2) 
  )

rg_wide <- rg_wide %>% 
  mutate(randomFirst = sapply(uuid, \(x){which_first$randomFirst[which_first$uuid == x][1]}))

rg_tpc <- rg_tpc %>% 
  mutate(randomFirst = sapply(uuid, \(x){which_first$randomFirst[which_first$uuid == x][1]}))

rg_values <- rg_values %>% 
  mutate(randomFirst = sapply(uuid, \(x){which_first$randomFirst[which_first$uuid == x][1]}))

# Add high_det_uuid column ------------------------------------------------
rg_values <- rg_values %>% 
  group_by(uuid) %>% 
  mutate(high_det_uuid = any(high_det)) %>% 
  ungroup
rg_tpc <- rg_tpc %>% 
  group_by(uuid) %>% 
  mutate(high_det_uuid = any(high_det)) %>% 
  ungroup
rg_wide <- rg_wide %>% 
  group_by(uuid) %>% 
  mutate(high_det_uuid = any(high_det)) %>% 
  ungroup

# Set factors, contrasts --------------------------------------------------
rg_wide <- rg_wide %>% 
  mutate(across(c(uuid:sequence, randomFirst, high_det, high_det_uuid), factor))
rg_tpc <- rg_tpc %>% 
  mutate(across(c(uuid:sequence, randomFirst, high_det, high_det_uuid), factor))
rg_values <- rg_values %>% 
  mutate(across(c(uuid:condition, sequence, randomFirst, high_det, high_det_uuid), factor))

# block 1, 2; contrasts -1, 1
contrasts(rg_wide$block) <- -contr.sum(2)
contrasts(rg_tpc$block) <- -contr.sum(2)
contrasts(rg_values$block) <- -contr.sum(2)

# male, female; contrasts -1, 1
contrasts(rg_wide$target_gender) <- contr.sum(2)
contrasts(rg_tpc$target_gender) <- contr.sum(2)
contrasts(rg_values$target_gender) <- contr.sum(2)

# NR, RR; -1, 1
contrasts(rg_wide$condition) <- -contr.sum(2)
contrasts(rg_tpc$condition) <- -contr.sum(2)
contrasts(rg_values$condition) <- -contr.sum(2)

# False, True; -1, 1
contrasts(rg_wide$randomFirst) <- -contr.sum(2)
contrasts(rg_tpc$randomFirst) <- -contr.sum(2)
contrasts(rg_values$randomFirst) <- -contr.sum(2)

# False, True; 0, 1
contrasts(rg_wide$high_det) <- contr.treatment(2)
contrasts(rg_tpc$high_det) <- contr.treatment(2)
contrasts(rg_values$high_det) <- contr.treatment(2)

# False, True; 0, 1
contrasts(rg_wide$high_det_uuid) <- contr.treatment(2)
contrasts(rg_tpc$high_det_uuid) <- contr.treatment(2)
contrasts(rg_values$high_det_uuid) <- contr.treatment(2)


# Save --------------------------------------------------------------------
write_rds(rg_wide, glue("{data_path}/rdata/rg_wide.rds"))
write_rds(rg_tpc, glue("{data_path}/rdata/rg_tpc.rds"))
write_rds(rg_values, glue("{data_path}/rdata/rg_values.rds"))
