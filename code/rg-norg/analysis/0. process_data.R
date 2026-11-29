rm(list=ls())
library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}") 

# Load tables
tableDir <- glue("{data_path}/raw/tables/")
for (tableName in list.files(tableDir)){
  variableName <- str_remove(tableName, ".csv")
  csvPath <- paste(tableDir, tableName, sep="")
  assign(variableName, read_csv(csvPath))
}

# Filter only completed participants
completed_ids <- user_table %>% 
  filter(experimentcompleted) %>% 
  pull(id)

audio_table <- audio_table %>% 
  filter(id %in% completed_ids) %>% 
  arrange(id, ts)

# check agreement
if (experiment == 1){
  accept1 <- read_csv(glue("{data_path}/practice_check/practice_check_1author.csv"))
  accept2 <- read_csv(glue("{data_path}/practice_check/practice_check_2author.csv"))
  
  ratings <- bind_rows(
    accept1 %>% mutate(annotator="A1"),
    accept2 %>% mutate(annotator="A2")  
  ) %>% 
    pivot_wider(names_from = annotator, values_from = accept, id_cols = file)
  
  ratings %>% select(A1:A2) %>% irr::agree() %>% print()
  ratings %>% select(A1:A2) %>% irr::kappa2() %>% print()
  
  ## Accept only those that have at least one acceptance
  accepted_ids <- ratings %>% 
    filter(A1 == 1 | A2 == 1) %>% 
    pull(file) %>% 
    lapply(., \(x){audio_table$id[audio_table$filename == x]}) %>% 
    unlist()
} else if (experiment == 2){
  accept1 <- read_csv(glue("{data_path}/practice_check/practice_check_1author.csv"))
  accept2 <- read_csv(glue("{data_path}/practice_check/practice_check_2author.csv"))
  
  ratings <- bind_rows(
    accept1 %>% select(annotator, audio, sentiment) %>% mutate(audio = str_sub(audio, 25)),
    accept2 %>% select(annotator, audio, sentiment) %>% mutate(audio = str_sub(audio, 26))
  ) %>%
    mutate(audio = str_replace(audio, ".mp3", ".wav")) %>%
    mutate(annotator = ifelse(annotator == 1, "A1", "A2")) %>%
    pivot_wider(names_from = annotator, values_from = sentiment) %>% 
    mutate(across(A1:A2, \(x){ifelse(x=="Audible", 1, 0)})) %>% 
    rename(file = "audio")

  
  ratings %>% select(A1:A2) %>% irr::agree() %>% print()
  ratings %>% select(A1:A2) %>% irr::kappa2() %>% print()

  accepted_ids <- ratings %>% 
    filter(A1 == 1 | A2 == 1) %>% 
    pull(file) %>% 
    lapply(., \(x){audio_table$id[audio_table$filename == x]}) %>% 
    unlist()
}

# Get demographic info before exclusion -----------------------------------
if (experiment == 2){
  # some participants data lost :( 
  # they did exp but their audios (or some of their audios) not stored 
  audio_ids <- audio_table %>% filter(block == "block2") %>% pull(id)
} else{
  audio_ids <- completed_ids
}

survey_table %>% 
  filter(id %in% completed_ids & id %in% audio_ids) %>% 
  group_by(gender) %>% 
  tally()

survey_table %>% 
  filter(id %in% completed_ids & id %in% audio_ids) %>% 
  summarise(n = n(), mean= mean(age), sd=sd(age))

survey_table %>%
  filter(id %in% completed_ids & id %in% audio_ids) %>% 
  # filter(id %in% rg_wide$uuid) %>%
  mutate(
    country = ifelse(
      country == "England" | country == "UK" | country == "england", 
      "United Kingdom", country
    )
  ) %>% 
  group_by(country) %>% 
  tally %>% 
  # drop_na() %>% 
  mutate(p = n/sum(n))

# keep only accepted ids in other tables ------
accepted_ids <- accepted_ids[accepted_ids %in% audio_ids]

heightlimits_table <- heightlimits_table %>% 
  filter(id %in% accepted_ids) %>% 
  arrange(id, ts)

rbeliefs_table <- rbeliefs_table %>% 
  filter(id %in% accepted_ids) %>% 
  arrange(id, ts)

survey_table <- survey_table %>% 
  filter(id %in% accepted_ids) %>% 
  arrange(id, ts) %>% 
  select(id, age, gender, country)

user_table <- user_table %>% 
  filter(id %in% accepted_ids) %>% 
  arrange(id) %>% 
  select(id, blockorder, targetgender)

dir.create(glue("{data_path}/processing/"), showWarnings = F)

write_csv(heightlimits_table, file = glue("{data_path}/processing/heightlimits_table.csv"))
write_csv(rbeliefs_table, file = glue("{data_path}/processing/rbeliefs_table.csv"))
write_csv(survey_table, file = glue("{data_path}/processing/survey_table.csv"))
write_csv(user_table, file = glue("{data_path}/processing/user_table.csv"))
