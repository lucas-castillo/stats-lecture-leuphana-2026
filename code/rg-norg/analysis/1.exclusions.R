library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")

rg_values <- read_csv(glue("{data_path}/raw/rg_values.csv"))

rg_values <- rg_values %>% 
  mutate(id = substr(id, 1, 6)) %>% 
  mutate(across(id:condition, factor)) %>% 
  mutate(unit = factor(unit)) %>% 
  rename(uuid = "id") %>% 
  mutate(sequence = factor(paste(uuid, condition, sep = "_")))

source("src/RQA.R")

# Exclude sequences based on DET ----------------------------------------------------
DET_scores <- rg_values %>% 
  group_by(sequence, uuid, condition) %>% 
  do(
    data.frame(DET=RQA(.$m_value)$DET, DET_d=RQA(diff(.$m_value))$DET)
  ) %>% 
  select(sequence, uuid, condition, DET, DET_d) %>% 
  ungroup %>% 
  pivot_longer(DET:DET_d, values_to = "DET")


# Statistics of normal sequences compared to excessive ones
(snm <- DET_scores %>% 
    filter(condition == "RR") %>% 
    filter(DET <= .75) %>%
    summarise(M = mean(DET), sd = sd(DET))
)

DET_scores %>% 
  filter(condition == "RR") %>% 
  filter(DET > .75) %>% 
  mutate(Z = (DET - snm[[1]]) / snm[[2]]) %>% 
  arrange(name) %>% 
  distinct(sequence, .keep_all = T) %>% 
  arrange(Z)

# exclude sequences + note if any id has 2 sequences excluded
high_det_sequences <- DET_scores %>% 
  filter(DET > .75) %>% 
  pull(sequence) %>% 
  unique

exclude_sequences <- high_det_sequences[
  which(str_detect(high_det_sequences, "_RR"))
]

### ... which roughly looks like this
rg_values %>% 
  filter(sequence %in% high_det_sequences) %>% 
  group_by(sequence) %>% 
  mutate(idx = 1:n()) %>% 
  ggplot(aes(idx, m_value)) + 
  geom_point() + 
  facet_wrap(vars(sequence), scale="free")

# Exclude sequences if < 50% items ----------------------------------------
short_sequences <- rg_values %>% 
  group_by(sequence) %>% 
  tally %>% 
  filter(n < 150*.5) %>% 
  pull(sequence)

short_sequences[which(!short_sequences %in% exclude_sequences)]

exclude_sequences <- c(
  exclude_sequences,
  rg_values %>% 
    group_by(sequence) %>% 
    tally %>% 
    filter(n < 150*.5) %>% 
    pull(sequence)
)
length(exclude_sequences)
length(exclude_sequences) - length(unique(exclude_sequences))


# Remove impossible values ------------------------------------------------
## create new corrected set of values
rg_values <- rg_values %>% 
  group_by(uuid) %>% 
  mutate(ub = mean(value, na.rm = T) + 4 * sd(value, na.rm=T)) %>%
  mutate(lb = mean(value, na.rm = T) - 4 * sd(value, na.rm=T)) %>% 
  ungroup() %>% 
  mutate(implausible = value > ub | value < lb) %>% 
  mutate(value2 = ifelse(implausible, NA, value)) %>% 
  mutate(m_value2 = ifelse(implausible, NA, m_value))

# see them manually
rg_values %>% 
  filter(implausible) %>% 
  arrange(value)

# What proportion?
rg_values %>% 
  mutate(n = sum(implausible), N = n()) %>%
  group_by(n, N) %>% 
  summarise(mean(implausible) * 100)

## replace original with new and remove utility columns
rg_values <- rg_values %>% 
  mutate(value = value2) %>% 
  mutate(m_value = m_value2) %>% 
  select(-c(ub, lb, value2, m_value2, implausible)) %>% 
  mutate(m_value = ifelse(is.na(value), NA, m_value))


# Replace less used unit --------------------------------------------------
rg_values <- rg_values %>% 
  group_by(sequence) %>% 
  mutate(unit_ratio = mean(unit == "cm")) %>% 
  mutate(seq_unit = ifelse(unit_ratio >= .5, "cm", "f_in"))
# how many weird? 
rg_values %>% 
  distinct(uuid, condition, unit_ratio) %>% 
  group_by(uuid, same=unit_ratio == 0 | unit_ratio == 1) %>%
  tally %>% 
  arrange(n, same) %>% 
  filter(!same)
# how weird?
rg_values %>% 
  distinct(sequence, unit_ratio) %>% 
  filter(unit_ratio != 1 & unit_ratio != 0)

if (experiment == 2){
  # this person does 50/50 each unit which makes their sequence impossible to analyse
  exclude_sequences <- c(
    exclude_sequences, 
    rg_values %>% 
    distinct(sequence, unit_ratio) %>% 
    filter(unit_ratio != 1 & unit_ratio != 0) %>% 
    pull(sequence)
  )
}
exclude_IDs <- exclude_sequences %>% 
  tibble(sequences = .) %>% 
  separate(sequences, into = c("uuid", "condition"), sep = "_") %>% 
  filter(duplicated(uuid)) %>% 
  pull(uuid)
# what's the typical unit?
rg_values %>% 
  ungroup %>% 
  distinct(uuid, seq_unit) %>% 
  group_by(seq_unit) %>% 
  tally
  
rg_values <- rg_values %>% 
  mutate(mm_value = m_value) %>% 
  mutate(
    m_value = 
      ifelse(unit == "cm" & seq_unit == "f_in", round(m_value / 2.54), 
      ifelse(unit == "f_in" & seq_unit == "cm", round(m_value * 2.54), 
      m_value    
    ))
  )

# Nobody uses mostly unit A in one sequence and mostly unit B in the other sequence
rg_values %>% 
  group_by(uuid, condition) %>% 
  distinct(seq_unit) %>% 
  ungroup %>% 
  pivot_wider(names_from = condition, values_from = seq_unit) %>% 
  filter(NR != RR)

# Save excluded due to DET in plot_data -----------------------------------
# save data for pretty plot...

rg_values %>% 
  filter(sequence %in% high_det_sequences) %>%
  # filter(!str_detect(sequence, "5eed3c")) %>% # don't plot bad units person
  group_by(sequence) %>% 
  mutate(idx = 1:n()) %>% 
  write_csv(glue("data/plot_data/high_det_seqs_exp{experiment}.csv"))


# update all tables ----------------------------------------
rg_values <- rg_values %>% 
  mutate(high_det = sequence %in% high_det_sequences) %>% 
  relocate(high_det, .after = sequence) %>% 
  filter(!sequence %in% exclude_sequences)

dir.create(glue("{data_path}/clean"), showWarnings = F)

read_csv(glue("{data_path}/processing/heightlimits_table.csv")) %>% 
  mutate(id = substr(id, 1, 6)) %>% 
  filter(!id %in% exclude_IDs) %>% 
  write_csv(glue("{data_path}/clean/heightlimits_table.csv"))

read_csv(glue("{data_path}/processing/rbeliefs_table.csv")) %>% 
  mutate(id = substr(id, 1, 6)) %>% 
  filter(!id %in% exclude_IDs) %>% 
  write_csv(glue("{data_path}/clean/rbeliefs_table.csv"))

read_csv(glue("{data_path}/processing/survey_table.csv")) %>% 
  mutate(id = substr(id, 1, 6)) %>% 
  filter(!id %in% exclude_IDs) %>% 
  write_csv(glue("{data_path}/clean/survey_table.csv"))

read_csv(glue("{data_path}/processing/user_table.csv")) %>% 
  mutate(id = substr(id, 1, 6)) %>% 
  filter(!id %in% exclude_IDs) %>% 
  write_csv(glue("{data_path}/clean/user_table.csv"))

# Save --------------------------------------------------------------------

# save this last table
rg_values %>% 
  write_csv(glue("{data_path}/clean/rg_values.csv"))

# check random allocation final balance ------
read_csv(glue("{data_path}/clean/user_table.csv")) %>% 
  group_by(blockorder, targetgender) %>% 
  tally() %>% 
  knitr::kable()
