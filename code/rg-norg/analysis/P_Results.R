library(tidyverse)
library(glue)
source("src/utils.R")
source("src/formatting.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")

library(latex2exp)
library(patchwork)
library(ggh4x)



# load models
load(glue("output/descriptives/exp_{experiment}/condition.RData"))

# load prepared data
rg_wide <- read_rds(glue("{data_path}/rdata/rg_wide.rds"))
rg_tpc <- read_rds(glue("{data_path}/rdata/rg_tpc.rds"))
rg_values <- read_rds(glue("{data_path}/rdata/rg_values.rds"))

measure_names <- c(
  'R', 'A', 'TPC', 'D',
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

BF_locations <- list(
  "E1" = list(
    "x" = c(
      1.9, 2, 1.9, 1.9, 1.9,
      1.8,1.8,1.8,1.8,1.7,
      1.8,1.8,1.8,1.8,1.8
    ),
    "y" = c(
      .5, .75, 0.05, 30, .75, 
      1, .6, .3, 0.5, 5,
      -2,-2,-1.5,-1.8,-1.5
    )
  ),
  "E2" = list(
    "x" = c(
      1.9, 2, 1.9, 1.9, 1.9,
      1.8,1.8,1.8,1.8,1.7,
      1.8,1.8,1.8,1.8,1.8
    ),
    "y" = c(
      .23, .75, 0.05, 30, .75, 
      1, .4, .1, 45, 2.5,
      -3,-2.5,-2,-1.6,-1.7
    )
  )
)


# Get bootstrap expectations ----------------------------------------------
expectations <- rg_values %>% 
  group_by(uuid, condition, sequence) %>% 
  summarise(across(boot_R:boot_Phi_7, mean)) %>% 
  group_by(uuid) %>% 
  summarise(across(boot_R:boot_Phi_7, mean)) %>% 
  ungroup %>% 
  summarise(across(boot_R:boot_Phi_7, mean)) %>% 
  pivot_longer(
    everything(), 
    names_to = "measure", 
    values_to = "expectation", names_transform = \(x){str_remove(x, "boot_")}
  ) %>% 
  mutate(measure = fancy_names[measure]) %>% 
  drop_na() %>% 
  mutate(measure = factor(measure, levels = fancy_names)) %>% 
  arrange(measure)

# get_BF + parse --------------------------------------------------------------
bfs <- c()
for (m in measure_names){
  bfs[m] <- exp(eval(parse(text=glue("mod{m}.bf")))$log_BF[2])
}
bfs <- sapply(bfs, format_BF)
bfs[bfs == "1/1"] <- "1"

bfs <- bfs %>% 
  as_tibble(rownames="measure") %>% 
  mutate(measure = fancy_names[measure]) %>% 
  mutate(measure = factor(measure, levels = fancy_names)) %>% 
  mutate(x = BF_locations[[glue("E{experiment}")]]$x) %>% 
  mutate(y = BF_locations[[glue("E{experiment}")]]$y) %>% 
  mutate(value = TeX(str_c("$BF_{10} = ", value, "$"), output = "character"))

# Get data ----------------------------------------------------------------
tpc_values <- rg_tpc %>% 
  group_by(sequence) %>% 
  summarise(TPC = mean(TPC))

high_det <- rg_values %>% 
  distinct(sequence, high_det_uuid) %>% 
  filter(high_det_uuid == T) %>% 
  pull(sequence)

df <- rg_wide %>% 
  rowwise() %>% 
  mutate(TPC = tpc_values$TPC[tpc_values$sequence == sequence]) %>% 
  ungroup %>% 
  pivot_longer(all_of(measure_names), names_to = "measure") %>% 
  mutate(measure = factor(measure, levels = measure_names)) %>% 
  mutate(condition_n = as.numeric(condition) + rnorm(n(), sd=.05)) %>% 
  select(uuid:sequence, randomFirst, measure, value, condition_n)

df <- df %>% 
  mutate(high_det = sequence %in% high_det)

df <- df %>% 
  mutate(measure = factor(fancy_names[measure], levels=fancy_names)) %>% 
  mutate(condition = ifelse(condition == "RR", "Random", "Not-Random")) %>% 
  mutate(high_det2 = high_det & condition == "Not-Random") 

df %>% 
  filter(!(value < -5 & str_detect(measure, "Phi"))) %>% 
  ggplot(aes(condition_n, value)) + 
  geom_hline(
    data=expectations, 
    mapping = aes(yintercept=expectation), 
    linetype="dashed", linewidth=1
  ) + 
  geom_point(
    aes(fill=high_det), 
    alpha=.6, shape=21, color="black", size=2.5, 
    show.legend = F
    ) + 
  geom_line(aes(group=uuid, color=high_det), alpha=.6) + 
  geom_text(
    data=bfs, 
    mapping = aes(x=x-.15, y=y, label=value), 
    parse=T,
    size=4.5
  ) + 
  facet_wrap(vars(measure), scales="free", ncol=5) + 
  scale_x_continuous(
    limits = c(.75, 2.25), 
    minor_breaks = NULL, 
    breaks = c(1, 2), labels = c("CTM", "RG")
  ) + 
  scale_y_continuous(minor_breaks = NULL, expand = expansion(.2, 0)) + 
  theme_bw(18) + 
  xlab("Condition") + 
  ylab("Value") +
  scale_color_brewer(palette = "Set2") +
  scale_fill_brewer(palette = "Set2") +
  guides(color=guide_legend(
    title = "High-Determinism Participant", 
    override.aes = list(linewidth=2, alpha=1)
  )) +
  theme(legend.position = "bottom") + 
  theme(
    axis.title = element_text(face="bold"), 
    strip.background = element_blank(), 
    strip.text = element_text(size=17, face="italic"),
    legend.margin=margin(0,0,0,0),
    legend.box.margin=margin(-10,-10,-5,-10)
  )
ggsave(glue("output/plots/results{experiment}.pdf"), width = 10.5, height=8.6)

df %>% 
  filter(randomFirst == F) %>% 
  ggplot(aes(condition_n, value)) + 
  geom_hline(
    data=expectations,
    mapping = aes(yintercept=expectation),
    linetype="dashed", linewidth=1
  ) +
  geom_point(
    aes(fill=high_det), 
    alpha=.6, shape=21, color="black", size=2.5, 
    show.legend = F
  ) + 
  geom_line(aes(group=uuid, color=high_det), alpha=.6) + 
  # geom_text(
  #   data=bfs, 
  #   mapping = aes(x=x-.15, y=y, label=value), 
  #   parse=T,
  #   size=4.5
  # ) + 
  facet_wrap(vars(measure), scales="free", ncol=5) + 
  scale_x_continuous(
    limits = c(.75, 2.25), 
    minor_breaks = NULL, 
    breaks = c(1, 2), labels = c("CTM", "RG")
  ) + 
  scale_y_continuous(minor_breaks = NULL, expand = expansion(.2, 0)) + 
  theme_bw(18) + 
  xlab("Condition") + 
  ylab("Value") +
  scale_color_brewer(palette = "Set2") +
  scale_fill_brewer(palette = "Set2") +
  guides(color=guide_legend(
    title = "High-Determinism Participant", 
    override.aes = list(linewidth=2, alpha=1)
  )) +
  theme(legend.position = "bottom") + 
  theme(
    axis.title = element_text(face="bold"), 
    strip.background = element_blank(), 
    strip.text = element_text(size=17, face="italic"),
    legend.margin=margin(0,0,0,0),
    legend.box.margin=margin(-10,-10,-5,-10)
  )

ggsave(glue("output/plots/results_RG2nd_exp_{experiment}.pdf"), width = 10.5, height=6)
