library(abc)
library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")

library(ggsci)
library(doParallel)
doParallel::registerDoParallel(15)
select <- dplyr::select
source("src/models.R")
source("S3. setup_ABC.R")

## Inference -------------------------------------------------------
# winning hyperparameters
MSE_CV <- readRDS("output/modelling/abc/exp_1/md/cv/MSE.rds")
t <- MSE_CV$tolerance[MSE_CV$mse == min(MSE_CV$mse)]
ss <- MSE_CV$sum_set[MSE_CV$mse == min(MSE_CV$mse)]
sum_set <- if(ss=="small") measure_names_small else measure_names_big

M <- foreach (
  i=1:nrow(obs_matrix),
  .combine="rbind",
  .packages = c("abc", "tibble", "nnet", "magrittr", "glue"),
  .export = c("seq_labels", "experiment")
  ) %dopar% {
  modsel <- postpr(
    target = obs_matrix[i, sum_set], 
    index = model_labels, 
    sumstat = summ_matrix[,sum_set], 
    tol=t, 
    method="mnlogistic", 
    trace = F
  )  
  saveRDS(modsel, file = glue("output/modelling/abc/exp_{experiment}/md/modsel_{seq_labels[i]}.rds"))
  modsel$pred
}

rg_wide <- readRDS(file = glue("{data_path}/rdata/rg_wide.rds"))

posterior <- M %>% 
  as_tibble() %>% 
  mutate(sequence = seq_labels) %>% 
  arrange(sequence) %>% 
  bind_cols(rg_wide %>% arrange(sequence) %>% select(-sequence)) %>% 
  pivot_longer(all_of(model_names), names_to = "model", values_to = "p") %>% 
  mutate(model = factor(model, levels=model_names))

saveRDS(posterior, glue("output/abc_posterior_exp_{experiment}.rds"))

# Prior Predictives ---------------------------------------------------------
fancy_names <- c(
  "R"="Repetitions",
  "A"="Adjacencies",
  "TPC"="Turning Points",
  "D"="Distances",
  "RNG"="RNG",
  "SWLZ_ER"="Entropy Rate",
  "gzip"="gzip Size",
  "lz76"="lz76 Size"
)
HDU <- rg_values %>% 
  filter(high_det_uuid == F) %>% 
  pull(sequence) %>% 
  unique %>% as.character

ref <- obs_matrix %>% 
  as_tibble %>% 
  select(R:rep_gap) %>% 
  select(-S, -TPF) %>% 
  slice(which(!seq_labels %in% HDU)) %>% 
  pivot_longer(everything()) %>% 
  group_by(name) %>% 
  summarise(M = mean(value), SD = sd(value), N = n()) %>% 
  mutate(value = M) %>% 
  mutate(name = factor(fancy_names[name], levels=fancy_names)) %>% 
  mutate(SE = SD / sqrt(N)) %>% 
  mutate(
    lb = M - qnorm(1 - .5 * .05) * SE,
    ub = M + qnorm(1 - .5 * .05) * SE
  )

ref <- ref %>% 
  expand_grid(model = factor(model_names, levels=model_names))

library(ggridges)
plot_df <- summ_matrix %>% 
  as_tibble %>% 
  select(R:TPC) %>% 
  # slice(which(model_labels == "MCREC")) %>% 
  mutate(model = factor(model_labels, levels=model_names)) %>% 
  pivot_longer(c(everything(), -model)) %>% 
  mutate(name = factor(fancy_names[name], levels=fancy_names)) %>% 
  group_by(name, model) %>% 
  filter(value < quantile(value, .975) & value > quantile(value, .025)) 

plot_df %>% 
  # filter(1:n() %% 12345 == 0) %>% 
  ggplot(aes(value)) + 
  ggridges::geom_density_ridges(
    aes(y=Model, fill=Model), 
    stat="binline"
  ) +
  geom_vline(
    data = ref,
    aes(xintercept = M)
  ) +
  # geom_rect(
  #   data = ref,
  #   aes(xmin = lb, xmax = ub),
  #   ymin = 0, ymax = Inf,
  #   alpha = .05
  # ) +
  facet_grid(cols=vars(name), scales="free") + 
  theme_bw(18) + 
  xlab("Value") + 
  scale_y_discrete(limits=rev, expand = c(0, 0)) + 
  theme(
    strip.text = element_text(size = 15, face = "bold"),
    strip.background = element_blank(),
    axis.title.y = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.x = element_text(size = 10)
  ) + 
  scale_fill_manual(values = RColorBrewer::brewer.pal(8, "Set2")[c(6,5,8,1,2,3,4,7)]) + 
  theme(legend.position = "bottom")
ggsave("output/plots/prior_predictives.jpg", height = 6, width = 13)

