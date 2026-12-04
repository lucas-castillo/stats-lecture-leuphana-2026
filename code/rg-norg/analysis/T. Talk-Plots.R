library(tidyverse)
library(ggslayer) # lucas-castillo/ggslayer
source("src/get_1D_summaries.R")
# source("0. process_data.R")
# source("1.exclusions.R")
# source("2a.prepare_descriptive_analyses.R")
dir.create("talk_plots")
myTheme <- function(size=20){
  theme_minimal(size) + 
    theme(
      panel.background = element_rect(fill = "#f4f1ea"), 
      plot.background = element_rect(fill = "#f4f1ea"), 
      panel.grid = element_blank()
    )
}
cat.colours <- c( "#2a76dd","#d2652a","#178f77","#a97e10","#c96a9a","#4f8f2f","#7656c9","#c8453f")
div.colours <- c("#1d58a8","#86aee9","#d9d3c7","#e8a37c","#a84e1e")

p.rep <- 1 - pbinom(q = 0, size = 10, prob = .1)

tibble(x = 0:17) %>% 
  rowwise() %>% 
  mutate(d = dbinom(x, size = 17, prob = p.rep)) %>% 
  ungroup %>% 
  mutate(D = cumsum(d)) %>% 
  mutate(sig = D < .05) %>% 
  ggplot(aes(x, d)) + 
  geom_col(aes(fill = sig)) + 
  scale_fill_manual(values = cat.colours[2:1]) + 
  scale_x_continuous(breaks=0:17, expand = c(0, .5)) + 
  ylab("p") + xlab("N attendees with at least one repetition") +
  myTheme() + 
  theme(legend.position = "none") + 
  annotate(
    geom = "text", 
    label = "N = 17, prob = .65",
    x = 3, y = .15
  )

ggslay(folder = "talk_plots/binomial")

tibble(x = 0:17) %>% 
  rowwise() %>% 
  mutate(d = dbinom(x, size = 17, prob = p.rep)) %>% 
  ungroup %>% 
  mutate(D = cumsum(d)) %>% 
  mutate(sig = D < .05) %>% 
  ggplot(aes(x, d)) + 
  geom_col(aes(fill = sig)) + 
  scale_fill_manual(values = cat.colours[rep(2, 2)]) + 
  scale_x_continuous(breaks=0:17) + 
  ylab("p") + xlab("N attendees with at least one repetition") +
  myTheme() + 
  theme(legend.position = "none") 

ggsave("talk_plots/binomial/1b.png")

tibble(x = 0:17) %>% 
  rowwise() %>% 
  mutate(d = dbinom(x, size = 17, prob = p.rep)) %>% 
  ungroup %>% 
  mutate(D = cumsum(d)) %>% 
  mutate(sig = D < .05) %>% 
  ggplot(aes(x, d)) + 
  geom_col(aes(fill = sig)) + 
  scale_fill_manual(values = cat.colours[2:1]) + 
  scale_x_continuous(breaks=0:17) + 
  ylab("p") + xlab("N attendees with at least one repetition") +
  myTheme() + 
  theme(legend.position = "none") + 
  annotate(
    geom = "text", 
    label = "N = 17, prob = .65",
    x = 3, y = .15
  )

expand_grid(
  N=10:17,
  k = 0:17
) %>% 
  filter(k <= N) %>% 
  rowwise() %>% 
  mutate(
    p = pbinom(k, N, p.rep)
  ) %>% 
  mutate(pl = ifelse(p < .05, "sig", "")) %>% 
  ggplot(aes(k, N, fill=p)) + 
  geom_tile(colour = "black") + 
  scale_fill_gradient2(
    midpoint = .05, 
    low = div.colours[5], mid = div.colours[3], high = div.colours[1]
  ) +
  geom_text(aes(label = pl)) + 
  scale_x_continuous(breaks = 0:17, expand = c(0, 0)) +
  scale_y_continuous(breaks = 10:17, expand = c(0, 0)) +
  xlab("Attendees with 1 or more repetitions") + 
  ylab("Total Number of Attendees") + 
  myTheme()



ggslayer::ggslay(folder = "talk_plots/siggrid")

set.seed(2)
v <- sample(0:9, 11, replace=T)

base_plot <- tibble(x = 1:11, v) %>% 
  mutate(
    rep = c(F, diff(v) == 0),
    adj = c(F, abs(diff(v)) == 1),
    tp = c(F, F, F, T, F, T, T, F, T, F, F)
  ) %>% 
  ggplot(aes(x, v)) + 
  geom_line() +
  scale_y_continuous(breaks = 0:9) +
  myTheme(40)
dir.create("talk_plots/measures")
base_plot + 
  geom_point(
    shape = 21, 
    fill = "#f4f1ea", 
    size = 15)
ggsave("talk_plots/measures/1.png")
base_plot + 
  geom_point(
    aes(fill = rep),
    shape = 21, 
    size = 15) + 
  scale_fill_manual(values = c("#f4f1ea", cat.colours[1])) +
  theme(legend.position = "none")
ggsave("talk_plots/measures/2.png")
base_plot + 
  geom_point(
    aes(fill = adj),
    shape = 21, 
    size = 15) + 
  scale_fill_manual(values = c("#f4f1ea", cat.colours[2])) +
  theme(legend.position = "none")
ggsave("talk_plots/measures/3.png")
base_plot + 
  geom_point(
    aes(fill = tp),
    shape = 21, 
    size = 15) + 
  scale_fill_manual(values = c("#f4f1ea", cat.colours[3])) +
  theme(legend.position = "none")
ggsave("talk_plots/measures/4.png")
base_plot + 
  geom_line(colour = cat.colours[4], linewidth=2) + 
  geom_point(
    shape = 21, 
    fill = "#f4f1ea", 
    size = 15) 
ggsave("talk_plots/measures/5.png")


# Descriptive -------------------------------------------------------------
rg_wide <- read_rds("data/exp_1/rdata/rg_wide.rds")
rg_wide <- rg_wide %>% select(
  uuid:high_det, randomFirst, high_det_uuid,
  boot_R, boot_A, boot_TPF, boot_D,
  R, A, TPF, D
) %>% 
  filter(high_det == "FALSE")

fancy_names <- c(
  "R"="Repetitions",
  "A"="Adjacencies",
  "TPF"="Turning Points",
  "D"="Distances"
)

rg_wide.fancy <- rg_wide %>% 
  pivot_longer(R:D) %>% 
  mutate(name = factor(fancy_names[name], levels=fancy_names))

descr <- rg_wide.fancy %>% group_by(name) %>% 
  summarise(across(value, c("mean"=mean, "sd"=sd), .names = "{.fn}"))

exp <- rg_wide %>% 
  pivot_longer(boot_R:boot_D) %>% 
  mutate(name = str_remove(name, "boot_")) %>% 
  group_by(name) %>% 
  summarise(mean = mean(value))

rg_wide %>% 
  pivot_longer(R:D) %>% 
  mutate(name = factor(fancy_names[name], levels=fancy_names)) %>%  
  ggplot(aes(value)) + 
  geom_histogram(aes(fill=name)) + 
  facet_wrap(vars(name), scales="free") + 
  scale_fill_manual(values = cat.colours, guide = "none") + 
  xlab("Value") +
  myTheme() + 
  theme(axis.title.y = element_blank())

ggsave("talk_plots/descriptives/1.png", width = 18, height=8)


rg_wide %>% 
  pivot_longer(R:D) %>% 
  mutate(name = factor(fancy_names[name], levels=fancy_names)) %>%  
  ggplot(aes(value)) + 
  geom_histogram(aes(fill=name)) + 
  facet_wrap(vars(name), scales="free") + 
  scale_fill_manual(values = cat.colours, guide = "none") + 
  xlab("Value") +
  myTheme() + 
  theme(axis.title.y = element_blank()) + 
  geom_vline(
    data = descr,
    aes(xintercept = mean)
  ) + 
  scale_color_manual(values = cat.colours, guide = "none")

ggsave("talk_plots/descriptives/2.png", width = 18, height=8)

rg_wide %>% 
  pivot_longer(R:D) %>% 
  mutate(name = factor(fancy_names[name], levels=fancy_names)) %>%  
  ggplot(aes(value)) + 
  geom_histogram(aes(fill=name)) + 
  facet_wrap(vars(name), scales="free") + 
  scale_fill_manual(values = cat.colours, guide = "none") + 
  xlab("Value") +
  myTheme() + 
  theme(axis.title.y = element_blank()) + 
  geom_vline(
    data = descr,
    aes(xintercept = mean)
  ) + 
  geom_vline(
    data = exp %>%   mutate(name = factor(fancy_names[name], levels=fancy_names)),
    aes(xintercept = mean), linetype = "dashed"
  ) + 
  scale_color_manual(values = cat.colours, guide = "none")

ggsave("talk_plots/descriptives/3.png", width = 18, height=8)

descr %>% 
  mutate(across(mean:sd, \(x){round(x, 2)})) %>% 
  knitr::kable(format="markdown")



descr %>% 
  mutate(
    expected = c(.04, .08, .63, 13.9),
    df = 65,
    t = c(
      t.test(rg_wide$R, mu = exp$mean[exp$name == "R"])$statistic,
      t.test(rg_wide$A, mu = exp$mean[exp$name == "A"])$statistic,
      t.test(rg_wide$TPF, mu = exp$mean[exp$name == "TPF"])$statistic,
      t.test(rg_wide$D, mu = exp$mean[exp$name == "D"])$statistic
    ),
    p = c(
      t.test(rg_wide$R, mu = exp$mean[exp$name == "R"])$p.value,
      t.test(rg_wide$A, mu = exp$mean[exp$name == "A"])$p.value,
      t.test(rg_wide$TPF, mu = exp$mean[exp$name == "TPF"])$p.value,
      t.test(rg_wide$D, mu = exp$mean[exp$name == "D"])$p.value
    )
  ) %>% 
  mutate(across(mean:p, \(x){round(x, 2)})) %>% 
  mutate(p = ifelse(p==0, "p < .001", p)) %>% 
  knitr::kable(format = "markdown")





