library(tidyverse)
library(ggslayer) # lucas-castillo/ggslayer
source("src/get_1D_summaries.R")
# source("0. process_data.R")
# source("1.exclusions.R")
# source("2a.prepare_descriptive_analyses.R")
dir.create("talk_plots")
myTheme <- theme_minimal(20) + 
  theme(
    panel.background = element_rect(fill = "#f4f1ea"), 
    plot.background = element_rect(fill = "#f4f1ea"), 
    panel.grid = element_blank()
    )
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
  scale_x_continuous(breaks=0:17) + 
  ylab("p") + xlab("N attendees with at least one repetition") +
  myTheme + 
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
  myTheme + 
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
  myTheme + 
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
  myTheme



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
  myTheme
dir.create("talk_plots/measures")
base_plot + 
  geom_point(
    shape = 21, 
    fill = "#f4f1ea", 
    size = 10)
ggsave("talk_plots/measures/1.png")
base_plot + 
  geom_point(
    aes(fill = rep),
    shape = 21, 
    size = 10) + 
  scale_fill_manual(values = c("#f4f1ea", cat.colours[1])) +
  theme(legend.position = "none")
ggsave("talk_plots/measures/2.png")
base_plot + 
  geom_point(
    aes(fill = adj),
    shape = 21, 
    size = 10) + 
  scale_fill_manual(values = c("#f4f1ea", cat.colours[2])) +
  theme(legend.position = "none")
ggsave("talk_plots/measures/3.png")
base_plot + 
  geom_point(
    aes(fill = tp),
    shape = 21, 
    size = 10) + 
  scale_fill_manual(values = c("#f4f1ea", cat.colours[3])) +
  theme(legend.position = "none")
ggsave("talk_plots/measures/4.png")
base_plot + 
  geom_line(colour = cat.colours[4], linewidth=2) + 
  geom_point(
    shape = 21, 
    fill = "#f4f1ea", 
    size = 10) 
ggsave("talk_plots/measures/5.png")