library(tidyverse)
library(ggslayer) # lucas-castillo/ggslayer
source("src/get_1D_summaries.R")
# source("0. process_data.R")
# source("1.exclusions.R")
# source("2a.prepare_descriptive_analyses.R")
dir.create("talk_plots")
myTheme <- function(size=30){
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
  myTheme(20) +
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
  myTheme(20) +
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
  myTheme(20) +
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
  myTheme(20)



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
  myTheme()
dir.create("talk_plots/measures")
base_plot +
  geom_point(
    shape = 21,
    fill = "#f4f1ea",
    size = 10)
ggsave("talk_plots/measures/1.png", width = 8.15, height = 5.68)
base_plot +
  geom_point(
    aes(fill = rep),
    shape = 21,
    size = 10) +
  scale_fill_manual(values = c("#f4f1ea", cat.colours[1])) +
  theme(legend.position = "none")
ggsave("talk_plots/measures/2.png", width = 8.15, height = 5.68)
base_plot +
  geom_point(
    aes(fill = adj),
    shape = 21,
    size = 10) +
  scale_fill_manual(values = c("#f4f1ea", cat.colours[2])) +
  theme(legend.position = "none")
ggsave("talk_plots/measures/3.png", width = 8.15, height = 5.68)
base_plot +
  geom_point(
    aes(fill = tp),
    shape = 21,
    size = 10) +
  scale_fill_manual(values = c("#f4f1ea", cat.colours[3])) +
  theme(legend.position = "none")
ggsave("talk_plots/measures/4.png", width = 8.15, height = 5.68)
base_plot +
  geom_line(colour = cat.colours[4], linewidth=2) +
  geom_point(
    shape = 21,
    fill = "#f4f1ea",
    size = 10)
ggsave("talk_plots/measures/5.png", width = 8.15, height = 5.68)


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
  summarise(mean = mean(value)) %>%
  mutate(name = factor(fancy_names[name], levels=fancy_names))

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
    data = exp,
    aes(xintercept = mean), linetype = "dashed"
  ) +
  scale_color_manual(values = cat.colours, guide = "none")

ggsave("talk_plots/descriptives/3.png", width = 18, height=8)

descr %>%
  mutate(across(mean:sd, \(x){round(x, 2)})) %>%
  knitr::kable(format="markdown")

mpm <- rg_wide %>% 
  group_by(uuid) %>% 
  summarise(across(R:D, mean, .names = "{.col}"))

descr %>%
  mutate(
    expected = c(.04, .08, .63, 13.9),
    df = 65,
    t = c(
      t.test(mpm$R, mu = exp$mean[exp$name == fancy_names["R"]])$statistic,
      t.test(mpm$A, mu = exp$mean[exp$name == fancy_names["A"]])$statistic,
      t.test(mpm$TPF, mu = exp$mean[exp$name == fancy_names["TPF"]])$statistic,
      t.test(mpm$D, mu = exp$mean[exp$name == fancy_names["D"]])$statistic
    ),
    p = c(
      t.test(mpm$R, mu = exp$mean[exp$name == fancy_names["R"]])$p.value,
      t.test(mpm$A, mu = exp$mean[exp$name == fancy_names["A"]])$p.value,
      t.test(mpm$TPF, mu = exp$mean[exp$name == fancy_names["TPF"]])$p.value,
      t.test(mpm$D, mu = exp$mean[exp$name == fancy_names["D"]])$p.value
    )
  ) %>%
  mutate(across(mean:p, \(x){round(x, 2)})) %>%
  mutate(p = ifelse(p==0, "p < .001", p)) %>%
  knitr::kable(format = "markdown")

## normality
R.fix <- rg_wide %>% 
  group_by(uuid) %>% 
  summarise(R = mean(R), boot_R = mean(boot_R)) %>% 
  pivot_longer(R:boot_R) %>% 
  mutate(
    R.sqrt = sqrt(value),
    R.log = log(value + 1e-8),
    R.inv = 1/(value + 1e-8)
  )

R.fix %>% 
  filter(name == "R") %>% 
  select(-name) %>% 
  rename(R = "value") %>% 
  pivot_longer(R:R.inv) %>% 
  ggplot(aes(value)) + 
  geom_histogram(fill = cat.colours[1]) + 
  facet_wrap(vars(name), scales="free") + 
  myTheme()

ggsave("talk_plots/descriptives/trans.png")

t.test(sqrt(mpm$R), mu = sqrt(exp$mean[exp$name == fancy_names["R"]]))
wilcox.test(mpm$R, mu = exp$mean[exp$name == fancy_names["R"]])

# Comparative -------------------------------------------------------------
agg <- rg_wide.fancy %>%
  mutate(condition = ifelse(condition == "NR", "CTM", "RG")) %>%
  group_by(name, condition) %>%
  summarise(value = mean(value))
#
rg_wide.fancy %>%
  mutate(condition = ifelse(condition == "NR", "CTM", "RG")) %>%
  ggplot(aes(condition, value, color=name, fill=name)) +
  geom_hline(
    data = exp,
    mapping = aes(yintercept = mean),
    linetype = "dashed"
  ) +
  geom_line(data=agg, mapping = aes(group=1), linewidth = 2) +
  geom_point(data = agg, size=5) +
  geom_line(aes(group = uuid), alpha = 0) +
  geom_point(shape=21, color="black", alpha = 0) +
  facet_wrap(vars(name), scales="free") +
  myTheme() +
  theme(legend.position = "none")
ggsave("talk_plots/comparisons/0.png", width = 18, height=8)

rg_wide.fancy %>%
  mutate(condition = ifelse(condition == "NR", "CTM", "RG")) %>%
  ggplot(aes(condition, value, color=name, fill=name)) +
  geom_hline(
    data = exp,
    mapping = aes(yintercept = mean),
    linetype = "dashed"
  ) +
  geom_line(aes(group = uuid)) +
  geom_point(shape=21, alpha=.3, color="black") +
  facet_wrap(vars(name), scales="free") +
  myTheme() +
  theme(legend.position = "none")

ggslay(folder="talk_plots/comparisons", width = 18, height=8)

comp.df <- rg_wide %>%
  pivot_longer(R:D) %>%
  pivot_wider(names_from = condition, values_from = value, id_cols = c(uuid, name)) %>%
  mutate(delta = RR - NR) %>%
  pivot_wider(names_from = name, values_from = delta, names_prefix = "delta_", id_cols = uuid)

paired_t <- function(measure){
  dat <- rg_wide %>% 
    pivot_wider(names_from = condition, values_from = {{measure}}, id_cols = uuid) %>% 
    drop_na()
  
  t.test(
    dat$RR,
    dat$NR, 
    paired = T
  )
}

paired_t(R)
paired_t(A)
paired_t(TPF)
paired_t(D)

rg_wide %>% 
  group_by(condition) %>% 
  summarise(across(R:D, c("M"=mean, "S"=sd))) %>% 
  pivot_longer(R_M:D_S) %>% 
  separate(name, into = c("measure", "func")) %>% 
  mutate(condition = ifelse(condition == "RR", "RG", "CTM")) %>% 
  mutate(title = str_c(condition, "_", func)) %>% 
  pivot_wider(names_from = title, id_cols=measure) %>% 
  mutate(measure = fancy_names[measure]) %>% 
  mutate(
    df = c(
      paired_t(R)$parameter,
      paired_t(A)$parameter,
      paired_t(TPF)$parameter,
      paired_t(D)$parameter
    ), 
    t = c(
      paired_t(R)$statistic,
      paired_t(A)$statistic,
      paired_t(TPF)$statistic,
      paired_t(D)$statistic
    ), 
    p = c(
      paired_t(R)$p.value,
      paired_t(A)$p.value,
      paired_t(TPF)$p.value,
      paired_t(D)$p.value
        )
  ) %>% 
  mutate(across(CTM_M:p, \(x){round(x, 2)})) %>% 
  knitr::kable(format="markdown")

