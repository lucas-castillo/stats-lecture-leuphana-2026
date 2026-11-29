library(tidyverse)
library(glue)
source("src/utils.R")
experiment <- which_experiment() # write 1 or 2 in parentheses to select experiment (e.g. `experiment <- which_experiment(1)`)
data_path <- glue("data/exp_{experiment}")

library(latex2exp)
library(ggsci)

source("src/formatting.R")

fancy_names <- c(
  "R"="Repetitions",
  "A"="Adjacencies",
  "TPC"="Turn. Points",
  "D"="Distances",
  "S"="Shape",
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


# Correlation Plots -------------------------------------------------------
## Setup ------------------------------------------------------------------
plot_correlations <- function(plot_df, annotations_df){
  plot_df %>%
    ggplot(aes(NR, RR)) +
    facet_wrap(vars(name), scales="free", ncol=5) +
    geom_point(
      aes(fill=high_det_uuid),
      color="black", shape=21, size=2.5, alpha=.6, show.legend = F
    ) +
    scale_color_brewer(palette = "Set2") +
    scale_fill_brewer(palette = "Set2") +
    scale_y_continuous(expand = c(.2, 0)) +
    ylab("Random Generation") +
    xlab("Comes-to-Mind") +
    geom_text(
      data = annotations_df,
      mapping = aes(label = ann),
      parse=T,
      size=4,
      x=-Inf, y=-Inf, vjust=-.1, hjust=0
    ) + 
    theme_bw(18) +
    theme(legend.position = "bottom") +
    theme(
      axis.title = element_text(face="bold"),
      axis.text = element_text(size=12),
      strip.background = element_blank(),
      strip.text = element_text(size=17, face="italic"),
      legend.margin=margin(0,0,0,0),
      legend.box.margin=margin(-10,-10,-5,-10)
    )
}


plot_df <- read_csv(glue("data/plot_data/correlations_full_exp_{experiment}.csv")) %>% 
  rowwise() %>% 
  mutate(name = factor(fancy_names[name], levels=fancy_names)) %>% 
  ungroup

correlations <- readRDS(glue("output/correlations/exp_{experiment}/correlation_results.rds")) %>% 
  rename(name = "measure")

correlations <- correlations %>% 
  mutate(name = fancy_names[name]) %>% 
  mutate(name = factor(name, levels=fancy_names)) %>% 
  mutate(rho = str_remove(round(rho, 3), "0")) %>% 
  mutate(BF = sapply(BF, format_BF)) %>% 
  mutate(BF = sapply(BF, \(x){ifelse(str_detect(x, ">"), x, str_c("= ", x))}))

annotations <- correlations %>% 
  mutate(BF = str_replace(BF, "1/1", "1")) %>% 
  filter(name != "Shape") %>% 
  mutate(ann = str_c("$\\rho$ = ", rho, "; $BF_{10}", BF, "$")) %>% 
  mutate(ann = TeX(ann, output = "character"))



## All participants --------------------------------------------------------
# make base correlations plot
p <- plot_correlations(plot_df, annotations %>% filter(type == "F"))
# add geom_smooth layer at the bottom (so points on top)
p$layers <- c(  geom_smooth(
  data = plot_df, color="black", alpha=.6,
  method="lm", show.legend = F
) , p$layers)
p

ggsave(glue("output/plots/correlations_full_exp_{experiment}.pdf"), width = 10.5, height=8.6)

## LD only -----------------------------------------------------------------
p <- plot_correlations(
  plot_df %>% filter(high_det_uuid == F), 
  annotations %>% filter(type == "LD_only")
)
# add geom_smooth layer at the bottom (so points on top)
p$layers <- c(  geom_smooth(
  data = plot_df %>% filter(high_det_uuid==F), 
  mapping = aes(color=high_det_uuid),
  alpha=.6,
  method="lm", show.legend = F
) , p$layers)
p
ggsave(glue("output/plots/correlations_full_ld_exp_{experiment}.pdf"), width = 10.5, height=8.6)


## Second Only -------------------------------------------------------------
p <- plot_correlations(
  plot_df %>% filter(high_det_uuid == F & randomFirst == F), 
  annotations %>% filter(type == "random_second")
)
# add geom_smooth layer at the bottom (so points on top)
p$layers <- c(geom_smooth(
  data = plot_df %>% filter(high_det_uuid == F & randomFirst == F), 
  mapping = aes(color=high_det_uuid),
  alpha=.6,
  method="lm", show.legend = F
) , p$layers)
p

ggsave(glue("output/plots/correlations_second_exp_{experiment}.pdf"), width = 10.5, height=8.6)


# Between/Within Plots ----------------------------------------------------------
## Setup -------------------------------------------------------------------
plot_halves <- function(correlations){
  correlations %>% 
    mutate(label = rho) %>% 
    mutate(
      first_condition = ifelse(first_condition == "RR", 
                               "Random Generation", 
                               "Comes-to-Mind"
      )
    ) %>% 
    mutate(measure = factor(fancy_names[measure], levels=fancy_names)) %>% 
    mutate(type = str_to_title(type)) %>% 
    ggplot(aes(measure, rho, fill=type)) + 
    # geom_col(position="dodge") + 
    facet_grid(vars(first_condition)) + 
    geom_hline(
      yintercept = 0, size=1, linetype="dashed"
    ) + 
    geom_errorbar(
      aes(ymin=lb, ymax=ub, color=type), 
      position=position_dodge(width=.8),
      linewidth=.9
    ) + 
    geom_point(
      position=position_dodge(width=.8),
      shape=21, color="transparent", size=3
    ) + 
    scale_colour_manual(
      values = RColorBrewer::brewer.pal(8, "Set2")[c(7,3)],
      aesthetics = c("colour", "fill")
    ) + 
    scale_x_discrete(limits=rev) + 
    scale_y_continuous(breaks=-3:5/5, labels = format(-3:5/5, drop0trailing = T)) + 
    xlab("Measure") +
    ylab("Correlation") +
    coord_flip() + 
    guides(colour=guide_legend(title=""), fill=guide_legend(title=""),) +
    theme_minimal(18) + 
    theme(
      axis.title = element_text(face="bold"), 
      strip.text = element_text(size=17, face="italic")
    )
}


## LD_only -----------------------------------------------------------------
correlations <- read_csv(glue("data/plot_data/correlations_between-within_exp_{experiment}.csv"))
plot_halves(correlations)
ggsave(glue("output/plots/correlation_halves_exp_{experiment}.pdf"), width = 10.5, height=6)


## Full -----------------------------------------------------------------
correlations <- read_csv(glue("data/plot_data/correlations_between-within.f_exp_{experiment}.csv"))
plot_halves(correlations)
ggsave(glue("output/plots/correlation_halves_full_exp_{experiment}.pdf"), width = 10.5, height=6)

