library(tidyverse)
source("src/get_1D_summaries.R")
library(RcppArmadillo)
library(RcppDist)
Rcpp::sourceCpp("src/samplers.cpp")

nIter <- 1e5
XX <- sampler_mc3_cpp(
  0,# NumericVector start,
  1,# int nChains,
  .1 * diag(1),# NumericMatrix sigma_prop,
  4,# double delta_T,
  F,# bool swap_all,
  nIter,# double iterations,
  "norm",# StringVector distr_name,
  c(0,1),# List distr_params,
  F,# bool discreteValues,
  F, # bool isMix,
  1,# NumericVector weights,
  \(x){},# Function custom_func,
  F, # bool useCustom
  0.99# double alpha=0
)
hist(XX$chain[1:nIter], freq = F, breaks = 300)
curve(dnorm(x), add=T)


get_Summaries(XX$chain[1:nIter])
source("src/RQA.R")
RQA(XX$chain[1:100])

data.frame(x=1:100, y=XX$chain[1:100]) %>% 
  ggplot(aes(x,y)) + 
  geom_line() + 
  geom_point()


X <- sampler_mh_cpp(
  0,# NumericVector start,
  diag(1) * .01, # NumericMatrix sigma_prop,
  1e6,# int iterations,
  "norm", # StringVector distr_name,
  c(0,1),# List distr_params,
  F,# bool discreteValues,
  F, # bool isMix,
  1,# NumericVector weights,
  \(x){},# Function custom_func,
  F,# bool useCustom
  .5
)

data.frame(v = X[[1]]) %>% 
  ggplot(aes(v)) + 
  geom_histogram(aes(y=..density..), bins = 200) + 
  geom_function(fun = \(x){dnorm(x)}, linewidth=1.4)


hist(X[[1]],freq=F,breaks = 50)
curve(dnorm(x), add = T)

alpha_trick(c(.2, .5), c(.1, -.3), .3)
horowitzRecycle(c(.2, .5), c(.1, -.3), .3)

data.frame(
  chain = X[[1]], 
  proposals = X[[2]], 
  # ps = t(X[[4]]), 
  jumps = X[[5]],
  true_jumps = X[[6]]
) %>% 
  mutate(idx = 1:n()) %>% 
  filter(idx < 2000) %>%
  ggplot(aes(idx, chain)) + 
  geom_line()

data.frame(x = X[[1]], p = t(X[[4]]))

horowitzRecycle <- function(random_jump, v, alpha){
  alpha * v + sqrt(1 - alpha ** 2) * random_jump
}

metropolisHastings <- function(
    nIter, 
    start,
    proposal_width, 
    alpha=0
  ){
  samples = vector(length=nIter)
  perturbations = vector(length=nIter)
  samples[1] = start
  perturbations[1] <- NA
  rejects <- 0
  for (iter in 2:nIter){
    # Propose new state
    if (iter == 2){
      p <- rnorm(1, 0, proposal_width) 
    } else{
      p <- horowitzRecycle(rnorm(1, 0, proposal_width), perturbations[iter-1], alpha)
    }
    proposal = samples[iter-1] + p
    
    # Accept probability is ratio of new/old
    
    acceptProbability = dnorm(proposal) / dnorm(samples[iter-1])
    
    if (runif(1) <= acceptProbability){
      samples[iter] = proposal
      perturbations[iter] <- p
    } else{
      samples[iter] = samples[iter-1]
      perturbations[iter] <- -p
      rejects <- rejects + 1
    }
  } 
  return(list(samples, perturbations, rejects / (nIter - 1)))
}

A <- metropolisHastings(1e6, 0, .5)
B <- metropolisHastings(1e6, 0, .5, .9)

hist(B[[1]],freq=F,breaks = 200)
curve(dnorm(x), add = T)

get_Summaries(A[[1]])
get_Summaries(B[[1]])


data.frame(x=1:250, y=B[[2]][1:250]) %>% 
  ggplot(aes(x,y)) + 
  # geom_line() + 
  geom_point()

data.frame(x=1:250, y=A[[2]][1:250]) %>% 
  ggplot(aes(x,y)) + 
  # geom_line() + 
  geom_point()
