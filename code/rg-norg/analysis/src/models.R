# Rcpp::sourceCpp("src/samplers.cpp")
model_names <-  c("MH", "RECMH", "HMC", "RECHMC", "MC3", "RECMC3", "MCHMC", "MCREC")
model_features <- expand_grid(
  replicas = c(F, T),
  gradients = c(F, T),
  autoc_proposals = c(F, T)
) %>% 
  mutate(model_name = model_names)
params_prior <- function(n){
  params <- matrix(0, nrow = n, ncol = 6)
  colnames(params) <- c("sigma", "L", "nChains", "deltaT", "swapAll", "alpha")
  
  # Proposal width for MH, RECMH, MC3, ...
  params[,"sigma"] <- runif(n,.001,50)
  # Trajectory length for HMC, RECHMC, ...
  params[,"L"] <- sample(1:100, n, replace = T)
  
  ## Multiple chains
  params[,"nChains"] <- sample(4:6, n, replace = T)
  params[,"deltaT"] <- runif(n,1,4) # steepness of temperature increase
  params[,"swapAll"] <- sample(c(T, F), n, replace = T)
  
  # Alpha for recycled samplers
  params[,"alpha"] <- runif(n,0,1)
  
  return(params)
}

mcmc_sampler <- function(model, params, start, dname=NULL, dparams=NULL, pdf=NULL, iter=200, unit="f_in"){
  #           1       2     3           4         5           6
  # params: "sigma", "L", "nChains", "deltaT", "swapAll", "alpha"
  
  epsilon <- .1
  if (unit == "cm"){
    epsilon <- epsilon * 2.54
    params[1] <- params[1] * 2.54
  }
  if (is.null(pdf) & is.null(dname) & is.null(dparams)){
    stop("Please provide either a custom pdf function or the name and parameters of a known pdf")
  }
  model <- toupper(model)
  
  if (model == "MH"){
    res <- samplr::sampler_mh(
      start = start, 
      distr_name = dname, 
      distr_params = dparams,
      sigma_prop = params[1], 
      iterations = iter, 
      custom_density = pdf)[[1]][1:iter]
  } else if (model == "RECMH"){
    res <- samplr::sampler_mh(
      start = start, 
      distr_name = dname, 
      distr_params = dparams,
      sigma_prop = params[1], 
      iterations = iter, 
      custom_density = pdf, 
      alpha=params[6]
      )[[1]][1:iter]
  } else if (model == "HMC"){
    res <- samplr::sampler_hmc(
      start = start, 
      distr_name = dname, 
      distr_params = dparams,
      epsilon = epsilon, 
      L = params[2], 
      iterations = iter, 
      custom_density = pdf
      )[[1]][1:iter]
  } else if (model == "RECHMC"){
    res <- samplr::sampler_mcrec(
      start = start, 
      distr_name = dname, 
      distr_params = dparams,
      nChains = 1, 
      epsilon = epsilon, 
      L = params[2], 
      alpha = params[6], 
      iterations = iter, 
      custom_density = pdf
      )[[1]][1:iter,,1]
  } else if (model == "MC3"){
    res <- samplr::sampler_mc3(
      start = start, 
      distr_name = dname, 
      distr_params = dparams,
      sigma_prop = params[1], 
      nChains = params[3], 
      delta_T = params[4], 
      swap_all = params[5], 
      iterations = iter, 
      custom_density = pdf
      )[[1]][1:iter,,1]
  } else if (model == "RECMC3"){
    res <- samplr::sampler_mc3(
      start = start, 
      distr_name = dname, 
      distr_params = dparams,
      sigma_prop = params[1], 
      nChains = params[3], 
      delta_T = params[4], 
      swap_all = params[5], 
      iterations = iter, 
      custom_density = pdf,
      alpha = params[6]
    )[[1]][1:iter,,1]
  } else if (model == "MCHMC"){
    res <- samplr::sampler_mchmc(
      start = start, 
      distr_name = dname, 
      distr_params = dparams,
      epsilon = epsilon, 
      L = params[2], 
      nChains = params[3], 
      delta_T = params[4],
      swap_all = params[5], 
      iterations = iter, 
      custom_density = pdf
    )[[1]][1:iter,,1]
  } else if (model == "MCREC"){
    res <- samplr::sampler_mcrec(
      start = start, 
      distr_name = dname, 
      distr_params = dparams,
      epsilon = epsilon, 
      L = params[2], 
      nChains = params[3], 
      delta_T = params[4],
      swap_all = params[5], 
      iterations = iter, 
      custom_density = pdf, 
      alpha = params[6]
    )[[1]][1:iter,,1]
  } else {
    stop("model not recognised")
  }
  
  
  return(res)
  
}


