library(ranger)
library(abcrf)
library(dplyr)
library(magrittr)
library(tidyr)
library(stringr)
library(foreach)
library(doParallel)
Rcpp::sourceCpp("src/find_leaf.cpp")
# Def functions -----------------------------------------------------------
find_leaf <- function(tree, datum){
  # NO LONGER USED ---
  currentNodeID <- 0
  terminal <- F
  while (!terminal){
    currentNode <- tree[tree$nodeID == currentNodeID, ]
    terminal <- currentNode$terminal
    if (!terminal){
      if (datum[[currentNode$splitvarName]] > currentNode$splitval){
        currentNodeID <- currentNode$rightChild
      } else{
        currentNodeID <- currentNode$leftChild
      }
    }
  }
  return(c(currentNodeID, as.numeric(currentNode$prediction)))
}
get_tree_memory <- function(tree, cacheDir, dv_name, n_options, nrow_sim){
  M <- matrix(0, nrow=nrow(tree), ncol=n_options)
  training_cols <- colnames(
    read_csv(paste(cacheDir, "/sim.csv", sep=""), n_max = 1, col_types=cols())
  )
  
  n_batches <- 100
  trailing_NA <- n_batches - ((nrow_sim / n_batches) - floor(nrow_sim / n_batches)) * n_batches
  
  read_plan <- matrix(
    c(1:nrow_sim, rep(NA, trailing_NA)), 
    nrow=n_batches, byrow = T
  )
  
  for (batch in 1:n_batches){
    rows <- read_plan[batch,]
    rows <- rows[!is.na(rows)]
    data <- read_csv(
      paste(cacheDir, "/sim.csv", sep=""), 
      n_max = length(rows), skip = rows[1], col_names = training_cols, col_types = cols()
    )
    
    for (data_row in 1:nrow(data)){
      datum <- data[data_row,]
      RES <- find_leaf_cpp(tree, datum, modelCol = which(training_cols == dv_name) - 1)
      true_label <- datum[[dv_name]]
      M[RES[1], true_label] <- M[RES[1], true_label] + 1
    }
  }
  M
}

get_forest_memory <- function(dv_name, n_trees, n_options, nrow_sim, cacheDir){
  foreach (
    treeIndex=1:n_trees, 
    .packages = c("abcrf", "ranger", "readr"),
    .export = c("get_tree_memory", "find_leaf"),
    .noexport = c("find_leaf_cpp")
    ) %dopar% {
    tree <- readRDS(paste(cacheDir, "/tree/", "tree_", treeIndex, ".rds", sep=""))
    M <- get_tree_memory(tree, cacheDir, dv_name, n_options, nrow_sim)
    saveRDS(M, paste(cacheDir, "/mem/", "mem_", treeIndex, ".rds", sep=""))
  }
}

get_posterior <- function(dat, n_trees, dv_name, training_colnames, cacheDir, n_options){
  s <- dat$sequence
  
  dat.use <- dat[1:nrow(dat), training_colnames[which(training_colnames != dv_name)]]
  modelCol <- length(colnames(dat.use)) + 1
  
  compute_posterior <- function(row){
    posterior <- rep(0, n_options)
    
    for (treeIndex in 1:n_trees){
      tree <- readRDS(paste(cacheDir, "/tree/", "tree_", treeIndex, ".rds", sep=""))
      leaf <- find_leaf_cpp(tree, dat.use[row,], modelCol = modelCol)
      mem <- readRDS(paste(cacheDir, "/mem/", "mem_", treeIndex, ".rds", sep=""))
      posterior <- posterior + (mem[leaf,] / sum(mem[leaf,]))
    }
    posterior / n_trees
  }
  
  temp <- foreach(
    r=1:nrow(dat), 
    .combine = "rbind", 
    .packages = c("ranger", "abcrf"),
    .export = c("dat"),
    .noexport = c("find_leaf_cpp")
  ) %dopar% {
    compute_posterior(r)
  }
  as_tibble(temp) %>% 
    mutate(sequence = s)
}
