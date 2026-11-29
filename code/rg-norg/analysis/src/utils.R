which_experiment <- function(x=NULL){
  # read if command line has passed an exp number
  args <- commandArgs(trailingOnly = T)
  cmd_number <- length(args) > 0
  code_number <- !is.null(x)
  ret <- c()  
  if (cmd_number & code_number){
    warning("cmd and script providing numbers; using cmd")
    ret <- as.numeric(args[1])
  } else if (cmd_number & !code_number){
    ret <- as.numeric(args[1])
  } else if (!cmd_number & code_number){
    ret <- x
  } else{
    warning("No experiment provided, using exp 1")
    ret <- 1
  }
  
  print(paste("Experiment:", ret))
  ret
}

stdCoef.merMod <- function(object) {
  sdy <- sd(getME(object,"y"))
  sdx <- apply(getME(object,"X"), 2, sd)
  sc <- fixef(object)*sdx/sdy
  se.fixef <- coef(summary(object))[,"Std. Error"]
  se <- se.fixef*sdx/sdy
  return(data.frame(stdcoef=sc, stdse=se))
}

effect_size <- function(model, lmer=T){
  r2 <- performance::model_performance(model, metrics="R2")
  r2 <- r2$R2_marginal
  if (lmer){
    ES <- tibble(stdCoef.merMod(model))
    # fixed_effects <- fixef(model)
    # coefficients <- coef(model)$uuid
    # predictors <- colnames(coefficients)
    # vcov_matrix <- vcov(model)
    # ds <- c()
    # for (i in 2:length(predictors)){
    #   diff <- abs(fixed_effects[i] * 2) # sum contrasts so difference is double beta
    #   v_intercept_part <- var(coefficients[,1])
    #   v_slope_part <- var(coefficients[,i])
    #   v_residual <- var(residuals(model))
    #   
    #   denominator <- sqrt(
    #     v_intercept_part + v_slope_part + v_residual
    #   )
    #   ds <- c(ds, diff / denominator)
    # }
    # names(ds) <- NULL
    return(ES)
  } else {
    return(tibble(eta2 = c(NA, effectsize::eta_squared(model)$Eta2), r2=r2))
  }
}

eta2_to_d <- function(eta2){
  (2 * sqrt(eta2)) / (sqrt(1 - eta2))
}
