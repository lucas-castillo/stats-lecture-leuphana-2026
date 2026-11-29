format_BF <- function(BF){
  if (BF > 1){
    if (BF > 1000){
      return(str_c(">10^{", as.numeric(str_split_1(format(BF, scientific=T), "e")[2]), "}"))
    } else (
      return(as.character(round(BF, 0)))
    )
  } else{
    return(str_c("1/", format_BF((BF)**(-1))))
  }
}

format_p <- function(p){
  if (p >= .001){
    return(str_remove(round(p, 3), "0"))
  } else{
    return("< .001")
  }
}