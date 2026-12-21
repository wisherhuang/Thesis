
##################6/16 update, Chossing immi_rate for each species(sigmoidal function). Apply for V7 ####################################################

chose_imm_rate <- function(feed, later_rate, early_rate, k, midpoint){
  imm_rate <- round((early_rate/(1 + exp( k * (feed - midpoint))))+0.003, 5)
  
  return(imm_rate)
}

