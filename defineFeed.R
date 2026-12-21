########################################################################################################################
#### MASTER CODE defineing the initial feedback matrix based on the given feedback regime ##############################
#### Feedbacks scenarios are as follows (i.e. based on S_{ij} values from Fukami & Nakajima, 2013, Ecology Letters) ####
########################################################################################################################
#### This function takes in an integer between 1 - 5 representing different feedback regimes as follows: 
#### (1) NO_FEEDBACK = 1;         All S_{ij} = 1
#### (2) POSITIVE_FEEDBACK = 2;   Conspecific S_{ii} are between 1 - 1.5 && Heterospecific S_{ij} = 1  
#### (3) NEGATIVE_FEEDBACK = 3;   Conspecific S_{ii} are between 0.5 - 1 && Heterospecific S_{ij} = 1  
#### (4) COMPLEX_FEEDBACK = 4;    Conspecific S_{ii} are between 0.5 - 1 && Heterospecific S_{ij} are between 0.5 - 1.5
#### (5) MIXED_FEEDBACK = 5;      All S_{ij} are between 0.5 - 1.5
########################################################################################################################


#### This function takes in: 
####      (1) FEED_REGIME: an integer between 1 - 5 representing different feedback regimes
####      (2) size: an integer representing the size of the species pool (i.e. number of species)
defineFeed <- function(FEED_REGIME, size = pool.size, t_num = trait_num){
  #6/17 update, create a group "na_group" ,if feed_type belongs in this group, code will run the last "if" loop
  library(tidyverse)
  na_group <- c(1:7)

  # Reiterate input variables (i.e. place-holders)
  feed_type <- FEED_REGIME
  
  # If "1", NO_FEEDBACK (i.e. generate a 2-dimension array with all elements = 1)
  if (feed_type == 1){
    feed <- array(1, dim=c(size, size))
  }

  # If "2", POSITIVE_FEEDBACK (i.e. generate a 2-dimension array with off-diagonal elements = 1 & diagonal elements between 1 - 1.5 from a uniform distribution)
  if (feed_type == 2){
    feed <- array(1, dim=c(size, size))
    for (i in 1:size){
      feed[i, i] <- runif(1, 1, 1.5)
    }
  }
  
  # If "3", NEGATIVE_FEEDBACK (i.e. generate a 2-dimension array with off-diagonal elements = 1 & diagonal elements between 0.5 - 1 from a uniform distribution)
  if (feed_type == 3){
    feed <- array(1, dim=c(size, size))
    for (i in 1:size){
      feed[i, i] <- runif(1, 0.5, 1)
    }
  }
  
  # If "4", COMPLEX_FEEDBACK (i.e. generate a 2-dimension array with off-diagonal elements between 0.5 - 1.5 & diagonal elements between 0.5 - 1 from a uniform distribution)
  if (feed_type == 4){
    feed <- array(runif(size^2, 0.5, 1.5), dim=c(size, size))
    for (i in 1:size){
      feed[i, i] <- runif(1, 0.5, 1)
    }
  }
  
  # If "5", MIX_FEEDBACK (i.e. generate a 2-dimension array with all elements between  0.5 - 1.5 from a uniform distribution)
  if (feed_type == 5){
    feed <- array(runif(size^2, 0.5, 1.5), dim=c(size, size))
  }
  
  
  
  
  #####6/9 UPDATE, IF "6", GENERATE 2-DIMENSIONAL FEEDBACK MATRIX THAT ALL DIAGONAL ELEMENTS ARE BETWEEN 0.5~1.5 FROM A UNIFORM DISTRIBUTION AND ALL OFF-DIAGONAL ELEMENTS ARE 1 (NO INTER, INTRA BETWEEN 0.5~1.5)
  if(feed_type == 6){
    feed <- array(1, dim=c(size, size))
    for (i in 1:size){
      feed[i, i] <- runif(1, 0.5, 1.5)
    }
  }
  ####### 6/16 update, if "7", generate 2-dimensional feedback matrix that early species id are 1~24, neureal species id are 25~26, later species id are 27~50, all elements are in order (small to large) (*OLD null model*)
  
  if(feed_type == 7){
    feed <- array(1, dim=c(size, size))
    early <- seq(0.5, 1, length.out = (size/2))
    later <- seq(1, 1.5, length.out = (size/2))
    for (i in 1:(size/2)){
      feed[i, i] <- early[i]
    }
    for (i in ((size/2)+1): size) {
      feed[i, i] <- later[i-(size/2)]
    }
  }
  
  ####### 11/16 update, if "8", generate a large list, this is the first version for trait model, but amplify the average psf within a species 
  
  if(feed_type == 8){
    feed <- list()
    feed_spe <- array(1, dim=c(size, size))
    if(size %% 2 == 0){
    early <- seq(0.5, 1, length.out = (size/2))
    later <- seq(1, 1.5, length.out = (size/2))
    for (i in 1:(size/2)){
      feed_spe[i, i] <- early[i]
    }
    for (i in ((size/2)+1): size) {
      feed_spe[i, i] <- later[i-(size/2)]
    }
    feed_spe <- cbind(feed_spe, rep(NA, size))
    feed_spe <- rbind(feed_spe, rep(NA, size+1))
     
    }else{
      
      all_spe <- seq(0.5, 1.5, length.out = size )
     
      for (i in 1:size){
        feed_spe[i, i] <- all_spe[i]
      }
      
      feed_spe <- cbind(feed_spe, rep(NA, size))
      feed_spe <- rbind(feed_spe, rep(NA, size+1))
    }
    
    
    for (i in 1:size) {
      matrix_name <- paste0("m", i)
      matrix_name <- matrix(1, nrow = t_num, ncol = t_num)
      diag(matrix_name) <- feed_spe[i,i]
      feed[[i]] <- matrix_name
    }
    
    m31 <- matrix(1, nrow = t_num, ncol = t_num)
    m31 <- cbind(m31, rep(NA, t_num))
    m31 <- rbind(m31, rep(NA, t_num + 1))
    feed[[size + 1]] <- m31   #for interspecific feedback
    
    feed[[size + 2]] <- feed_spe
  
  }
  
  ## 12/1 update, if "9", generate a large list similar to 8, but all feed = 1 (only dilute, no additive). in this scenario, individual affect ones in same trait, but not affect the different traits, even is in the same species.(so just like the redundant 5 same species)  (*Diluted feedback model and new null model*)
  
  if(feed_type == 9){
    feed <- list()
    feed_spe <- array(1, dim=c(size, size))
    early <- seq(0.5, 1, length.out = (size/2))
    later <- seq(1, 1.5, length.out = (size/2))
    for (i in 1:(size/2)){
      feed_spe[i, i] <- early[i]
    }
    for (i in ((size/2)+1): size) {
      feed_spe[i, i] <- later[i-(size/2)]
    }
    feed_spe <- cbind(feed_spe, rep(NA, size))
    feed_spe <- rbind(feed_spe, rep(NA, size+1))
    
    for (i in 1:size) {
      matrix_name <- paste0("m", i)
# if redundant null model, unblock this chunk
      matrix_name <- matrix(feed_spe[i, i], nrow = t_num, ncol = t_num)
# if normal dilute model, unlock this chunk
#      matrix_name <- matrix(1, nrow = t_num, ncol = t_num)
     diag(matrix_name) <- feed_spe[i,i]
      feed[[i]] <- matrix_name
    }
    
    m31 <- matrix(1, nrow = t_num, ncol = t_num)
    m31 <- cbind(m31, rep(NA, t_num))
    m31 <- rbind(m31, rep(NA, t_num + 1))
    feed[[31]] <- m31   # For interspecific psf
    
    no_affect <- array(1, dim=c(size, size))
    no_affect<- cbind(no_affect, rep(NA, size))
    no_affect <- rbind(no_affect, rep(NA, size+1))
    
    feed[[32]] <- no_affect   #RECORDING THE "SPECIES-LEVEL" FEEDBACK
    
    feed[[33]] <- feed_spe    # FOR GENERATE SOME PARAMETERS
    
  }
  
  ##(*stronger / weaker feedback model*) 2/2 update, if "10", generate the large list for redundant trait model but with "within-species variation". (you should change the argument when different within-species variation setting)
  if(feed_type == 10){
    source("func_find_intersection.R")
    feed <- list()
    feed_spe <- array(1, dim=c(size, size))
    early <- seq(0.5, 1, length.out = (size/2))
    later <- seq(1, 1.5, length.out = (size/2))
    for (i in 1:(size/2)){
      feed_spe[i, i] <- early[i]
    }
    for (i in ((size/2)+1): size) {
      feed_spe[i, i] <- later[i-(size/2)]
    }
    ###new (can adjust arguments now)###
    original_psf <- diag(feed_spe)
    trait_psf <- t(sapply(original_psf, function(x) find_intersection(c_val = x,x_c = -2, y_c = 1, equal = -1)))
    ##########
    feed_spe <- cbind(feed_spe, rep(NA, size))
    feed_spe <- rbind(feed_spe, rep(NA, size+1))
    
    for (i in 1:size) {
      matrix_name <- paste0("m", i) #seems useless but the code can still work
      matrix_name <- matrix(trait_psf[i,2], nrow = t_num, ncol = t_num)
      diag(matrix_name) <- trait_psf[i,1]
      feed[[i]] <- matrix_name
    }
    
    m31 <- matrix(1, nrow = t_num, ncol = t_num)
    m31 <- cbind(m31, rep(NA, t_num))
    m31 <- rbind(m31, rep(NA, t_num + 1))
    feed[[31]] <- m31
    
    no_affect <- array(1, dim=c(size, size))
    no_affect<- cbind(no_affect, rep(NA, size))
    no_affect <- rbind(no_affect, rep(NA, size+1))
    
    feed[[32]] <- no_affect   #RECORDING THE "SPECIES-LEVEL" FEEDBACK
    
    feed[[33]] <- feed_spe    # FOR GENERATE SOME PARAMETERS
    
  }
  ## 6/15 update, for feed_type = 11, generate the large list for redundant trait model but with "within-species variation". this is the special case for "combining the stronger & weaker same-genotype feedback models", making GENETIC VARIATION MAINTAIN in the whole succession process.
  
  if(feed_type == 11){
    source("func_find_intersection.R")
    feed <- list()
    feed_spe <- array(1, dim=c(size, size))
    early <- seq(0.5, 1, length.out = (size/2))
    later <- seq(1, 1.5, length.out = (size/2))
    for (i in 1:(size/2)){
      feed_spe[i, i] <- early[i]
    }
    for (i in ((size/2)+1): size) {
      feed_spe[i, i] <- later[i-(size/2)]
    }
    ###new (can adjust arguments now)###
    original_psf_neg <- diag(feed_spe)[1: (size/2)]  #subset the negative feedback species
    trait_psf_neg <- t(sapply(original_psf_neg, function(x) find_intersection(c_val = x)))  #generate the within-species variation for negative species(stronger self-negative feedback)
    
    original_psf_pos <- diag(feed_spe)[((size/2)+1):size] #subset the positive feedback species
    trait_psf_pos <- t(sapply(original_psf_pos, function(x) find_intersection(c_val = x, x_c = -2, y_c = 1, equal = -1)))  #generate the within-species variation for positive species (weaker self-positive feedback)
    
    ##########
    feed_spe <- cbind(feed_spe, rep(NA, size))
    feed_spe <- rbind(feed_spe, rep(NA, size+1))
    
    for (i in 1:(size/2)) {
      matrix_name <- paste0("m", i) #seems useless but the code can still work
      matrix_name <- matrix(trait_psf_neg[i,2], nrow = t_num, ncol = t_num)
      diag(matrix_name) <- trait_psf_neg[i,1]
      feed[[i]] <- matrix_name
    }
    for (i in ((size/2)+1) : size ) {
      matrix_name <- paste0("m", i) #seems useless but the code can still work
      matrix_name <- matrix(trait_psf_pos[i-15,2], nrow = t_num, ncol = t_num)
      diag(matrix_name) <- trait_psf_pos[i-15,1]
      feed[[i]] <- matrix_name
    }
    
    m31 <- matrix(1, nrow = t_num, ncol = t_num)
    m31 <- cbind(m31, rep(NA, t_num))
    m31 <- rbind(m31, rep(NA, t_num + 1))
    feed[[31]] <- m31
    
    no_affect <- array(1, dim=c(size, size))
    no_affect<- cbind(no_affect, rep(NA, size))
    no_affect <- rbind(no_affect, rep(NA, size+1))
    
    feed[[32]] <- no_affect   #RECORDING THE "SPECIES-LEVEL" FEEDBACK
    
    feed[[33]] <- feed_spe    # FOR GENERATE SOME PARAMETERS
    
  }
  
  ## 6/16 update, for feed_type = 12, generate the large list for redundant trait model but with "within-species variation". this is the special case for "combining the stronger & weaker same-genotype feedback models", making GENETIC VARIATION LOST in the whole succession process.
  
  if(feed_type == 12){
    source("func_find_intersection.R")
    feed <- list()
    feed_spe <- array(1, dim=c(size, size))
    early <- seq(0.5, 1, length.out = (size/2))
    later <- seq(1, 1.5, length.out = (size/2))
    for (i in 1:(size/2)){
      feed_spe[i, i] <- early[i]
    }
    for (i in ((size/2)+1): size) {
      feed_spe[i, i] <- later[i-(size/2)]
    }
    ###new (can adjust arguments now)###
    original_psf_neg <- diag(feed_spe)[1: (size/2)]  #subset the negative feedback species
    trait_psf_neg <- t(sapply(original_psf_neg, function(x) find_intersection(c_val = x, x_c = -2, y_c = 1, equal = -1)))  #generate the within-species variation for negative species (weaker self-negative feedback)
    
    original_psf_pos <- diag(feed_spe)[((size/2)+1):size] #subset the positive feedback species
    trait_psf_pos <- t(sapply(original_psf_pos, function(x) find_intersection(c_val = x)))  #generate the within-species variation for positive species(stronger self-positive feedback)
    ##########
    feed_spe <- cbind(feed_spe, rep(NA, size))
    feed_spe <- rbind(feed_spe, rep(NA, size+1))
    
    for (i in 1:(size/2)) {
      matrix_name <- paste0("m", i) #seems useless but the code can still work
      matrix_name <- matrix(trait_psf_neg[i,2], nrow = t_num, ncol = t_num)
      diag(matrix_name) <- trait_psf_neg[i,1]
      feed[[i]] <- matrix_name
    }
    for (i in ((size/2)+1) : size ) {
      matrix_name <- paste0("m", i) #seems useless but the code can still work
      matrix_name <- matrix(trait_psf_pos[i-15,2], nrow = t_num, ncol = t_num)
      diag(matrix_name) <- trait_psf_pos[i-15,1]
      feed[[i]] <- matrix_name
    }
    
    m31 <- matrix(1, nrow = t_num, ncol = t_num)
    m31 <- cbind(m31, rep(NA, t_num))
    m31 <- rbind(m31, rep(NA, t_num + 1))
    feed[[31]] <- m31
    
    no_affect <- array(1, dim=c(size, size))
    no_affect<- cbind(no_affect, rep(NA, size))
    no_affect <- rbind(no_affect, rep(NA, size+1))
    
    feed[[32]] <- no_affect   #RECORDING THE "SPECIES-LEVEL" FEEDBACK
    
    feed[[33]] <- feed_spe    # FOR GENERATE SOME PARAMETERS
    
  }
  
  
    ##11/16 update, if loop
  if(feed_type %in% na_group == TRUE){
      # Add column and row of NaN
  # This allows indexing "No-species arrival scenario" easier in later parts of the main simulation code (i.e. func_DemoDynAssembly.R)
  feed <- cbind(feed, rep(NA, size))
  feed <- rbind(feed, rep(NA, size+1))
  }

  # Output of the function is a list with one element: "feed"
  output <- list(feed = feed)
  return(output)
  
  
  }
  
  
  

  
 # End of function body