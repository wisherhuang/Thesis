plotdata_codominant <- function(file_path, attempts = 300, pool_size = 30){
  
  #create a large matrix to store the value
  co_domi <- matrix(0, ncol = 2000, nrow = 300)
  
  for(i in 1:attempts){
    #load data
    file_name <- paste0(file_path, "\\simulation_", i , ".rds")
    Sim <- readRDS(file_name)
    Time <- Sim$param_list$time
    comm <- Sim$output$full_patch_time[ , , 1]
    
    #calculate the co-dominant ratio
    for (j in 1:Time) {
      
      current_comm <- comm[, j]
      abundance <- tabulate(current_comm, nbins = pool_size)
      #sort them from most abundance to least
      sorted_counts <- sort(abundance, decreasing = TRUE)
      
      top_domi <- sorted_counts[1]
      sec_domi <- sorted_counts[2]
      
      if(top_domi == 0){
        
        co_domi[i, j] <- NA   #if there's no any species, just return NA
        
      }else{
        
        co_domi[i, j] <- sec_domi/top_domi #if there has species, return co-dominant index 
        
      }
      
    }
  }
  
  #calculate the mean(col)
  #26/12/21 update, additional statistic analysis
  median_of_each_time <- apply(co_domi, 2, median, na.rm = TRUE)
  
  return(list(
    median = median_of_each_time,
    raw = co_domi
  ))
}