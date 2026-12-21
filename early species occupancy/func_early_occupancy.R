early_patch_ratio <- function(sample_size = 50, early_group = c(1:14), file_path, model_name){
  
  all_line <- list()
  
  for(i in 1:sample_size){
    
    file_name_everyfeed <- paste0(file_path, "\\simulation_", i, ".rds")
    Sim_everyfeed <- readRDS(file_name_everyfeed)
    comm <- Sim_everyfeed$output$full_patch_time[, , 1]
    
    result_per_rep <-  apply(comm, 2, function(x){
      
      occupied <- x[x != 0]
      num_occupied <- length(occupied)
      
      if(num_occupied == 0){
        return(NA)
        
      }else{
        
        early_occu_patch <- occupied[occupied %in% early_group]
        early_num <- length(early_occu_patch)
        
        early_ratio <- early_num/num_occupied
        
        return(early_ratio)
      }
    })
    
    all_line[[i]] <- data.frame(ratio = result_per_rep, time = 1:dim(comm)[2], model = model_name, replicates = i)
  }
  
  return(all_line)
}
