###distribution plot for final observed turnover time points 
library(ggplot2)
library(tidyverse)

get_final_turnover_time <- function(folder_path, model_label, attempts = 300, max_species = 30) {
  time_results <- vector(mode = "numeric", attempts)
  
  for (n in 1:attempts) {
    filename <- file.path(folder_path, paste0("simulation_", n, ".rds"))
    Sim <- readRDS(filename)
    

    temp_data <- Sim$output$full_patch_time[, , 1] 
    total_steps <- Sim$param_list$time
    
    # ---------------------------------------------------------
 
    final_comm <- temp_data[, total_steps]
    final_comm_no_zero <- final_comm[final_comm > 0]
    
    if (length(final_comm_no_zero) == 0) {
      time_results[n] <- 1  
      next
    }
    

    final_counts <- tabulate(final_comm_no_zero, nbins = max_species)
    final_winner <- which.max(final_counts)
    
    # ---------------------------------------------------------
   


    is_winner_matrix <- (temp_data == final_winner)
    

    winner_abundance_by_time <- colSums(is_winner_matrix)
    

    total_occupied_by_time <- colSums(temp_data > 0)
    

    non_dominant_times <- which(winner_abundance_by_time <= (total_occupied_by_time / 2))
    
    if (length(non_dominant_times) == 0) {
      time_results[n] <- 1  
    } else {
 
      time_results[n] <- max(non_dominant_times) + 1
    }
  }
  
  return(data.frame(Time = time_results, Model = model_label))
}