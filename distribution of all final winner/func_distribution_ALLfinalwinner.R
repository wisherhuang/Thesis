###final observed winner
attempt = 300
time = 2000
tag <- c(1:30)


final_obs_winner <- function(attempt = 300, time = 2000, tag_input = tag, filepath){
  
  final_winner_vector <- vector(mode = "numeric", 300)
  
  for (i in 1:attempt) {
    file_name <- paste0(filepath, "//simulation_", i ,".rds")
    Sim <- readRDS(file = file_name)
    final_comm <- Sim$output$full_patch_time[ ,time , 1]
    
    abundance <- table(factor(final_comm, levels = tag))
    final_winner_vector[i] <- as.numeric(which(abundance == max(abundance)))
  }
  
  species_counts <- table(final_winner_vector)
  
  plot_data <- as.data.frame(species_counts)
  colnames(plot_data) <- c("Species_ID", "Frequency")
  
  return(plot_data)
}