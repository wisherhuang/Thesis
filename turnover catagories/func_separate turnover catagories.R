
freq_num_of_reversal_turnover <- function(file_path, attempts = 300, max_species = 30, model_name, treatment = "before", occupancy_threshold = TRUE, ratio_dataframe){
  
  #create a vector to store the number  of turnover in each replicates
  num_vec <- vector("numeric", length = attempts)
  true_turnover <- vector("numeric", length = attempts)
  dom_again <- vector("numeric", length = attempts)
  
  for (i in 1:attempts) {
    #input data
    file_name <- paste0(file_path, "\\simulation_", i , ".rds")
    Sim <- readRDS(file_name)
    Time <- Sim$param_list$time
    species_matrix <- Sim$output$full_patch_time[ , , 1]
    
    #create a vector to store the dominant species every time
    dominant_species_vec <- apply(species_matrix, 2, function(x){
      table_id <- tabulate(x, nbins = max_species) #ignore 0 , calculate the frequency of species ID 1 ~ pool_size
      if(sum(table_id) == 0){
        return(NA)
      }else{
        
        return(which.max(table_id))
      }
    })
    
    if(occupancy_threshold == TRUE){
      current_df <- ratio_dataframe[[i]]
      selected <- current_df[current_df$ratio <= 0.5,]
      selected <- selected[!is.na(selected$ratio), ]
      critical_position <- min(selected$time)
      
    }else{
      #first, find out the critical turnover time
      critical_position <- min(which(dominant_species_vec >= (max_species/2) + 2))
    }
    
    
    #get wanted sequence
    if(treatment == "after"){
      dominant_window <- dominant_species_vec[critical_position:Time]
    }else if(treatment == "before"){
      dominant_window <- dominant_species_vec[1:critical_position]
    }else{
      dominant_window <- dominant_species_vec[1:as.numeric(treatment)]
    }
    
    dominant_window <- dominant_window[!is.na(dominant_window)]
    
    #use diff function to find out the possible turnover number
    num_turnover <- sum(diff(dominant_window) != 0)
    
    #store into a vector
    num_vec[i] <- num_turnover
    
    
    #calculate true turnover events
    len <- length(dominant_window)
    seen <- dominant_window[1]
    new_dom <- 0
    redom <- 0
    
    if(len >= 2){
      
      
      for(j in 2:len){
        prev <- dominant_window[j - 1]
        current <- dominant_window[j]
        
        if(prev != current){
          
          if(current %in% seen){
            redom <- redom + 1
          }else{
            new_dom <- new_dom + 1
          }
        }
        seen <- c(seen, current)  
      }
      
    }
    #store into vector
    true_turnover[i] <- new_dom
    dom_again[i] <- redom
  }
  
  
  #turn into the plot data , first col is number(names), sec col is frequency`
  count_result <- table(num_vec)
  fake_turnover_num <- table(dom_again)
  true_turnover_num <- table(true_turnover)
  
  
  
  whole_turnover_data <- data.frame(Number = as.numeric(names(count_result)), Frequency = as.numeric(count_result), Model = model_name)
  
  fake_turnover_data <- data.frame(Number = as.numeric(names(fake_turnover_num)), Frequency = as.numeric(fake_turnover_num), Model = model_name)
  
  true_turnover_data <- data.frame(Number = as.numeric(names(true_turnover_num)), Frequency = as.numeric(true_turnover_num), Model = model_name)
  
  replicate_data <- data.frame(
    replicate = 1:attempts,
    whole = num_vec,
    true = true_turnover,
    fake = dom_again
  )
  
  return(list(whole_thing = whole_turnover_data, mutual_turnover = fake_turnover_data, wanted_turnover = true_turnover_data, replicate_data = replicate_data))
  
  
}