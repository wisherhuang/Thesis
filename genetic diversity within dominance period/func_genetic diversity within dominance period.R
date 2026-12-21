single_turnover_genetic_with_highdomi_v2 <- function(attempts = 300, pool_size = 30, trait_num = 5, file_path, threshold = 0.5, boundary_df, time_metric = 2){
  
  #create a list to store the dominant genetic diversity at n certain time metrics (each length = 300)
  inverse_simpson_all <- vector("list", time_metric)
  
  for (j in 1:time_metric) {
    inverse_simpson_all[[j]] <- numeric(attempts)
  }
  
  for (n in 1: attempts) {
    #input data
    file_name <- paste0(file_path, "\\simulation_", n , ".rds")
    Sim <- readRDS(file_name)
    Time <- Sim$param_list$time
    comm <- Sim$output$full_patch_time[ , , 1]
    gene_rec <- Sim$output$full_patch_time_trait[ , , 1]
    
    #vectorized dominant species
    dominant_species_vec <- apply(comm, 2, function(x){
      table_id <- tabulate(x, nbins = pool_size) #ignore 0 , calculate the frequency of species ID 1 ~ pool_size
      if(sum(table_id) == 0){
        return(NA)
      }else{
        
        return(which.max(table_id))
      }
    })
    
    #detect occupancy threshold time point
    critical_position <- boundary_df$time_wanted[boundary_df$replicates == n]
    
    #subset all time points before and including the boundary
    early_region_domancy_0 <- dominant_species_vec[1:critical_position]
    
    #find the last early-successional dominant at or before boundary
    early_position <- which(early_region_domancy_0 < 17)
    
    #three different case(normal, first is critical, and short prev)
    
    #if no early-successional dominant occurs before or at boundary
    if(length(early_position) == 0){
      
      for (k in 1:time_metric) {
        
        inverse_simpson_all[[k]][n] <- NA
      }
      
      cat("In simulation", n, ", no early-successional dominant before or at boundary\n")
      
    }else{
      
      #subset up to the last early-successional dominant
      last_early_position <- max(early_position)
      
      early_region_domancy <- early_region_domancy_0[1:last_early_position]
      early_region_domancy <- early_region_domancy[is.na(early_region_domancy) == FALSE]
      
      #find the range for the previous turnover
      d <- which(diff(early_region_domancy) != 0)
      
      if(length(d) == 0){  #d = 0 means before critical turnover, there's only 1 dominant species
        prev_turnover_occur <- 1
      } else {
        prev_turnover_occur <- max(d) + 1
      }
      
      prev_turnover_region <- early_region_domancy[prev_turnover_occur:length(early_region_domancy)]
      
      previous_dominant <- prev_turnover_region[1] #just to know who is the dominant species
      
      whole_length <- length(prev_turnover_region)
      
      if(whole_length < time_metric && whole_length >= 1){
        
        
        # 7/15 update, Now we make short previous stage NA
        for (k in 1:time_metric) {
          inverse_simpson_all[[k]][n] <- NA
        }
        
        cat("In simulation", n, ", previous dominant species only last for \n", whole_length
            , "years\n")
        
        
      }else{
        
        cat("In simulation", n ,", previous dominant species last more than", time_metric,  "years\n")
        
        #find the time metric
        
        for(k in 1:time_metric){
          
          posi_wanted <- c(1, whole_length)[k]
          
          posi_whole_scale <- last_early_position - whole_length +
            posi_wanted
          
          #subset the species/genetic record of the selected time
          comm_wanted <- comm[, posi_whole_scale]
          gene_rec_wanted <- gene_rec[, posi_whole_scale]
          
          ###26/08/06 updated ---- 只在第一次 (k==1) 檢查 co-dominant ratio ---- ###
          if(k == 1){
            species_count <- tabulate(comm_wanted, nbins = pool_size)
            sorted_count <- sort(species_count, decreasing = TRUE)
            
            co_dominant_ratio <- ifelse(is.na(sorted_count[2]), 0, sorted_count[2] / sorted_count[1])
            
            
            
            if(co_dominant_ratio >= threshold){
              #不符合條件,整個attempt都設NA,並跳出k迴圈
              for(h in 1:time_metric){
                inverse_simpson_all[[h]][n] <- NA
              }
              
              cat("In simulation", n, ", co-dominant ratio at first time metric >=", threshold, ",skipped\n")
              
              break
            }
          }
          ### -------------------------------------------------- ###
          
          
          #only subset the genetic information of dominant species
          gene_rec_wanted <- gene_rec_wanted[comm_wanted == previous_dominant]
          
          #get the information of genetic diversity
          counts <- tabulate(gene_rec_wanted, nbins = trait_num)
          
          #calaulate p_i
          p_i <- counts / sum(counts)
          
          #Inverse Simpson
          p_i <- p_i[p_i >0]
          inverse_simpson_all[[k]][n] <- 1 / sum(p_i^2)
        }
        
      }
      
    }
    
  }
  
  return(inverse_simpson_all)
  
}
