### duration
Plot_freqbar_V3 <- function(attempts = 300,
                            filepath,
                            before = TRUE,
                            pool_size = 30,
                            treatment = "true_turnover",
                            occupancy_threshold = TRUE,
                            ratio_dataframe){
  
  # store lasting time from all replicates
  all_lasting_time <- list()
  
  # record how many co-dominant events are ignored
  count <- 1
  
  
  for(i in 1:attempts){
    
    simulation_path <- paste0(filepath, "//simulation_", i, ".rds")
    Sim <- readRDS(simulation_path)
    comm <- Sim$output$full_patch_time[ , , 1]
    
    
    
    # Get dominant species at each time step
    
    
    mode_vector <- apply(comm, 2, function(x){
      
      tab <- tabulate(x, nbins = pool_size)
      
      # no species in the community
      if(sum(tab) == 0){
        
        return(NA)
        
      }else{
        
        mode <- which(tab == max(tab))
        
        # co-dominance
        if(length(mode) > 1){
          
          cat("there has", count,
              "ignored co-dominant events in replicates",
              i, "\n")
          
          count <<- count + 1
          
          # choose the species with smaller ID
          return(mode[1])
          
        }else{
          
          return(mode)
          
        }
      }
    })
    
    
    
    # Find critical turnover position
    
    
    if(occupancy_threshold == TRUE){
      current_df <- ratio_dataframe[[i]]
      selected <- current_df[current_df$ratio <= 0.5,]
      selected <- selected[!is.na(selected$ratio), ]
      critical_position <- min(selected$time)
      
    }else{
      #first, find out the critical turnover time
      critical_position <- min(which(dominant_species_vec >= (max_species/2) + 2))
    }
    
    
    
    # BEFORE critical turnover
    
    
    if(before == TRUE){
      
      # subset all time points BEFORE critical turnover
      wanted_region_domancy <- mode_vector[
        1:(critical_position - 1)
      ]
      
      
      # use diff() to find turnover events
      difference_pre <- diff(wanted_region_domancy)
      
      # remove NA caused by the empty period
      # at the beginning of simulation
      difference <- difference_pre[
        is.na(difference_pre) == FALSE
      ]
      
      # positions of turnover events
      turnover <- which(difference != 0)
      
      
      # Because diff() and removing NA shift the positions,
      # add them back to recover the original time scale
      turnover_time <- turnover +
        1 +
        (length(difference_pre) - length(difference))
      
      
      # first time point at which species colonize
      start <- 1 +
        length(difference_pre) -
        length(difference)
      
      
      # boundaries of dominance bouts
      series <- c(
        start,
        turnover_time,
        critical_position
      )
      
      
      # lasting time of every dominance bout
      lasting_time <- diff(series)
      
      
      # dominant species corresponding to each dominance bout
      #
      # The last element of series is the END of the last bout,
      # so we only use the first to second-last elements.
      dominant_species <- mode_vector[
        series[1:(length(series) - 1)]
      ]
      
      
      
      
      # AFTER critical turnover
      
      
    }else{
      
      before_criti <- length(
        mode_vector[1:(critical_position - 1)]
      )
      
      
      # subset all time points AFTER critical turnover
      wanted_region_domancy <- mode_vector[
        critical_position:length(mode_vector)
      ]
      
      
      # use diff() to find turnover events
      difference_pre <- diff(wanted_region_domancy)
      
      # remove NA
      difference <- difference_pre[
        is.na(difference_pre) == FALSE
      ]
      
      # positions of turnover events
      turnover <- which(difference != 0)
      
      
      # Add the period before critical turnover back
      # to recover the whole-simulation time scale
      turnover_time <- turnover +
        1 +
        before_criti +
        (length(difference_pre) - length(difference))
      
      
      # boundaries of dominance bouts
      series <- c(
        critical_position,
        turnover_time,
        dim(comm)[2] + 1
      )
      
      
      # lasting time of every dominance bout
      lasting_time <- diff(series)
      
      
      # dominant species corresponding to each dominance bout
      dominant_species <- mode_vector[
        series[1:(length(series) - 1)]
      ]
    }
    
    
    
    # Select turnover treatment
    
    
    if(treatment == "true_turnover"){
      
      # duplicated() returns TRUE if a species
      # has already appeared earlier in this window
      #
      # Therefore !duplicated() keeps only the
      # FIRST dominance bout of each species
      
      true_bout <- !duplicated(dominant_species)
      
      # only keep lasting times associated
      # with first-time dominant species
      lasting_time <- lasting_time[true_bout]
      
      
    }else if(treatment == "all_turnover"){
      
      # keep everything, same as V2
      lasting_time <- lasting_time
      
      
    }else{
      
      stop(
        "treatment must be either 'all_turnover' or 'true_turnover'"
      )
    }
    
    
    
    # Store result of this replicate
    
    
    all_lasting_time[[i]] <- lasting_time
    
  }
  
  
  
  # Combine all replicates
  
  
  final_vector <- unlist(all_lasting_time)
  
  return(final_vector)
  
}