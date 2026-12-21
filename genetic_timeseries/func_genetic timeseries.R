## plot for genetic time series
library(ggplot2)
library(dplyr)
library(viridisLite)

plot_timeseries_gene <- function(file_path, attempts = 300, pool_size = 30, trait_num = 5, single_plot = FALSE, sim_id = 1){
  #set working directory
  setwd(file_path)
  
  #fix the color for all species
  species_col <- rainbow(pool_size)
  names(species_col) <- as.character(1:pool_size)
  species_col["NA"] <- 'grey'  #delete it after checking
  
  #get the data
  if(single_plot == FALSE){
    
    #create the lists for store all attempts data
    all_sim_list <- list()
    all_turnover_list <- list()
    
    for(i in 1:attempts){
      #input data
      file_name <- paste0(file_path, "\\simulation_", i , ".rds")
      Sim <- readRDS(file_name)
      Time <- Sim$param_list$time
      species_matrix <- Sim$output$full_patch_time[ , , 1]
      genetic_matrix <- Sim$output$full_patch_time_trait[ , ,1]
      
      #plot dataframe
      gene_timeseries_df <- data.frame(sim_time = 1:Time)
      
      #create a vector to store the dominant species every time
      dominant_species_vec <- apply(species_matrix, 2, function(x){
        table_id <- tabulate(x, nbins = pool_size) #ignore 0 , calculate the frequency of species ID 1 ~ pool_size
        if(sum(table_id) == 0){
          return(NA)
        }else{
          
          return(which.max(table_id))
        }
      })
      
      #bind the data frame
      gene_timeseries_df$dominant_species <-  as.character(dominant_species_vec)
      
      
      #get turnover time points for draw the vline
      turnover_time <- which(diff(dominant_species_vec) != 0) + 1
      

      if (length(turnover_time) > 0) {
        all_turnover_list[[i]] <- data.frame(
          simulation_id = paste0("simulation_", i),
          t_time = turnover_time
        )
      } else {

        all_turnover_list[[i]] <- data.frame(
          simulation_id = paste0("simulation_", i),
          t_time = NA
        )
      }
      
      
      #get inverse Simpson index in genetic data
      #create a vector to store the dominant species genetic diversity (inverse Simpson) at every time point
      inverse_simpson <- vector(mode = "numeric", length = Time) 
      
      for(j in 1: Time){
        focal_genetic <- genetic_matrix[, j][species_matrix[,j] == dominant_species_vec[j]]
        
        if(is.na(dominant_species_vec[j]) == TRUE){
          inverse_simpson[j] <- 0  #time = 1, no individuals
        }else{
          counts <- tabulate(focal_genetic, nbins = trait_num)
          
          #calaulate p_i
          p_i <- counts / sum(counts)
          
          #Inverse Simpson
          p_i <- p_i[p_i >0]
          inverse_simpson[j] <- 1 / sum(p_i^2)
        }
      }
      # finish the data frame
      gene_timeseries_df$inverse_simpson <- inverse_simpson
      gene_timeseries_df$simulation_id <- paste0("simulation_", i)
      
      all_sim_list[[i]] <- gene_timeseries_df
    }
    ##combine all plot data for plot
    full_plot_df <- bind_rows(all_sim_list)
    full_turnover_df <- bind_rows(all_turnover_list) 
    
    ##every 6 figures in one page
    full_plot_df <- full_plot_df %>%
      mutate(
        simulation_num = as.numeric(gsub("simulation_", "", simulation_id)),
        page_id = (simulation_num - 1) %/% 6 + 1
      )
    
    full_turnover_df <- full_turnover_df %>%
      mutate(
        simulation_num = as.numeric(gsub("simulation_", "", simulation_id)),
        page_id = (simulation_num - 1) %/% 6 + 1
      )
    
    ##plot and save the figure
    output_dir <- "genetic_timeserise"
    if(!dir.exists(output_dir)) dir.create(output_dir)
    
    total_pages <- max(full_plot_df$page_id)
    
    for (p in 1:total_pages) {
      

      df_subset     <- full_plot_df %>% filter(page_id == p)
      turnover_subset <- full_turnover_df %>% filter(page_id == p)
      
  
      p_obj <- ggplot(df_subset, aes(x = sim_time, y = inverse_simpson)) +

        geom_line(aes(color = dominant_species, group = interaction(simulation_id, 1)), size = 0.5) +
        

        geom_vline(data = turnover_subset, aes(xintercept = t_time), 
                   linetype = "dashed", color = "#e74c3c", alpha = 0.5) +

        scale_color_manual(values = species_col) +

        facet_wrap(~simulation_id, ncol = 2, nrow = 3) + 
        

        labs(
          title = paste("Genetic time series — Batch", p),
          x = "Time",
          y = "Inverse Simpson Index",
          color = "Dominant Species ID"
        ) +
        theme(
          legend.position = "bottom",
          strip.background = element_rect(fill = "#f5f5f5", color = NA),
          strip.text = element_text(face = "bold", size = 8),
          panel.border = element_rect(color = "grey85", fill = NA)
        )+
        theme_minimal() 

      file_output_path <- file.path(output_dir, paste0("Genetic_timeserise_Page_", p, ".png"))
      ggsave(file_output_path, plot = p_obj, width = 16, height = 12, dpi = 200, bg = "white")
      
      message("Finished: ", p, " / ", total_pages, " page into", file_output_path)
    }
    
    message("All done!")
  }else{
    #draw a simulation file
    random_num <- sim_id
    #sample(1:attempts, size = 1)
    
    file_name <- paste0(file_path, "\\simulation_", random_num , ".rds")
    Sim <- readRDS(file_name)
    Time <- 500
    # Sim$param_list$time
    
    species_matrix <- Sim$output$full_patch_time[ ,1:Time , 1]
    genetic_matrix <- Sim$output$full_patch_time_trait[ ,1:Time ,1]
    
    #plot dataframe
    gene_timeseries_df <- data.frame(sim_time = 1:Time)
    
    #create a vector to store the dominant species every time
    dominant_species_vec <- apply(species_matrix, 2, function(x){
      table_id <- tabulate(x, nbins = pool_size) #ignore 0 , calculate the frequency of species ID 1 ~ pool_size
      if(sum(table_id) == 0){
        return(NA)
      }else{
        
        return(which.max(table_id))
      }
    })
    
    #bind the data frame
    gene_timeseries_df$dominant_species <-  as.character(dominant_species_vec)
    
    
    #get turnover time points for draw the vline
    turnover_time <- which(diff(dominant_species_vec) != 0) + 1
    
    turnover_df <- data.frame(t_time = turnover_time)
    
    #get inverse Simpson index in genetic data
    #create a vector to store the dominant species genetic diversity (inverse Simpson) at every time point
    inverse_simpson <- vector(mode = "numeric", length = Time) 
    
    for(j in 1: Time){
      focal_genetic <- genetic_matrix[, j][species_matrix[,j] == dominant_species_vec[j]]
      
      if(is.na(dominant_species_vec[j]) == TRUE){
        inverse_simpson[j] <- 0  #time = 1, no individuals
      }else{
        counts <- tabulate(focal_genetic, nbins = trait_num)
        
        #calaulate p_i
        p_i <- counts / sum(counts)
        
        #Inverse Simpson
        p_i <- p_i[p_i >0]
        inverse_simpson[j] <- 1 / sum(p_i^2)
      }
    }
    # finish the data frame
    gene_timeseries_df$inverse_simpson <- inverse_simpson
    gene_timeseries_df$simulation_id <- paste0("simulation_", random_num)
    
    ## plot it
    
    p_single <- ggplot(gene_timeseries_df, aes(x = sim_time, y = inverse_simpson)) +
 
      geom_line(aes(color = dominant_species, group = 1), size = 0.8) +
      

      geom_vline(data = turnover_df, aes(xintercept = t_time), 
                 linetype = "dashed", color = "#e74c3c", alpha = 0.5) +

      scale_color_manual(values = species_col) +

      
      labs(
        title = paste("Genetic time series — Simulation No.", random_num),
        x = "Time",
        y = "Inverse Simpson Index",
        color = "Dominant Species ID"
      ) +
      theme(
        legend.position = "bottom",
        strip.background = element_rect(fill = "#f5f5f5", color = NA),
        strip.text = element_text(face = "bold", size = 8),
        panel.border = element_rect(color = "grey85", fill = NA)
      )+
      theme_minimal() 
    return(p_single)
  }
  
}
