library(rio)
library(tidyverse)
library(doParallel)
library(foreach)
library(doSNOW)
library(correlation)

roi <- "ca23dg-body"

data_files <- list.files("../data", pattern = roi, recursive = TRUE, full.names = TRUE)
data <- list()
for (i in 1:length(data_files)){
  data[[i]] <- read.csv(data_files[i])
  #print(ncol(data[[i]]))
}
data <- bind_rows(data)

data2 <- data %>% 
  select(sub, roi, run, trial, starts_with("x"), -X) %>%
  filter(sub != "sub-GLACIER10") %>%
  mutate(category = ifelse(grepl("beach", trial), "beach", 
                           ifelse(grepl("gazebo", trial), "gazebo", trial)), .after = trial,
         run = gsub("run-", "", run) %>% as.numeric(), 
         run_type = ifelse(run %% 2 == 0, "even", "odd"),
         run_group = case_when(run %in% c(1, 2) ~ 1,
                               run %in% c(3, 4) ~ 2,
                               run %in% c(5, 6) ~ 3,
                               run %in% c(7, 8) ~ 4)) %>%
  filter(category %in% c("beach", "gazebo")) 

data_summary1 <- data2 %>%
  group_by(sub, run_type, run_group, category, trial) %>%
  summarize_at(vars(starts_with("X")), mean)

cl <- makeCluster(10)
registerDoParallel(cl)


#for (subj in unique(data_summary1$sub)){
cors <- foreach (subj = unique(data_summary1$sub), .packages = "tidyverse", .verbose = TRUE) %dopar% {
  
  sub_data <- data_summary1 %>% 
    ungroup() %>% 
    filter(sub == subj)
  
  return_df <- expand.grid(trial1 = unique(data_summary1$trial),
                           trial2 = unique(data_summary1$trial),
                           run_group = unique(data_summary1$run_group),
                           sub = subj,
                           cor = NA)
  
  for(rg in unique(data_summary1$run_group)){
    
    rungroup <- sub_data %>%
      filter(run_group == rg)
    
    for(trial1 in unique(data_summary1$trial)){
      
      v1 <- rungroup %>% 
        filter(trial == trial1)
      v1_odd <- v1 %>%
        filter(run_type == "odd") %>%
        as.numeric() %>%
        na.omit()
      
      v1_even <- v1 %>%
        filter(run_type == "even") %>%
        as.numeric() %>%
        na.omit()
      
      for (trial2 in unique(data_summary1$trial)){
        
        v2 <- rungroup %>% 
          filter(trial == trial2)
        
        v2_odd <- v2 %>%
          filter(run_type == "odd") %>%
          as.numeric() %>%
          na.omit()
        
        v2_even <- v2 %>%
          filter(run_type == "even") %>%
          as.numeric() %>%
          na.omit()
        
        cor_odd_even <- cor(v1_odd, v2_even)
        cor_even_odd <- cor(v1_even, v2_odd)
        
        return_df[return_df$run_group == rg & return_df$trial1 == trial1 & return_df$trial2 == trial2,]$cor <- mean(c(cor_odd_even, cor_even_odd))
        return_df[return_df$run_group == rg & return_df$trial1 == trial2 & return_df$trial2 == trial1,]$cor <- mean(c(cor_odd_even, cor_even_odd))
        #iter <- iter+1
        #print(iter)
        
      }
      #print(trial1)
    }
    
  }
  #print(subj)
  return(return_df)
}


cors <- bind_rows(cors)
cors$roi <- roi

cors$trial1 <- factor(cors$trial1, levels = c(paste0("beach", 0:23), paste0("gazebo", 0:23)))
cors$trial2 <- factor(cors$trial2, levels = c(paste0("beach", 0:23), paste0("gazebo", 0:23)))

saveRDS(cors, paste0("cors_", roi, "2.RDS"))
