library(rio)
library(tidyverse)

failed_glms <- list.files("failed_glms/", pattern = "tsv", recursive = TRUE, full.names = TRUE)
failed_glms_ID <- str_extract(failed_glms, "(?<=GLACIER)[[:digit:]]+(?=_)")
failed_glms_run <- str_extract(failed_glms, "(?<=run-)[[:digit:]]+(?=_)")

  
failed_glms_data <- lapply(1:length(failed_glms), function(x){
  failed_glms[x] %>%
    import(na.strings= "n/a") %>%
    select(dvars, std_dvars, framewise_displacement) %>%
    mutate(sub = failed_glms_ID[x] %>% as.numeric(),
           run = failed_glms_run[x] %>% as.numeric(),
           TR = 1:n(),
           Time = TR*2, .before = dvars) 
}) %>%
  bind_rows()

subs <- failed_glms_data$sub %>% unique()

behavior <- list.files(paste0("behavioral_data/sub", subs), pattern = "exposure[[:digit:]]+_timing", recursive = TRUE, full.names = TRUE)
behavior_data <- lapply(behavior, import) %>%
  bind_rows() %>%
  mutate(run = round+1,
         Time = round(design_onset)) %>%
  filter(stimli != "fixation", !grepl("resp", stimli))


failed_glms_data <- left_join(failed_glms_data, behavior_data)

goodTRs <- list.files("failed_glms/goodTRs/", pattern = "_good", recursive = TRUE, full.names = TRUE)
goodTRs_ID <- str_extract(goodTRs, "(?<=GLACIER)[[:digit:]]+")
goodTRs_run <- str_extract(goodTRs, "[[:digit:]]+(?=_good)")
goodTRs_data <- lapply(1:length(goodTRs), function(x){
  read.table(goodTRs[x]) %>%
    mutate(sub = goodTRs_ID[x] %>% as.numeric(),
           run = goodTRs_run[x] %>% as.numeric(),
           TR = 1:n(),
           Time = TR*2,
           is_good_TR = V1) %>%
    select(-V1)
}) %>%
  bind_rows() 


failed_glms_data <- left_join(failed_glms_data, goodTRs_data) 


where_glm_failed <- data.frame(sub = c(100, 113, 119, 123, 133),
                               run = c(1, 1, 4, 2, 1),
                               Time = c(30, 30, 234, 12, 72))

ggplot(failed_glms_data, aes(x = Time, y = framewise_displacement))+
  geom_line(color = "black")+
  geom_hline(aes(yintercept = 0.5), color = "red", linetype = "dashed")+
  geom_vline(data = where_glm_failed, aes(xintercept = Time), color = "red", lwd = 1.5)+
  geom_point(data = goodTRs_data %>%
               filter(is_good_TR == 0), aes(y = 0), color = "red", pch = "|", size = 2)+
  facet_grid(sub~run)+
  coord_cartesian(ylim = c(0, 0.8))+
  labs(title = "Framewise Displacement",
       subtitle = "Current Threshold: 0.5",
       y = "Framewise Displacement")+
  theme_classic()

ggplot(failed_glms_data, aes(x = Time, y = std_dvars))+
  geom_line(color = "black")+
  geom_hline(aes(yintercept = 1.5), color = "red", linetype = "dashed")+
  geom_vline(data = where_glm_failed, aes(xintercept = Time), color = "red", lwd = 1.5)+
  geom_point(data = goodTRs_data %>%
               filter(is_good_TR == 0), aes(y = 0), color = "red", pch = "|", size = 2)+
  facet_grid(sub~run)+
  coord_cartesian(ylim = c(0, 2.5))+
  labs(title = "Standardized DVARS",
       subtitle = "Current Threshold: 1.5",
       y = "DVARS")+
  theme_classic()


#16 TRs after onset

scenes <- failed_glms_data %>%
  group_by(sub, run, stimli) %>%
  slice(1) %>%
  filter(!is.na(stimli)) %>%
  select(TR) %>% 
  arrange(sub, run, TR) %>%
  mutate(N_good_TR = NA,
         min_fd = NA,
         mean_fd = NA,
         max_fd = NA,
         min_dvars = NA,
         mean_dvars = NA,
         max_dvars = NA,)


for(i in 1:nrow(scenes)){
  tmp <- failed_glms_data %>% 
    filter(sub == scenes$sub[i],
           run == scenes$run[i],
           TR %in% c((scenes$TR[i]+1) : (scenes$TR[i]+16)))
  
  scenes$N_good_TR[i] <- sum(tmp$is_good_TR)
  scenes$min_fd[i] <- min(tmp$framewise_displacement, na.rm = TRUE)
  scenes$mean_fd[i] <- mean(tmp$framewise_displacement, na.rm = TRUE)
  scenes$max_fd[i] <- max(tmp$framewise_displacement, na.rm = TRUE)
  scenes$min_dvars[i] <- min(tmp$std_dvars, na.rm = TRUE)
  scenes$mean_dvars[i] <- mean(tmp$std_dvars, na.rm = TRUE)
  scenes$max_dvars[i] <- max(tmp$std_dvars, na.rm = TRUE)
}


scenes %>%
  filter(N_good_TR == 0) %>%
  select(sub, run, stimli, min_fd, min_dvars)



