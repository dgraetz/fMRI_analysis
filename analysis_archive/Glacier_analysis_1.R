library(rio)
library(tidyverse)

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
         run_type = ifelse(run %% 2 == 0, "even", "odd")) %>%
  filter(category %in% c("beach", "gazebo")) %>%
  filter(run >= 4)

data_summary1 <- data2 %>%
  group_by(sub, run_type, category, trial) %>%
  summarize_at(vars(starts_with("X")), mean)

# cors <- expand.grid(sub = unique(data_summary1$sub),
#                     trial1 = unique(data_summary1$trial) %>% as.character(),
#                     trial2 = unique(data_summary1$trial) %>% as.character())
# 
# cors$run_type1 <- "even"
# cors$run_type2 <- "odd"
# cors$cor <- NA
# 
# for (i in 1:nrow(cors)){
#   temp <- data_summary1 %>%
#     filter(sub == cors$sub[i]) %>%
#     filter((trial == cors$trial1[i] & run_type == cors$run_type1[i]) |
#              (trial == cors$trial2[i] & run_type == cors$run_type2[i])) %>%
#     ungroup() %>%
#     select(starts_with("X"))
#   
#   v1 <- temp[1,] %>% unlist() %>% as.vector()
#   v2 <- temp[2,] %>% unlist() %>% as.vector()
#   cors$cor[i] <- cor(v1, v2, use = "pairwise.complete.obs")
#   print(i)
# }


library(doParallel)
library(foreach)
library(doSNOW)

cl <- makeCluster(10)
registerDoParallel(cl)


#for (subj in unique(data_summary1$sub)){
cors <- foreach (subj = unique(data_summary1$sub), .packages = "tidyverse", .verbose = TRUE) %dopar% {
  sub_data <- data_summary1 %>% ungroup() %>% filter(sub == subj)
  return_df <- expand.grid(trial1 = unique(data_summary1$trial),
                           trial2 = unique(data_summary1$trial),
                           run_type1 = "odd",
                           run_type2 = "even",
                           sub = subj,
                           cor = NA)
  
  for(trial1 in unique(data_summary1$trial)){
    
    v1 <- sub_data %>% 
      filter(trial == trial1 & run_type == "odd") %>%
      as.numeric() %>%
      na.omit()
    
    for (trial2 in unique(data_summary1$trial)){
      v2 <- sub_data %>% 
        filter(trial == trial2 & run_type == "even") %>%
        as.numeric() %>%
        na.omit()
      
      return_df[return_df$trial1 == trial1 & return_df$trial2 == trial2,]$cor <- cor(v1, v2)
      #iter <- iter+1
      #print(iter)
      
    }
    #print(trial1)
  }
  #print(subj)
  return(return_df)
}
beepr::beep()

cors <- bind_rows(cors)
cors$roi <- roi

saveRDS(cors, paste0("cors_late_", roi, ".RDS"))



cors_agg <- cors %>%
  group_by(trial1, trial2) %>%
  summarize(cor = mean(cor))

cors_agg <- cors_agg %>%
  mutate(category1 = gsub("[[:digit:]]*", "",  trial1),
         category2 = gsub("[[:digit:]]*", "",  trial2),
         overlap   = ifelse(category1 == category2, "within", "across"),
         overlap   = ifelse(trial1 == trial2, "withinitem", overlap))


cors_agg2 <- cors_agg %>%
  group_by(overlap) %>%
  summarize(M = mean(cor))

cors_agg$trial1 <- factor(cors_agg$trial1, levels = c(paste0("beach", 0:23), paste0("gazebo", 0:23)))
cors_agg$trial2 <- factor(cors_agg$trial2, levels = c(paste0("beach", 0:23), paste0("gazebo", 0:23)))

ggplot(cors_agg, aes(x = trial1, y = trial2, fill = cor))+
  geom_tile()+
  #scale_fill_gradient(low = "blue", high = "yellow")+
  scale_fill_viridis_c()+
  scale_y_discrete(limits = rev)+
  geom_vline(xintercept = 24.5)+
  geom_hline(yintercept = 24.5)+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#############
evc <- readRDS("cors_early_evc.RDS")
ca23 <- readRDS("cors_late_ca23dg-body.RDS")

all_rois <- bind_rows(evc, ca23)

all_rois_agg <- all_rois %>%
  group_by(roi, trial1, trial2) %>%
  summarize(cor = mean(cor))

ggplot(all_rois_agg, aes(x = trial1, y = trial2, fill = cor))+
  geom_tile()+
  #scale_fill_gradient(low = "blue", high = "yellow")+
  scale_fill_viridis_c()+
  scale_y_discrete(limits = rev)+
  facet_wrap(~roi)+
  geom_vline(xintercept = 24.5)+
  geom_hline(yintercept = 24.5)+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


all_rois <- all_rois %>% 
  pivot_wider(id_cols = c(sub, trial1, trial2, run_type1, run_type2), 
              names_from = roi, 
              values_from = cor) %>%
  rename(ca23dg_body = "ca23dg-body") %>%
  mutate(category1 = gsub("[[:digit:]]*", "",  trial1),
         category2 = gsub("[[:digit:]]*", "",  trial2),
         overlap   = ifelse(category1 == category2, "within", "across"),
         overlap   = ifelse(trial1 == trial2, "withinitem", overlap))


all_rois_agg <- all_rois %>%
  group_by(trial1, trial2, category1, category2, overlap) %>%
  summarize(ca23dg_body = mean(ca23dg_body),
            evc = mean(evc))

ggplot(all_rois_agg %>% filter(overlap != "between"), aes(x = evc, y = ca23dg_body, color = overlap))+
  geom_point()+
  #geom_smooth(method = "loess")+
  facet_grid(category1~category2)+
  theme_classic()

library(lmerTest)

lmer(ca23dg_body ~ poly(evc, 2) + category1 + (1|sub), all_rois %>% filter(overlap == "within")) %>% summary()
lm(ca23dg_body ~ poly(scale(evc, center = TRUE, scale = FALSE), 2) * category1,  all_rois %>% filter(overlap == "within")) %>% summary()

