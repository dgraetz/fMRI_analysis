library(rio)
library(tidyverse)
library(doParallel)
library(foreach)
library(doSNOW)
library(correlation)

#function to calculate within-subjects data that can be used to calculate within-subjects errorbars
normWS <- function(d ,s, dv, between = NULL) {
  eval(substitute(d %>%
                    dplyr::group_by(s, between) %>%
                    dplyr::mutate(sAV = mean(dv, na.rm = TRUE)) %>%
                    dplyr::group_by(between) %>% #this is grouping by between subjects variables
                    dplyr::mutate(gAV = mean(dv, na.rm = TRUE)) %>%
                    dplyr::mutate(DV_n = dv - sAV + gAV), list(s = as.name(s), 
                                                               dv = as.name(dv),
                                                               between = as.name(between))))
}

roi <- "ca23dg_t1"
roi <- "ca23dg-body"
roi <- "ppa"
roi <- "evc"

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
                               run %in% c(7, 8) ~ 4),
         # run_group = case_when(run %in% c(1, 2) ~ 1,
         #                       run %in% c(3, 4) ~ 1,
         #                       run %in% c(5, 6) ~ 2,
         #                       run %in% c(7, 8) ~ 2)
         ) %>%
  filter(category %in% c("beach", "gazebo")) 

#this averages across runs if run_group*run_type is not number of runs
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

saveRDS(cors, paste0("cors_", roi, "3.RDS"))

# cors_agg <- cors %>%
#   group_by(trial1, trial2) %>%
#   summarize(cor = mean(cor))
# 
# cors_agg_wide <- pivot_wider(cors_agg, names_from = trial2, values_from = cor) %>% ungroup() %>% select(-1) %>% as.matrix()
# 
# soroush <- readxl::read_xlsx("C:/Users/domin/Downloads/EVC Pairwise similarity.xlsx", col_names = FALSE) %>% as.matrix()
# 
# cor(as.vector(cors_agg_wide), as.vector(soroush))


#behavioral data: C:\Users\domin\Dropbox\Glacier\behavior-design\fMRI-scan\behavioral-code\data\sub01

behavioral <- "C:/Users/domin/Dropbox/Glacier/behavior-design/fMRI-scan/behavioral-code/data/"
exposure_files <- list.files(behavioral, pattern = "exposure[[:digit:]]*_behav", recursive = TRUE, full.names = TRUE)

exposure <- list()
for (i in 1:length(exposure_files)){
  exposure[[i]] <- import(exposure_files[i])
}

exposure <- bind_rows(exposure)
exposure <- exposure %>%
  group_by(sub, scene) %>%
  summarize(training = category[1])


ppa <- readRDS("cors_ppa2.RDS")
ca23_body <- readRDS("cors_ca23dg-body2.RDS")
ca23 <- readRDS("cors_ca23dg_t12.RDS")
evc <- readRDS("cors_evc2.RDS")

ppa <- readRDS("cors_ppa3.RDS")
ca23_body <- readRDS("cors_ca23dg-body3.RDS")
ca23 <- readRDS("cors_ca23dg_t13.RDS")
evc <- readRDS("cors_evc3.RDS")

all_rois <- bind_rows(ppa, ca23_body, ca23, evc)
all_rois$sub <- gsub("sub-GLACIER0", "", all_rois$sub)
all_rois$sub <- gsub("sub-GLACIER", "", all_rois$sub)
all_rois$sub <- all_rois$sub %>% as.numeric()

all_rois <- left_join(all_rois, exposure %>% rename(trial1 = scene), by = c("sub", "trial1")) %>% rename(training1 = training)
all_rois <- left_join(all_rois, exposure %>% rename(trial2 = scene), by = c("sub", "trial2")) %>% rename(training2 = training)

all_rois <- all_rois %>%
  mutate(category1 = gsub("[[:digit:]]*", "",  trial1),
         category2 = gsub("[[:digit:]]*", "",  trial2),
         overlap   = ifelse(category1 == category2, "within", "across"),
         overlap   = ifelse(trial1 == trial2, "withinitem", overlap))

cors_agg_ID <- all_rois %>%
  group_by(sub, roi, run_group, overlap, trial1, trial2) %>%
  summarize(cor = mean(cor)) %>%
  group_by(sub, roi, run_group, overlap) %>%
  summarize(cor = mean(cor)) %>%
  group_by(sub, roi, run_group) %>%
  summarize(within_diff = cor[overlap == "within"] - cor[overlap == "across"],
            within_item_diff = cor[overlap == "withinitem"] - cor[overlap == "across"]) %>%
  pivot_longer(cols = c(within_item_diff, within_diff), names_to = "measure")
  

ggplot(cors_agg_ID, aes(x = run_group, y = value, color = measure, group = interaction(measure, sub)))+
  geom_line()+
  facet_wrap(~roi)+
  theme_classic()


cors_agg <- cors_agg_ID %>%
  normWS(s = "sub", dv = "value", between = "measure") %>%
  mutate(value = DV_n) %>%
  group_by(roi, run_group, measure) %>%
  summarize(cor = mean(value),
            SD = sd(value),
            N = n(),
            SE = SD/sqrt(N),
            CI = abs(SE*(qt(.025, N - 1))))

pos <- position_dodge(width = 0.2)
ggplot(cors_agg, aes(x = run_group, y = cor, color = measure, group = measure))+
  geom_hline(yintercept = 0, linewidth = 0.1)+
  geom_line(position = pos)+
  geom_errorbar(aes(ymin = cor - CI, ymax = cor + CI),position = pos)+
  facet_wrap(~roi)+
  theme_classic()+
  ylim(-0.01, 0.015)



cors_agg_ID_training <- all_rois %>%
  mutate(overlap2 = ifelse(overlap == "across", overlap, training1)) %>%
  group_by(sub, roi, run_group, overlap, overlap2, trial1, trial2) %>%
  summarize(cor = mean(cor)) %>%
  group_by(sub, roi, run_group, overlap, overlap2) %>%
  summarize(cor = mean(cor)) %>%
  group_by(sub, roi, run_group) %>%
  mutate(within_diff_high = cor[overlap == "within" & overlap2 == "high"] - cor[overlap == "across"],
         within_item_diff_high = cor[overlap == "withinitem" & overlap2 == "high"] - cor[overlap == "across"],
         within_diff_low= cor[overlap == "within" & overlap2 == "low"] - cor[overlap == "across"],
         within_item_diff_low = cor[overlap == "withinitem" & overlap2 == "low"] - cor[overlap == "across"]) %>%
  pivot_longer(cols = c(within_diff_high, within_item_diff_high, within_diff_low, within_item_diff_low), names_to = "measure")

cors_agg_training <- cors_agg_ID_training %>%
  normWS(s = "sub", dv = "value", between = "measure") %>%
  mutate(value2 = DV_n) %>%
  group_by(roi, run_group, measure) %>%
  summarize(cor2 = mean(value2),
            cor = mean(value),
            SD = sd(value2),
            N = n(),
            SE = SD/sqrt(N),
            CI = abs(SE*(qt(.025, N - 1))))


pos <- position_dodge(width = 0.2)
ggplot(cors_agg_training %>% filter((measure == "within_diff_high"|measure == "within_diff_low")), aes(x = run_group, y = cor, color = measure, group = measure))+
  geom_hline(yintercept = 0, linewidth = 0.1)+
  geom_line(position = pos)+
  geom_errorbar(aes(ymin = cor - CI, ymax = cor + CI),position = pos)+
  facet_wrap(~roi)+
  theme_classic()


#############################################################################

similarity_evc_ca23dg <- all_rois %>%
  filter(overlap == "within") %>% 
  #mutate(run_group = ifelse(run_group <= 2, 1, 2)) %>%
  group_by(sub, roi, run_group, trial1, trial2, category1, training1) %>%
  summarize(cor = mean(cor)) %>%
  group_by(sub, roi,            trial1, trial2, category1, training1) %>%
  summarize(cor = mean(cor)) %>%
  group_by(sub, roi,            trial1, trial2, training1) %>%
  summarize(cor = mean(cor)) %>%
  pivot_wider(names_from = roi, values_from = cor) %>%
  janitor::clean_names()

ggplot(similarity_evc_ca23dg, aes(x = evc, y = ca23dg_body))+
  geom_point(alpha = 0.1)+
  geom_smooth(method = "lm", formula = y ~ x + I(x^2), size = 1)+
  facet_grid(~training1, scales = "free")+
  theme_classic()

for (i in unique(similarity_evc_ca23dg$sub)){
  ggplot(similarity_evc_ca23dg %>% filter(sub == i), aes(x = evc, y = ca23dg_body))+
    geom_point(alpha = 0.1)+
    geom_smooth(method = "lm", formula = y ~ x + I(x^2), size = 1)+
    facet_grid(run_group~training1, scales = "free")+
    labs(title = paste0("Subject: ", i))+
    theme_classic()
  ggsave(paste0(i, "plot.png"))
}

ggplot(similarity_evc_ca23dg, aes(x = evc, y = ca23dg_body))+
  #geom_point(alpha = 0.1)+
  geom_smooth()+
  facet_grid(~category1, scales = "free")+
  theme_classic()

library(lmerTest)
lmer(ca23dg_body ~ category1*poly(evc,2) + (category1*poly(evc,2)|sub), similarity_evc_ca23dg) %>% summary()

#############################################################################

similarity <- all_rois %>%
  group_by(sub, roi, run_group, overlap, trial1, trial2) %>%
  summarize(cor = mean(cor)) %>%
  group_by(sub, roi           , overlap, trial1, trial2) %>%
  summarize(cor = mean(cor)) %>%
  pivot_wider(names_from = "roi", values_from = cor) %>%
  janitor::clean_names()
  

ggplot(similarity, aes(x = ppa, y = ca23dg_body, color = overlap)) +
  geom_point(alpha = 0.01)+
  geom_smooth() +
  facet_grid(overlap~sub)+
  theme_classic()


# cors_agg2 <- cors_agg %>%
#   group_by(overlap, run_group) %>%
#   summarize(M = mean(cor))
# 
# cors_agg2_diff <- cors_agg2 %>%
#   group_by(run_group) %>%
#   summarize(diff_within = M[overlap == "within"] - M[overlap == "across"],
#             diff_within_item = M[overlap == "withinitem"] - M[overlap == "across"])
# 
# #cors_agg$trial1 <- factor(cors_agg$trial1, levels = c(paste0("beach", 0:23), paste0("gazebo", 0:23)))
# #cors_agg$trial2 <- factor(cors_agg$trial2, levels = c(paste0("beach", 0:23), paste0("gazebo", 0:23)))
# 
# ggplot(cors_agg2, aes(x = run_group, y = M, color = overlap))+
#   geom_line()
# 
# 
# ggplot(cors_agg2_diff, aes(x = run_group))+
#   geom_line(aes(y = diff_within), color = "red")+
#   geom_line(aes(y = diff_within_item), color = "blue")
# 
# ggplot(cors_agg, aes(x = trial1, y = trial2, fill = cor))+
#   geom_tile()+
#   #scale_fill_gradient(low = "blue", high = "yellow")+
#   scale_fill_viridis_c()+
#   scale_y_discrete(limits = rev)+
#   geom_vline(xintercept = 24.5)+
#   geom_hline(yintercept = 24.5)+
#   theme(axis.text.x = element_text(angle = 45, hjust = 1))

#############
ppa <- readRDS("cors_ppa.RDS")
evc <- readRDS("cors_evc.RDS")
ca23 <- readRDS("cors_ca23dg-body.RDS")

# all_rois <- bind_rows(ppa, evc, ca23)
# all_rois$trial1 <- factor(all_rois$trial1, levels = c(paste0("beach", 0:23), paste0("gazebo", 0:23)))
# all_rois$trial2 <- factor(all_rois$trial2, levels = c(paste0("beach", 0:23), paste0("gazebo", 0:23)))
# 
# all_rois <- group_by()
# 
# all_rois_agg <- all_rois %>%
#   group_by(roi, trial1, trial2) %>%
#   summarize(cor = mean(cor))
# 
# ggplot(all_rois_agg %>% filter(roi == "evc"), aes(x = trial1, y = trial2, fill = cor))+
#   geom_tile()+
#   #scale_fill_gradient(low = "blue", high = "yellow")+
#   scale_fill_viridis_c()+
#   scale_y_discrete(limits = rev)+
#   facet_wrap(~roi)+
#   geom_vline(xintercept = 24.5)+
#   geom_hline(yintercept = 24.5)+
#   theme(axis.text.x = element_text(angle = 45, hjust = 1))
# 
# 
# all_rois <- all_rois %>% 
#   pivot_wider(id_cols = c(sub, trial1, trial2, run_type1, run_type2), 
#               names_from = roi, 
#               values_from = cor) %>%
#   rename(ca23dg_body = "ca23dg-body") %>%
#   mutate(category1 = gsub("[[:digit:]]*", "",  trial1),
#          category2 = gsub("[[:digit:]]*", "",  trial2),
#          overlap   = ifelse(category1 == category2, "within", "across"),
#          overlap   = ifelse(trial1 == trial2, "withinitem", overlap))
# 
# 
# all_rois_agg <- all_rois %>%
#   group_by(trial1, trial2, overlap) %>%
#   summarize(ppa = mean(ppa),
#             ca23dg_body = mean(ca23dg_body),
#             evc = mean(evc))
# 
# ggplot(all_rois_agg, aes(x = ppa, y = ca23dg_body, color = overlap))+
#   geom_point()+
#   geom_smooth(method = "loess")
# 
# library(lmerTest)
# 
# lmer(ca23dg_body ~ poly(ppa, 2) + category1 + (1|sub), all_rois %>% filter(overlap == "within")) %>% summary()
# lm(ca23dg_body ~ poly(scale(ppa, center = TRUE, scale = FALSE), 2) * category1,  all_rois %>% filter(overlap == "within")) %>% summary()

