post_behav_err <- post_behav2 %>%
  filter(correct == 0)


key <- lapply(data, function(x){
  
  if (!is.null(x$behav$key)){
  
  ID <- x$subject$ID %>% as.numeric() %>% factor()
  x$behav$key %>%
    mutate(ID = ID, .before = scene)
  }
  
}) %>%
  bind_rows()


key_tmp <- key %>%
  rename(scene_selected = scene,
         resp = correct_obj)

post_behav_err <- post_behav_err %>%
  left_join(key_tmp, by = c("ID", "resp")) %>% 
  bind_rows()


brain_all_tmp <- brain_all %>%
  filter(cat1 == cat2) %>%
  filter(scene1 != scene2) %>%
  left_join(sim) %>%
  group_by(ID, scene1) %>%
  mutate(rank_ca23dg = rank(ca1), .before = ca23dg,
         rank_ca23dg_c = rank_ca23dg - 12,
         rank_pc1 = rank(pc1),
         rank_pc1_c = rank_pc1 - 12,
         rank_pc2 = rank(pc2),
         rank_pc2_c = rank_pc2 - 12)

post_behav_err2 <- left_join(post_behav_err, brain_all_tmp, by = c("ID", 
                                                                   "scene" = "scene1",
                                                                   "scene_selected" = "scene2"))


lmer(rank_ca23dg_c ~ 1 + (1|ID), post_behav_err2) %>% summary()


######################
#conditional logit model


post_behav_err3 <- post_behav_err %>%
  select(-starts_with("avg")) %>%
  rowwise() %>%
  mutate(option = list(scene_levels)) %>%
  unnest(option) %>%
  mutate(opt_scene = gsub("[[:digit:]]+", "", option)) %>%
  filter(cat == opt_scene) %>%
  mutate(selected = ifelse(scene_selected == option, 1, 0))

post_behav4 <- post_behav_err3 %>%
  left_join(brain_all, by = c("ID", 
                              "scene" = "scene1",
                              "option" = "scene2")) %>%
  left_join(sim, by = c("scene" = "scene1",
                              "option" = "scene2")) %>%
  mutate(unique_trial = paste0(ID, "_", trials))


library(survival)


model_clogit <- clogit(selected ~ ppa + strata(unique_trial) + cluster(ID),
                       data = post_behav4 %>% filter(is_old == 0 & training == "low"),
                       method = "efron")

summary(model_clogit)

model_clogit <- clogit(selected ~ pc1 + strata(unique_trial) + cluster(ID),
                       data = post_behav4 %>% filter(is_old == 0 & training == "low"),
                       method = "efron")

summary(model_clogit)

model_clogit <- clogit(selected ~ pc2 + strata(unique_trial) + cluster(ID),
                       data = post_behav4 %>% filter(is_old == 0 & training == "low"),
                       method = "efron")

summary(model_clogit)

model_clogit <- clogit(selected ~ pc1_r*pc2_r*ca23dg_body + strata(unique_trial) + cluster(ID),
                       data = post_behav4 %>% filter(is_old == 0 & training == "low"),
                       method = "efron")

summary(model_clogit)



model_clogit <- clogit(selected ~ pc1_r*pc2_r*ca23dg_body*is_old + strata(unique_trial) + cluster(ID),
                       data = post_behav4 %>% filter(training == "low"),
                       method = "efron")

summary(model_clogit)


model_clogit <- clogit(selected ~ pc2_r*ca23dg_body*is_old + strata(unique_trial) + cluster(ID),
                       data = post_behav4 %>% filter(training == "low"),
                       method = "efron")

summary(model_clogit)


ggplot(post_behav4 %>% filter(ID == 1) %>% mutate(tmp_t = 1:n()), aes(x = factor(selected), y = ca23dg_body))+
  geom_jitter(alpha = 0.2, width = 0.1, height = 0)


post_behav4 %>%
  group_by(ID, trials, selected) %>%
  summarize(M = mean(ca23dg_body)) %>%
  group_by(ID, selected) %>%
  summarize(M = mean(M)) %>%
  ggplot(aes(x = factor(selected), y = M))+
  geom_violin()+
  geom_boxplot()





########################################


post_behav_err13 <- post_behav %>%
  left_join(key_tmp, by = c("ID", "resp")) %>%
  select(-starts_with("avg")) %>%
  rowwise() %>%
  mutate(option = list(scene_levels)) %>%
  unnest(option) %>%
  mutate(opt_scene = gsub("[[:digit:]]+", "", option)) %>%
  filter(cat == opt_scene) %>%
  mutate(selected = ifelse(scene_selected == option, 1, 0),
         is_target = ifelse(scene == option, 1, 0))

post_behav14 <- post_behav_err13 %>%
  left_join(brain_all, by = c("ID", 
                              "scene" = "scene1",
                              "option" = "scene2")) %>%
  left_join(sim, by = c("scene" = "scene1",
                        "option" = "scene2")) %>%
  mutate(unique_trial = paste0(ID, "_", trials))


library(survival)


model_clogit <- clogit(selected ~ pc1_r*pc2_r*ca23dg_body*correct + strata(unique_trial) + cluster(ID),
                       data = post_behav14 %>% filter(is_old == 0 & training == "low"),
                       method = "efron")

summary(model_clogit)

model_clogit <- clogit(selected ~ pc1_r*pc2_r*(ca23dg_body+evc+ppa+ca1_body)*correct + strata(unique_trial) + cluster(ID),
                       data = post_behav14 %>% filter(is_old == 0 & training == "low"),
                       method = "efron")

summary(model_clogit)






model_clogit <- clogit(selected ~ pc1_r*pc2_r*ca23dg_body*is_target + strata(unique_trial) + cluster(ID),
                       data = post_behav14 %>% filter(is_old == 0 & training == "low"),
                       method = "efron")

summary(model_clogit)

model_clogit <- clogit(selected ~ pc1_r*pc2_r*ca23dg_body + strata(unique_trial) + cluster(ID),
                       data = post_behav14 %>% filter(is_old == 0 & training == "low" & is_target == 0),
                       method = "efron")

summary(model_clogit)

model_clogit <- clogit(selected ~ pc1_r*pc2_r*ca23dg_body*is_old + strata(unique_trial) + cluster(ID),
                       data = post_behav14 %>% filter(training == "low" & is_target == 0),
                       method = "efron")

summary(model_clogit)


model_clogit <- clogit(selected ~ pc1_r*pc2_r*ca23dg_body*is_old*training*high_training_cat + strata(unique_trial) + cluster(ID),
                       data = post_behav14 %>% filter(is_target == 0),
                       method = "efron")

summary(model_clogit)



model_full <- clogit(selected ~ 
                       # 1. The Distractor Competition (The "Background" Physics)
                       # Do visually similar or neurally similar distractors get picked?
                       pc1_r + pc2_r + ca23dg_body + 
                       
                       # 2. The Protective Interaction (Your Discovery)
                       # Does Brain Sim modulate Visual Sim for distractors?
                       pc2_r:ca23dg_body +
                       
                       # 3. The Target "Pop-Out" Effect (The New Question)
                       # Does being the Target make you more likely to be selected?
                       is_target + 
                       
                       # 4. The Critical Test: Brain Sim for Target vs. Distractor
                       # Does High Brain Sim help Targets (Positive) vs. Distractors (Negative/Positive)?
                       ca23dg_body:is_target +
                       
                       # Structure
                       strata(unique_trial) + cluster(ID),
                     
                     data = post_behav14 %>% filter(is_old == 0 & training == "low"),
                     method = "efron")

summary(model_full)




