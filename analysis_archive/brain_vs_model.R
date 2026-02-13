library(lmerTest)
library(tidyverse)

cors <- readRDS("../similarity_analysis/cors.RDS")

evc <- readRDS("analysis/cors_evc.RDS")
evc <- readRDS("analysis/cors_ppa.RDS")
evc <- readRDS("analysis/cors_ca23dg-body.RDS")

evc <- evc %>%
  group_by(sub, trial1, trial2) %>%
  summarize(cor = mean(cor))

#uneven gazebo high

cors_wide <- cors %>% 
  mutate(model = ifelse(model == "resnet-18", "resnet", model))%>%
  pivot_wider(id_cols = c(pic1, pic2, type), names_from = model, values_from = cor) %>%
  rename(trial1 = pic1,
         trial2 = pic2) %>%
  mutate(trial1 = gsub(".jpg", "", trial1),
         trial2 = gsub(".jpg", "", trial2))

all <- left_join(evc, cors_wide)
all <- all %>%
  mutate(training1 = ifelse(as.numeric(as.character(gsub("sub-GLACIER", "", sub)))%%2 == 0 & grepl("beach", trial1), "high", NA),
         training1 = ifelse(as.numeric(as.character(gsub("sub-GLACIER", "", sub)))%%2 == 0 & grepl("gazebo", trial1), "low", training1),
         training1 = ifelse(as.numeric(as.character(gsub("sub-GLACIER", "", sub)))%%2 != 0 & grepl("beach", trial1), "low", training1),
         training1 = ifelse(as.numeric(as.character(gsub("sub-GLACIER", "", sub)))%%2 != 0 & grepl("gazebo", trial1), "high", training1),
         training2 = ifelse(as.numeric(as.character(gsub("sub-GLACIER", "", sub)))%%2 == 0 & grepl("beach", trial2), "high", NA),
         training2 = ifelse(as.numeric(as.character(gsub("sub-GLACIER", "", sub)))%%2 == 0 & grepl("gazebo", trial2), "low", training2),
         training2 = ifelse(as.numeric(as.character(gsub("sub-GLACIER", "", sub)))%%2 != 0 & grepl("beach", trial2), "low", training2),
         training2 = ifelse(as.numeric(as.character(gsub("sub-GLACIER", "", sub)))%%2 != 0 & grepl("gazebo", trial2), "high", training2))



model_data <- all %>% 
  filter(type != "across" & trial1 != trial2) %>%
  mutate(alexnet = scale(alexnet, scale = FALSE) %>% as.vector())

ggplot(model_data, aes(x = alexnet, y = cor))+
  geom_point(alpha = 0.1, aes(color = type))+
  geom_smooth()+
  #geom_smooth(method = "lm", aes(color = type))+
  #geom_smooth(method = "lm")+
  facet_grid(training1~sub)+
  theme_classic()

model_sq <- lmer(cor ~ (alexnet + I(alexnet^2)) * training1+ (alexnet + I(alexnet^2) * training1|sub), model_data)
model_li <- lmer(cor ~ (alexnet)                * training1 + (alexnet               * training1|sub), model_data)
anova(model_sq, model_li)
summary(model_sq)

prediction <- expand.grid(alexnet = seq(-.5, .5, by = 0.01),
                          training1 = c("high", "low"),
                          sub = unique(model_data$sub))


prediction$pred <- predict(model_sq, prediction)

ggplot(prediction, aes(x = alexnet, y = pred, color = sub, linetype = training1))+
  geom_line()+
  geom_hline(yintercept = 0)+
  theme_classic()

ggplot(model_data, aes(x = alexnet, y = cor))+
  geom_point(alpha = 0.1, aes(color = type))+
  geom_smooth()+
  geom_line(data = prediction, aes(x = alexnet, y = pred))+
  geom_hline(yintercept = 0)+
  #geom_smooth(method = "lm", aes(color = type))+
  #geom_smooth(method = "lm")+
  facet_grid(training1~sub)+
  theme_classic()


lmer(cor ~ vgg * type +training1+ (vgg* type+training1|sub), all %>% filter(type != "across" & trial1 != trial2)) %>% summary()
lmer(cor ~ resnet * type *training1+ (resnet* type+training1|sub), all %>% filter(type != "across" & trial1 != trial2)) %>% summary()
lmer(cor ~ alexnet* type *training1+ (alexnet* type+training1|sub), all %>% filter(type != "across" & trial1 != trial2)) %>% summary()
lmer(cor ~ densenet* type *training1+ (densenet* type+training1|sub), all %>% filter(type != "across" & trial1 != trial2)) %>% summary()

