#load library
library(tidyverse)
# load dataset
CA4_try<- read.csv(file.choose(), stringsAsFactors=FALSE)
#define variables as factors
dat <- within(CA4_try, { 
  X1 <- factor(X1)
  Region <- factor(Region)
  Population <- factor(Population)
})
# convert from wide to long format
dat_long <- dat %>%
  gather(key = "treatment", value = "CA4", CA4_AW, CA4_SW)
names(dat_long)
# define variables as factors in the converted dataset
dat_long <- within(dat_long, {
  X1 <- factor(X1)
  Region <- factor(Region)
  treatment <- factor(treatment)
  Population <- factor(Population)
})
#specify "CA4_AW" as the first test session
dat_long$treatment <- relevel(dat_long$treament, "CA4_AW")
CA4 <- dat_long$CA4
sum <- dat_long %>%
  group_by(Region, treatment, Population) %>%
  summarize(
    mean = mean(CA4),
    sd = sd(CA4)
  )
sum

#plot mean CA4 values at each treatment for each region
ggplot(sum, aes(x = treatment, y = mean, color = Region, group=Region)) +
geom_point() +
  geom_line() +
  ggtitle("CA4 activity") +
  theme(plot.title = element_text(hjust = 0.5))
# two-way ANOVA (factors are region and treatment), population treated as random effect

model <- lme(CA4~ treatment * Region random = ~1|Population, data = dat_long, method = "REML") 
anova(model)

library(emmeans)
lsmip(model, treatment~Region)
lsmeans(model, pairwise ~Region|treatment)

#compare regions
emm_region <- emmeans(model, ~ Region | treatment)
pairs(emm_region, adjust = "tukey")
# compare treatment within each region
emm_treatment <- emmeans(model, ~ treatment | Region)
pairs(emm_treatment, adjust = "tukey")
# diaplay grouping letters
cld_region <- cld(emm_region, Letters = letters, adjust = "tukey")
cld_region
cld_treatment <- cld(emm_treatment, Letters = letters, adjust = "tukey")
cld_treatment