install.packages(c(
  "lme4",
  "lmerTest",
  "dplyr",
  "purrr",
  "broom.mixed",
  "car",
  "tidyverse"
))
library(lme4)
library(lmerTest)
library(dplyr)
library(tidyverse)
dat <- read.csv("Downloads/maternalbehaviour.csv")
# Set SAL NB as the reference group
dat$treatment <- relevel(factor(dat$treatment), ref = "SAL NB")

# Time spent on the nest
duration_mod <- lmer(
  duration ~ treatment + day + time + (1 | ID),
  data = dat
)

anova(duration_mod)
summary(duration_mod)

# Frequency of nest exits
nest_exits_mod <- lmer(
  sortie ~ treatment + day + time + (1 | ID),
  data = dat
)

anova(nest_exits_mod)
summary(nest_exits_mod)

ggplot(dat,
       aes(x = factor(day),
           y = sortie,
           fill = treatment)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  scale_fill_manual(values = c(
    "POLY IC NB" = "#ce057b",
    "POLY IC LB" = "#62284F", "SAL LB" = "#3d85c6", "SAL NB" = "#6aa84f"
  )) +
  
  geom_point(
    position = position_jitterdodge(
      jitter.width = 0.15,
      dodge.width = 0.4
    ),
    size = 2,
    alpha = 0.8
  ) +
  facet_wrap(~time) +
  theme_classic(base_size = 16) +
  labs(
    title = "Maternal Behavior: Nest exits",
    x = "Day",
    y = "Frequency of nest exits",
    fill = "Treatment"
  )


ggplot(dat,
       aes(x = factor(day),
           y = duration,
           fill = treatment)) +
  geom_boxplot(position = position_dodge(width = 0.8)) +
  scale_fill_manual(values = c(
    "POLY IC NB" = "#ce057b",
    "POLY IC LB" = "#62284F", "SAL LB" = "#3d85c6", "SAL NB" = "#6aa84f"
  )) +
  
  geom_point(
    position = position_jitterdodge(
      jitter.width = 0.15,
      dodge.width = 0.8
    ),
    size = 2,
    alpha = 0.8
  ) +
  facet_wrap(~time) +
  theme_classic(base_size = 16) +
  labs(
    title = "Maternal Behavior: Duration on nest",
    x = "Day",
    y = "Duration (s)",
    fill = "Treatment"
  )
