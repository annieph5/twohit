library(lme4)
library(lmerTest)
library(emmeans)
library(dplyr)
library(ggplot2)
library(ggpubr)

dat <- read.csv("project5iba1.csv")

# Check treatment names
unique(dat$treatment)

# Set treatment order and reference group
dat$treatment <- factor(
  dat$treatment,
  levels = c("control", "POLYIC", "LB", "TWO_HIT")
)

dat$ID <- as.factor(dat$ID)
dat$litter <- as.factor(dat$litter)
dat$sex <- as.factor(dat$sex)

# Verify treatment groups
table(dat$treatment, useNA = "ifany")

# Chapter 5 treatment colours
treatment_colors <- c(
  "control" = "#6aa84f",
  "POLYIC" = "#ce057b",
  "LB" = "#3d85c6",
  "TWO_HIT" = "#62284f"
)

treatment_labels <- c(
  "control" = "Control",
  "POLYIC" = "Poly I:C",
  "LB" = "LBN",
  "TWO_HIT" = "Two-hit"
)
acc <- dat %>%
  filter(ROI == "ACC")

acc_model <- lmer(
  slice_value ~ treatment + sex + (1|ID) + (1|litter),
  data = acc
)

summary(acc_model)
dg <- dat %>%
  filter(ROI == "DG")

dg_model <- lmer(
  slice_value ~ treatment + sex + (1|ID) + (1|litter),
  data = dg
)

summary(dg_model)
s1 <- dat %>%
  filter(ROI == "S1")

s1_model <- lmer(
  slice_value ~ treatment + sex + (1|ID) + (1|litter),
  data = s1
)

summary(s1_model)
plot_iba1 <- function(data, plot_title) {

  ggplot(
    data,
    aes(
      x = treatment,
      y = slice_value,
      color = treatment
    )
  ) +
    geom_boxplot(
      outlier.shape = NA,
      width = 0.6,
      linewidth = 0.9
    ) +
    geom_jitter(
      aes(shape = sex),
      width = 0.1,
      size = 3
    ) +
    scale_color_manual(
      values = treatment_colors
    ) +
    scale_x_discrete(
      labels = treatment_labels
    ) +
    guides(color = "none") +
    labs(
      title = plot_title,
      x = "Treatment",
      y = "IBA1+ Cells per Slice",
      shape = "Sex"
    ) +
    theme_classic() +
    theme(
      axis.title = element_text(size = 20),
      axis.text = element_text(size = 18),
      plot.title = element_text(size = 20, face = "bold"),
      legend.title = element_text(size = 18),
      legend.text = element_text(size = 18)
    )
}
acc_plot <- plot_iba1(acc, "Anterior Cingulate Cortex")

dg_plot <- plot_iba1(dg, "Dentate Gyrus")

s1_plot <- plot_iba1(s1, "Primary Somatosensory Cortex")

acc_plot
dg_plot
s1_plot
