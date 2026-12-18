library(lme4)
library(lmerTest)
library(dplyr)
library(ggplot2)
library(ggpubr)
library(emmeans)

dat <- read.csv("project3neun.csv")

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

# Define treatment colours
treatment_colors <- c(
  "control" = "#6aa84f",
  "POLYIC" = "#ce057b",
  "LB" = "#3d85c6",
  "TWO_HIT" = "#62284f"
)

# Define treatment labels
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

ggplot(acc, aes(x = slice_value)) +
  geom_histogram(
    bins = 12,
    fill = "#497B9C",
    color = "white"
  ) +
  facet_wrap(
    ~ treatment,
    nrow = 1,
    labeller = as_labeller(treatment_labels)
  ) +
  labs(
    title = "ACC NeuN+ Cell Count",
    x = "NeuN-positive cell count per slice",
    y = "Number of slices"
  ) +
  theme_classic(base_size = 12)

dg_data <- dat %>%
  filter(ROI == "DG")

dg_model <- lmer(
  slice_value ~ treatment + sex + (1|ID) + (1|litter),
  data = dg_data
)

summary(dg_model)

s1_data <- dat %>%
  filter(ROI == "S1")

s1_model <- lmer(
  slice_value ~ treatment + sex + (1|ID) + (1|litter),
  data = s1_data
)

summary(s1_model)

plot_neun <- function(data, plot_title) {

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
      y = "NeuN+ Cells per Slice",
      shape = "Sex"
    ) +
    theme_classic() +
    theme(
      axis.title = element_text(size = 16),
      axis.text = element_text(size = 14),
      plot.title = element_text(size = 18, face = "bold"),
      legend.title = element_text(size = 14),
      legend.text = element_text(size = 12)
    )
}
acc_plot <- plot_neun(acc, "Anterior Cingulate Cortex")

dg_plot <- plot_neun(dg_data, "Dentate Gyrus")

s1_plot <- plot_neun(s1_data, "Primary Somatosensory Cortex")

acc_plot
dg_plot
s1_plot
