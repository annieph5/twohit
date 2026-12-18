library(lme4)
library(lmerTest)
library(ggplot2)
library(RMINC)
library(dplyr)
library(effects)

df <- read.csv(
  file = "data_jacobian.csv",
  header = TRUE,
  sep = ","
)

# Verify treatment names
unique(df$treatment)

# Set factors
df$mouse <- as.factor(df$mouse)
df$mom_ID <- as.factor(df$mom_ID)

# Set treatment order and control as reference
df$treatment <- factor(
  df$treatment,
  levels = c(
    "SAL NB",
    "POLY IC NB",
    "SAL LB",
    "POLY IC LB"
  )
)

# Set male as reference
df$sex <- relevel(factor(df$sex), ref = "M")

# Verify that age is numeric
df$day <- as.numeric(as.character(df$day))

levels(df$treatment)

model <- mincLmer(
  absjac ~ treatment:day + sex + weight_residuals +
    (1 | mouse) + (1 | mom_ID),
  df,
  mask = mask
)

# Estimate degrees of freedom
model <- mincLmerEstimateDF(model)

# FDR correction
quickfdr <- mincFDR(model)
quickfdr

# Extract FDR thresholds
thresholds <- attr(quickfdr, "thresholds")
print(thresholds)

# Replace coordinates with the Chapter 5 peak voxel
df$rawjac <- mincGetWorldVoxel(
  filenames = df$absjac,
  0.7, 2.9, 0.6
)

df <- df %>%
  dplyr::select(
    mom_ID,
    mouse,
    ID,
    treatment,
    sex,
    day,
    weight,
    reljac,
    absjac,
    rawjac
  )
mean_voxel <- df %>%
  filter(day == 3) %>%
  group_by(treatment) %>%
  summarise(
    baseline_mean = mean(rawjac, na.rm = TRUE),
    .groups = "drop"
  )

mean_voxel

df <- df %>%
  left_join(mean_voxel, by = "treatment") %>%
  mutate(
    voxel_centered = rawjac - baseline_mean,
    voxel_pct_change = 100 * (exp(voxel_centered) - 1)
  )

# Verify baseline values
df %>%
  filter(day == 3) %>%
  group_by(treatment) %>%
  summarise(
    mean_pct = mean(voxel_pct_change, na.rm = TRUE),
    N = n(),
    .groups = "drop"
  )
pct_model <- lmer(
  voxel_pct_change ~ treatment * day + sex +
    (1 | mom_ID) + (1 | mouse),
  data = df
)

summary(pct_model)

fitdata_pct <- as.data.frame(
  Effect(
    c("treatment", "day"),
    pct_model,
    xlevels = list(
      day = seq(3, 9, by = 0.1)
    )
  )
)
treatment_colors <- c(
  "SAL NB" = "#6aa84f",
  "POLY IC NB" = "#ce057b",
  "SAL LB" = "#3d85c6",
  "POLY IC LB" = "#62284f"
)

treatment_labels <- c(
  "SAL NB" = "Control",
  "POLY IC NB" = "Poly I:C",
  "SAL LB" = "LBN",
  "POLY IC LB" = "Two-hit"
)

ggplot() +

  geom_point(
    data = df,
    aes(
      x = day,
      y = voxel_pct_change,
      color = treatment,
      shape = sex
    ),
    alpha = 0.4,
    size = 2,
    position = position_jitter(
      width = 0.15,
      height = 0
    )
  ) +

  geom_ribbon(
    data = fitdata_pct,
    aes(
      x = day,
      ymin = lower,
      ymax = upper,
      fill = treatment
    ),
    alpha = 0.2
  ) +

  geom_line(
    data = fitdata_pct,
    aes(
      x = day,
      y = fit,
      color = treatment
    ),
    linewidth = 1.5
  ) +

  scale_color_manual(
    values = treatment_colors,
    labels = treatment_labels
  ) +

  scale_fill_manual(
    values = treatment_colors,
    labels = treatment_labels
  ) +

  scale_x_continuous(
    breaks = c(3, 5, 7, 9)
  ) +

  labs(
    x = "Postnatal Day",
    y = "Volume Change from Baseline (%)",
    color = "Treatment",
    fill = "Treatment",
    shape = "Sex",
    title = "Peak Voxel in R Nucleus Accumbens"
  ) +

  theme_classic(base_size = 16)
