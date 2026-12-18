pup_weights <- read.csv("Downloads/pupweightstwohit.csv")

pup_weights <- pup_weights %>%
  mutate(
    treatment = factor(treatment, levels = c(
      "SAL NB", "POLYIC NB", "SAL LB", "POLYIC LB"
    )),
    sex = factor(sex, levels = c("F", "M"),
                 labels = c("Female", "Male")),
    litter_ID = factor(sub("_.*", "", ID)),
    ID = factor(ID)
  )

treatment_colors <- c(
  "SAL NB"    = "#6aa84f",
  "POLYIC NB" = "#ce057b",
  "SAL LB"    = "#3d85c6",
  "POLYIC LB" = "#62284f"
)

plot_days <- c(3, 5, 7, 9)

weight_mod <- lmer(
  weight ~ treatment:day + sex + scan_status
    (1 | litter_ID) + (1 | ID),
  data = pup_weights
)

summary(weight_mod)
anova(weight_mod)

pup_weight_combined <- ggplot() +
  geom_jitter(
    data = pup_weights,
    aes(
      x = day,
      y = weight,
      color = treatment,
      shape = sex
    ),
    width = 0.15,
    height = 0,
    alpha = 0.4,
    size = 2
  ) +
  geom_ribbon(
    data = fit_combined,
    aes(
      x = day,
      ymin = lower.CL,
      ymax = upper.CL,
      fill = treatment,
      group = treatment
    ),
    alpha = 0.45
  ) +
  geom_line(
    data = fit_combined,
    aes(
      x = day,
      y = emmean,
      color = treatment,
      group = treatment
    ),
    linewidth = 0.7
  ) +
  scale_color_manual(
    name = "Treatment",
    values = treatment_colors
  ) +
  scale_fill_manual(
    values = treatment_colors,
    guide = "none"
  ) +
  scale_shape_manual(
    name = "Sex",
    values = c("Female" = 17, "Male" = 16)
  ) +
  scale_x_continuous(breaks = plot_days) +
  labs(
    x = "Postnatal Day",
    y = "Weight (g)"
  ) +
  guides(
    color = guide_legend(order = 1),
    shape = guide_legend(order = 2)
  ) +
  theme_classic(base_size = 18) +
  theme(
    axis.title = element_text(face = "bold"),
    legend.position = "right",
    legend.direction = "vertical",
    legend.box = "vertical",
      linewidth = 0.2,
    legend.box.margin = margin(5, 5, 5, 5),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 14, face = "bold")
  )

print(pup_weight_combined)
