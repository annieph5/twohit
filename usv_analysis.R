  library(ggplot2)  
  library(lme4)
  library(lmerTest)
  library(graphics)
  library(rogme)
  library(summarytools)
  library(tidyverse)
  library(ggpubr)
  library(magrittr)
  library(tibble)


data <- read.csv("allcalls.csv")

#set treatment as a factor
data$treatment = as.factor(data$treatment)
data$sex = as.factor(data$sex)
data$sex <- relevel(data$sex, ref = "female")
data$treatment <- relevel(data$treatment, ref = "saline")



# remove calls longer than 300ms. 
filtered.data=subset(data, data$call_duration <300)


special_histogram_counts <- function(x) {
  list(hist(x, breaks = c(0,30,60,90,120,150,180,210,240,270,300))$counts)
}
binned_calls = filtered.data %>% group_by(treatment) %>% dplyr::summarize(mycounts=special_histogram_counts(call_duration))

binned_calls2 = data.frame()

for (n in seq(1,length(binned_calls$subject_id))) {
  binned_calls2 = rbind(binned_calls2,t(as.data.frame(binned_calls[n,2][[1]])))
}
rownames(binned_calls2) <- NULL

final_binned_calls <- cbind(binned_calls[1],binned_calls2)
write.csv(final_binned_calls, '/data/chamal/projects/annie/annie_doses/USV_data/binned_calls.csv')

filtered.data$treatment=interaction(filtered.data$treatment)
filtered.data.tibble <- as_tibble(filtered.data)

sf <- shifthd_pbci(data = filtered.data.tibble, formula = call_duration ~ treatment, todo = list(c("SAL NB","POLYIC NB")))
sf

plot_sf(sf)
p = plot_sf(sf)
p = add_sf_lab(p, sf=sf)
p
sf2 <- shifthd_pbci(data = filtered.data.tibble, formula = call_duration ~ treatment, todo = list(c("SAL NB","POLYIC NB"),c("SAL NB","SAL LB"),c("SAL NB","POLYIC LB")))
sf2
plot_sf(sf2)
p = plot_sf(sf2)
p = add_sf_lab(p, sf=sf2)
p


p_scat <- plot_scat2(data = filtered.data.tibble, formula = call_duration ~ treatment,
                xlabel = "",
                ylabel = "Call length (ms)",
                alpha = 1,
                shape = 21,
                colour = "grey20",
                fill = "grey90",
                size = 3) +
  scale_x_discrete(breaks=c("SAL NB", "POLYIC NB", "SAL LB", "POLYIC LB"),
                   labels=c("SAL NB", "POLYIC NB", "SAL LB", "POLYIC LB")) +
  theme(axis.text.y = element_text(angle = 90, hjust = .5))
p_scat <- plot_hd_bars(p_scat,
                  col = "black",
                  q_size = 0.5,
                  md_size = 1.5,
                  alpha = 1)
p_scat <- p_scat + coord_flip() #> flip axes
