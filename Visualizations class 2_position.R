library(tidyverse)
data = read.csv("QuantCourse_leaf_herbivory_data.csv")
data$position_factor = factor(data$position_factor, levels = c("1","2","3"))

cols = c("#869B27", "#E49B36", "#A13E2B", "#78CAE0",
         "#B69AC9", "#EA5599", "#31954E", "#493F3D",
         "#CC6666", "#9999CC", "#000000", "#66CC99")


bootst = function(vec) {
  mn = numeric(1000)
  
  for (i in 1:1000)
  {
    temp = sample(vec, replace = T)
    mn[i] = mean(temp)
  }
  
  cil = quantile(mn,0.025)
  med = median(mn)
  ciu = quantile(mn,0.975)
  
  res = c(cil,med,ciu)
  
  return(res)
}

# calculate means

# Compare means of lengths, widths, and damage 
# (percentage and presence/absence) across

# 2) species and position

# now let's plot this




summary_boot = data %>%
  group_by(species,position_factor) %>%
  reframe(length.cil = bootst(na.omit(length_cm))[1],
          length.mean = bootst(na.omit(length_cm))[2],
          length.ciu = bootst(na.omit(length_cm))[3],
          width.cil = bootst(na.omit(width_cm))[1],
          width.mean = bootst(na.omit(width_cm))[2],
          width.ciu = bootst(na.omit(width_cm))[3],
          damage_yn.cil = bootst(na.omit(damage_yn))[1],
          damage_yn.mean = bootst(na.omit(damage_yn))[2],
          damage_yn.ciu = bootst(na.omit(damage_yn))[3],
          damage_perc.cil = bootst(na.omit(percent_damage))[1],
          damage_perc.mean = bootst(na.omit(percent_damage))[2],
          damage_perc.ciu = bootst(na.omit(percent_damage))[3])


summary_long_cil = summary_boot %>%
  pivot_longer(
    cols = contains("cil"),    
    names_to = "metric",             
    values_to = "cil"             
  ) %>%
  separate(metric, into = c("left", "right"), sep = "\\.", remove = FALSE) %>%
  select(-right,-metric) %>%
  rename(metric = left) %>%
  select(species,position_factor,metric,cil)

summary_long_mean = summary_boot %>%
  pivot_longer(
    cols = contains("mean"),    
    names_to = "metric",             
    values_to = "mean"             
  ) %>%
  separate(metric, into = c("left", "right"), sep = "\\.", remove = FALSE) %>%
  select(-right,-metric) %>%
  rename(metric = left) %>%
  select(species,position_factor,metric,mean)

summary_long_ciu = summary_boot %>%
  pivot_longer(
    cols = contains("ciu"),    
    names_to = "metric",             
    values_to = "ciu"             
  ) %>%
  separate(metric, into = c("left", "right"), sep = "\\.", remove = FALSE) %>%
  select(-right,-metric) %>%
  rename(metric = left) %>%
  select(species,position_factor,metric,ciu)

summary_boot_long = summary_long_cil %>%
  left_join(summary_long_mean) %>%
  left_join(summary_long_ciu)

pd = position_dodge(0.2)

plot = summary_boot_long %>%
  filter(metric == "damage_perc") %>%
  mutate(species = factor(species, levels = c("Urena lobata","Santalum album","Litsea oleoides","Syzigium","Tectona grandis"))) %>%
  ggplot(aes(x = species, y = mean, col = position_factor)) +
  geom_point(size = 2, position = pd) +
  geom_errorbar(aes(ymin = cil, ymax = ciu), linewidth = 1, width = 0.1, position = pd) +
  xlab("Plant species") +
  ylab("Percentage insect damage") +
  scale_x_discrete(breaks = c("Urena lobata","Santalum album","Litsea oleoides","Syzigium","Tectona grandis"),
                   labels = c("U. lobata","S. album","L. oleoides","Syzigium sp.","T. grandis")) +
  scale_colour_manual(breaks = c("1","2","3"),
                      labels = c("1","2","3"),
                      values = cols[1:3]) +
  theme(legend.position = "bottom", 
        legend.title = element_blank(),
        legend.text = element_text(face = "italic",
                                   size = 16)) +
  #everything can be in the same "theme" but we are using
  #different ones to be more organized
  theme(axis.title.x = element_text(size = 22), axis.text.x = element_text(size = 22, face = "italic"),
        axis.title.y = element_text(angle = 90, size = 24), axis.text.y = element_text(size = 22)) +
  #how can axis ticks be removed?
  theme(text=element_text(family="Times New Roman")) +
  #try Arial also
  #now let's modify the background
  theme(plot.background = element_rect(fill = "transparent", colour = NA),
        panel.background = element_rect(fill = "transparent", colour = NA))

ggsave(filename = "damage_perc_meansCIs_pos_boot.png", plot = plot, dpi = 500, bg = "white",
       width = 11, height = 7.5, units = "in")


# boxplot to compare

plot = data %>%
  mutate(species = factor(species, levels = c("Urena lobata","Santalum album","Litsea oleoides","Syzigium","Tectona grandis"))) %>%
  ggplot(aes(x = species, y = percent_damage, col = position_factor)) +
  geom_boxplot() +
  xlab("Plant species") +
  ylab("Percentage insect damage") +
  scale_x_discrete(breaks = c("Urena lobata","Santalum album","Litsea oleoides","Syzigium","Tectona grandis"),
                   labels = c("U. lobata","S. album","L. oleoides","Syzigium sp.","T. grandis")) +
  scale_colour_manual(breaks = c("1","2","3"),
                      labels = c("1","2","3"),
                      values = cols[1:3]) +
  theme(legend.position = "bottom", 
        legend.title = element_blank(),
        legend.text = element_text(face = "italic",
                                   size = 16)) +
  #everything can be in the same "theme" but we are using
  #different ones to be more organized
  theme(axis.title.x = element_text(size = 22), axis.text.x = element_text(size = 22, face = "italic"),
        axis.title.y = element_text(angle = 90, size = 24), axis.text.y = element_text(size = 22)) +
  #how can axis ticks be removed?
  theme(text=element_text(family="Times New Roman")) +
  #try Arial also
  #now let's modify the background
  theme(plot.background = element_rect(fill = "transparent", colour = NA),
        panel.background = element_rect(fill = "transparent", colour = NA))

ggsave(filename = "damage_perc_boxplot_pos.png", plot = plot, dpi = 500, bg = "white",
       width = 11, height = 7.5, units = "in")
