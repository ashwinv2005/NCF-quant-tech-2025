library(tidyverse)
data = read.csv("QuantCourse_leaf_herbivory_data.csv")

# did you all manage to make the plot with species as the x-axis?

# calculate means

# Compare means of lengths, widths, and damage 
# (percentage and presence/absence) across

# 1) species

# traditional calculation
summary = data %>%
  group_by(species) %>%
  reframe(length.cil = mean(length_cm) - 1.96*sd(length_cm)/sqrt(n()),
          length.mean = mean(length_cm),
          length.ciu = mean(length_cm) + 1.96*sd(length_cm)/sqrt(n()),
          width.cil = mean(width_cm) - 1.96*sd(width_cm)/sqrt(n()),
          width.mean = mean(width_cm),
          width.ciu = mean(width_cm) + 1.96*sd(width_cm)/sqrt(n()),
          damage_yn.cil = mean(damage_yn) - 1.96*sd(damage_yn)/sqrt(n()),
          damage_yn.mean = mean(damage_yn),
          damage_yn.ciu = mean(damage_yn) + 1.96*sd(damage_yn)/sqrt(n()),
          damage_perc.cil = mean(percent_damage) - 1.96*sd(percent_damage)/sqrt(n()),
          damage_perc.mean = mean(percent_damage),
          damage_perc.ciu = mean(percent_damage) + 1.96*sd(percent_damage)/sqrt(n()))


# Why are there NAs?

summary = data %>%
  group_by(species) %>%
  reframe(length.cil = mean(na.omit(length_cm)) - 1.96*sd(na.omit(length_cm))/sqrt(n()),
          length.mean = mean(na.omit(length_cm)),
          length.ciu = mean(na.omit(length_cm)) + 1.96*sd(na.omit(length_cm))/sqrt(n()),
          width.cil = mean(na.omit(width_cm)) - 1.96*sd(na.omit(width_cm))/sqrt(n()),
          width.mean = mean(na.omit(width_cm)),
          width.ciu = mean(na.omit(width_cm)) + 1.96*sd(na.omit(width_cm))/sqrt(n()),
          damage_yn.cil = mean(na.omit(damage_yn)) - 1.96*sd(na.omit(damage_yn))/sqrt(n()),
          damage_yn.mean = mean(na.omit(damage_yn)),
          damage_yn.ciu = mean(na.omit(damage_yn)) + 1.96*sd(na.omit(damage_yn))/sqrt(n()),
          damage_perc.cil = mean(na.omit(percent_damage)) - 1.96*sd(na.omit(percent_damage))/sqrt(n()),
          damage_perc.mean = mean(na.omit(percent_damage)),
          damage_perc.ciu = mean(na.omit(percent_damage)) + 1.96*sd(na.omit(percent_damage))/sqrt(n()))

# Let's make this long format instead of wide

summary_long_cil = summary %>%
  pivot_longer(
    cols = contains("cil"),    
    names_to = "metric",             
    values_to = "cil"             
  ) %>%
  separate(metric, into = c("left", "right"), sep = "\\.", remove = FALSE) %>%
  select(-right,-metric) %>%
  rename(metric = left) %>%
  select(species,metric,cil)

summary_long_mean = summary %>%
  pivot_longer(
    cols = contains("mean"),    
    names_to = "metric",             
    values_to = "mean"             
  ) %>%
  separate(metric, into = c("left", "right"), sep = "\\.", remove = FALSE) %>%
  select(-right,-metric) %>%
  rename(metric = left) %>%
  select(species,metric,mean)

summary_long_ciu = summary %>%
  pivot_longer(
    cols = contains("ciu"),    
    names_to = "metric",             
    values_to = "ciu"             
  ) %>%
  separate(metric, into = c("left", "right"), sep = "\\.", remove = FALSE) %>%
  select(-right,-metric) %>%
  rename(metric = left) %>%
  select(species,metric,ciu)

summary_long = summary_long_cil %>%
  left_join(summary_long_mean) %>%
  left_join(summary_long_ciu)

# now let's plot this

cols = c("#869B27", "#E49B36", "#A13E2B", "#78CAE0",
         "#B69AC9", "#EA5599", "#31954E", "#493F3D",
         "#CC6666", "#9999CC", "#000000", "#66CC99")

plot = summary_long %>%
  filter(metric == "damage_yn") %>%
  mutate(species = factor(species, levels = c("Urena lobata","Santalum album","Litsea oleoides","Syzigium","Tectona grandis"))) %>%
  ggplot(aes(x = species, y = mean)) +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = cil, ymax = ciu), linewidth = 1, width = 0.1) +
  xlab("Plant species") +
  ylab("Percentage insect damage") +
  scale_x_discrete(breaks = c("Urena lobata","Santalum album","Litsea oleoides","Syzigium","Tectona grandis"),
                   labels = c("U. lobata","S. album","L. oleoides","Syzigium sp.","T. grandis")) +
  #scale_y_continuous(breaks = seq(0,100,25)) +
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

ggsave(filename = "damage_perc_meansCIs.png", plot = plot, dpi = 500, bg = "white",
       width = 11, height = 7.5, units = "in")




####### What is fundamentally wrong with this?

# What is bootstrapping?

mn = numeric(1000)

vec = na.omit(data$length_cm)
for (i in 1:1000)
{
  temp = sample(vec, replace = T)
  mn[i] = mean(temp)
}

quantile(mn,0.025)
median(mn)
quantile(mn,0.975)

# Let's create a function for bootstrapping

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


summary_boot = data %>%
  group_by(species) %>%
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
  select(species,metric,cil)

summary_long_mean = summary_boot %>%
  pivot_longer(
    cols = contains("mean"),    
    names_to = "metric",             
    values_to = "mean"             
  ) %>%
  separate(metric, into = c("left", "right"), sep = "\\.", remove = FALSE) %>%
  select(-right,-metric) %>%
  rename(metric = left) %>%
  select(species,metric,mean)

summary_long_ciu = summary_boot %>%
  pivot_longer(
    cols = contains("ciu"),    
    names_to = "metric",             
    values_to = "ciu"             
  ) %>%
  separate(metric, into = c("left", "right"), sep = "\\.", remove = FALSE) %>%
  select(-right,-metric) %>%
  rename(metric = left) %>%
  select(species,metric,ciu)

summary_boot_long = summary_long_cil %>%
  left_join(summary_long_mean) %>%
  left_join(summary_long_ciu)

plot = summary_boot_long %>%
  filter(metric == "damage_perc") %>%
  mutate(species = factor(species, levels = c("Urena lobata","Santalum album","Litsea oleoides","Syzigium","Tectona grandis"))) %>%
  ggplot(aes(x = species, y = mean)) +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = cil, ymax = ciu), linewidth = 1, width = 0.1) +
  xlab("Plant species") +
  ylab("Percentage insect damage") +
  scale_x_discrete(breaks = c("Urena lobata","Santalum album","Litsea oleoides","Syzigium","Tectona grandis"),
                   labels = c("U. lobata","S. album","L. oleoides","Syzigium sp.","T. grandis")) +
  #scale_y_continuous(breaks = seq(0,100,25)) +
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

ggsave(filename = "damage_perc_meansCIs_boot.png", plot = plot, dpi = 500, bg = "white",
       width = 11, height = 7.5, units = "in")