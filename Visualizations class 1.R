library(tidyverse)
data = read.csv("QuantCourse_leaf_herbivory_data.csv")

# First, explore the data to check character types, correct entry mistakes and find out other details

## distribution of leaf length/width for the different species
## histogram
data %>%
  filter(species == "Syzigium") %>%
  ggplot(aes(x = width_cm)) +
    geom_histogram()

data %>%
  filter(species == "Syzigium") %>%
  ggplot(aes(x = length_cm)) +
  geom_histogram()

data %>%
  filter(species == "Syzigium") %>%
  ggplot(aes(x = percent_damage)) +
  geom_histogram()

## modify binwidth or the number of bins

## add a colour/fill aesthetic that maps species
data %>%
  ggplot(aes(x = length_cm, fill = species)) +
  geom_histogram()

data %>%
  ggplot(aes(x = width_cm, fill = species)) +
  geom_histogram()


## Can we move the aesthetics to the geom?
data %>%
  ggplot() +
  geom_histogram(aes(x = width_cm, fill = species))

## Can we have species in different panels?
## How to "free" the x-axis?
data %>%
  ggplot() +
  facet_wrap(~species) +
  geom_histogram(aes(x = length_cm))

data %>%
  ggplot() +
  facet_wrap(~species, scales = "free") +
  geom_histogram(aes(x = percent_damage))

## check separately for each individual and each species
## also check width, and check percent damage


##################################

## correlation of length with width, of percent damage with width
  
data %>%
  ggplot(aes(x = width_cm, y = length_cm)) +
  facet_wrap(~species, scales = "free") +
  geom_point()

data %>%
  ggplot(aes(x = width_cm, y = height_cm)) +
  facet_wrap(~species, scales = "free") +
  geom_point()

data %>%
  ggplot() +
  facet_wrap(~species, scales = "free") +
  geom_point(aes(x = width_cm, y = percent_damage))

## Now how do we add a line through the scatterplot?

data %>%
  ggplot(aes(x = width_cm, y = length_cm)) +
  facet_wrap(~species, scales = "free") +
  geom_point() +
  geom_smooth()

## What we want is a straight line - how can we do this?
## Also remember, SMOOTHING IS NOT STATISTICS!
  
data %>%
  ggplot(aes(x = width_cm, y = length_cm)) +
  facet_wrap(~species, scales = "free") +
  geom_point() +
  geom_smooth(method = "lm")

## Now let's beautify this graph a bit after considering only Urena lobata
## Try to work out the relationship/slope between length and width in both cases

data %>%
  filter(species %in% c("Urena lobata","Litsea oleoides")) %>%
  ggplot(aes(x = width_cm, y = length_cm, col = species, fill = species)) +
  geom_point() +
  geom_smooth(method = "lm")

data %>%
  filter(species %in% c("Urena lobata","Litsea oleoides")) %>%
  ggplot(aes(x = width_cm, y = length_cm, col = species, fill = species)) +
  geom_point(size = 2) +
  geom_smooth(method = "lm", alpha = 0.2) +
  # what does colour and fill control in geom smooth?
  xlab("Leaf Width (cm)") +
  ylab("Leaf Length (cm)") +
  scale_x_continuous(breaks = 1:10) +
  scale_y_continuous(breaks = seq(2,20,2)) +
  scale_colour_manual(breaks = c("Urena lobata","Litsea oleoides"),
                      labels = c("U. lobata","L. oleoides"),
                      values = c("#869B27","#E49B36")) +
  scale_fill_manual(breaks = c("Urena lobata","Litsea oleoides"),
                      labels = c("U. lobata","L. oleoides"),
                      values = c("#869B27","#E49B36")) +
  theme(legend.position = "bottom", 
        legend.title = element_blank(),
        legend.text = element_text(face = "italic",
                                   size = 16)) +
  #everything can be in the same "theme" but we are using
  #different ones to be more organized
  theme(axis.title.x = element_text(size = 22), axis.text.x = element_text(size = 22),
        axis.title.y = element_text(angle = 90, size = 24), axis.text.y = element_text(size = 22)) +
  #how can axis ticks be removed?
  theme(text=element_text(family="Times New Roman")) +
  #try Arial also
  #now let's modify the background
  theme(plot.background = element_rect(fill = "transparent", colour = NA),
        panel.background = element_rect(fill = "transparent", colour = NA))
  

## save ggplots top compare

plot_basic = data %>%
  filter(species %in% c("Urena lobata","Litsea oleoides")) %>%
  ggplot(aes(x = width_cm, y = length_cm, col = species, fill = species)) +
  geom_point() +
  geom_smooth(method = "lm")

ggsave(filename = "basic scatterplot.png", plot = plot_basic, dpi = 500, bg = "white",
       width = 11, height = 7.5, units = "in")

plot_advanced = data %>%
  filter(species %in% c("Urena lobata","Litsea oleoides")) %>%
  ggplot(aes(x = width_cm, y = length_cm, col = species, fill = species)) +
  geom_point(size = 2) +
  geom_smooth(method = "lm", alpha = 0.2) +
  # what does colour and fill control in geom smooth?
  xlab("Leaf Width (cm)") +
  ylab("Leaf Length (cm)") +
  scale_x_continuous(breaks = 1:10) +
  scale_y_continuous(breaks = seq(2,20,2)) +
  scale_colour_manual(breaks = c("Urena lobata","Litsea oleoides"),
                      labels = c("U. lobata","L. oleoides"),
                      values = c("#869B27","#E49B36")) +
  scale_fill_manual(breaks = c("Urena lobata","Litsea oleoides"),
                    labels = c("U. lobata","L. oleoides"),
                    values = c("#869B27","#E49B36")) +
  theme(legend.position = "bottom", 
        legend.title = element_blank(),
        legend.text = element_text(face = "italic",
                                   size = 16)) +
  #everything can be in the same "theme" but we are using
  #different ones to be more organized
  theme(axis.title.x = element_text(size = 22), axis.text.x = element_text(size = 22),
        axis.title.y = element_text(angle = 90, size = 24), axis.text.y = element_text(size = 22)) +
  #how can axis ticks be removed?
  theme(text=element_text(family="Times New Roman")) +
  #try Arial also
  #now let's modify the background
  theme(plot.background = element_rect(fill = "transparent", colour = NA),
        panel.background = element_rect(fill = "transparent", colour = NA))

ggsave(filename = "advanced scatterplot.png", plot = plot_advanced, dpi = 500, bg = "white",
       width = 11, height = 7.5, units = "in")

######################

## now lets explore how percentage damage varies across species
## let's do this in two ways - one with species as the x-axis
## and the other with different colours for the species
## Also remember, A BOXPLOT IS NOT STATISTICS!


cols = c("#869B27", "#E49B36", "#A13E2B", "#78CAE0",
         "#B69AC9", "#EA5599", "#31954E", "#493F3D",
         "#CC6666", "#9999CC", "#000000", "#66CC99")

data %>%
  mutate(species = factor(species, levels = c("Urena lobata","Santalum album","Litsea oleoides","Syzigium","Tectona grandis"))) %>%
  ggplot(aes(y = percent_damage, fill = species)) +
  geom_boxplot() +
  xlab("Plant species") +
  ylab("Percentage insect damage") +
  scale_y_continuous(breaks = seq(0,100,25)) +
  scale_fill_manual(breaks = c("Urena lobata","Santalum album","Litsea oleoides","Syzigium","Tectona grandis"),
                      labels = c("U. lobata","S. album","L. oleoides","Syzigium sp.","T. grandis"),
                      values = cols[1:5]) +
  theme(legend.position = "bottom", 
        legend.title = element_blank(),
        legend.text = element_text(face = "italic",
                                   size = 16)) +
  #everything can be in the same "theme" but we are using
  #different ones to be more organized
  theme(axis.title.x = element_blank(), axis.text.x = element_blank(), axis.ticks.x = element_blank(),
        axis.title.y = element_text(angle = 90, size = 24), axis.text.y = element_text(size = 22)) +
  #how can axis ticks be removed?
  theme(text=element_text(family="Times New Roman")) +
  #try Arial also
  #now let's modify the background
  theme(plot.background = element_rect(fill = "transparent", colour = NA),
        panel.background = element_rect(fill = "transparent", colour = NA))

# how do I modify the direction of species?

data = data %>%
  mutate(species = factor(species, levels = c("Urena lobata","Santalum album","Litsea oleoides","Syzigium","Tectona grandis")))

# with species as the x-axis?

data %>%
  ggplot(aes(x = species, y = percent_damage)) +
  geom_boxplot() +
  xlab("Plant species") +
  ylab("Percentage insect damage") +
  scale_x_discrete(breaks = c("Urena lobata","Santalum album","Litsea oleoides","Syzigium","Tectona grandis"),
                   labels = c("U. lobata","S. album","L. oleoides","Syzigium sp.","T. grandis")) +
  scale_y_continuous(breaks = seq(0,100,25)) +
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