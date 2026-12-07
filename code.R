library(ggridges)
library(tidyverse)
library(scales)
library(ggplot2)
library(tidytuesdayR)
library(gganimate)
library(av)
library(plotly)

pokemon_df <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-04-01/pokemon_df.csv')
pokemon_clean <- pokemon_df %>%
  filter(!is.na(generation_id))

#BST Ridge Plot

ggplot(pokemon_clean,
       aes(x = hp + attack + defense + special_attack + special_defense + speed,
           y = as.character(generation_id),
           fill = generation_id))+
  geom_density_ridges(alpha = 0.5) +
  labs(title = "Distribution of Base Stat Total across Generations", x = "Base Stat Total (BST)", y = "Generation") +
  guides(fill = "none")

#BST Plot Animation

a <- ggplot(pokemon_clean,
       aes(x = hp + attack + defense + special_attack + special_defense + speed,
           fill = as.character(generation_id))) +
  geom_density(alpha = 0.5) +
  labs(title = "Distribution of Base Stat Total across Generations", x = "Base Stat Total (BST)", y = "Density", fill = "Generation")
show(a)
anim <- a +
  transition_states(as.character(generation_id),
                    transition_length = 2)
animate(anim +
          ggtitle('Generation {closest_state}',
                  subtitle = 'Frame {frame} of {nframes}'))
animate(anim,
        renderer = av_renderer()
)  

mygif <- animate(anim, width = 1600, height = 800,
                 renderer = gifski_renderer(loop = TRUE))

anim_save(filename = "BST.gif", mygif)

#Highest Stat Ridge Plot

ggplot(pokemon_clean,
       aes(x = pmax(hp, attack, defense, special_attack, special_defense, speed),
           y = as.character(generation_id),
           fill = generation_id))+
  geom_density_ridges(alpha = 0.5) +
  labs(title = "Distribution of Highest Stat Values", x = "Highest Stat Value", y = "Generation") +
  guides(fill = "none")

#Highest Stat Plot Animation

b <- ggplot(pokemon_clean,
            aes(x = pmax(hp, attack, defense, special_attack, special_defense, speed),
                fill = as.character(generation_id))) +
  geom_density(alpha = 0.5) +
  labs(title = "Distribution of Highest Stat Values", x = "Highest Stat Value", y = "Density", fill = "Generation")

banim <- b +
  transition_states(as.character(generation_id),
                    transition_length = 2)
animate(banim +
          ggtitle('Generation {closest_state}',
                  subtitle = 'Frame {frame} of {nframes}'))
animate(banim,
        renderer = av_renderer()
)  

highest <- animate(banim, width = 1600, height = 800,
                 renderer = gifski_renderer(loop = TRUE))

anim_save(filename = "Highest.gif", highest)

#BST Pikalytics

#install.packages("readxl")
library(readxl)

show(Pikalytics_Data)
p <- Pikalytics_Data %>%
  mutate(detailed = paste0(Pokemon, "<br>",
                           "Usage: ", Usage_Percentage, "%", "<br>",
                           "BST: ", hp + attack + defense + special_attack + special_defense + speed, "<br>",
                           "Generation: ", generation_id))
pika <- ggplot(p,
       aes(y = Usage_Percentage, 
           x = hp + attack + defense + special_attack + special_defense + speed,
           color = as.character(generation_id))) +
  geom_point(aes(text = detailed)) +
  labs(title = "Top Usage vs Base Stat Total", x = "Base Stat Total (BST)", y = "Usage Percentage", color = "Generation")

pikalytic <- ggplotly(pika, tooltip = "text")
show(pikalytic)
htmlwidgets::saveWidget(pikalytic, "pikalytic.html")

#Highest Stat Value Pikalytics

ph <- Pikalytics_Data %>%
  mutate(detailed = paste0(Pokemon, "<br>",
                           "Usage: ", Usage_Percentage, "%", "<br>",
                           "Highest Stat: ", pmax(hp, attack, defense, special_attack, special_defense, speed), "<br>",
                           "Generation: ", generation_id))
pikapi <- ggplot(p,
               aes(y = Usage_Percentage, 
                   x = pmax(hp, attack, defense, special_attack, special_defense, speed),
                   color = as.character(generation_id))) +
  geom_point(aes(text = detailed)) +
  labs(title = "Top Usage vs Highest Stat Value", x = "Highest Stat Value", y = "Usage Percentage", color = "Generation")

pikapika <- ggplotly(pikapi, tooltip = "text")
show(pikapika)
htmlwidgets::saveWidget(pikapika, "pikapika.html")
