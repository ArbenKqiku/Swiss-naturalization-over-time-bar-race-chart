library(tidyverse)
library(openxlsx)
library(colorBlindness)
library(paletteer)
library(gganimate)
library(gifski)
library(scales)
library(ggimage)
library(dplyr)
library(ggtext)
library(png)
library(grid)
library(shadowtext)

# 1 Import data ----
raw_data <- read.xlsx("px-x-0103010000_151_20251111-115050.xlsx") %>% 
  
  as_tibble()
  
# 1.5 Initial clieaning ----
clean_data <- raw_data %>% 
  
  filter(country != "Citizenship - total",
         country != "Switzerland") %>% 
  
  mutate(count = count * (-1)) %>% 
  
  mutate(year = year %>% as.numeric()) %>% 
  
  rename(naturalisations = count)

# 2 Add rank ----
# data_with_rank <- 

clean_data %>% 
  
  filter(naturalisations > 0) %>% 
  
  # Change Yugoslavia of 1 value as otherwise they share the same rank as Turkey
  mutate(naturalisations = case_when(
    year == 1997 & country == "Yugoslavia" ~ 1813,
    TRUE ~ naturalisations
  )) %>% 
  
  group_by(year) %>% 
  mutate(rank = rank(-naturalisations)) %>% 
  ungroup() %>%
  
  group_by(year) %>% 
  arrange(year, rank) %>% 
  slice(1:10) %>% 
  ungroup()

# 3 Add flags ----
data_with_rank %>% 
  
  distinct(country) %>% 
  pull(country)


flags <- tibble(
  country = c("Serbia", "Italy", "Germany", "Kosovo", "Portugal", "Türkiye", "Bosnia and Herzegovina",
                   "North Macedonia", "France", "Croatia", "Spain", "United Kingdom", "Hungary", "Austria",
                   "Netherlands", "India", "United States", "Vietnam", "Poland", "Lebanon",
                   "Sri Lanka", "Serbia and Montenegro", "Czechoslovakia", "Yugoslavia"),
  # add white space so that everything is properly aligned
  country_text = c("                Serbia", "                 Italy", "               Germany", "                Kosovo", "              Portugal", "               Türkiye", "Bosnia and Herzegovina",
              "       North Macedonia", "                France", "               Croatia", "                 Spain", "        United Kingdom", "               Hungary", "               Austria",
              "           Netherlands", "                 India", "         United States", "               Vietnam", "                Poland", "               Lebanon",
              "             Sri Lanka", "Serbia and Montenegro", "        Czechoslovakia", "            Yugoslavia"),
  flags = c("flags/serbia.png", "flags/italy.png","flags/germany.png", "flags/kosovo.png",
            "flags/portugal.png", "flags/turkey.png", "flags/bosnia_and_herzegovina.png",
            "flags/north_macedonia.png", "flags/france.png", "flags/croatia.png",
            "flags/spain.png", "flags/united_kingdom.png", "flags/hungary.png",
            "flags/austria.png", "flags/netherlands.png", "flags/india.png",
            "flags/united_states.png", "flags/vietnam.png", "flags/poland.png",
            "flags/lebanon.png", "flags/sri_lanka.png", "flags/serbia_and_montenegro.png",
            "flags/czechoslovakia.png", "flags/yugoslavia.png"
            ),
  color = c("#040701", "#2D270B", "#59411F", "#89583C", "#B2736F", "#C69BA7", "#010709", "#0C2D2B", "#264F3E", "#4F7046", "#692D53", "#7F508B",
            "#868B5C", "#B6A885", "#090214", "#201F51", "#26476F", "#3C6D83", "#5B9196", "#88B3A9", "#100201", "#441320", "#897DB4", "#9CA8C8")
  )

  # add flags and clean certain country names 
data_with_rank_and_flags <- data_with_rank %>% 
  
  left_join(flags)

  # get max value for reference point
max_nat <- max(data_with_rank_and_flags$naturalisations)

  # data viz
theme_set(theme_light(base_size = 14))

  # calculate totals
totals <- clean_data %>% 
  
  group_by(year) %>% 
  reframe(total = sum(naturalisations)) %>% 
  ungroup() %>% 
  
  # filter(year %in% c(2006)) %>%
  # filter(year %in% c(1986, 1987, 2006)) %>% 
  
  mutate(total = scales::number(total, scale_cut = cut_short_scale(), accuracy = 0.1)) 
 
png("naturalisation_temp.png", width = 1024, height = 768, res = 100)

data_for_graph <- 

data_with_rank_and_flags %>% 
  
  # filter(year %in% c(2006)) %>% 
  # filter(year %in% c(1986, 1987, 2006)) %>% 
  
  mutate(naturalisations_label = case_when(
    naturalisations >= 1000 ~ paste0(" ", number(naturalisations, scale_cut = cut_short_scale(), accuracy = 0.1)),
    TRUE ~ paste0(" ", naturalisations)
  ))

  # image of switzerland
switzerland_image <- file.choose()
switzerland_png <- readPNG(switzerland_image)
g <- rasterGrob(switzerland_png, interpolate=TRUE)

p <-

data_for_graph %>% 
  
  ggplot(aes(rank, group = country, fill = I(color))) +
  
  geom_tile(aes(y = naturalisations / 2 - max_nat * 0.035, height = naturalisations, width = 0.9), alpha = 0.9) +
  
  geom_text(aes(y = -max_nat * 0.035, label = country_text), vjust = 0.5, hjust = 1.05, size = 3.6, color = "#222") +
  
  geom_label(aes(y = ifelse(naturalisations > 10000, naturalisations + 1125, ifelse(naturalisations > 1000, naturalisations + 925, naturalisations + 725)), label = naturalisations_label), hjust = ifelse(data_for_graph$naturalisations > 800, 1.5, 1),
             fill = "#e0e0e0", label.size = 0, color = "#222222", size = 4, label.r = unit(0, "pt")) +
  
  geom_image(aes(y = ifelse(naturalisations > 800, naturalisations - 800, naturalisations - 400), image = flags), size = 0.055, by = "width") +
  
  annotation_custom(g, xmin=-1, xmax=Inf, ymin=4000, ymax=12000) +
  
  # year
  geom_text(aes(x = 8.5, y = max_nat * 0.87, label = as.character(year)), size = 25, color = "#d0d0d0", alpha = 0.5, family = "sans", fontface = "bold") +
  
  # totals
  geom_text(data = totals, aes(x = 9.7, y = max_nat * 0.78, label = paste0(" ", str_c("Total: ", total))), inherit.aes = FALSE, size = 15, color = "#b0b0b0", alpha = 0.8, family = "sans") +
    
  coord_flip(clip = "off", expand = FALSE) +
  # coord_cartesian(clip = "off") +
  scale_x_reverse() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  
  theme(
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    plot.title= element_markdown(size = 18, face = "bold", color = "black"),
    # plot.title = element_text(size = 14, face = "bold", color = "#424242"),
    legend.position = "none",
    plot.margin = margin(t = 20, r = 50, b = 20, l = 120),
    panel.background = element_rect(fill = "#f7f7f7", color = NA),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(color = "#e3e3e3", linewidth = 0.3),
    plot.caption = element_text(face = "italic", size = 8, color = "#6a6a6a", hjust = 1),
    
    # extra polish
    plot.background = element_rect(fill = "white"),
    plot.subtitle = element_text(size = 11, color = "#555", margin = margin(b = 8)),
  ) +
  
    labs(title = "Swiss naturalisations by country of origin",
         subtitle = "Top 10 countries, 1981-2024",
         caption = "Data Source: Federal Office of Statistics (FSO) - Author: Arben Kqiku")
  
  dev.off()  
  
  # animation
anim <- p + transition_states(year, transition_length = 4, state_length = 4) +
  view_follow(fixed_x = TRUE, fixed_y = TRUE) +
  ease_aes('cubic-in-out') +
  enter_fade(alpha = 0.4)

animate(
  anim,
  width = 1024,
  height = 768,
  res = 100,
  duration = 56,
  fps = 60,
  renderer = gifski_renderer("naturalisations_race_chart.gif")
)

