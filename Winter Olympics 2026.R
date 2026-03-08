library(tidyverse)
library(tidytuesdayR)
library(ggplot2)
library(showtext)
library(waffle)
library(ggtext)
library(MetBrewer)
install.packages("MetBrewer")
install.packages("git")

tuesdata <- tidytuesdayR::tt_load(2026, week = 6)

schedule <- tuesdata$schedule

view(schedule)

#which sports discipline has the most event scheduled?

work <- select(schedule, 
               discipline_name, 
               is_medal_event,
               is_training)

work <- pivot_wider(work, 
            names_from = discipline_name,
            values_from = discipline_name,
            values_fn = length,
            values_fill = 0)

worklong<- mutate(work,
              event_type = case_when(
                is_medal_event == TRUE  ~ "Medal Events",
                is_training == TRUE     ~ "Training Events",
                TRUE                    ~ "Qualifying Events"
                )) %>% 
                select(-is_medal_event, -is_training) %>% 
                pivot_longer(cols = -event_type,
                             names_to = "Sport",
                             values_to = "n")

font_add_google("Outfit", "title_font")
font_add_google("Cabin", "body_font")
showtext_auto()

title_font <- "title_font"
body_font <- "body_font"

title_text <- "Why are there so many curling events???"
subtitle_text <- "Which sports have the most events scheduled at the 2026 Winter Olympics?"
caption_text <- "Graphic: Sarvagnya Jatadharan | Data: TidyTuesday"
    


e <- ggplot(worklong, aes(fill = event_type, values = n)) +
    geom_waffle(color = "white",
                size = 0.25, 
                n_rows = 5, 
                flip = TRUE) +
    facet_wrap(~Sport,
               nrow = 1, 
               strip.position = "bottom") +
    scale_x_discrete() + 
    scale_y_continuous(labels = function(x) x * 5,
                       expand = c(0,0)) +
    MetBrewer::scale_fill_met_d("Hiroshige", direction=1)+
    coord_equal() +
    labs(title = title_text,
         subtitle = subtitle_text,
         caption =  caption_text) +
    theme_minimal() +
    theme(
      axis.title = element_blank(),
      axis.text.x = element_blank(),
      axis.text.y = element_text(family = body_font, 
                                 size=12),
      strip.text = element_text(size = 8, 
                                angle= 90),
     
      #legend
      legend.position = "top",
      legend.title = element_blank(),
      legend.spacing = unit(0.5, 'cm'),
      legend.key.height= unit(0.5, 'cm'),
      legend.key.width= unit(0.7, 'cm'),
      legend.text = element_text(family = body_font,
                                 size=13,
                                 face = 'plain',
                                 color = "grey10"),
      #Title
      plot.title.position = "plot",
      plot.title = element_textbox(margin = margin(20, 0, 10, 0),
                                   size = 30,
                                   family = title_font,
                                   face = "bold",
                                   width = unit(30, "lines")),
      # SUB-TITLE
      plot.subtitle = element_text(margin = margin(10, 0, 20, 0),
                                   size = 13,
                                   family = body_font,
                                   color = "grey15"), 
      # Caption
      plot.caption = element_text(family=body_font,
                                  face="plain",
                                  size=10, 
                                  color="grey40",
                                  hjust=.5,
                                  margin=margin(20,0,0,0)),
      
      plot.background = element_rect(color="white", fill="white"),
      plot.margin = margin(20, 40, 40, 40))
      
ggsave("olympics_waffle.png", plot = e, width = 20, height = 10, dpi = 300)


print(e)
