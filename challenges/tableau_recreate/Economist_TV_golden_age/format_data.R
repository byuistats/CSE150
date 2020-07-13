library(tidyverse)
library(readxl)

dat <- read_csv("challenges/tableau_recreate/Economist_TV_golden_age/IMDb_Economist_tv_ratings.txt")

dat <- dat %>%
  mutate(
    title = ifelse(title == "The X-Files" & seasonNumber > 9, "The X-Files (later)", title),
    av_rating_filter = ifelse(title %in% c("The X-Files", "The X-Files (later)",
                                           "Breaking Bad", "The Wire", "The Sopranos", 
                                           "Sex and the City", 
                                                "Game of Thrones"), av_rating, NA),
    title_filter = ifelse(title %in% c("The X-Files", "The X-Files (later)",
                                       "Breaking Bad", "The Wire", "The Sopranos", 
                                       "Sex and the City", 
                                       "Game of Thrones"), title, NA)
         )

writexl::write_xlsx(dat, "challenges/tableau_recreate/Economist_TV_golden_age/IMDb_Economist_tv_ratings.xlsx")
writexl::write_xlsx(dat, "docs/data/IMDb_Economist_tv_ratings.xlsx")


ggplot(dat, aes(x = date, y = av_rating )) +
  geom_point(aes(size = share)) +
  geom_line(aes(y = av_rating_filter, group = title_filter)) +
  geom_label(data = dat %>% 
                group_by(title_filter) %>% 
              filter(date == max(date)), 
                     aes( y = av_rating_filter, label = title_filter), nudge_y = .1) +
  coord_cartesian(ylim = c(6,9.5)) +
  geom_smooth(method = "lm")
  
