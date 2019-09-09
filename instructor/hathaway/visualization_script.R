# Get packages

# install.packages("tidyverse")
# install.packages("ggridges")
library(tidyverse)
library(readxl)
library(ggridges)

# Read in data
course <- read_xlsx(path = "google_drive/data/course_data.xlsx", 
                      sheet = "Course Evaluation Data")

rcw_wide <- read_xlsx(path = "google_drive/data/department_data.xlsx", 
                      sheet = "RCW_data_byyear")
rcw <- read_xlsx(path = "google_drive/data/department_data.xlsx", 
                 sheet = "RCW_data_long")

############# RCW attendance visualization  ################

# Tile plot like the 3d plot from Excel. 
rcw %>%
  ggplot(aes(x = factor(Semester_Date), 
             y = factor(Department, 
                        levels = c("DCM", "Math", "Chem", "GEO",
                                      "PHY", "CSEE", "ME")), 
             fill = Count)) +
  geom_tile(color = "white") +
  geom_text(aes(label = Count), color = "white") +
  labs(x = "Semester", y = "Department", 
       fill = "Number of RCW\nparticipants") +
  scale_y_discrete(position = "right") +
  theme_bw() +
  theme(legend.position = "bottom")

# How have departments particaption grown over the years?

rcw %>%
  ggplot(aes(x = Semester_Date, y = Count, color = Department)) +
  geom_point() +
  geom_line() +
  scale_color_brewer(type = "qual") +
  theme_bw() +
  labs(x = "Semester (2016-2018", y = "Number of Students", title = "Count of student participants at RCW by department of CPSE")
  
# How has the CPSE college participation changed over the years?

rcw %>%
  ggplot(aes(x = str_c(Year, " - ", Semester) %>% fct_inorder(), y = Count, fill = Department)) +
  geom_col() +
  scale_fill_brewer(type = "qual") +
  theme_bw() +
  theme(legend.position = "bottom") +
  labs(x = "Semester (2016-2018)", y = "Number of Students", title = "The count of RCW student participants for CPSE")

###### Exame 'Course Evaluation Data' #######

# How are gospel values perceived by course?

course %>%
  ggplot(aes(x = Course, y = AvgGospelValues )) +
  geom_boxplot() +
  geom_jitter(height = 0, width = .2)

# Is there a course that has poor survey results?
# Or a course that has unique attributes that should be examined further?

course_long <- course %>%
  select(Course.SectionID:Course) %>%
  gather(key = "metric", value = "score", -Course.SectionID, -Course) 

course_long %>%
  ggplot(aes(x = metric, y = score )) +
  geom_boxplot() +
  geom_jitter(height = 0, width = .2) +
  facet_wrap(~Course, nrow = 1) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1)) +
  labs(x = "Course survey metric", y = "Avg. score per section", title = "Course performance for 5 foundation courses (b,c,d,e,f)")

course_long %>%
  ggplot(aes(x = Course, y = score )) +
  geom_boxplot() +
  geom_jitter(height = 0, width = .2) +
  facet_wrap(~metric)

## Ridgline plots (density plots that overlap)

course_long %>%
  ggplot(aes(x = score, y = Course, fill = Course)) +
  stat_density_ridges(quantile_lines = TRUE, quantiles = 2, alpha = .7, scale = 4) + 
  theme_ridges() +
  facet_wrap(~metric) 
 
course %>%
  ggplot(aes(x = AvgInstructorRating, y = Course)) +
  stat_density_ridges(quantile_lines = TRUE, quantiles = 2, alpha = .7, scale = 3) + theme_ridges()

