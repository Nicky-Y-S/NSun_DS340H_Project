# DS 340H HW3
# Author: Nicky Sun
# Date created: 09/17/2026
# Date updated:
# Purpose: reproduce graphic using ATUS data

setwd("~/Desktop/DS 340H")

########################################################################################################################################################################

# Install relevant packages
#install.packages("tidyverse")
#install.packages("ggforce")

# Load relevant packages
library(tidyverse)
library(ggforce)

########################################################################################################################################################################

# Load relevant datasets

# Respondent file; one row per respondent; includes employment status and occupation
respondent <- read_csv("atusresp_2024.dat", show_col_types = FALSE)

# Roster file; one row per person in the household; includes ages and relationship
roster <- read_csv("atusrost_2024.dat", show_col_types = FALSE)

# Activity file; one row per activity reported by respondent in a day (long); includes activity type and start/stop times
activity <- read_csv("atusact_2024.dat", show_col_types = FALSE)

# Who file; one row per person present during activity (long); includes people present during each activity
who <- read_csv("atuswho_2024.dat", show_col_types = FALSE)

########################################################################################################################################################################

# Keep only relevant variables in each dataset

# Respondent file: 
# TUCASEID: unique identifier for each respondent
# TELFS: employment status
# TRMJOCC1: occupation code
respondent <- respondent %>% select(TUCASEID, TELFS, TRMJOCC1)

# Roster file:
# TUCASEID
# TULINENO: person's number within that household
# TEAGE: age
roster <- roster %>% select(TUCASEID, TULINENO, TEAGE)

# Activity file:
# TUCASEID
# TUACTIVITY_N: activity number for one respondent's activity in a day
# TUCUMDUR24: cumulative minutes since 4:00 AM
# TRCODE: activity code
activity <- activity %>% select(TUCASEID, TUACTIVITY_N, TUCUMDUR24, TRCODE)

# Who file:
# TUCASEID     
# TUACTIVITY_N 
# TULINENO
who <- who %>% select(TUCASEID, TUACTIVITY_N, TULINENO)

########################################################################################################################################################################

# Restrict to only employed respondents and recode occupation
respondent <- respondent %>%
  filter(TELFS %in% c(1, 2)) %>%
  mutate(
    occupation = case_when(
      TRMJOCC1 == 1 ~ "Business",
      TRMJOCC1 == 9 ~ "Production",
      TRMJOCC1 %in% 2:8 | TRMJOCC1 == 10 ~ "Other",
      TRUE ~ NA_character_
    )
  )

# Find age variable
respondent_age <- roster %>% filter(TULINENO == 1) %>% select(TUCASEID, TEAGE) %>% rename(age = TEAGE)

# Add age to the new dataset (used for graphic); filter to adults only
graphic <- respondent %>%
  left_join(respondent_age, by = "TUCASEID") %>%
  filter(age >= 18)

View(graphic)

# Keep only the activity rows occurring at noon
activity_noon <- activity %>%
  
  # Group activity by respondent
  group_by(TUCASEID) %>%
  
  # Keep only activities that end after 480 mins from 4:00 AM start,
  # this means these activity ended after noon
  filter(TUCUMDUR24 > 480) %>%
  
  # With all activities that ended after noon, keep the one with the earliest
  # end time (i.e., smallest TUCUMDUR24), this is what they are doing at noon
  slice_min(TUCUMDUR24, with_ties = FALSE) %>%
  ungroup()

# Create variable for eating with kid <10 at noon
noon_kid <- activity_noon %>%
  
  # Add other people present during this activity into the activity_noon 
  # Note: this creates a long dataset (multiple rows for one respondent) 
  # because more than one person may be present 
  left_join(
    who,
    by = c("TUCASEID", "TUACTIVITY_N")
  ) %>%
  
  # Using TUCASEID and TULINENO to identify the other people, and attach their age
  left_join(
    roster %>% select(TUCASEID, TULINENO, TEAGE),
    by = c("TUCASEID", "TULINENO")
  ) %>%
  
  # Since there are multiple rows per respondent, group the rows by respondent 
  group_by(TUCASEID) %>%
  
  # eating_with_kid = 1 if the noon activity is eating/drinking (TRCODE begins with 11), 
  # AND at least one person present is less than 10 years old 
  summarise(
    eating_with_kid = as.integer(
      any(str_starts(TRCODE, "11") & TEAGE < 10, na.rm = TRUE)
    ),
    .groups = "drop"
  )

# Add eating_with_kid to the new dataset (used for graphic)
graphic <- graphic %>%
  left_join(noon_kid, by = "TUCASEID") 

########################################################################################################################################################################

occ_fill <- c(
  Business = "#d98c99",
  Production = "#4f83d8",
  Other = "#f4b400"
)

occ_point <- c(
  Business = "red",
  Production = "blue",
  Other = "#cc6f00"
)

graphic <- graphic %>%
  mutate(
    eating_with_kid = factor(eating_with_kid, levels = c(0, 1), labels = c("No", "Yes")), # Convert binary to factor
    occupation      = factor(occupation, levels = c("Business", "Production", "Other")), # Reorder how the occupations should appear on the graphic
    plot_group      = interaction(occupation, eating_with_kid, sep = " ", lex.order = TRUE) # Create a variable with 6 levels that reproduces the x axis
  )

ggplot(graphic, aes(plot_group, age, fill = occupation)) +
  geom_violin(color = "black", scale = "width", linewidth = 0.6) + # Add violin shapes
  geom_sina(
    aes(color = occupation),
    shape = 1,
    size = 1.6,
    stroke = 0.6, # Thickness of hollow circle
    alpha = 0.8, # Transparency
    scale = "width",
    maxwidth = 0.9
  ) +
  geom_boxplot(
    width = 0.08,
    outlier.shape = NA,
    fill = "white",
    color = "black"
  ) +
  stat_summary(
    fun = median,
    geom = "point",
    shape = 21,
    size = 2.5,
    fill = "black",
    color = "white"
  ) +
  scale_fill_manual(
    values = occ_fill,
    guide = guide_legend(override.aes = list(shape = 22, size = 5))
  ) +
  scale_color_manual(
    values = occ_point,
    guide = "none"
  ) +
  scale_x_discrete(labels = rep(c("No", "Yes"), 3)) +
  scale_y_continuous(breaks = seq(20, 90, by = 10)) +
  labs(
    title = "Ages of adults with jobs,\nby occupation and whether they are eating with kids (under 10) at noon",
    x = "Eating with kid (under 10) at noon?",
    y = "Age",
    fill = NULL
  ) +
  theme_bw(base_size = 15) +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "right"
  )