# Read in data
tuesdata <- tidytuesdayR::tt_load(2026, week = 14)

repairs <- tuesdata$repairs
repairs_text <- tuesdata$repairs_text

# Load packages
library(tidyverse)
library(ggdist)
library(ggthemes)

# Explore data
summary(repairs)
summary(repairs_text)

# Kind of items most easily repaired
repairs |>
  select(kind_of_product) |>
  table() |>
  as.data.frame() |>
  arrange(desc(Freq))

repairability_df <- repairs |>
  mutate(repair_bool = case_when(repaired == "yes" ~ TRUE,
                                 repaired == "no" ~ FALSE,
                                 TRUE ~ NA)) |>
  group_by(kind_of_product, category) |>
  summarize(Mean = mean(repair_bool, na.rm = TRUE), N = n()) |>
  filter(N > 100) |>
  as.data.frame() |>
  arrange(desc(Mean))

cats_df <- repairability_df |>
  group_by(category) |>
  summarize(category_mean = mean(Mean, na.rm = TRUE), N = n()) |>
  filter(N > 10) |>
  as.data.frame() |>
  arrange(desc(category_mean)) |>
  mutate(cats_label = case_when(category == "Display and sound equipment" ~ "Display and\nsound equipment",
                                category == "Computer equipment / phones" ~ "Computer equipment/\nphones",
                                category == "Household appliances electric" ~ "Household appliances\nelectric",
                                TRUE ~ category))

categories <- cats_df$category

repairability_df |>
  filter(category %in% categories) |>
  left_join(cats_df, by = join_by(category)) |>
  ggplot(aes(x = fct_reorder(cats_label, category_mean), y = Mean, fill = category)) +
  stat_halfeye(adjust = .5, width = .6, justification = -.2) + 
  stat_dots(side = "left", dotsize = .4) +
  labs(x = "\nCategory", y = "Proportion repaired\n", fill = NULL) +
  theme_economist() +
  theme(legend.position = "none")
  
