# Read in data
tuesdata <- tidytuesdayR::tt_load(2026, week = 14)

repairs <- tuesdata$repairs
repairs_text <- tuesdata$repairs_text

# Load packages
library(tidyverse)
library(ggdist)
library(countrycode)
library(ggthemes)
library(wesanderson)
library(ggrepel) 
library(grid)
library(gridExtra)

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
  mutate(cats_label = case_when(category == "Display and sound equipment" ~ "Display and\nsound\nequipment",
                                category == "Computer equipment / phones" ~ "Computer\nequipment/\nphones",
                                category == "Household appliances electric" ~ "Household\nappliances\n(electric)",
                                category == "Tools electric" ~ "Tools\n(electric)",
                                TRUE ~ category))

categories <- cats_df$category

p1 <- repairability_df |>
  filter(category %in% categories) |>
  left_join(cats_df, by = join_by(category)) |>
  ggplot(aes(x = fct_reorder(cats_label, category_mean), y = Mean, fill = category)) +
  stat_halfeye(adjust = .5, width = .6, justification = -.2) + 
  stat_dots(aes(colour = category), side = "left", dotsize = .5) +
  labs(x = "\nCategory", y = "Percentage successfully\nrepaired\n", fill = NULL) +
  theme_economist() +
  scale_y_continuous(label = scales::label_percent()) +
  theme(legend.position = "none", axis.title = element_text(size = 16),
        axis.text = element_text(size = 12), 
        panel.background = element_rect(fill = '#fffcc9', color = '#fffcc9'),
        plot.background = element_rect(fill = '#fffcc9', color = '#fffcc9'),
        panel.grid.major = element_line(color = "darkgrey")) +
  scale_color_manual(values = wes_palette(n = 6, name = "Darjeeling1",
                                          type = "continuous")) +
  scale_fill_manual(values = wes_palette(n = 6, name = "Darjeeling1",
                                         type = "continuous"))

# Most common reasons
t1 <- repairs_text |>
  select(failure_reasons) |>
  table() |>
  as.data.frame() |>
  arrange(desc(Freq)) |>
  rename(`Reason for Failure` = failure_reasons, N = Freq) |>
  head(5) |>
  tableGrob(rows = NULL)

# Most growing countries
repairs_df <- repairs |>
  mutate(year = year(ymd(repair_date)))

repairs_per_country <- table(repairs_df$country, repairs_df$year) |>
  as.data.frame() |>
  pivot_wider(names_from = Var2, values_from = Freq) |>
  rename(country_code = Var1) |>
  mutate(country = countrycode(country_code, "iso2c", "country.name")) |>
  arrange(desc(`2026`)) |>
  head(5) |>
  pivot_longer(cols = `2015`:`2026`) |>
  rename(year = name, repairs = value)

p2 <- repairs_per_country |>
  filter(year != 2026) |>
  ggplot(aes(x = year, y = repairs, group = country, color = country)) +
    geom_line(linewidth = 2) +
    theme_economist() +
    labs(x = "Year", y = "Repairs", group = "Country", color = "Country") +
    guides(color = guide_legend(reverse = TRUE), group = guide_legend(reverse = TRUE)) +
    theme(axis.line = element_blank(), axis.ticks = element_blank(),
          axis.title = element_blank(), legend.position = "right",
          legend.text = element_text(size = 10), legend.title = element_text(size = 12),
          plot.title = element_text(size = 24, hjust = 0.5),
          panel.background = element_rect(fill = '#fffcc9', color = '#fffcc9'),
          plot.background = element_rect(fill = '#fffcc9', color = '#fffcc9'),
          panel.grid.major = element_line(color = "darkgrey"),
          axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1)) +
    scale_color_manual(values = wes_palette(n = 5, name = "Darjeeling1"))



# Assemble the plot
tg <- textGrob("Repair Cafés Worldwide", gp = gpar(fontsize = 32, fontface = 'bold'))
sg <- textGrob("This week\'s TidyTuesday data is about repair cafés, which are places where volunteers help repair household items.\n
Among frequent repairs, textile items were most often successfully fixed. The most common reasons for failed repairs\n
were that items were beyond repair, missing spare parts and unidentified failures.", gp = gpar(fontsize = 14, lineheight = .5))
cap <- textGrob("Plots: Josefina Bernardo | BlueSky: @josefina-bernardo.bsky.social | Data: RepairMonitor", gp = gpar(fontsize = 12))

grid <- grid.arrange(arrangeGrob(tg),
                     arrangeGrob(sg),
                     arrangeGrob(p1),
                     arrangeGrob(p2),
                     arrangeGrob(cap),
                     heights = c(1, 1, 4, 3, 1))

g2 <- cowplot::ggdraw(grid) + 
  theme(plot.background = element_rect(fill = "#fffcc9", color = "#fffcc9"))

plot(g2)

ggsave("tidy-tuesday-repair-cafes.jpg", width = 8, height = 12, units = "in")

