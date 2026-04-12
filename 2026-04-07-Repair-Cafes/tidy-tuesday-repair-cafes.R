# Read in data
tuesdata <- tidytuesdayR::tt_load(2026, week = 14)

repairs <- tuesdata$repairs
repairs_text <- tuesdata$repairs_text

# Load packages
library(tidyverse)
library(ggdist)
library(ggpubr)
library(countrycode)
library(stringr)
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
  stat_halfeye(adjust = 1, width = 1, justification = -.05) + 
  stat_dots(aes(colour = category), side = "left", dotsize = .6) +
  labs(x = "\nCategory", y = "Percentage successfully\nrepaired\n", fill = NULL) +
  theme_economist() +
  scale_y_continuous(label = scales::label_percent()) +
  theme(legend.position = "none", axis.title = element_text(size = 14),
        axis.text = element_text(size = 10), 
        panel.background = element_rect(fill = '#fffcc9', color = '#fffcc9'),
        plot.background = element_rect(fill = '#fffcc9', color = '#fffcc9'),
        panel.grid.major = element_line(color = "darkgrey")) +
  scale_color_manual(values = wes_palette(n = 6, name = "Darjeeling1",
                                          type = "continuous")) +
  scale_fill_manual(values = wes_palette(n = 6, name = "Darjeeling1",
                                         type = "continuous"))

p1

# Most common reasons
t1 <- repairs_text |>
  select(failure_reasons) |>
  table() |>
  as.data.frame() |>
  arrange(desc(Freq)) |>
  rename(`Reason for Failure` = failure_reasons, N = Freq) |>
  head(5) |>
  ggtexttable(rows = NULL,
              theme = ttheme(
                colnames.style = colnames_style(color = "black", fill = "#f8ad03"),
                tbody.style = tbody_style(color = "black", fill = c("#fffcc9", "#f8ad03"))))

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

repairs_per_country$country <- factor(repairs_per_country$country, levels = c("Netherlands",
                                                                              "United Kingdom",
                                                                              "France",
                                                                              "Canada",
                                                                              "United States"))

p2 <- repairs_per_country |>
  filter(year != 2026) |>
  ggplot(aes(x = year, y = repairs, group = country, color = country)) +
    geom_line(linewidth = 1.5) +
    theme_economist() +
    labs(x = "\nYear", y = "Number of\nRepairs\n", group = "Country", color = "Country") +
    theme(axis.line = element_blank(), axis.ticks = element_blank(),
          legend.position = "right", axis.title = element_text(size = 14),
          axis.text = element_text(size = 10),
          legend.text = element_text(size = 10), legend.title = element_text(size = 12),
          plot.title = element_text(size = 24, hjust = 0.5),
          panel.background = element_rect(fill = '#fffcc9', color = '#fffcc9'),
          plot.background = element_rect(fill = '#fffcc9', color = '#fffcc9'),
          panel.grid.major = element_line(color = "darkgrey")) +
    scale_color_manual(values = wes_palette(n = 5, name = "Darjeeling1"))

# Gen AI vs. YouTube
duplicates <- repairs %>%
  count(repair_id) %>%
  filter(n > 1)

repairs_text_df <- repairs_df |>
  filter(!(repair_id %in% duplicates)) |>
  left_join(filter(repairs_text, !(repair_id %in% duplicates)), by = join_by(repair_id)) |>
  select(country, repair_info_source, year) |>
  drop_na()

table(repairs_text_df$repair_info_source) |>
  as.data.frame() |>
  arrange(desc(Freq)) |>
  head(10)

repairs_text_df <- repairs_text_df |>
  mutate(string = str_to_lower(repair_info_source),
         yt = str_detect(string, "^yt$|youtube|you tube"),
         ai = str_detect(string, "^ai$|chatgpt|chat gpt|gemini|openai"))

fixes_youtube <- repairs_text_df |>
  select(year, yt) |>
  group_by(year, yt) |>
  summarize(n = n()) |>
  filter(yt == TRUE) |>
  select(!(yt)) |>
  rename(yt = n)

fixes_genai <- repairs_text_df |>
  select(year, ai) |>
  group_by(year, ai) |>
  summarize(n = n()) |>
  filter(ai == TRUE) |>
  select(!(ai)) |>
  rename(ai = n)
  
left_join(fixes_youtube, fixes_genai, by = join_by(year))

# Assemble the plot
tg <- textGrob("Repair Cafés Worldwide", gp = gpar(fontsize = 32, fontface = 'bold'))
sg <- textGrob(
"This week\'s TidyTuesday data is about repair cafés, which are places where volunteers\n
help repair household items. Among frequent repairs, textile items were most often\n
successfully fixed. The most common reasons for failed repairs were that items were\n
beyond repair, missing spare parts and unidentified failures. Dutch shops completed\n
by far the most repairs and the preferred resource were still YouTube and Google,\n
though generative AI has been gaining popularity.", gp = gpar(fontsize = 14, lineheight = .5))
cap <- textGrob("Plots: Josefina Bernardo | BlueSky: @josefina-bernardo.bsky.social | Data: RepairMonitor", gp = gpar(fontsize = 12))

grid <- grid.arrange(arrangeGrob(tg),
                     arrangeGrob(sg),
                     arrangeGrob(p1),
                     arrangeGrob(p2),
                     arrangeGrob(cap),
                     heights = c(1, 3, 5, 4, 1))

g2 <- cowplot::ggdraw(grid) + 
  theme(plot.background = element_rect(fill = "#fffcc9", color = "#fffcc9"))

plot(g2)

ggsave("tidy-tuesday-repair-cafes.jpg", width = 8, height = 10, units = "in")

