# Load in data
tuesdata <- tidytuesdayR::tt_load(2025, week = 43)
prizes <- tuesdata$prizes

# Load libraries
library(tidyverse)
library(ggthemes)
library(grid)
library(gridExtra)
library(wesanderson)

# In which genres are women, Black, Asian and ethnically diverse writers most
# likely to be shortlisted and/or awarded?
ethnicity_table <- table(prizes$prize_genre, prizes$ethnicity_macro)

# Overall percentages per ethnicity
round(colSums(ethnicity_table)/sum(ethnicity_table)*100, 2)

# Percentages per genre
round(ethnicity_table/rowSums(ethnicity_table)*100, 2)

# Black authors perform above the overall average in fiction and poetry
# Asian authors perform above the overall average in children's drama and fiction

# Have prizes improved their record on gender and/or ethnic representation in
# shortlists and awardees?

ethnicity_by_year_awards <- prizes |>
  filter(person_role == "winner") |>
  group_by(prize_year, ethnicity_macro) |>
  summarize(n = n()) |>
  mutate(prop = n/sum(n)) |>
  filter(ethnicity_macro %in% c("African", "Asian", "Black British", "Non-UK White", "Non-white American", "White British"))

ethnicities_awards <- ethnicity_by_year_awards$ethnicity_macro |> unique()
years_awards <- ethnicity_by_year_awards$prize_year |> unique()

awards <- data.frame(prize_year = rep(years_awards, length(ethnicities_awards)),
                         ethnicity_macro = rep(ethnicities_awards, length(years_awards))) |>
  merge(ethnicity_by_year_awards, all.x = TRUE, by = c("prize_year", "ethnicity_macro")) |>
  replace_na(list(n = 0, prop = 0))

# Create a plot of ethnicity by year
p1 <- ggplot(awards, aes(x = prize_year, y = prop, group = ethnicity_macro, color = ethnicity_macro)) +
  geom_line(alpha = 0.5) +
  geom_smooth(se = FALSE, size = 1) +
  theme_economist() +
  labs(x = "Year", y = "Proportion", group = "Ethnicity", color = "Ethnicity",
       title = "Awards") +
  guides(color = guide_legend(reverse = TRUE), group = guide_legend(reverse = TRUE)) +
  scale_y_continuous(limits = c(0, 0.85), label = scales::label_percent()) +
  theme(axis.line = element_blank(), axis.ticks = element_blank(),
        axis.title = element_blank(), legend.position = "none",
        legend.text = element_text(size = 10), legend.title = element_text(size = 12),
        plot.title = element_text(size = 24, hjust = 0.5),
        panel.background = element_rect(fill = '#fffcc9', color = '#fffcc9'),
        plot.background = element_rect(fill = '#fffcc9', color = '#fffcc9'),
        panel.grid.major = element_line(color = "darkgrey")) +
  scale_color_manual(values = wes_palette(n = 5, name="Darjeeling1"))

# Same for shortlisted books
ethnicity_by_year_shortlist <- prizes |>
  filter(person_role == "shortlisted") |>
  group_by(prize_year, ethnicity_macro) |>
  summarize(n = n()) |>
  mutate(prop = n/sum(n)) |>
  filter(ethnicity_macro %in% c("African", "Asian", "Black British", "Non-UK White", "Non-white American", "White British"))

ethnicities_shortlist <- ethnicity_by_year_shortlist$ethnicity_macro |> unique()
years_shortlist <- ethnicity_by_year_shortlist$prize_year |> unique()

shortlists <- data.frame(prize_year = rep(years_shortlist, length(ethnicities_shortlist)),
                         ethnicity_macro = rep(ethnicities_shortlist, length(years_shortlist))) |>
  merge(ethnicity_by_year_shortlist, all.x = TRUE, by = c("prize_year", "ethnicity_macro")) |>
  replace_na(list(n = 0, prop = 0))

# Create a plot of ethnicity by year
p2 <- ggplot(shortlists, aes(x = prize_year, y = prop, group = ethnicity_macro, color = ethnicity_macro)) +
  geom_line(alpha = 0.5) +
  geom_smooth(se = FALSE, size = 1) +
  theme_economist() +
  labs(x = "Year", y = "Proportion", group = "Ethnicity", color = "Ethnicity",
       title = "Shortlists") +
  guides(color = guide_legend(reverse = TRUE), group = guide_legend(reverse = TRUE)) +
  scale_y_continuous(limits = c(0, 0.85), label = scales::label_percent()) +
  theme(axis.line = element_blank(), axis.ticks = element_blank(),
        axis.title = element_blank(), legend.position = "bottom",
        legend.text = element_text(size = 14), legend.title = element_text(size = 18),
        plot.title = element_text(size = 24, hjust = 0.5),
        panel.background = element_rect(fill = '#fffcc9', color = '#fffcc9'),
        plot.background = element_rect(fill = '#fffcc9', color = '#fffcc9'),
        panel.grid.major = element_line(color = "darkgrey")) +
  scale_color_manual(values = wes_palette(n = 5, name="Darjeeling1"))

# Extract legend
get_only_legend <- function(plot) {
  plot_table <- ggplot_gtable(ggplot_build(plot)) 
  legend_plot <- which(sapply(plot_table$grobs, function(x) x$name) == "guide-box") 
  legend <- plot_table$grobs[[legend_plot]]
  return(legend) 
}
legend <- get_only_legend(p2)
p2 <- p2 + theme(legend.position = "none")

# Assemble the plot
tg <- textGrob("Diversity in British Literary Prizes", gp = gpar(fontsize = 32, fontface = 'bold'))
sg <- textGrob("This week\'s TidyTuesday data is about awardees and shortlisted authors of British literary prizes.
In recent years, shortlists have gotten more diverse with regard to nationality as more non-UK white
authors are nominated. Awards have gotten more diverse in favor of Asian, African and Black British authors.
White British authors consistently make up most of the awardees, but are not always the most shortlisted group.", gp = gpar(fontsize = 14))
cap <- textGrob("Plots: Josefina Bernardo | BlueSky: @josefina-bernardo.bsky.social | Data: Post45 Data Collective", gp = gpar(fontsize = 12))

grid <- grid.arrange(arrangeGrob(tg),
                     arrangeGrob(sg),
                     arrangeGrob(p2, p1, ncol = 2, nrow = 1),
                     arrangeGrob(legend),
                     arrangeGrob(cap),
                     heights = c(1, 2, 5, 1, 1))

g2 <- cowplot::ggdraw(grid) + 
  theme(plot.background = element_rect(fill = "#fffcc9", color = "#fffcc9"))

plot(g2)

ggsave("tidy-tuesday-british-literary-prizes.jpg", width = 12, height = 8, units = "in")

