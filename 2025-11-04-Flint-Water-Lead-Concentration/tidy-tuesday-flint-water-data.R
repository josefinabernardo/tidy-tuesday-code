# Load in data using the tidytuesdayR package
tuesdata <- tidytuesdayR::tt_load(2025, week = 44)

flint_mdeq <- tuesdata$flint_mdeq
flint_vt <- tuesdata$flint_vt

# Load in packages
library(tidyverse)
library(ggthemes)
library(grid)
library(gridExtra)

# Explore the data
summary(flint_mdeq)
summary(flint_vt)

# Prepare and combine data
upper_bound <- max(flint_vt$lead, flint_mdeq$lead, flint_mdeq$lead2, na.rm = TRUE)
  
plotvt <- flint_vt |>
  ggplot(aes(lead)) +
  geom_histogram(color = "black", fill = "skyblue") +
  scale_x_continuous(limits = c(0, upper_bound)) +
  theme_economist() +
  labs(x = "\nLead concentration in parts per billion (ppb)", y = "No. of samples\n",
       title = "Virginia Tech (VT)") +
  theme(panel.background = element_rect(fill = '#0e4d92', color = '#0e4d92'),
        plot.background = element_rect(fill = '#0e4d92', color = '#0e4d92'),
        panel.grid.major = element_line(color = "darkgrey"))

plotmdeq <- flint_mdeq |>
  ggplot() +
  geom_histogram(aes(lead), color = "black", fill = "red") +
  geom_histogram(aes(lead2), color = "black", fill = "skyblue") +
  scale_x_continuous(limits = c(0, upper_bound)) +
  theme_economist() +
  labs(x = "\nLead concentration in parts per billion (ppb)", y = "No. of samples\n",
       title = "Michigan Department of Environment (MDEQ)") +
  theme(panel.background = element_rect(fill = '#0e4d92', color = '#0e4d92'),
        plot.background = element_rect(fill = '#0e4d92', color = '#0e4d92'),
        panel.grid.major = element_line(color = "darkgrey"))

tg <- textGrob("Lead Concentration in Water Samples from Flint, Michigan", gp = gpar(fontsize = 24, fontface = 'bold'))
sg <- textGrob("This week\'s TidyTuesday data comes from tap water samples from Flint in Michigan. It shows the lead concentrations in tap water from two data collections:
               One from Michigan Department of Environment and one from Virginia Tech.", gp = gpar(fontsize = 12))
cap <- textGrob("Plots: Josefina Bernardo | BlueSky: @josefina-bernardo.bsky.social | Data: Post45 Data Collective", gp = gpar(fontsize = 12))

grid <- grid.arrange(arrangeGrob(tg),
                     arrangeGrob(sg),
                     arrangeGrob(plotmdeq, plotvt, ncol = 1, nrow = 2),
                     arrangeGrob(cap),
                     heights = c(1, 2, 10, 1))

grid_final <- cowplot::ggdraw(grid) + 
  theme(plot.background = element_rect(fill = "#0e4d92", color = "#0e4d92"))

plot(grid_final)

ggsave("tidy-tuesday-flint-water-data.jpg", width = 12, height = 8, units = "in")

