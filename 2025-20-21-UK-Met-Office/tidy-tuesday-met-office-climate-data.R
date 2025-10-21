# Load in data using the tidytuesdayR package
tuesdata <- tidytuesdayR::tt_load(2025, week = 42)

historic_station_met <- tuesdata$historic_station_met
station_meta <- tuesdata$station_meta

# Other packages
library(tidyverse)
library(maps)
library(viridis)
library(ggthemes)
library(gridExtra)
library(RColorBrewer)
library(gridExtra)
library(grid)

# Data exploration
historic_station_met |>
  summary()

# Rainiest, sunniest, hottest regions
met_by_station <- historic_station_met |>
  dplyr::select(station, tmax, rain, sun) |>
  group_by(station) |>
  summarize(mean_tmax = mean(tmax, na.rm = TRUE),
            mean_rain = mean(rain, na.rm = TRUE),
            mean_sun = mean(sun, na.rm = TRUE))

print("Warmest station(s):")
subset(met_by_station, mean_tmax == max(mean_tmax))
print("Rainiest station(s):")
subset(met_by_station, mean_rain == max(mean_rain))
print("Sunniest station(s):")
subset(met_by_station, mean_sun == max(mean_sun))

# Create a map for the warmest regions
warm_map_data <- met_by_station |>
  left_join(station_meta, by = c("station"))

worldmap <- map_data('world')

p1 <- ggplot() +
  geom_polygon(data = worldmap, aes(x = long, y = lat, group = group), fill = 'gray90', color = 'black') + 
  geom_point(data = warm_map_data, aes(x = lng, y = lat, fill = mean_sun), size = 3, shape = 21) +
  coord_fixed(ratio = 1.3, xlim = c(-10,3), ylim = c(50.3, 59)) +
  theme_economist() +
  scale_fill_viridis_c(option = "magma") +
  labs(fill = "Sunny Hours\n") +
  theme(axis.line = element_blank(), axis.text = element_blank(),
        axis.ticks = element_blank(), axis.title = element_blank(),
        legend.position = "right", legend.text = element_text(size = 10),
        legend.title = element_text(size = 12), panel.grid.major = element_blank())

p2 <- ggplot() +
  geom_polygon(data = worldmap, aes(x = long, y = lat, group = group), fill = 'gray90', color = 'black') + 
  geom_point(data = warm_map_data, aes(x = lng, y = lat, fill = mean_rain), size = 3, shape = 21) +
  coord_fixed(ratio = 1.3, xlim = c(-10,3), ylim = c(50.3, 59)) +
  scale_fill_distiller(direction = 1) +
  theme_economist() +
  labs(fill = "Rainfall\nin mm\n") +
  theme(axis.line = element_blank(), axis.text = element_blank(),
        axis.ticks = element_blank(), axis.title = element_blank(),
        legend.position = "right", legend.text = element_text(size = 10),
        legend.title = element_text(size = 12), panel.grid.major = element_blank())

met_by_year_long <- historic_station_met |>
  dplyr::select(month, year, tmin, tmax) |>
  group_by(month, year) |>
  summarize(mean_tmax = mean(tmax, na.rm = TRUE),
            mean_tmin = mean(tmin, na.rm = TRUE)) |>
  mutate(month_abb = as.factor(month.abb[month]))

max_by_year_wide <- met_by_year_long[,c(2, 3, 5)] |>
  spread(key = month_abb, value = mean_tmax) |>
  rowwise() |>
  mutate(avg_max = mean(Jan:Dec))

min_by_year_wide <- met_by_year_long[,c(2, 4, 5)] |>
  spread(key = month_abb, value = mean_tmin) |>
  rowwise() |>
  mutate(avg_min = mean(Jan:Dec))

print("Warmest month:")
subset(met_by_year_long, mean_tmax == max(mean_tmax))
print("Coldest month:")
subset(met_by_year_long, mean_tmax == min(mean_tmax))

print("Warmest years:")
max_by_year_wide |>
  arrange(desc(avg_max))
print("Coldest years:")
min_by_year_wide |>
  arrange(desc(avg_min))

met_by_year_min_max <- max_by_year_wide |>
  dplyr::select(year, avg_max) |>
  left_join(min_by_year_wide, by = c("year")) |>
  dplyr::select(year, avg_max, avg_min) |>
  pivot_longer(cols = -year, values_to = "temp") |>
  mutate(name = as.factor(name))

levels(met_by_year_min_max$name) <- c("Highest", "Lowest")
 
# spread(key = month, value = mean_tmax)
colors <- c("#fc8961", "#51127c")
p3 <- ggplot(met_by_year_min_max, aes(x = year, y = temp, group = name, color = name)) +
  geom_line(alpha = 0.3) +
  geom_smooth(se = FALSE) +
  theme_economist() +
  labs(group = "Mean\nTemperature\n", color = "Mean\nTemperature\n") +
  theme(axis.line = element_blank(), axis.ticks = element_blank(),
        axis.title = element_blank(), legend.position = "right",
        legend.text = element_text(size = 10), legend.title = element_text(size = 12),
        panel.grid.major = element_blank(), axis.text.x = element_blank()) +
  scale_color_manual(values = colors)

fit_max <- lm(data = max_by_year_wide, avg_max ~ year)
summary(fit_max)

fit_min <- lm(data = min_by_year_wide, avg_min ~ year)
summary(fit_min)

fit_min$coefficients[2]*(max(min_by_year_wide$year) - min(min_by_year_wide$year))
fit_max$coefficients[2]*(max(max_by_year_wide$year) - min(max_by_year_wide$year))

p4 <- ggplot(met_by_year_long, aes(x = year, y = month_abb, fill = mean_tmax)) +
  geom_tile() +
  theme_economist() +
  scale_fill_distiller(palette = "RdYlBu") +
  labs(fill = "Maximum\nTemperature\n") +
  theme(axis.line = element_blank(), axis.ticks = element_blank(),
        axis.title = element_blank(), legend.position = "right",
        legend.text = element_text(size = 10), legend.title = element_text(size = 12),
        panel.grid.major = element_blank())

tg <- textGrob("It's getting hot in here!", gp = gpar(fontsize = 24, fontface = 'bold'))
sg <- textGrob("This week\'s TidyTuesday data comes from the Met Office and consists of
meteorological measurements of 37 stations across the UK. Between 1853
and 2024 both minimum and maximum teperatures have increased by about 1°C.", gp = gpar(fontsize = 14))
cap <- textGrob("Plots: Josefina Bernardo | BlueSky: @josefina-bernardo.bsky.social | Data: Met Office", gp = gpar(fontsize = 10))

grid <- grid.arrange(arrangeGrob(tg, sg, nrow = 2),
             arrangeGrob(p1, p2, ncol = 2, nrow = 1),
             arrangeGrob(p3, ncol=1, nrow=1), arrangeGrob(p4, ncol=1, nrow=1),
             arrangeGrob(cap),
             heights=c(3, 4, 2, 4, 1))

g2 <- cowplot::ggdraw(grid) + 
  theme(plot.background = element_rect(fill="#d5e4eb", color = NA))
  
plot(g2)

ggsave("tidy-tuesday-uk-met-office.jpg", width = 8, height = 9.25, units = "in")

