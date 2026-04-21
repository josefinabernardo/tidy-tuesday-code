# Load in data
tuesdata <- tidytuesdayR::tt_load(2026, week = 16)

financing_schemes <- tuesdata$financing_schemes
health_spending <- tuesdata$health_spending
spending_purpose <- tuesdata$spending_purpose

# Load packages
library(tidyverse)
library(ggthemes)

# Out-of-pocket payments
schemes_wide <- financing_schemes |>
  filter(financing_scheme == "Household out-of-pocket payments (OOPS)",
         str_detect(indicator_code, "che$")) |>
  select(!c(indicator_code, financing_scheme, unit))

average_oop <- schemes_wide |>
  group_by(country_name) |>
  summarize(M = mean(value, na.rm = TRUE)) |>
  arrange(desc(M))

extreme_countries <- average_oop$country_name[1:10]

# Plot over time
ggplot(schemes_wide, aes(x = year, y = value, group = country_name)) +
  geom_line(alpha = 0.1) +
  geom_line(data = filter(schemes_wide, country_name %in% extreme_countries),
            aes(x = year, y = value, group = country_name, colour = country_name)) +
  geom_text(data = filter(schemes_wide, country_name %in% extreme_countries & year == 2023),
            aes(label = country_name, colour = country_name, x = Inf, y = value), hjust = -.1) +
  theme_economist() +
  labs(x = "Year", y = "Percentage", group = "Country") +
  theme(legend.position = "none")
