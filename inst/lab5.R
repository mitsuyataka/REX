library(dplyr)
library(nycflights13)
library(ggplot2)
library(zoo)

data("starwars")
head(starwars)

starwars_filtered <- starwars %>%
  select(name, species, height, mass) %>%
  filter(!is.na(species), !is.na(height), height > 100) %>%
  arrange(desc(height))

head(starwars_filtered)

ggplot(starwars_filtered, aes(
    x = reorder(name, height),
    y = height,
    fill = species
  )) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(
    title = "Height of Star Wars Characters",
    x = "Character",
    y = "Height (cm)"
  ) +
  theme_minimal()

species_summary <- starwars %>%
  group_by(species) %>%
  summarize(
    avg_height = mean(height, na.rm = TRUE),
    avg_mass = mean(mass, na.rm = TRUE),
    count = n(),
    .groups = "drop"
  ) %>%
  arrange(desc(count))

head(species_summary)

ggplot(
  filter(species_summary, !is.nan(avg_height)), aes(
    x = reorder(species, avg_height),
    y = avg_height,
    fill = species
  )) +
  geom_bar(stat = "identity") +
  coord_flip() +
  labs(
    title = "Average Height by species",
    x = "Species",
    y = "Average Height (cm)"
  ) +
  theme_minimal()

starwars_classified <- starwars %>%
  mutate(
    height_category = case_when(
      is.na(height) ~ "Unknown",
      height > 180 ~ "Tall",
      TRUE ~ "Short"
    )
  )

head(starwars_classified)

ggplot(
  starwars_classified,
  aes(x = height_category, fill = height_category)
) +
  geom_bar() +
  labs(
    title = "Distribution of Height Categories",
    x = "Height Category",
    y = "Count"
  ) +
  theme_minimal()

data("flights")
data("airlines")

flights_inner_join <- flights %>%
  inner_join(airlines, by = "carrier")

flights_outer_join <- flights %>%
  full_join(airlines, by = "carrier")

head(flights_inner_join)

flights_rolling <- flights %>%
  arrange(year, month, day, sched_dep_time) %>%
  mutate(
    arr_delay = ifelse(is.na(arr_delay), 0, arr_delay),
    rolling_avg_delay = zoo::rollmean(
      arr_delay,
      k = 5,
      fill = NA,
      align = "right"
    ),
    cumulative_delay = cumsum(arr_delay)
  )

head(flights_rolling)

ggplot(flights_rolling, aes(x = day)) +
  geom_line(
    aes(y = rolling_avg_delay, color = "Rolling Average Delay"),
    na.rm = TRUE
  ) +
  geom_line(
    aes(y = cumulative_delay / 1000, color = "Cumulative Delay (X1000)")
  ) +
  labs(
    title = "Rolling Average and Cumulative Delay of Flights",
    x = "Day of the Month",
    y = "Delay (minutes)",
    color = "Metric"
  ) +
  scale_color_manual(
    values = c(
      "Rolling Average Delay" = "blue",
      "Cumulative Delay (X1000)" = "red"
    )
  ) +
  theme_minimal()
