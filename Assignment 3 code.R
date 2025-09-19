# -----------------------------
# Load libraries
# -----------------------------
library(ggplot2)
library(dplyr)
library(readr)
library(tidyr)
library(janitor)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

# -----------------------------
# 1. Import and clean dataset
# -----------------------------
data <- read_csv("Jan 2021 Data - Viz5 Gender Inequality and HIVAIDS.csv")
data <- data %>% clean_names()

# Filter for 2018, Age 10-19, incidence rate only
data_2018 <- data %>%
  filter(year == 2018, age == "Age 10-19") %>%
  select(
    country,
    sex,
    incidence_rate = estimated_incidence_rate_of_new_hiv_infection_per_1_000_uninfected_population
  )

# Pivot wide: Female vs Male incidence
data_2018_wide <- data_2018 %>%
  pivot_wider(names_from = sex, values_from = incidence_rate) %>%
  rename(FemaleIncidence = Female, MaleIncidence = Male) %>%
  mutate(GenderGap = FemaleIncidence - MaleIncidence)

# -----------------------------
# 2. Get Africa map
# -----------------------------
africa_map <- ne_countries(scale = "medium", continent = "Africa", returnclass = "sf")

# -----------------------------
# 3. Merge data with shapefile
# -----------------------------
africa_map_country <- africa_map %>%
  left_join(data_2018_wide, by = c("name" = "country"))

# -----------------------------
# 4. Plot choropleth
# -----------------------------
ggplot(africa_map_country) +
  geom_sf(aes(fill = GenderGap), color = "black", size = 0.2) +  # black borders for outline
  scale_fill_gradient2(
    low = "lightblue",  # lower values (if Male > Female)
    mid = "white",      # midpoint at 0
    high = "darkred",   # higher values (Female > Male)
    midpoint = 0,
    na.value = "grey80",   # distinguish missing data clearly
    name = "Female - Male\nIncidence (per 1,000)"
  ) +
  labs(
    title = "Gender Disparities in Adolescent HIV Incidence (2018)",
    subtitle = "Female incidence minus male incidence (ages 10–19, per 1,000 uninfected population).\nGrey = no data available.",
    caption = "Data source: UNICEF / UNAIDS (2021)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "bottom"
  )

# -----------------------------
# 5. Save map
# -----------------------------
ggsave("HIV_gender_disparities_map_clean_2018.png", width = 10, height = 8)
