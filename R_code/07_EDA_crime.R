
library(tidyverse)

crime_clean = read_csv(
  "~/Documents/lavnik_15941978_datasci/cleaned_data/crime_clean.csv",
  show_col_types = FALSE
)

population_clean = read_csv(
  "~/Documents/lavnik_15941978_datasci/cleaned_data/population_clean.csv",
  # show_col_types = FALSE
)


crime_clean = crime_clean %>%
  mutate(county = case_when(
    district_name %in% c("Breckland", "Broadland", "Great Yarmouth",
                         "King's Lynn and West Norfolk", "North Norfolk",
                         "Norwich", "South Norfolk") ~ "Norfolk",
    district_name %in% c("Babergh", "East Suffolk", "Ipswich",
                         "Mid Suffolk", "West Suffolk") ~ "Suffolk"
  ))


pop_district = population_clean %>%
  group_by(district_name) %>%
  summarise(population = sum(population), .groups = "drop")

glimpse(crime_clean)



# 1. Boxplot of drug offence rate by district (2024)


drug_rate = crime_clean %>%
  filter(crime_type == "Drugs", year == 2024) %>%
  count(district_name, county) %>%
  left_join(pop_district, by = "district_name") %>%
  mutate(drug_rate_per_10k = (n / population) * 10000)

# Norfolk
p1 = drug_rate %>%
  filter(county == "Norfolk") %>%
  ggplot(aes(x = reorder(district_name, drug_rate_per_10k),
             y = drug_rate_per_10k, fill = district_name)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Drug Offence Rate per 10,000 People (2024)",
    subtitle = "Norfolk Districts",
    x = "District",
    y = "Rate per 10,000"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p1)


# Suffolk
p2 = drug_rate %>%
  filter(county == "Suffolk") %>%
  ggplot(aes(x = reorder(district_name, drug_rate_per_10k),
             y = drug_rate_per_10k, fill = district_name)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Drug Offence Rate per 10,000 People (2024)",
    subtitle = "Suffolk Districts",
    x = "District",
    y = "Rate per 10,000"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p2)


# 2. Radar chart - vehicle crime rate per 100k (2024, June)

library(fmsb)

vehicle_rate = crime_clean %>%
  filter(crime_type == "Vehicle crime", year == 2024, month_num == 6) %>%
  count(district_name, county) %>%
  left_join(pop_district, by = "district_name") %>%
  mutate(vehicle_rate_per_100k = (n / population) * 100000)

# Function to create radar chart
make_radar = function(data, title) {
  radar_data = data %>%
    select(district_name, vehicle_rate_per_100k) %>%
    pivot_wider(names_from = district_name, values_from = vehicle_rate_per_100k)

  max_val = ceiling(max(data$vehicle_rate_per_100k))
  min_val = 0

  radar_data = rbind(rep(max_val, ncol(radar_data)),
                     rep(min_val, ncol(radar_data)),
                     radar_data)

  radarchart(radar_data,
             title = title,
             pcol = "#4E79A7",
             pfcol = scales::alpha("#4E79A7", 0.3),
             plwd = 2,
             cglcol = "grey",
             cglty = 1,
             axislabcol = "grey",
             vlcex = 0.8)
}

# Norfolk radar
png("~/Documents/lavnik_15941978_datasci/graphs/crime_vehicle_radar_norfolk_2024.png",
    width = 800, height = 800)
make_radar(
  vehicle_rate %>% filter(county == "Norfolk"),
  "Vehicle Crime Rate per 100,000 People\nNorfolk Districts (June 2024)"
)
dev.off()

# Suffolk radar
png("~/Documents/lavnik_15941978_datasci/graphs/crime_vehicle_radar_suffolk_2024.png",
    width = 800, height = 800)
make_radar(
  vehicle_rate %>% filter(county == "Suffolk"),
  "Vehicle Crime Rate per 100,000 People\nSuffolk Districts (June 2024)"
)
dev.off()

# 3. Line chart - drug offence rate per 10k monthly both counties


drug_monthly = crime_clean %>%
  filter(crime_type == "Drugs") %>%
  count(month, county) %>%
  left_join(
    population_clean %>%
      left_join(
        crime_clean %>% distinct(district_name, county),
        by = "district_name"
      ) %>%
      group_by(county) %>%
      summarise(population = sum(population), .groups = "drop"),
    by = "county"
  ) %>%
  mutate(
    drug_rate_per_10k = (n / population) * 10000,
    month = as.Date(paste0(month, "-01"))
  )

p3 = ggplot(drug_monthly, aes(x = month, y = drug_rate_per_10k,
                              color = county, group = county)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  scale_color_manual(values = c("Norfolk" = "#4E79A7", "Suffolk" = "#F28E2B")) +
  labs(
    title = "Monthly Drug Offence Rate per 10,000 People",
    subtitle = "Norfolk vs Suffolk (2023-2025)",
    x = "Month",
    y = "Rate per 10,000",
    color = "County"
  ) +
  theme_minimal()

print(p3)


# 4. Bump Chart - District Ranking by Crime Rate Over Time

bump_data = crime_clean %>%
  count(year, district_name, county) %>%
  left_join(pop_district, by = "district_name") %>%
  mutate(crime_rate_per_10k = (n / population) * 10000) %>%
  group_by(year) %>%
  mutate(rank = rank(crime_rate_per_10k)) %>%
  ungroup()

p4 = ggplot(bump_data, aes(x = year, y = rank,
                           color = district_name,
                           group = district_name)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  geom_text(data = bump_data %>% filter(year == max(year)),
            aes(label = district_name),
            nudge_x = 0.05,
            hjust = 0, size = 3) +
  scale_x_continuous(breaks = unique(bump_data$year),
                     limits = c(min(bump_data$year),
                                max(bump_data$year) + 0.8)) +
  scale_y_reverse() +
  labs(
    title = "District Crime Rate Ranking Over Time",
    subtitle = "Rank 1 = Highest crime rate per 10,000 people",
    x = "Year",
    y = "Rank"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p4)
