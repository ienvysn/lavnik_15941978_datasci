
library(tidyverse)



house_clean = read_csv(
  "~/Documents/lavnik_15941978_datasci/cleaned_data/house_prices_clean.csv",
  show_col_types = FALSE
)

# Add county column
house_clean = house_clean %>%
  mutate(county = case_when(
    district %in% c("BRECKLAND", "BROADLAND", "GREAT YARMOUTH",
                    "KING'S LYNN AND WEST NORFOLK", "NORTH NORFOLK",
                    "NORWICH", "SOUTH NORFOLK") ~ "Norfolk",
    district %in% c("BABERGH", "EAST SUFFOLK", "IPSWICH",
                    "MID SUFFOLK", "WEST SUFFOLK") ~ "Suffolk"
  ))


# 1. Boxplot of avg house price by district (2023)

house_2023 = house_clean %>%
  filter(year == 2023)

p1 = ggplot(house_2023, aes(x = reorder(district, price, median),
                            y = price, fill = county)) +
  geom_boxplot(outlier.alpha = 0.3) +
  scale_y_continuous(labels = scales::comma) +
  scale_fill_manual(values = c("Norfolk" = "#4E79A7", "Suffolk" = "#F28E2B")) +
  coord_flip() +
  labs(
    title = "House Price Distribution by District (2023)",
    subtitle = "Norfolk and Suffolk",
    x = "District",
    y = "Price (£)",
    fill = "County"
  ) +
  theme_minimal()

print(p1)
ggsave("~/Documents/lavnik_15941978_datasci/graphs/house_boxplot_2023.png",
       p1, width = 10, height = 6, dpi = 300)


# 2. Bar chart of avg house price by district (2023)

house_avg_2023 = house_2023 %>%
  group_by(district, county) %>%
  summarise(avg_price = mean(price), .groups = "drop")

p2 = ggplot(house_avg_2023, aes(x = reorder(district, avg_price),
                                y = avg_price, fill = county)) +
  geom_col() +
  scale_y_continuous(labels = scales::comma) +
  scale_fill_manual(values = c("Norfolk" = "#4E79A7", "Suffolk" = "#F28E2B")) +
  coord_flip() +
  labs(
    title = "Average House Price by District (2023)",
    subtitle = "Norfolk and Suffolk",
    x = "District",
    y = "Average Price (£)",
    fill = "County"
  ) +
  theme_minimal()

print(p2)


# 3. Line chart of avg house price 2021-2025 by county

house_yearly = house_clean %>%
  group_by(year, county) %>%
  summarise(avg_price = mean(price), .groups = "drop")

p3 = ggplot(house_yearly, aes(x = year, y = avg_price,
                              color = county, group = county)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  scale_y_continuous(labels = scales::comma) +
  scale_color_manual(values = c("Norfolk" = "#4E79A7", "Suffolk" = "#F28E2B")) +
  labs(
    title = "Average House Price Trend 2021-2025",
    subtitle = "Norfolk vs Suffolk",
    x = "Year",
    y = "Average Price (£)",
    color = "County"
  ) +
  theme_minimal()

print(p3)


# 4. Dumbbell Plot - Average Price 2021 vs 2025 by District

house_dumbbell = house_clean %>%
  filter(year %in% c(2021, 2025)) %>%
  group_by(district, county, year) %>%
  summarise(avg_price = mean(price), .groups = "drop") %>%
  pivot_wider(names_from = year, values_from = avg_price, names_prefix = "year_") %>%
  filter(!is.na(year_2021), !is.na(year_2025))

p4 = ggplot(house_dumbbell) +
  # Line connecting the two points
  geom_segment(aes(x = year_2021, xend = year_2025,
                   y = reorder(district, year_2025),
                   yend = reorder(district, year_2025)),
               color = "#cccccc", linewidth = 1.5) +
  # 2021 point
  geom_point(aes(x = year_2021, y = reorder(district, year_2025),
                 color = county), size = 3, alpha = 0.6) +
  # 2025 point
  geom_point(aes(x = year_2025, y = reorder(district, year_2025),
                 color = county), size = 3) +
  scale_x_continuous(labels = scales::comma) +
  scale_color_manual(values = c("Norfolk" = "#4E79A7", "Suffolk" = "#F28E2B")) +
  labs(
    title = "Average House Price Change 2021 vs 2025",
    subtitle = "Faded = 2021, Solid = 2025",
    x = "Average Price (£)",
    y = "District",
    color = "County"
  ) +
  theme_minimal()

print(p4)
