library(tidyverse)

broadband_clean = read_csv(
  "~/Documents/lavnik_15941978_datasci/cleaned_data/broadband_clean.csv",
  show_col_types = FALSE
)

broadband_clean = broadband_clean %>%
  mutate(county = case_when(
    district_name %in% c("Breckland", "Broadland", "Great Yarmouth",
                         "King's Lynn and West Norfolk", "North Norfolk",
                         "Norwich", "South Norfolk") ~ "Norfolk",
    district_name %in% c("Babergh", "East Suffolk", "Ipswich",
                         "Mid Suffolk", "West Suffolk") ~ "Suffolk"
  ))

glimpse(broadband_clean)


# 2. Boxplot of avg download speed - Norfolk


p1 = broadband_clean %>%
  filter(county == "Norfolk") %>%
  ggplot(aes(x = reorder(district_name, avg_download, median),
             y = avg_download, fill = district_name)) +
  geom_boxplot(outlier.alpha = 0.3) +
  coord_flip() +
  labs(
    title = "Average Download Speed by District",
    subtitle = "Norfolk (2018)",
    x = "District",
    y = "Average Download Speed (Mbit/s)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p1)
ggsave("~/Documents/lavnik_15941978_datasci/graphs/broadband_boxplot_norfolk.png",
       p1, width = 10, height = 6, dpi = 300)


# 3. Boxplot of avg download speed - Suffolk


p2 = broadband_clean %>%
  filter(county == "Suffolk") %>%
  ggplot(aes(x = reorder(district_name, avg_download, median),
             y = avg_download, fill = district_name)) +
  geom_boxplot(outlier.alpha = 0.3) +
  coord_flip() +
  labs(
    title = "Average Download Speed by District",
    subtitle = "Suffolk (2018)",
    x = "District",
    y = "Average Download Speed (Mbit/s)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p2)
ggsave("~/Documents/lavnik_15941978_datasci/graphs/broadband_boxplot_suffolk.png",
       p2, width = 10, height = 6, dpi = 300)


# 4. Stacked bar - avg vs max download speed - Norfolk


broadband_district = broadband_clean %>%
  group_by(district_name, county) %>%
  summarise(
    avg_download = mean(avg_download, na.rm = TRUE),
    max_download = mean(max_download, na.rm = TRUE),
    .groups = "drop"
  )

broadband_stacked = broadband_district %>%
  pivot_longer(cols = c(avg_download, max_download),
               names_to = "speed_type",
               values_to = "speed") %>%
  mutate(speed_type = recode(speed_type,
                             "avg_download" = "Average Download",
                             "max_download" = "Maximum Download"
  ))

p3 = broadband_stacked %>%
  filter(county == "Norfolk") %>%
  ggplot(aes(x = reorder(district_name, speed),
             y = speed, fill = speed_type)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_fill_manual(values = c("Average Download" = "#4E79A7",
                               "Maximum Download" = "#F28E2B")) +
  labs(
    title = "Average vs Maximum Download Speed by District",
    subtitle = "Norfolk (2018)",
    x = "District",
    y = "Speed (Mbit/s)",
    fill = "Speed Type"
  ) +
  theme_minimal()

print(p3)
ggsave("~/Documents/lavnik_15941978_datasci/graphs/broadband_stacked_norfolk.png",
       p3, width = 10, height = 6, dpi = 300)


# 5. Stacked bar - avg vs max download speed - Suffolk


p4 = broadband_stacked %>%
  filter(county == "Suffolk") %>%
  ggplot(aes(x = reorder(district_name, speed),
             y = speed, fill = speed_type)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_fill_manual(values = c("Average Download" = "#4E79A7",
                               "Maximum Download" = "#F28E2B")) +
  labs(
    title = "Average vs Maximum Download Speed by District",
    subtitle = "Suffolk (2018)",
    x = "District",
    y = "Speed (Mbit/s)",
    fill = "Speed Type"
  ) +
  theme_minimal()

print(p4)
ggsave("~/Documents/lavnik_15941978_datasci/graphs/broadband_stacked_suffolk.png",
       p4, width = 10, height = 6, dpi = 300)

p5 = broadband_clean %>%
  filter(avg_download < 200) %>%  # Remove extreme outliers for clarity
  ggplot(aes(x = avg_download, fill = county, color = county)) +
  geom_density(alpha = 0.4, linewidth = 1) +
  scale_fill_manual(values = c("Norfolk" = "#4E79A7", "Suffolk" = "#F28E2B")) +
  scale_color_manual(values = c("Norfolk" = "#4E79A7", "Suffolk" = "#F28E2B")) +
  labs(
    title = "Distribution of Average Download Speed",
    subtitle = "Norfolk vs Suffolk (2018)",
    x = "Average Download Speed (Mbit/s)",
    y = "Density",
    fill = "County",
    color = "County"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "bottom"
  )

print(p5)
ggsave("~/Documents/lavnik_15941978_datasci/graphs/broadband_density.png",
       p5, width = 10, height = 6, dpi = 300)
