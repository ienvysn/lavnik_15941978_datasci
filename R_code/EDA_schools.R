
library(tidyverse)

schools_clean = read_csv(
  "~/Documents/lavnik_15941978_datasci/cleaned_data/schools_clean.csv",
  show_col_types = FALSE
)


schools_clean = schools_clean %>%
  mutate(county = case_when(
    lea_code == "926" ~ "Norfolk",
    lea_code == "935" ~ "Suffolk"
  ))

glimpse(schools_clean)


# 2. Boxplot of Att8 scores by district (2021-2022)


# Norfolk
p1 = schools_clean %>%
  filter(academic_year == "2021-2022", county == "Norfolk",
         !is.na(district_name)) %>%
  ggplot(aes(x = reorder(district_name, att8_score, median),
             y = att8_score, fill = district_name)) +
  geom_boxplot(outlier.alpha = 0.5) +
  coord_flip() +
  labs(
    title = "Average Attainment 8 Score by District (2021-2022)",
    subtitle = "Norfolk",
    x = "District",
    y = "Attainment 8 Score"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p1)

# Suffolk
p2 = schools_clean %>%
  filter(academic_year == "2021-2022", county == "Suffolk",
         !is.na(district_name)) %>%
  ggplot(aes(x = reorder(district_name, att8_score, median),
             y = att8_score, fill = district_name)) +
  geom_boxplot(outlier.alpha = 0.5) +
  coord_flip() +
  labs(
    title = "Average Attainment 8 Score by District (2021-2022)",
    subtitle = "Suffolk",
    x = "District",
    y = "Attainment 8 Score"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p2)

# 3. Line chart of Att8 score 2021-2025 by county


att8_yearly = schools_clean %>%
  filter(!is.na(district_name)) %>%
  group_by(academic_year, county) %>%
  summarise(avg_att8 = mean(att8_score, na.rm = TRUE), .groups = "drop")

# Norfolk
p3 = att8_yearly %>%
  filter(county == "Norfolk") %>%
  ggplot(aes(x = academic_year, y = avg_att8, group = 1)) +
  geom_line(linewidth = 1.2, color = "#4E79A7") +
  geom_point(size = 3, color = "#4E79A7") +
  labs(
    title = "Average Attainment 8 Score Trend",
    subtitle = "Norfolk (2021-2025)",
    x = "Academic Year",
    y = "Average Att8 Score"
  ) +
  theme_minimal()

print(p3)


# Suffolk
p4 = att8_yearly %>%
  filter(county == "Suffolk") %>%
  ggplot(aes(x = academic_year, y = avg_att8, group = 1)) +
  geom_line(linewidth = 1.2, color = "#F28E2B") +
  geom_point(size = 3, color = "#F28E2B") +
  labs(
    title = "Average Attainment 8 Score Trend",
    subtitle = "Suffolk (2021-2025)",
    x = "Academic Year",
    y = "Average Att8 Score"
  ) +
  theme_minimal()

print(p4)



# 5. Spiral Bar Chart of Att8 Scores by District

att8_district = schools_clean %>%
  filter(!is.na(district_name)) %>%
  group_by(district_name, county) %>%
  summarise(avg_att8 = mean(att8_score, na.rm = TRUE), .groups = "drop") %>%
  arrange(county, avg_att8)

p5 = ggplot(att8_district, aes(x = reorder(district_name, avg_att8),
                               y = avg_att8, fill = county)) +
  geom_col(width = 0.8, alpha = 0.9) +
  geom_text(aes(label = round(avg_att8, 1)),
            hjust = -0.2, size = 3) +
  scale_fill_manual(values = c("Norfolk" = "#4E79A7", "Suffolk" = "#F28E2B")) +
  scale_y_continuous(limits = c(0, 70)) +
  coord_polar(theta = "x") +
  labs(
    title = "Average Attainment 8 Score by District",
    subtitle = "Norfolk and Suffolk (All Years)",
    x = "",
    y = "Avg Att8 Score",
    fill = "County"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(size = 8),
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "bottom"
  )

print(p5)
