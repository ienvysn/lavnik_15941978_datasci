
library(tidyverse)



house_clean = read_csv(
  "~/Documents/lavnik_15941978_datasci/cleaned_data/house_prices_clean.csv",
  show_col_types = FALSE
)

crime_clean = read_csv(
  "~/Documents/lavnik_15941978_datasci/cleaned_data/crime_clean.csv",
  show_col_types = FALSE
)

schools_clean = read_csv(
  "~/Documents/lavnik_15941978_datasci/cleaned_data/schools_clean.csv",
  show_col_types = FALSE
)

population_clean = read_csv(
  "~/Documents/lavnik_15941978_datasci/cleaned_data/population_clean.csv",
  show_col_types = FALSE
)

broadband_clean = read_csv(
  "~/Documents/lavnik_15941978_datasci/cleaned_data/broadband_clean.csv",
  show_col_types = FALSE
)


# 1. Prepare district level metrics


# Population per district
pop_district = population_clean %>%
  group_by(district_name) %>%
  summarise(population = sum(population), .groups = "drop")

# Average house price per district
house_district = house_clean %>%
  mutate(district = str_to_title(district)) %>%
  group_by(district) %>%
  summarise(avg_price = mean(price, na.rm = TRUE), .groups = "drop")

# Drug offence rate per district
drug_district = crime_clean %>%
  filter(crime_type == "Drugs") %>%
  count(district_name) %>%
  left_join(pop_district, by = "district_name") %>%
  mutate(drug_rate = (n / population) * 10000) %>%
  select(district_name, drug_rate)

# Average Att8 per district
att8_district = schools_clean %>%
  filter(!is.na(district_name)) %>%
  group_by(district_name) %>%
  summarise(avg_att8 = mean(att8_score, na.rm = TRUE), .groups = "drop")

# Average broadband speed per district
broadband_district = broadband_clean %>%
  group_by(district_name) %>%
  summarise(avg_download = mean(avg_download, na.rm = TRUE), .groups = "drop")

# Combine all metrics

rec_df = house_district %>%
  inner_join(drug_district, by = c("district" = "district_name")) %>%
  inner_join(att8_district, by = c("district" = "district_name")) %>%
  inner_join(broadband_district, by = c("district" = "district_name"))

glimpse(rec_df)

# Normalise each metric to 0-10 scale

# Lower is better: house price, drug rate
# Higher is better: att8, download speed

normalise_inverse = function(x) {
  10 * (1 - (x - min(x)) / (max(x) - min(x)))
}

normalise = function(x) {
  10 * (x - min(x)) / (max(x) - min(x))
}

rec_df = rec_df %>%
  mutate(
    score_price = normalise_inverse(avg_price),
    score_crime = normalise_inverse(drug_rate),
    score_schools = normalise(avg_att8),
    score_broadband = normalise(avg_download),
    total_score = (score_price + score_crime + score_schools + score_broadband) / 4
  )

# Display results

results = rec_df %>%
  select(district, score_price, score_crime,
         score_schools, score_broadband, total_score) %>%
  arrange(desc(total_score))

print(results)

# Top 3 districts
cat("\n=============================\n")
cat("  TOP 3 RECOMMENDED DISTRICTS\n")
cat("=============================\n")
top3 = results %>% slice(1:3)
for (i in 1:3) {
  cat(i, ". ", top3$district[i],
      " - Overall Score: ", round(top3$total_score[i], 2),
      "\n", sep = "")
}


# Visualise scores

results_long = results %>%
  pivot_longer(cols = c(score_price, score_crime,
                        score_schools, score_broadband),
               names_to = "metric",
               values_to = "score") %>%
  mutate(metric = recode(metric,
                         "score_price" = "House Price",
                         "score_crime" = "Crime Rate",
                         "score_schools" = "Schools",
                         "score_broadband" = "Broadband"
  ))

p1 = ggplot(results_long, aes(x = reorder(district, total_score),
                              y = score, fill = metric)) +
  geom_col(position = "dodge") +
  coord_flip() +
  scale_fill_manual(values = c(
    "House Price" = "#4E79A7",
    "Crime Rate" = "#E15759",
    "Schools" = "#59A14F",
    "Broadband" = "#F28E2B"
  )) +
  labs(
    title = "District Scores by Metric",
    subtitle = "Score out of 10 per characteristic",
    x = "District",
    y = "Score (0-10)",
    fill = "Metric"
  ) +
  theme_minimal()

print(p1)

# Overall score bar chart
p2 = ggplot(results, aes(x = reorder(district, total_score),
                         y = total_score,
                         fill = total_score)) +
  geom_col() +
  geom_text(aes(label = round(total_score, 2)),
            hjust = -0.2, size = 3.5) +
  coord_flip() +
  scale_fill_gradient(low = "#E15759", high = "#59A14F") +
  scale_y_continuous(limits = c(0, 11)) +
  labs(
    title = "Overall Recommendation Score by District",
    subtitle = "Combined score from house price, crime, schools and broadband",
    x = "District",
    y = "Overall Score (0-10)",
    fill = "Score"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

print(p2)


# Radar chart for top 3 districts


make_radar_data = function(data) {
  metrics = unique(data$metric)
  n = length(metrics)
  angles = seq(0, 2 * pi, length.out = n + 1)[-(n + 1)]

  data %>%
    group_by(district) %>%
    mutate(
      angle = angles[match(metric, metrics)],
      x = score * cos(angle),
      y = score * sin(angle)
    ) %>%
    ungroup()
}

# Grid lines data
make_grid = function(levels = c(2.5, 5, 7.5, 10)) {
  metrics = c("House Price", "Crime Rate", "Schools", "Broadband")
  n = length(metrics)
  angles = seq(0, 2 * pi, length.out = n + 1)[-(n + 1)]

  map_dfr(levels, function(r) {
    tibble(
      x = r * cos(c(angles, angles[1])),
      y = r * sin(c(angles, angles[1])),
      r = r
    )
  })
}

# Axis labels
make_labels = function() {
  metrics = c("House Price", "Crime Rate", "Schools", "Broadband")
  n = length(metrics)
  angles = seq(0, 2 * pi, length.out = n + 1)[-(n + 1)]
  tibble(
    metric = metrics,
    x = 11 * cos(angles),
    y = 11 * sin(angles)
  )
}

plot_radar = function(radar_data, title, colors) {
  coords = make_radar_data(radar_data)

  # Close the polygon
  coords_closed = coords %>%
    group_by(district) %>%
    group_modify(~ bind_rows(.x, .x[1,])) %>%
    ungroup()

  grid = make_grid()
  labels = make_labels()

  ggplot() +
    # Grid circles
    geom_path(data = grid, aes(x = x, y = y, group = r),
              color = "grey80", linewidth = 0.4) +
    # Axis lines
    geom_segment(data = labels,
                 aes(x = 0, y = 0, xend = x * 0.9, yend = y * 0.9),
                 color = "grey70", linewidth = 0.4) +
    # Axis labels
    geom_text(data = labels, aes(x = x, y = y, label = metric),
              size = 4, fontface = "bold") +
    # District polygons
    geom_polygon(data = coords_closed,
                 aes(x = x, y = y, color = district, fill = district,
                     group = district),
                 alpha = 0.2, linewidth = 1.2) +
    geom_point(data = coords,
               aes(x = x, y = y, color = district),
               size = 3) +
    scale_color_manual(values = colors) +
    scale_fill_manual(values = colors) +
    coord_equal() +
    labs(title = title, color = "District", fill = "District") +
    theme_void() +
    theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5),
      legend.position = "bottom"
    )
}

# Top 3
top3_radar = results %>%
  slice(1:3) %>%
  select(district, score_price, score_crime, score_schools, score_broadband) %>%
  pivot_longer(cols = -district, names_to = "metric", values_to = "score") %>%
  mutate(metric = recode(metric,
                         "score_price" = "House Price",
                         "score_crime" = "Crime Rate",
                         "score_schools" = "Schools",
                         "score_broadband" = "Broadband"
  ))

p3 = plot_radar(top3_radar,
                "Top 3 Districts - Score Profile",
                c("#4E79A7", "#F28E2B", "#59A14F"))

print(p3)


# Bottom 3
bottom3_radar = results %>%
  slice((n()-2):n()) %>%
  select(district, score_price, score_crime, score_schools, score_broadband) %>%
  pivot_longer(cols = -district, names_to = "metric", values_to = "score") %>%
  mutate(metric = recode(metric,
                         "score_price" = "House Price",
                         "score_crime" = "Crime Rate",
                         "score_schools" = "Schools",
                         "score_broadband" = "Broadband"
  ))

p4 = plot_radar(bottom3_radar,
                "Bottom 3 Districts - Score Profile",
                c("#E15759", "#B07AA1", "#9C755F"))

print(p4)


