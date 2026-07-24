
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


# 2. Prepare district level summary data

# Average house price per district per year
house_district = house_clean %>%
  mutate(district = str_to_title(district)) %>%
  group_by(district) %>%
  summarise(avg_price = mean(price, na.rm = TRUE), .groups = "drop")

# Population per district
pop_district = population_clean %>%
  group_by(district_name) %>%
  summarise(population = sum(population), .groups = "drop")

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

# Combine all into one modelling dataframe
model_df = house_district %>%
  inner_join(drug_district, by = c("district" = "district_name")) %>%
  inner_join(att8_district, by = c("district" = "district_name"))

glimpse(model_df)
nrow(model_df)


# 3. Linear Model 1 - House Price vs Drug Offence Rate

lm1 = lm(avg_price ~ drug_rate, data = model_df)
summary(lm1)

p1 = ggplot(model_df, aes(x = drug_rate, y = avg_price)) +
  geom_point(size = 3, color = "#4E79A7") +
  geom_smooth(method = "lm", se = TRUE, color = "#E15759") +
  geom_text(aes(label = district), vjust = -0.8, size = 3) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "House Price vs Drug Offence Rate",
    subtitle = paste("R² =", round(summary(lm1)$r.squared, 3)),
    x = "Drug Offence Rate per 10,000",
    y = "Average House Price (£)"
  ) +
  theme_minimal()

print(p1)


# Diagnostic plots
png("~/Documents/lavnik_15941978_datasci/graphs/lm1_diagnostics.png",
    width = 1200, height = 800)
par(mfrow = c(2, 2))
plot(lm1)
dev.off()


# 4. Linear Model 2 - House Price vs Att8 Score


lm2 = lm(avg_price ~ avg_att8, data = model_df)
summary(lm2)

p2 = ggplot(model_df, aes(x = avg_att8, y = avg_price)) +
  geom_point(size = 3, color = "#4E79A7") +
  geom_smooth(method = "lm", se = TRUE, color = "#E15759") +
  geom_text(aes(label = district), vjust = -0.8, size = 3) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "House Price vs Attainment 8 Score",
    subtitle = paste("R² =", round(summary(lm2)$r.squared, 3)),
    x = "Average Att8 Score",
    y = "Average House Price (£)"
  ) +
  theme_minimal()

print(p2)

png("~/Documents/lavnik_15941978_datasci/graphs/lm2_diagnostics.png",
    width = 1200, height = 800)
par(mfrow = c(2, 2))
plot(lm2)
dev.off()


# 5. Linear Model 3 - Drug Crime vs Att8 Score

lm3 = lm(drug_rate ~ avg_att8, data = model_df)
summary(lm3)

p3 = ggplot(model_df, aes(x = avg_att8, y = drug_rate)) +
  geom_point(size = 3, color = "#4E79A7") +
  geom_smooth(method = "lm", se = TRUE, color = "#E15759") +
  geom_text(aes(label = district), vjust = -0.8, size = 3) +
  labs(
    title = "Drug Crime Rate vs Attainment 8 Score",
    subtitle = paste("R² =", round(summary(lm3)$r.squared, 3)),
    x = "Average Att8 Score",
    y = "Drug Offence Rate per 10,000"
  ) +
  theme_minimal()

print(p3)

png("~/Documents/lavnik_15941978_datasci/graphs/lm3_diagnostics.png",
    width = 1200, height = 800)
par(mfrow = c(2, 2))
plot(lm3)
dev.off()


# 6. Correlation Matrix of all variables

library(corrplot)

cor_matrix = model_df %>%
  select(avg_price, drug_rate, avg_att8) %>%
  cor()

png("~/Documents/lavnik_15941978_datasci/graphs/correlation_matrix.png",
    width = 800, height = 800)
corrplot(cor_matrix,
         method = "color",
         type = "upper",
         addCoef.col = "black",
         tl.col = "black",
         title = "Correlation Matrix - House Price, Drug Rate, Att8 Score",
         mar = c(0, 0, 2, 0))
dev.off()


# 7. Linear Model 4 - Att8 Score vs House Price

lm4 = lm(avg_att8 ~ avg_price, data = model_df)
summary(lm4)

p5 = ggplot(model_df, aes(x = avg_price, y = avg_att8)) +
  geom_point(size = 3, color = "#4E79A7") +
  geom_smooth(method = "lm", se = TRUE, color = "#E15759") +
  geom_text(aes(label = district), vjust = -0.8, size = 3) +
  scale_x_continuous(labels = scales::comma) +
  labs(
    title = "Attainment 8 Score vs House Price",
    subtitle = paste("R² =", round(summary(lm4)$r.squared, 3)),
    x = "Average House Price (£)",
    y = "Average Att8 Score"
  ) +
  theme_minimal()

print(p5)


png("~/Documents/lavnik_15941978_datasci/graphs/lm4_diagnostics.png",
    width = 1200, height = 800)
par(mfrow = c(2, 2))
plot(lm4)
dev.off()


# 8. Load broadband data and add to model_df


broadband_clean = read_csv(
  "~/Documents/lavnik_15941978_datasci/cleaned_data/broadband_clean.csv",
  show_col_types = FALSE
)

broadband_district = broadband_clean %>%
  group_by(district_name) %>%
  summarise(avg_download = mean(avg_download, na.rm = TRUE), .groups = "drop")

model_df = model_df %>%
  inner_join(broadband_district, by = c("district" = "district_name"))

glimpse(model_df)

# 9. Linear Model 5 - House Price vs Download Speed

lm5 = lm(avg_price ~ avg_download, data = model_df)
summary(lm5)

p6 = ggplot(model_df, aes(x = avg_download, y = avg_price)) +
  geom_point(size = 3, color = "#4E79A7") +
  geom_smooth(method = "lm", se = TRUE, color = "#E15759") +
  geom_text(aes(label = district), vjust = -0.8, size = 3) +
  scale_y_continuous(labels = scales::comma) +
  labs(
    title = "House Price vs Average Download Speed",
    subtitle = paste("R² =", round(summary(lm5)$r.squared, 3)),
    x = "Average Download Speed (Mbit/s)",
    y = "Average House Price (£)"
  ) +
  theme_minimal()

print(p6)


png("~/Documents/lavnik_15941978_datasci/graphs/lm5_diagnostics.png",
    width = 1200, height = 800)
par(mfrow = c(2, 2))
plot(lm5)
dev.off()


# 10 Linear Model 6 - Drug Rate vs Download Speed


lm6 = lm(drug_rate ~ avg_download, data = model_df)
summary(lm6)

p7 = ggplot(model_df, aes(x = avg_download, y = drug_rate)) +
  geom_point(size = 3, color = "#4E79A7") +
  geom_smooth(method = "lm", se = TRUE, color = "#E15759") +
  geom_text(aes(label = district), vjust = -0.8, size = 3) +
  labs(
    title = "Drug Offence Rate vs Average Download Speed",
    subtitle = paste("R² =", round(summary(lm6)$r.squared, 3)),
    x = "Average Download Speed (Mbit/s)",
    y = "Drug Offence Rate per 10,000"
  ) +
  theme_minimal()

print(p7)

png("~/Documents/lavnik_15941978_datasci/graphs/lm6_diagnostics.png",
    width = 1200, height = 800)
par(mfrow = c(2, 2))
plot(lm6)
dev.off()

# 11. Linear Model 7 - Att8 vs Download Speed

lm7 = lm(avg_att8 ~ avg_download, data = model_df)
summary(lm7)

p8 = ggplot(model_df, aes(x = avg_download, y = avg_att8)) +
  geom_point(size = 3, color = "#4E79A7") +
  geom_smooth(method = "lm", se = TRUE, color = "#E15759") +
  geom_text(aes(label = district), vjust = -0.8, size = 3) +
  labs(
    title = "Attainment 8 Score vs Average Download Speed",
    subtitle = paste("R² =", round(summary(lm7)$r.squared, 3)),
    x = "Average Download Speed (Mbit/s)",
    y = "Average Att8 Score"
  ) +
  theme_minimal()

print(p8)


png("~/Documents/lavnik_15941978_datasci/graphs/lm7_diagnostics.png",
    width = 1200, height = 800)
par(mfrow = c(2, 2))
plot(lm7)
dev.off()

