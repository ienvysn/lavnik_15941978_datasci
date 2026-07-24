
library(tidyverse)

broadband_raw = read_csv(
  "~/Downloads/DATA/Wifi/201805_fixed_pc_performance_r03.csv",
  show_col_types = FALSE
)
glimpse(broadband_raw)
nrow(broadband_raw)

postcode_clean = read_csv(
  "~/Documents/lavnik_15941978_datasci/cleaned_data/postcode_lookup_clean.csv",
  show_col_types = FALSE
)

broadband_clean = broadband_raw %>%
  select(
    postcode,
    avg_download = `Average download speed (Mbit/s)`,
    max_download = `Maximum download speed (Mbit/s)`,
    avg_upload = `Average upload speed (Mbit/s)`,
    max_upload = `Maximum upload speed (Mbit/s)`
  ) %>%
  mutate(postcode = gsub(" ", "", postcode)) %>%
  filter(!is.na(avg_download), !is.na(max_download)) %>%
  filter(avg_download < 750) %>%  # Remove outliers
  inner_join(postcode_clean, by = "postcode")
  select(
    postcode,
    avg_download = `Average download speed (Mbit/s)`,
    max_download = `Maximum download speed (Mbit/s)`,
    avg_upload = `Average upload speed (Mbit/s)`,
    max_upload = `Maximum upload speed (Mbit/s)`
  ) %>%
  # Standardise postcode format
  mutate(postcode = gsub(" ", "", postcode)) %>%
  # Remove missing values
  filter(!is.na(avg_download), !is.na(max_download)) %>%
  # Join with postcode lookup to get district
  inner_join(postcode_clean, by = "postcode")

# Check
nrow(broadband_clean)
broadband_clean %>%
  distinct(district_name) %>%
  arrange(district_name)


write_csv(broadband_clean, "~/Documents/lavnik_15941978_datasci/cleaned_data/broadband_clean.csv")

