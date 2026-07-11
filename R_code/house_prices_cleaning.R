
library(tidyverse)

# column names
col_names = c(
  "transaction_id",
  "price",
  "date",
  "postcode",
  "property_type",
  "old_new",
  "duration",
  "paon",
  "saon",
  "street",
  "locality",
  "town",
  "district",
  "county",
  "ppd_type",
  "record_status"
)

# Combine all yearly files (2021-2025)
files = list.files(
  path = "~/Downloads/DATA/House/",
  pattern = "pp-20(21|22|23|24|25)\\.csv",
  full.names = TRUE
)
house_raw = files %>%
  map_dfr(~ read_csv(.x, col_names = col_names, show_col_types = FALSE))

# Filter to Norfolk and Suffolk only
house_filtered = house_raw %>%
  filter(county %in% c("NORFOLK", "SUFFOLK"))

#CLEANING THE DATA
house_clean = house_filtered %>%
  # Remove rows with missing postcode or price and duplicate
  filter(!is.na(postcode), !is.na(price)) %>%
  distinct(transaction_id, .keep_all = TRUE) %>%

  # Extract year from date
  mutate(
    year = year(date),
    month = month(date)
  ) %>%
  # Remove outliers (prices below 1000 or above 10 million)
  filter(price >= 1000, price <= 10000000) %>%
  mutate(postcode = gsub(" ", "", postcode))

# Check
nrow(house_clean)
glimpse(house_clean)


# Save cleaned house prices data
write_csv(house_clean, "~/lavnik_15941978_datasci/cleaned_data/house_prices_clean.csv")


