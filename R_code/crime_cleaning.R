

library(tidyverse)

crime_files = list.files(
  path = "~/Downloads/DATA/Crime/",
  pattern = "*.csv",
  full.names = TRUE,
  recursive = TRUE
)


crime_raw = crime_files %>%
  map_dfr(~ read_csv(.x, show_col_types = FALSE))



crime_clean = crime_raw %>%
  # Rename columns to remove spaces
  rename(
    crime_id = `Crime ID`,
    month = Month,
    reported_by = `Reported by`,
    falls_within = `Falls within`,
    longitude = Longitude,
    latitude = Latitude,
    location = Location,
    lsoa_code = `LSOA code`,
    lsoa_name = `LSOA name`,
    crime_type = `Crime type`,
    last_outcome = `Last outcome category`
  ) %>%

  select(-Context) %>%
  # Remove rows with missing LSOA code
  filter(!is.na(lsoa_code)) %>%

  mutate(
    year = as.integer(substr(month, 1, 4)),
    month_num = as.integer(substr(month, 6, 7))
  )

# Check crime types
crime_clean %>%
  count(crime_type, sort = TRUE)


postcode_clean = read_csv(
  "~/Documents/lavnik_15941978_datasci/cleaned_data/postcode_lookup_clean.csv",
  show_col_types = FALSE
)

# Join on lsoa_code
crime_clean = crime_clean %>%
  inner_join(
    postcode_clean %>% distinct(lsoa_code, district_name),
    by = "lsoa_code"
  )

# Check districts
crime_clean %>%
  distinct(district_name) %>%
  arrange(district_name)

nrow(crime_clean)


write_csv(crime_clean, "~/Documents/lavnik_15941978_datasci/cleaned_data/crime_clean.csv")