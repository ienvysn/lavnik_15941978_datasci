# ============================================================
# ST5014CEM Data Science Coursework
# 02 - Postcode Lookup Cleaning (ONSPD)
# Lavnik - 15941978
# ============================================================

library(tidyverse)

# ============================================================
# 1. Read ONSPD lookup file
# ============================================================

postcode_raw = read_csv(
  "~/Downloads/DATA/PCD_OA21_LSOA21_MSOA21_LAD_MAY26_UK_LU.csv",
  show_col_types = FALSE
)

glimpse(postcode_raw)


postcode_clean = postcode_raw %>%

  select(
    postcode = pcds,
    lsoa_code = lsoa21cd,
    lsoa_name = lsoa21nm,
    district_code = ladcd,
    district_name = ladnm
  ) %>%

  mutate(postcode = gsub(" ", "", postcode)) %>%
  # Filter to Norfolk and Suffolk only
  filter(district_name %in% c(
    "Breckland", "Broadland", "Great Yarmouth",
    "King's Lynn and West Norfolk", "North Norfolk",
    "Norwich", "South Norfolk",
    "Babergh", "East Suffolk", "Ipswich",
    "Mid Suffolk", "West Suffolk"
  # ))


nrow(postcode_clean)
distinct(postcode_clean, district_name)

write_csv(postcode_clean, "~/Documents/lavnik_15941978_datasci/cleaned_data/postcode_lookup_clean.csv")

