# SCRIPT:    stateRecreational_RedSnapperLandings_Scrape.R
# AUTHOR:    J. THORR
# OBJECTIVE: Extract state-wide recreational Red Snapper landings data
#            online source

library(pdftools)
library(stringr)

pdf_url <- "https://www.fisheries.noaa.gov/s3/2025-01/Gulf_red_snap_Private_landings_thru23_Jan25update.pdf"

# Extract text from page with table of state-specific landings:
# "The following landings are based on state survey program estimates 
#   as reported to NOAA Fisheries by each Gulf state. All landings 
#   are in pounds whole weight"
page_1_text <- pdf_text(pdf_url)[1]
lines       <- str_split(page_1_text, "\r?\n")[[1]]

# Match year rows, split on whitespace, and keep ONLY rows with 6 columns (Year + 5 states)
year_lines <- str_subset(str_trim(lines), "^(2018|2019|2020|2021|2022|2023)\\b")
split_rows <- str_split(year_lines, "\\s+")
six_col_rows <- split_rows[lengths(split_rows) == 6]

parsed_matrix <- do.call(rbind, six_col_rows)

red_snapper_df <- data.frame(
  Year         = as.integer(parsed_matrix[, 1]),
  Texas        = as.numeric(str_remove_all(parsed_matrix[, 2], ",")),
  Louisiana    = as.numeric(str_remove_all(parsed_matrix[, 3], ",")),
  Mississippi  = as.numeric(str_remove_all(parsed_matrix[, 4], ",")),
  Alabama      = as.numeric(str_remove_all(parsed_matrix[, 5], ",")),
  West_Florida = as.numeric(str_remove_all(parsed_matrix[, 6], ",")),
  stringsAsFactors = FALSE
)

print(red_snapper_df)

# Pivot and make the column names and format match the sero_acl_scrape.csv file 
red_snapper_df <- red_snapper_df %>%
  pivot_longer(!Year, names_to = 'state', values_to = 'total_landings_lbs') %>%
  mutate(spp    = 'Red Snapper',
         sector = 'recreational') %>%
  dplyr::rename(year = Year)


# Save the file
write.csv(red_snapper_df,
          './data/intermediate/stateRecreational_RedSnapperLandings_Scrape.csv', 
          row.names = FALSE)
