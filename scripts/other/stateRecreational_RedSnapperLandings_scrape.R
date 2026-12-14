# SCRIPT: Scrape_StateRec_RedSnapperLandings.R
# AUTHOR: J. THORR
# OBJECTIVE: Extract state-wide recreational Red Snapper landings data
#            online source


library(pdftools)
library(stringr)

pdf_url <- "https://www.fisheries.noaa.gov/s3/2025-01/Gulf_red_snap_Private_landings_thru23_Jan25update.pdf"

# 1. Extract text from page 1
page_1_text <- pdf_text(pdf_url)[1]
lines <- str_split(page_1_text, "\r?\n")[[1]]

# 2. Keep only the rows belonging to the first table (2018–2023)
table_rows <- str_subset(lines, "^\\s*(2018|2019|2020|2021|2022|2023)\\s+")

# 3. Parse whitespace-separated columns into a matrix, then data.frame
parsed_matrix <- do.call(rbind, str_split(str_trim(table_rows), "\\s+"))

red_snapper_df <- data.frame(
  Year         = as.integer(parsed_matrix[, 1]),
  Texas        = as.numeric(str_remove_all(parsed_matrix[, 2], ",")),
  Louisiana    = as.numeric(str_remove_all(parsed_matrix[, 3], ",")),
  Mississippi  = as.numeric(str_remove_all(parsed_matrix[, 4], ",")),
  Alabama      = as.numeric(str_remove_all(parsed_matrix[, 5], ",")),
  West_Florida = as.numeric(str_remove_all(parsed_matrix[, 6], ",")),
  stringsAsFactors = FALSE
)