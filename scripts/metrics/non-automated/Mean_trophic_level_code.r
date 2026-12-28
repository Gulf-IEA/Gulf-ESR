# File created on 2026-10-13

#### 0. Setup ####
# Add any packages that are needed for analysis here.
library(IEAnalyzeR)
library(here)
library(ggplot2)
library(dplyr)

# File Naming Setup.
# !! Auto generated-Do Not Change !!
root_name_bySector      <- "Mean_trophic_level_bySector"
csv_filename_bySector    <- here(paste0("data/formatted/formatted_csvs/", root_name_bySector, "_formatted.csv"))
object_filename_bySector <- here(paste0("data/formatted/final_objects/", root_name_bySector, "_object.rds"))
plot_filename_bySector   <- here(paste0("figures/plots/", root_name_bySector, "_plot.png"))

root_name_combined       <- "Mean_trophic_level_combined"
csv_filename_combined    <- here(paste0("data/formatted/formatted_csvs/", root_name_combined, "_formatted.csv"))
object_filename_combined <- here(paste0("data/formatted/final_objects/", root_name_combined, "_object.rds"))
plot_filename_combined   <- here(paste0("figures/plots/", root_name_combined, "_plot.png"))

#----------------------------------------------------
#### 1. Read Data ####
# Pull data from its source:
# Manual data: data/unformatted data
# Automated data: Add script for data call (API, package, etc.)
# Confidential data: Store locally in the confidential data folder
#   - This folder is excluded using gitignore and will not push to the GitHub repo
# If intermediate data (shapefiles etc.) are needed, please put them in data>intermediate
#   - Filename should use the syntax rootname_descriptivename

# managed   <- read.csv(here("data/unformatted/managed_species_landings_with_trophic.csv"))
# unmanaged <- read.csv(here("data/unformatted/unmanaged_species_landings_with_trophic.csv"))


# Open the data
spRef           <- read.csv('./data/reference/species_NamesInfo_refCrosswalk.csv') # species reference file
recLandings_raw <- readRDS("data/intermediate/gulf_rec_landings_raw.rds")          # recreational landings
comLandings_raw <- readRDS("data/intermediate/all_commercial_landings_1950_2025_nonconf_raw.rds") # commercial landings
spFMP           <- read.csv("data/reference/species_regionalFMP.csv") %>%                         # species listed in FMPs by region
                   dplyr::select(1:5) %>% # just select Gulf FMP column
                   rename_with(toupper)   # make uppercase for consistancy

# PREP LANDINGS DATA ------------------------------------------------

# Commercial landings
comLandings <- left_join(comLandings_raw %>% mutate(SPECIES_ITIS = as.numeric(SPECIES_ITIS)),
                         spRef[c('COMMON_NAME_REF', 'SCIENTIFIC_NAME_REF', 'COMM_COMMON_NAME', # Add the species information from the reference file
                                 'COMM_SPECIES_ITIS', 'TROPHIC_LEVEL','FMP_COMMON_NAME',
                                 'FRESHWATER')] %>%
                           # Drop the multiple bluefin tuna rows related to size (required for MRIP data)
                           group_by(COMM_SPECIES_ITIS,SCIENTIFIC_NAME_REF) %>%
                           slice(1),
                         by = c('COMMON_NAME'='COMM_COMMON_NAME','SPECIES_ITIS'='COMM_SPECIES_ITIS')) %>%
  # Add the species FMP information to identify managed vs unmanaged species
  left_join(., spFMP,by=c('COMMON_NAME_REF', 'SCIENTIFIC_NAME_REF','FMP_COMMON_NAME')) %>% # Note -- species not listed in a FMP are considered 'UNMANAGED' (will have NA for GULF_FMP column)
  # Drop freshwater species
  filter(FRESHWATER == 0) %>%
  # Make names the same for both recreational and commercial datasets
  dplyr::rename(YEAR = LAND_YEAR)

# Recreational landings -- drop rows with no species identifer (just a blank row with no info) 
# then prep data similar to commercial landings
recland     <- recLandings_raw[-which(is.na(recLandings_raw$NEW_COM) & is.na(recLandings_raw$SP_CODE) & is.na(recLandings_raw$NEW_SCI)),]
recLandings <- left_join(recland %>% 
                           mutate(SP_CODE = as.numeric(SP_CODE), SPECIES_ITIS = as.numeric(SPECIES_ITIS)),
                         spRef[c('COMMON_NAME_REF', 'SCIENTIFIC_NAME_REF', 'MRIP_NEW_COM', # Add the species information from the reference file
                                 'MRIP_NEW_SCI', 'MRIP_SP_CODE', 'MRIP_SPECIES_ITIS', 
                                 'TROPHIC_LEVEL','FMP_COMMON_NAME',
                                 'FRESHWATER')],
                         by = c('NEW_COM'='MRIP_NEW_COM',
                                'NEW_SCI'='MRIP_NEW_SCI',
                                'SP_CODE'='MRIP_SP_CODE',
                                'SPECIES_ITIS' = 'MRIP_SPECIES_ITIS')) %>%
  # Add the species FMP information to identify managed vs unmanaged species
  left_join(., spFMP,by=c('COMMON_NAME_REF', 'SCIENTIFIC_NAME_REF','FMP_COMMON_NAME')) %>% # Note -- species not listed in a FMP are considered 'UNMANAGED' (will have NA for GULF_FMP column)
  # Drop freshwater species
  filter(FRESHWATER == 0) %>%
  # Need to exclude FL_REG = 3 from the unmanaged AND managed recreational landings - this is south Florida counties that are not part of Gulf managed species. 
  filter(FL_REG != 3) %>%
  # Make names the same for both recreational and commercial datasets
  dplyr::rename(TOTAL_LIVE_POUNDS = LBSEST_SECWWT)


# Identify managed and not managed species
commercial_managed     <- comLandings[which(!is.na(comLandings$GULF_FMP)),]
commercial_unmanaged   <- comLandings[which(is.na(comLandings$GULF_FMP)),]

recreational_managed   <- recLandings[which(!is.na(recLandings$GULF_FMP)),]
recreational_unmanaged <- recLandings[which(is.na(recLandings$GULF_FMP)),]


# Combine commercial and recreational by managed and unmanaged
keepCols <- c('COMMON_NAME_REF','YEAR','TOTAL_LIVE_POUNDS','TROPHIC_LEVEL',
              'FMP_COMMON_NAME','GROUP_CATEGORY','GULF_FMP')
manLand   <- rbind(commercial_managed[keepCols]     %>% mutate(SECTOR = 'COMMERCIAL'),
                   recreational_managed[keepCols]   %>% mutate(SECTOR = 'RECREATIONAL'))
unmanLand <- rbind(commercial_unmanaged[keepCols]   %>% mutate(SECTOR = 'COMMERCIAL'),
                   recreational_unmanaged[keepCols] %>% mutate(SECTOR = 'RECREATIONAL'))



#----------------------------------------------------
#### 2. Clean data and create time series csv ####

#Transform the data to fit the IEA data format.
#For more info on IEA data format go to the IEAnalyzeR vignette (https://gulf-iea.github.io/IEAnalyzeR/articles/How_to_use_IEAnalyzeR.html).
#Once data are formatted with time (annual or monthly) as column 1 and metric values in the remaining columns, you can use the function convert_cleaned_data to convert your csv into a format that can be read by the data_prep function. Replace "your_data" in the code below with whatever your dataframe is called.

#Define header components for the data rows (ignore year). Fill in the blanks here.
# Calculate annual catch-weighted mean trophic level.
calculate_mtl <- function(data) {
  
  years <- sort(unique(data$YEAR))
  
  mtl <- sapply(years, function(y) {
    
    d <- data[data$YEAR == y, ]
    
    # Use only positive landings with known trophic levels
    valid <- !is.na(d$`TOTAL_LIVE_POUNDS`) &
      is.finite(d$`TOTAL_LIVE_POUNDS`) &
      d$`TOTAL_LIVE_POUNDS` > 0 &
      !is.na(d$TROPHIC_LEVEL) &
      is.finite(d$TROPHIC_LEVEL)
    
    d <- d[valid, ]
    
    if (nrow(d) == 0) {
      return(NA_real_)
    }
    
    weighted.mean(
      d$TROPHIC_LEVEL,
      d$`TOTAL_LIVE_POUNDS`
    )
  })
  
  data.frame(year = years, MTL = as.numeric(mtl))
}


# Calculate MTL for each dataset 
managed_mtl                <- calculate_mtl(manLand)   # pooled commercial and recreational
unmanaged_mtl              <- calculate_mtl(unmanLand)

commercial_managed_MTL     <- calculate_mtl(comLandings[which(!is.na(comLandings$GULF_FMP)),])
commercial_unmanaged_MTL   <- calculate_mtl(comLandings[which(is.na(comLandings$GULF_FMP)),])

recreational_managed_MTL   <- calculate_mtl(recLandings[which(!is.na(recLandings$GULF_FMP)),]) 
recreational_unmanaged_MTL <- calculate_mtl(recLandings[which(is.na(recLandings$GULF_FMP)),])

# Combine the two annual time series
your_data <- merge(
  merge(commercial_managed_MTL,  commercial_unmanaged_MTL,  by = 'year',all= T,suffixes = c("_commercial_managed",  "_commercial_unmanaged")),
  merge(recreational_managed_MTL,recreational_unmanaged_MTL,by = 'year',all= T,suffixes = c("_recreational_managed","_recreational_unmanaged")),
  by = "year",
  all = TRUE
)

# Add the combined time series 
your_data <- merge(
  your_data,
  merge(managed_mtl %>% filter(year >= 1981), # Make 1950-1980 NAs because only commercial
        unmanaged_mtl%>% filter(year >= 1981),by = 'year',all= T,suffixes = c("_combined_managed","_combined_unmanaged")),
  by = "year",
  all = TRUE
)


# Arrange columns in the required format
names(your_data) <- c(
  "year",
  "Commercial managed species",
  "Commercial unmanaged species",
  "Recreational managed species",
  "Recreational unmanaged species",
  "Combined managed species",
  "Combined unmanaged species"
)

your_data <- your_data[order(your_data$year), ]

# Define header components for the data rows (ignore year).
indicator_names <- c(
  "Commercial managed species",
  "Commercial unmanaged species",
  "Recreational managed species",
  "Recreational unmanaged species",
  "Combined managed species",
  "Combined unmanaged species"
)

unit_names <- c(
  "Trophic level",
  "Trophic level",
  "Trophic level",
  "Trophic level",
  "Trophic level",
  "Trophic level"
)

extent_names <- c(
  "Commercial managed species",
  "Commercial unmanaged species",
  "Recreational managed species",
  "Recreational unmanaged species",
  "managed species",
  "unmanaged species"
)

formatted_data_combined <- IEAnalyzeR::convert_cleaned_data(
  your_data,
  indicator_names,
  unit_names,
  extent_names
)

formatted_data_bySector <- IEAnalyzeR::convert_cleaned_data(
  your_data[c(1:5)],
  indicator_names[1:4],
  unit_names[1:4],
  extent_names[1:4]
)

# This is just the combined (pooled recreational and commercial)
# formatted_data_combined2 <- IEAnalyzeR::convert_cleaned_data(
#   merge(managed_mtl %>% filter(year >= 1981), # Make 1950-1980 NAs because only commercial
#         unmanaged_mtl%>% filter(year >= 1981),by = 'year',all= T,suffixes = c("_combined_managed","_combined_unmanaged")),
#   c("Combined managed species",
#     "Combined unmanaged species"),
#   rep("Trophic level",2),
#   c("managed species",
#     "unmanaged species")
# )


#----------------------------------------------------
#### 3. Save Formatted data as csv ####
 
# This will save your data to the appropriate folder.
write.csv(formatted_data_combined, file = csv_filename_combined, row.names = F)
write.csv(formatted_data_bySector, file = csv_filename_bySector, row.names = F)
#write.csv(formatted_data_combined2, file = gsub('\\formatted.csv','_2_formatted.csv',csv_filename_combined), row.names = F)


#----------------------------------------------------
#### 4. Create Data_Prep object ####
  
#Please use your formatted csv to create a "data_prep" object.
#For more info on the data_prep function see the vignette linked above.
data_obj_combined <- IEAnalyzeR::data_prep(formatted_data_combined)
data_obj_bySector <- IEAnalyzeR::data_prep(csv_filename_bySector)
#data_obj_combined2 <- IEAnalyzeR::data_prep(formatted_data_combined2)


#----------------------------------------------------
#### 5. Save Formatted data_prep object ####

#This will save your data to the appropriate folder.
saveRDS(data_obj_combined, file = object_filename_combined)
saveRDS(data_obj_bySector, file = object_filename_bySector)


#----------------------------------------------------
#### 6. Preview Plot ####
# Use the IEAnalyzeR plotting function to preview the data. This will not necessarily be the final figure used in reports.
# For more info on the plot_fn_obj function go HERE

#IEAnalyzeR::plot_fn_obj(df_obj = data_obj, trend = TRUE)
p_cbd    <- IEAnalyzeR::plot_fn_obj(df_obj = data_obj_combined, trend = TRUE) +
            ggplot2::labs(title = "Catch Weighted Mean Trophic Level")
p_sector <- IEAnalyzeR::plot_fn_obj(df_obj = data_obj_bySector, trend = TRUE) +
            ggplot2::labs(title = "Catch Weighted Mean Trophic Level")
p_cbd2   <- IEAnalyzeR::plot_fn_obj(df_obj = data_obj_combined2, trend = TRUE) +
            ggplot2::labs(title = "Catch Weighted Mean Trophic Level")

#----------------------------------------------------
#### 7. Save plot ####
# This will save the plot to the correct folder.
# Adjust height & width using (height=, width=, unit="in") if needed.

# The trend dot/arrow icons sit to the right of each panel, so leave room for them
# (extra panel spacing + right margin); otherwise they are covered or cut off.
p_save_cbd <- p_cbd + ggplot2::theme(
  panel.spacing.x = grid::unit(1.2, "in"),
  plot.margin = grid::unit(c(0.15, 1.3, 0.15, 0.15), "in")
)
ggsave(filename = plot_filename_combined, plot = p_save_cbd, height = 10, width = 20, unit = 'in')

# Plot the combined (sectors pooled)
p_save_cbd2 <- p_cbd2 + ggplot2::theme(
  panel.spacing.x = grid::unit(1.2, "in"),
  plot.margin = grid::unit(c(0.15, 1.3, 0.15, 0.15), "in")
)
ggsave(filename = gsub('\\_combined_plot.png','_combined_plot2.png',plot_filename_combined), plot = p_cbd2, height = 8, width = 7, unit = 'in')
