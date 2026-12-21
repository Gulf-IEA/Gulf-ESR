library(dplyr)
library(stringr)
options(scipen = 999)

# Open the stock assessment files
ssout <- readRDS("data/intermediate/SS_outputs_all.rds")


# Loop thru stock assessment files & pull the derived quantaties
recDev_2 <- list()
for(i in 1:length(ssout)) {

  annualRecruit <- ssout[[i]]$derived_quants
  avgRecruit    <- mean(annualRecruit$Value)
  
  recDev_2[[i]] <- cbind('sedar' = names(ssout)[[i]],   # stock assessment name
                         'label' = annualRecruit$Label, # name of value recorded
                         'annualRecruit' = ssout[[i]]$derived_quants$Value) # value
}
recdevout <- do.call(rbind.data.frame,recDev_2)
recdevout <- recdevout[grepl('Recr_', recdevout$label),] # extract recruitment values


# prep the data for evaluation
recdevout <- recdevout %>%
  tidyr::separate(label, into = c('name', 'year'), sep = '_', remove = FALSE) %>%
  mutate(annualRecruit = as.numeric(annualRecruit)) %>%
  group_by(sedar) %>%
  mutate(std_recruit = annualRecruit/mean(annualRecruit)) %>%
  filter(!grepl("Assessment Report.sso files", sedar))  %>% # remove the "Assessment Report.sso files_Yellowtail Snapper" entry
  # Extract the Species and Assessment ID
  # Species: Everything before the last '_'
  # ID: Everything after the last 'SEDAR'
  tidyr::separate(sedar, 
           into = c("species", "sedarNum", "id_raw"), 
           sep = "_SEDAR", 
           remove = FALSE, 
           extra = "merge")  %>%
  # Clean up the species name (since 'SEDAR' might have split it weirdly)
  mutate(
    # Recalculate species by dropping the trailing _SEDAR[ID]
    species = sub("(_SEDAR.*)", "", sedar), 
    # Extract the numeric part of the ID (e.g., 28 from 28U, 68 from 68OA)
    id_num =  gsub("[^0-9]", "", sedar),
    extraID = gsub("\\d+", "", sedarNum),
    extraID2 = gsub('',NA,extraID),
    
    # Determine the complexity/newness rank of the suffix
    # Suffixes (U, OA, etc.) make an assessment newer than one with no suffix
    suffix_rank = ifelse(!is.na(extraID), 1, 0)
  ) %>%
  
  group_by(species) %>%
  filter()
unique(recdevout$sedar)
summary(recdevout)

