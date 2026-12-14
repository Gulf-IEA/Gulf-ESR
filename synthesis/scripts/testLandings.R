library(dplyr)

# Load the data stored on github
man_com   <- read.csv("data/intermediate/managed_species_landings_by_species.csv")        # Managed commercial species:
unman_com <- read.csv("data/intermediate/unmanaged_species_landings_by_species.csv")      # Unmanaged commercial species 
man_rec   <- read.csv("data/intermediate/managed_species_landings_by_species_rec.csv")    # Managed recreational species

# Load data stored on Google Drive -- not on github [Ryan provided via email 12/9/2026]
localPath <- "G:/My Drive/Data/Gulf_ESR/"
unman_rec <- read.csv(paste0(localPath,"/rec_unmanaged_species_landings_by_species.csv")) # Unmanaged recreational species


