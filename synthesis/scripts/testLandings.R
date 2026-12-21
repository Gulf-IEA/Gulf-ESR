library(dplyr)
library(stringr)

# Load the data stored on github
man_com   <- read.csv("data/intermediate/managed_species_landings_by_species.csv")        # Managed commercial species:
unman_com <- read.csv("data/intermediate/unmanaged_species_landings_by_species.csv")      # Unmanaged commercial species 
man_rec   <- read.csv("data/intermediate/managed_species_landings_by_species_rec.csv")    # Managed recreational species

# Load data stored on Google Drive -- not on github [Ryan provided via email 12/9/2026]
localPath <- "G:/Shared drives/NOAA Gulf-IEA/Ecosystem Status Reports/2025 Gulf ESR/02. Data   Resources/"
unman_rec <- read.csv(paste0(localPath,"/rec_unmanaged_species_landings_by_species.csv")) # Unmanaged recreational species


# After comparison of files, use this one
com_ref <- read.csv(paste0(localPath, 'MTL_comm_landings_data/landings_CONF_ref_2016update.csv'))

# 
# com_ref1 <- read.csv('data/intermediate/landings_ref_MKedits.csv')
# com_ref2 <- read.csv("G:/Shared drives/NOAA Gulf-IEA/Ecosystem Status Reports/2017 Gulf ESR/ESR_2017_update/MTL_comm_landings_data/landings_ref_MKedits_2016update.csv")
# com_ref3 <- read.csv("G:/Shared drives/NOAA Gulf-IEA/Ecosystem Status Reports/2017 Gulf ESR/ESR_2017_update/MTL_comm_landings_data/landings_CONF_ref_2016update.csv")
# 
# dim(com_ref1)
# length(unique(com_ref1$spp)); length(unique(com_ref1$spp_name))
# colnames(com_ref1)
# 
# dim(com_ref2)
# length(unique(com_ref2$spp)); length(unique(com_ref2$spp_name))
# colnames(com_ref2)
# 
# dim(com_ref3)
# length(unique(com_ref3$spp)); length(unique(com_ref3$spp_name))
# colnames(com_ref3)
# 
# unique(com_ref2$spp)[which(!unique(com_ref2$spp) %in% unique(com_ref$spp))]

#













# 
# left_join(test,man_com, by = 'COMMON_NAME')
# dim(man_com)
# tt <- left_join(man_com, test, by = 'COMMON_NAME')
# dim(tt)
# View(tt)
# 
# 
# 
# bb <- both[,c(1:2,7:8,10)]
# left_join(man_com,bb,by= c('SPECIES_ITIS' = 'SPECIES_ITIS_COM', 'COMMON_NAME'))
# hh <- left_join(unman_com,bb,by= c('SPECIES_ITIS' = 'SPECIES_ITIS_COM', 'COMMON_NAME'))
# summary(hh)
# 
# cc <- both[,c(1:6)]
# hh <- left_join(man_rec,cc,by= c('SPECIES_ITIS' = 'SPECIES_ITIS_MRIP', 'NEW_COM','NEW_SCI','SP_CODE'))
# dim(man_rec)
# dim(hh)
# which(is.na(hh$SCIENTIFIC_NAME_REF))
# which(is.na(hh$COMMON_NAME_REF))
