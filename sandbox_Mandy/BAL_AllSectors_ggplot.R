# ==============================================================================
# Script: BAL_AllSectors_ggplot.R
# Purpose: Combined multi-panel figure in ggplot that shows the species 
#          landings, ACL, and biomasses
# ==============================================================================

library(IEAnalyzeR)
library(dplyr)
library(ggplot2)
library(tidyr)
library(readxl)
library(patchwork)


# LOAD PLOTTING INFORMATION FILE -----------------------------------------------
#
# Load file that identifies the type of plot (combined ACL or separate 
# recreational and commercial ACLs) wanted for each species.
sppList_file      <- "sandbox_Mandy/BALplot_spp_lists.xlsx" # file from Mandy and saved in sandbox 
sppList           <- read_excel(sppList_file)[2:21,2:9] 
colnames(sppList) <- gsub("\\ ", "", colnames(sppList))
sppList$species   <- stringr::str_to_title(sppList$species)

# Make an index for deep and shallow water grouper
#   * Use Yellowedge grouper biomass as proxy for deep water grouper biomass
#   * Use Scamp biomass as proxy for shallow water grouper biomass
sppList$complex_species<- ifelse(sppList$species == 'Yellowedge Grouper', 'Deep Water Grouper', 
                                 ifelse(sppList$species  == 'Scamp', 'Shallow Water Grouper', sppList$species))

# LOAD LANDINGS AND BIOMASS DATA -----------------------------------------------
#
# Load biomass
biomass_file <- "data/intermediate/combined_biomass_trends.csv"
biomass_raw  <- read.csv(biomass_file, stringsAsFactors = FALSE)

# Load Red Sanpper biomass estimates from SEDAR 98
# redSnapper98_biomass   <- read.csv('./data/formatted/formatted_csvs/Red Snapper_SEDAR98_Biomass_formatted.csv')
# redSnapper98_biomass   <- redSnapper98_biomass[-c(1:2),] 
# redSnapper98_biomass[] <- lapply(redSnapper98_biomass, as.numeric)
# 
# biomass_raw <- left_join(biomass_raw[,-grep('Red.Snapper',colnames(biomass_raw))],# remove sedar 74
#                          redSnapper98_biomass,
#                          by = 'indicator')

# Prep biomass data -- sum biomass across regions (when applicable) 
biomass_long <- biomass_raw %>%
  tidyr::pivot_longer(!indicator) %>%
  separate(name, into = c('SPECIES','SEDAR', 'ID_REGION'), sep = '_') %>%
  mutate(species = gsub('\\.',' ',SPECIES)) %>%
  group_by(indicator, species, SEDAR) %>%
  summarise(Biomass = sum(value,na.rm = TRUE)) %>%
  mutate(Biomass = ifelse(Biomass == 0, NA, Biomass)) %>% # convert 0s back to NAs 
  mutate(cn = paste0(species,'_',SEDAR,'_Biomass')) %>%
  dplyr::rename(year = indicator) %>%
  ungroup() 

# Load landings
sero_file    <- "data/intermediate/sero_acl_pull.csv"
sero_raw     <- read.csv(sero_file,    stringsAsFactors = FALSE) %>% mutate(spp = stringr::str_to_title(spp))

# Prep ACL and landings data
sero_comm          <- sero_raw
sero_comm$species  <- trimws(sero_comm$spp)
sero_comm$year     <- as.integer(sero_comm$year)

# Convert Landings and ACL to millions of pounds
sero_comm$landings <- as.numeric(sero_comm$total_landings_lbs) / 1e6
sero_comm$acl      <- as.numeric(sero_comm$acl_lbs) / 1e6
sero_comm          <- sero_comm[, c("species", "year", "sector", "landings", "acl",'acl_percent')]


# 4. Function for plotting -----------------------------------------------

# Color palette
BAL_palette <- c(
  'Landings' = 'black',
  'ACL' =  "#e41a1c",
  'Stock Biomass' = "#1E90FF" 
)

# Function to round to nearest 5 for x-axis plotting
mfloor <- function(x, base = 2) {
  base * floor(x / base)
}
mround <- function(x, base = 2) {
  base * round(x / base)
}

# Function for plotting each species
f.plotBAL <- function(sp, sero_data, biomass_data){
  
  # INPUTS:
  # sp           = species of interest
  # sero_data    = sero_raw filtered to the species with combined or separate ACLs
  # biomass_data = biomass_long filtered to the species with combined or separate ACLs
  
  # Filter the data to the species
  sero_dt    <- sero_data[which(sero_data$species == sp),] %>%
    pivot_longer(!c(species,year,sector,acl_percent),names_to = 'landings_acl',values_to = 'value') %>%
    mutate(landings_acl = ifelse(landings_acl == 'landings', 'Landings', 'ACL'))
  biomass_dt <- biomass_data[which(biomass_data$species == sp),]%>%
    mutate(legend = 'Stock Biomass')
  
  if(nrow(sero_dt) > 1) {
    
    # Plot ACL and landings
    p1 <- ggplot() +
      geom_point(data = sero_dt, aes(x = year, y = value, color = landings_acl)) +
      geom_line(data  = sero_dt, aes(x = year, y = value, color = landings_acl), lwd = 1.3) +
      scale_color_manual(values = BAL_palette) +
      scale_x_continuous(breaks = seq(mfloor(min(sero_dt$year)),mround(max(sero_dt$year)),2),
                         limits = c(mfloor(min(sero_dt$year)),mround(max(sero_dt$year))),
                         expand = expansion(add = c(0.5,0.5))) +
      scale_y_continuous(limits = c(0, NA),
                         expand = expansion(mult = c(0, 0.08))) +
      labs(title = sp, x = "Year", y = "Landings & ACL (million lbs)") +
      theme_bw(base_size = 14) +
      theme(plot.title = element_text(hjust = 0.5, face = "bold"),
            legend.title = element_blank(),
            axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
            panel.grid.major = element_blank(),
            panel.grid.minor = element_blank(),
            axis.line = element_line(colour = "black"))
    
    # If biomass available then add the biomass data as a secondary axis
    if(nrow(biomass_dt) > 1) {
      
      # Make scale factor for plotting the secondary axis
      p1_max <- max(sero_dt$value, na.rm = TRUE)
      p1_mean<- mean(sero_dt$value, na.rm = TRUE)
      p2_min <- min(biomass_dt$Biomass, na.rm = TRUE)
      p2_max <- max(biomass_dt$Biomass, na.rm = TRUE)
      p2_mean<- mean(biomass_dt$Biomass, na.rm = TRUE)
      
      # buffer <- 1.10
      # SF     <- ifelse(p2_min == 0, p1_mean / p2_mean, (p1_mean * buffer) / p2_min)
      SF      <- p1_mean/p2_mean      
      
      
      # Calculate the exact ceiling needed (5% above the highest blue point)
      # and hard code Gag from having excessive white space
      y_top <- ifelse(sp == "Gag Grouper", 35, max(p1_max, p2_max * SF) * 1.05)
      
      out <- p1 +
        geom_point(data = biomass_dt, aes(x = year, y = Biomass * SF, color = legend)) +
        geom_line(data = biomass_dt, aes(x = year, y = Biomass * SF, color = legend), lwd = 1.3) +
        scale_y_continuous(
          name     = "Landings & ACL (million lbs)",
          #limits   = c(0, NA),
          #expand   = c(0, NA), # Removes extra padding above y_top
          sec.axis = sec_axis(
            transform = ~ . / SF,
            name      = "Stock Biomass (million lbs)",
            breaks    = scales::breaks_pretty(n = 4)
          )
        ) +
        theme(
          axis.title.y.left  = element_text(color = BAL_palette["Landings"]),
          axis.text.y.left   = element_text(color = BAL_palette["Landings"]),
          axis.title.y.right = element_text(color = BAL_palette["Stock Biomass"], angle = 90, vjust = 0.5),
          axis.text.y.right  = element_text(color = BAL_palette["Stock Biomass"]),
          legend.text        = element_text(size = 14),
          legend.key.size    = unit(1.2, "cm")
        )
      
    } else {out <- p1  + theme(legend.position = "none")} # turn off legend if species does not have biomass data
    
    return(out)
    
  } else {NA}
  
}

#

# Clean up environment
keepls <- c(ls(), 'keepls')

#

# BAL PLOTS FOR SPECIES WITH COMBINED ACL -----------------------------

# Filter ACL and Landings Data
sero_combSpp       <- sppList[grep('combined', sppList$typeofplot),]$complex_species
sero_combSpp       <- gsub(' Complex','',sero_combSpp)
sero_combSpp       <- gsub('Jack','Jacks',sero_combSpp)
sero_combSpp       <- stringr::str_to_title(sero_combSpp)
sero_combSpp       <- sero_combSpp[order(sero_combSpp)] # make alphabetical
sero_comb          <- sero_comm[which(tolower(sero_comm$sector) == "total stock" & sero_comm$species %in% sero_combSpp), ]
sero_combSpp

# Filter biomass data 
#  * species without SEDAR assessments will be missing biomass, but we want 
#    to plot the ACL and landings trends 
biomass_comb <- biomass_long[which(biomass_long$species %in% sero_combSpp),]
unique(biomass_comb$species)

# Reorder the species for plotting so those with stock biomass data are 
# plotted together
sero_combSpp <- sero_combSpp[c(which(!sero_combSpp %in% unique(biomass_comb$species)),
                               which(sero_combSpp %in% unique(biomass_comb$species)))]

# Loop over each species and generate BAL plots
BALplt_lst <- list()
for(i in 1:length(sero_combSpp)){
  BALplt_lst[[i]] <- f.plotBAL(sp           = sero_combSpp[i],
                               sero_data    = sero_comb,
                               biomass_data = biomass_comb)
}

# Format specific plots 
BALplt_lst[[15]] <- guide_area() # Add guide to bottom white space
BALplt_lst[[8]]  <- BALplt_lst[[8]]  + theme(axis.title.y.right = element_blank(), axis.title.y.left = element_blank()) 
BALplt_lst[[13]] <- BALplt_lst[[13]] + theme(axis.title.y.right = element_blank())
BALplt_lst[[14]] <- BALplt_lst[[14]] + theme(axis.title.y.right = element_blank())

# Wrap plots together
BALplot_combined <- wrap_plots(BALplt_lst) + 
  plot_layout(guides = "collect", axis_titles = "collect") +
  plot_annotation("Combined Catch Limits, Landings & Stock Biomass Trends",
                  theme = theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold")))
BALplot_combined

# Save plot
dir.create("figures", showWarnings = FALSE, recursive = TRUE)
output_path <- "figures/plots/combined_biomass_acl_ggplot_2.png"
png(output_path, width = 19, height = 11, units = "in", res = 500, pointsize = 20)
print(BALplot_combined)
dev.off()

#

# Clean up environment
keepls <- c(keepls,'BALplot_combined','sero_combSpp')
rm(list = ls()[which(!ls() %in% keepls)])

#

# COMMERCIAL BAL PLOTS ~ SPECIES WITH SEPARATE RECREATIONAL AND COMMERCIAL ACLS -------------------

# Filter & Clean Commercial ACL Data
sero_commercialSpp       <- sppList[grep('com & rec', sppList$typeofplot),]$complex_species
sero_commercialSpp       <- gsub(' Complex','',sero_commercialSpp)
sero_commercialSpp       <- stringr::str_to_title(sero_commercialSpp)
sero_commercialSpp       <- sero_commercialSpp[order(sero_commercialSpp)] # make alphabetical
sero_commercial          <- sero_comm[which(tolower(sero_comm$sector) == "commercial" & sero_comm$species %in% sero_commercialSpp), ]

# Make an index for deep and shallow water grouper
#   * Use Yellowedge grouper biomass as proxy for deep water grouper biomass
#   * Use Scamp biomass as proxy for shallow water grouper biomass
sero_commercialSpp_indx  <- data.frame('complex' = sero_commercialSpp) %>%
  mutate(species = ifelse(complex == 'Deep Water Grouper', 'Yellowedge Grouper', 
                          ifelse(complex  == 'Shallow Water Grouper', 'Scamp Grouper', complex))) 

# Filter biomass data 
biomass_commercial <- biomass_long[which(biomass_long$species %in% unique(c(sero_commercialSpp_indx$complex, sero_commercialSpp_indx$species))),] %>%
                mutate(species = ifelse(species == 'Yellowedge Grouper', 'Deep Water Grouper', 
                                         ifelse(species  == 'Scamp Grouper', 'Shallow Water Grouper', species)))
  
unique(biomass_commercial$species)


# Plot by looping over each species and wrapping outputs together
BALplt_lst_comm      <- list()
for(i in 1:length(sero_commercialSpp)){
  BALplt_lst_comm[[i]] <- f.plotBAL(sp           = sero_commercialSpp[i],
                                    sero_data    = sero_commercial,
                                    biomass_data = biomass_commercial)
}

# Formatting
BALplt_lst_comm[[7]]  <- guide_area() # Add guide to bottom white space

# Wrap plots together
BALplot_commercial    <- wrap_plots(BALplt_lst_comm, ncol = 4) + 
  plot_layout(guides = "collect", axis_titles = "collect") +
  plot_annotation("Commercial Catch Limits, Landings & Stock Biomass Trends",
                  theme = theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold")))
BALplot_commercial

# Save plot
dir.create("figures", showWarnings = FALSE, recursive = TRUE)
output_path <- "figures/plots/commercial_biomass_acl_ggplot_final.png"
png(output_path, width = 19, height = 10, units = "in", res = 500, pointsize = 20)
print(BALplot_commercial)
dev.off()


# 

# Clean up environment
keepls <- c(keepls, 'sero_commercialSpp', 'BALplot_commercial')
rm(list = ls()[which(!ls() %in% keepls)])

#


# RECREATIONAL BAL PLOTS ~ SPECIES WITH SEPARATE RECREATIONAL AND COMMERCIAL ACLS -------------------

# Filter & Clean recreational ACL Data
sero_recreationalSpp       <- sppList[grep('com & rec', sppList$typeofplot),]$complex_species
sero_recreationalSpp       <- gsub(' Complex','',sero_recreationalSpp)
sero_recreationalSpp       <- stringr::str_to_title(sero_recreationalSpp)
sero_recreationalSpp       <- sero_recreationalSpp[order(sero_recreationalSpp)] # make alphabetical
sero_recreational          <- sero_comm[which(tolower(sero_comm$sector) == "recreational" & sero_comm$species %in% sero_recreationalSpp), ]

# Make an index for deep and shallow water grouper
#   * Use Yellowedge grouper biomass as proxy for deep water grouper biomass
#   * Use Scamp biomass as proxy for shallow water grouper biomass
sero_recreationalSpp_indx  <- data.frame('complex' = sero_recreationalSpp) %>%
  mutate(species = ifelse(complex == 'Deep Water Grouper', 'Yellowedge Grouper', 
                          ifelse(complex  == 'Shallow Water Grouper', 'Scamp Grouper', complex))) 

# Filter biomass data 
biomass_recreational <- biomass_long[which(biomass_long$species %in% unique(c(sero_recreationalSpp_indx$complex, sero_recreationalSpp_indx$species))),] %>%
  mutate(species = ifelse(species == 'Yellowedge Grouper', 'Deep Water Grouper', 
                          ifelse(species  == 'Scamp Grouper', 'Shallow Water Grouper', species)))

unique(biomass_recreational$species)


# # #

# TEMPORARY FIX ~ ~ ~ 

# Load red snapper recreational landings and exclude all private sector landings
# after-2018
rs_landings_file    <- "C:/Users/jill.thorr/Documents/StockAssessment/Gulf/Data/red_snapper_landings_2010_2024.xlsx"
redSnapper_landings <- read_xlsx(rs_landings_file, sheet = 2) %>%
  mutate(year = as.numeric(Year)) %>%
  filter(year >= 2018)
rs_private_landings <- redSnapper_landings[which(redSnapper_landings$Sector == 'Private Angler'),c('year','ACL')] 
colnames(rs_private_landings)[2] <- 'Private_ACL'

sero_recreational_rs <- sero_recreational[which(sero_recreational$species == 'Red Snapper'),] %>%
  left_join(., rs_private_landings, by = 'year') %>%
  mutate(acl2 = acl - (Private_ACL/1000000)) %>%
  mutate(acl = ifelse(is.na(acl2), acl, acl2)) %>%
  select(-c(Private_ACL, acl2))

sero_recreational <- rbind(sero_recreational[-which(sero_recreational$species == 'Red Snapper'),],
                           sero_recreational_rs)

# # # 

# Plot by looping over each species and wrapping outputs together
BALplt_lst_rec       <- list()
sero_recreationalSpp <- sero_recreationalSpp[order(sero_recreationalSpp)] # make alphabetical
for(i in 1:length(sero_recreationalSpp)){
  BALplt_lst_rec[[i]] <- f.plotBAL(sp           = sero_recreationalSpp[i],
                                   sero_data    = sero_recreational,
                                   biomass_data = biomass_recreational)
}
BALplt_lst_rec         <- BALplt_lst_rec[!sapply(BALplt_lst_rec, function(x) all(is.na(x)))]
BALplt_lst_rec[[7]]    <- guide_area() # Add guide to bottom white space
BALplot_recreational   <- wrap_plots(BALplt_lst_rec, ncol = 4) + 
  plot_layout(guides      = "collect", 
              axis_titles = "collect") +
  plot_annotation(title   = "Recreational Catch Limits, Landings & Stock Biomass Trends",
                  theme   = theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold")))
BALplot_recreational

# Save plot
dir.create("figures", showWarnings = FALSE, recursive = TRUE)
output_path <- "figures/plots/recreational_biomass_acl_ggplot_final_updatedRedSnapper.png"
png(output_path, width = 19, height = 10, units = "in", res = 500, pointsize = 20)
print(BALplot_recreational)
dev.off()


# 6. SPECIES WITH SEPARATE RECREATIONAL AND COMMERCIAL ACLS: COMMERCIAL PLOTS LIMITED TO REC SP-------------------

# Filter & Clean Commercial ACL Data
sero_commercialSpp       <- sero_recreationalSpp[-grep('Water Grouper|Tilefish',sero_recreationalSpp)]
sero_commercial          <- sero_comm[which(tolower(sero_comm$sector) == "commercial" & sero_comm$species %in% sero_commercialSpp), ]

# Make an index for deep and shallow water grouper
#   * Use Yellowedge grouper biomass as proxy for deep water grouper biomass
#   * Use Scamp biomass as proxy for shallow water grouper biomass
sero_commercialSpp_indx  <- data.frame('complex' = sero_commercialSpp) %>%
  mutate(species = ifelse(complex == 'Deep Water Grouper', 'Yellowedge Grouper', 
                          ifelse(complex  == 'Shallow Water Grouper', 'Scamp Grouper', complex))) 

# Filter biomass data 
biomass_commercial <- biomass_long[which(biomass_long$species %in% unique(c(sero_commercialSpp_indx$complex, sero_commercialSpp_indx$species))),] %>%
  mutate(species = ifelse(species == 'Yellowedge Grouper', 'Deep Water Grouper', 
                          ifelse(species  == 'Scamp Grouper', 'Shallow Water Grouper', species)))

unique(biomass_commercial$species)


# Plot by looping over each species and wrapping outputs together
BALplt_lst_comm    <- list()
for(i in 1:length(sero_commercialSpp)){BALplt_lst_comm[[i]] <- f.plotBAL(sp           = sero_commercialSpp[i],
                                                                         sero_data    = sero_commercial,
                                                                         biomass_data = biomass_commercial)}
#BALplt_lst_comm[[10]] <- guide_area() # Add guide to bottom white space
BALplot_commercial    <- wrap_plots(BALplt_lst_comm) + 
  plot_layout(guides = "collect", axis_titles = "collect") +
  plot_annotation("Commercial Catch Limits, Landings & Stock Biomass Trends",
                  theme = theme(plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
                                theme(legend.position = "bottom")))
BALplot_commercial

# Save plot
dir.create("figures", showWarnings = FALSE, recursive = TRUE)
output_path <- "figures/plots/commercial_limitedSpp_biomass_acl_ggplot.png"
png(output_path, width = 15, height = 11, units = "in", res = 500, pointsize = 20)
print(BALplot_commercial)
dev.off()

# Clean up environment
keepls <- c(keepls, 'sero_recreationalSpp', 'BALplot_recreational')
rm(list = ls()[which(!ls() %in% keepls)])

