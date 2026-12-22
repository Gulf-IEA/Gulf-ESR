library(ggplot2)
library(ROracle)
library(keyring)
library(tidyverse)
library(scales)
library(stringr)

# Define your username using the local path (specified under users)
if(grepl(tolower('THORR'), tolower(getwd()))){my_username <- "JTHORR"}
if(grepl(tolower('GERVASI'), tolower(getwd()))){my_username <- "CGERVASI"}

# RECREATIONAL FISHERIES INDEPENDENT DATA --------------------------------------

# Open MRIP data and make dataframe of unique species names 

# Connect to ROracle
Sys.setenv(TZ = "UTC", ORA_SDTZ = "UTC")

# Define your username using the local path (specified under users)
if(grepl(tolower('THORR'), tolower(getwd()))){my_username <- "JTHORR"}
if(grepl(tolower('GERVASI'), tolower(getwd()))){my_username <- "CGERVASI"}

# Connect using stored keyring password 
con <- dbConnect(dbDriver("Oracle"), 
                 username = my_username,
                 password = key_get("SECPR_Oracle", my_username),
                 dbname   = "SECPR")

# Quick test loading the data. Remember to be on the VPN.
ACL.test = dbGetQuery(con,
                      paste0("select *
                        from rdi.V_REC_ACL_MRIP_FES_IMP@secapxdv_dblk.sfsc.noaa.gov WHERE ROWNUM <= 1000" ))

# Now run the real query to get the entire table (takes a few min)
ACL.raw <- dbGetQuery(con, "SELECT *
                     FROM rdi.V_REC_ACL_MRIP_FES_IMP@secapxdv_dblk.sfsc.noaa.gov")


# Pull out the unique species information:
sp_cols  <- c('NEW_SCI','NEW_COM','SP_CODE', 'SPECIES_ITIS', 
              'SPECIES', 'SA_LABEL', 'GOM_LABEL', 'MIGRA_GRP')
MRIP_ref <- ACL.raw[sp_cols] %>%
  mutate(NEW_SCI = gsub("\\t", "", NEW_SCI)) %>% # remove any encoding issues
  group_by(NEW_SCI,NEW_COM,SP_CODE) %>% #  SPECIES_ITIS, SPECIES,SA_LABEL, GOM_LABEL, MIGRA_GRP
  slice(1) %>%
  group_by(NEW_SCI,NEW_COM,SP_CODE) %>%#, SPECIES_ITIS, SA_LABEL, GOM_LABEL, MIGRA_GRP
  mutate(SPECIES = ifelse(is.na(SPECIES),'',SPECIES)) %>%
  filter(!grepl('8850010601', NEW_COM))  

# Check if things line up -- they don't but the problem is only with a few
# species were not interested in currently with ESRs
nrow(MRIP_ref)
length(unique(ACL.raw$NEW_SCI))      # [1] 921
length(unique(ACL.raw$NEW_COM))      # [1] 925
length(unique(ACL.raw$SP_CODE))      # [1] 926
length(unique(ACL.raw$SPECIES_ITIS)) # [1] 919
length(unique(ACL.raw$SPECIES))      # [1] 340
MRIP_ref %>%
  group_by(NEW_COM) %>%
  summarise(N = n_distinct(NEW_SCI)) %>%
  arrange(-N)
# MRIP_ref[which(MRIP_ref$NEW_COM == 'killifish family'),]

# close the connection
dbDisconnect(con)

# Write a temporary file 
write.csv(MRIP_ref[,1:4], file = './data/intermediate/temp_MRIP_speciesNamesRef.csv', row.names = FALSE)

# COMMERCIAL FISHERIES INDEPENDENT DATA ----------------------------------------

# Connect to database if you are not already
is_open <- tryCatch({
  !is.null(DBI::dbGetInfo(con))
}, error = function(e) {
  FALSE
})

if(!is_open){
  # Connect to ROracle
  Sys.setenv(TZ = "UTC", ORA_SDTZ = "UTC")
  
  # Define your username using the local path (specified under users)
  if(grepl(tolower('THORR'), tolower(getwd()))){my_username <- "JTHORR"}
  if(grepl(tolower('GERVASI'), tolower(getwd()))){my_username <- "CGERVASI"}
  
  # Connect using stored keyring password 
  con <- dbConnect(dbDriver("Oracle"), 
                   username = my_username,
                   password = key_get("SECPR_Oracle", my_username),
                   dbname   = "SECPR")
}

# SQL Query filtered at database level
query <- "SELECT LAND_YEAR, SPECIES_ITIS, COMMON_NAME, SCIENTIFIC_NAME, SPECIES_NMFS, FLAG_FMP_SPP, SUM(LIVE_POUNDS) AS TOTAL_LIVE_POUNDS, SUM(DOLLARS) AS TOTAL_DOLLARS, COUNT(*) AS RECORD_COUNT 
          FROM SEDAT.COM_LAND_EXTRACTION_MV@secdw_dblk.SFSC.NOAA.GOV
          WHERE LIVE_POUNDS > 0
            AND LAND_YEAR >= 1950
            AND REGION IN ('GOM', 'GOM INTL')
          GROUP BY
            LAND_YEAR, SPECIES_ITIS, COMMON_NAME, SCIENTIFIC_NAME, SPECIES_NMFS, FLAG_FMP_SPP
          ORDER BY
            LAND_YEAR ASC, TOTAL_LIVE_POUNDS DESC"
com_landings_raw <- dbGetQuery(con, query)

# Pull out the unique species information:
COM_ref <- com_landings_raw %>%
  group_by(SPECIES_ITIS, COMMON_NAME, SCIENTIFIC_NAME) %>%
  slice(1) %>%
  arrange(SCIENTIFIC_NAME) %>%
  select(SPECIES_ITIS, COMMON_NAME, SCIENTIFIC_NAME, SPECIES_NMFS)

nrow(MRIP_ref)
length(unique(COM_ref$SPECIES_ITIS))    # [1] 767
length(unique(COM_ref$COMMON_NAME))     # [1] 763
length(unique(COM_ref$SCIENTIFIC_NAME)) # [1] 760
length(unique(COM_ref$SPECIES_NMFS))    # [1] 255

# close the connection
dbDisconnect(con)

# Save the file
write.csv(COM_ref, file = './data/intermediate/temp_COMMERCIAL_speciesNamesRef.csv', row.names = FALSE)

# # #

# CLEAN UP THE ENVIRONMENT
rm(list = ls())

# # #

# BIND THE NAME REFERENCES TOGETHER VIA GEMINI AND READ IN THE RESULT ----------
# NOTES:
#   * SPECIES_ITIS does not match between the MRIP and COMMERCIAL database for 
#     4 records, so SPECIES_ITIS columns will be retained from both datasets
#   * 8 COMMERCIAL species do not have scientific names associated in the database,
#     so I'm leaving them without for consistency/hoping future df joins work :)
#   * AFS Fish names (see data/reference/AFS_fishnames_2023.csv) were added
#     using Gemini 

# Combine references into single cross-walk file
both <- read.csv("./data/intermediate/temp_cbd_speciesNameRef.csv",
                 na.strings = c("", " ", "NA")) %>%
        mutate(across(where(is.character), ~ na_if(trimws(.), ""))) %>%
        # Make an "ESR official" scientific name column for reference within all things ESR (e.g., plots)
        mutate(SCINAME2 = ifelse(NEW_SCI == SCIENTIFIC_NAME, NEW_SCI, NA)) %>%
        mutate(SCINAME2 = ifelse(is.na(SCINAME2) & is.na(SCIENTIFIC_NAME), NEW_SCI, SCINAME2)) %>%
        mutate(SCIENTIFIC_NAME_REF = ifelse(is.na(SCINAME2) & is.na(NEW_SCI), SCIENTIFIC_NAME, SCINAME2)) %>%
        dplyr::select(-SCINAME2) %>%
        # Make a "ESR official" common name column for reference within all things ESR (e.g., plots)
        
        # Flip Commercial common names ("SNAPPER, BLACK" -> "BLACK SNAPPER")
        mutate(
          COMM_CLEAN_COMMONNAME = sapply(COMMON_NAME, function(x) {
            if (is.na(x)) return(NA_character_)
            entries <- str_split(x, ";\\s*")[[1]]
            flipped <- sapply(entries, function(item) {
              parts <- str_trim(str_split(item, ",")[[1]])
              paste(rev(parts), collapse = " ")
            })
            paste(flipped, collapse = "; ")
          })
        ) %>%
        
        # Official ESR common name (0 NAs where any name exists)
        mutate(
          COMMON_NAME_REF = case_when(
            # Both agree (case-insensitive)
            tolower(NEW_COM) == tolower(COMM_CLEAN_COMMONNAME) ~ NEW_COM,
            # Only one source exists
            is.na(COMM_CLEAN_COMMONNAME)                       ~ NEW_COM,
            is.na(NEW_COM)                                     ~ COMM_CLEAN_COMMONNAME,
            # Conflict: both exist but differ -> prefer AFS English_Common_Name, else MRIP NEW_COM
            TRUE                                               ~ coalesce(AFS_Common_Name, NEW_COM, COMM_CLEAN_COMMONNAME)
          )
        ) %>%
        mutate(SCIENTIFIC_NAME_REF = str_to_sentence(SCIENTIFIC_NAME_REF),
               COMMON_NAME_REF = str_to_title(COMMON_NAME_REF)) %>%
        
        # Reorder the columns
        select(COMMON_NAME_REF, SCIENTIFIC_NAME_REF, 
               NEW_SCI, NEW_COM, SP_CODE, SPECIES_ITIS_MRIP,
               SCIENTIFIC_NAME, COMMON_NAME, SPECIES_NMFS, SPECIES_ITIS_COM,
               AFS_Family, AFS_Scientific_Name, AFS_Common_Name)

# Check for NAs
both[which(is.na(both$SCIENTIFIC_NAME_REF)),] # see note above
both[which(is.na(both$COMMON_NAME_REF)),]
#write.csv(both, file = './data/intermediate/temp_cbd_speciesNameRef2.csv', row.names = FALSE)


# Open the references files from the commercial and recreational databases &
# check all MRIP and COM species are represented
MRIP_ref <- read.csv('./data/intermediate/temp_MRIP_speciesNamesRef.csv')       # rec
COM_ref  <- read.csv('./data/intermediate/temp_COMMERCIAL_speciesNamesRef.csv') # com
MRIP_ref[which(!MRIP_ref$NEW_COM %in% both$NEW_COM),]
COM_ref[which(!COM_ref$COMMON_NAME %in% both$COMMON_NAME),] # these all have " " after the name...


#

# IDENTIFY WHICH OTHER SCRIPTS REFERENCE SPECIES NAMES THAT SHOULD BE 
# INCORPERATED IN THIS REFERENCE
#
# bash $ grep -rlEi "(species|spp|scientific_name|common_name|taxon)" scripts/ | sort -u
# ALL SCRIPTS IDENTIFIED ~ IS NAME INCLUDED IN SPECIES REF DOCUMENT
#
# scripts/helper_functions/func_expand_status.R                 - y
# scripts/helper_functions/process_SS_assessments.R             - y
#
# scripts/metrics/automated/ACL_Open-Close-dates_code.r         - y
# scripts/metrics/automated/SA_biomass_code.qmd                 - y
# scripts/metrics/automated/SA_catch_code.qmd                   - y
# scripts/metrics/automated/SA_recdev_code.qmd                  - y
# scripts/metrics/automated/SA_stockstatus_code.qmd             - y
# scripts/metrics/automated/recreational_acls_code.r            - y
#
# scripts/metrics/confidential/com_landings_code.qmd            - y
# scripts/metrics/confidential/rec_data_code.qmd                - y
#
# scripts/metrics/non-automated/Coral_code_WFGB.r
# scripts/metrics/non-automated/Mean_trophic_level_code.r
# scripts/metrics/non-automated/reef_fish_abundance_code.qmd
#
# scripts/other/SA_combined_code.R
# scripts/other/create_fishery_open_close_matrices.R            - y
# scripts/other/fishery_open_close_validation.R                 - y
# scripts/other/oracle.R                                        - y
# scripts/other/ppt_SA_outputs_draft.R                            NA
# scripts/other/sero_acl_scrape.R                               - y
# scripts/other/sero_acl_scrape_mk.R                            - y
# scripts/other/stateRecreational_RedSnapperLandings_scrape.R   - y

#

# MANAGEMENT HISTORY NAMES -------------------------------------------------------

# Open the data used in ACL_Open-Close-dates_code.r code
mh <- readRDS('./data/intermediate/MH_DL_2025Sep10.RDS')

# Collect the species names
MH_ref <- trimws(gsub('\\d','',unique(mh$COMMON_NAME_USE)), which = "right")
MH_ref <- trimws(gsub("^[^:]*:", "", MH_ref), which = "left") # remove management identifier (e.g., IFQ: <SPECIES NAME>)
MH_ref <- MH_ref[-grep('COMBINED|ALL|PROHIBITED', MH_ref)]

# Added these names using Gemini
# Note that if a species in MH_COMMON_NAME_CLEAN is referenced with multiple names
# (e.g., little tunny & tunny, little tunny) in the management history database,
# the species names are separated by a ;
# COMMON_NAME_CLEAN in "data/intermediate/acl_tac_quota.csv" uses these names



# SERO AND STOCK ASSESSMENT NAMES ----------------------------------------------

# Names are pulled from websites (see sero_acl_scape_mk.R for code on 
# scraping names) 
sero_acl <- read.csv("data/intermediate/sero_acl_pull.csv")
unique(sero_acl$spp) # paste into gemini

# These names were added to the SERO_COMMON_NAME column
# Species used to represent grouper complexes for BAL plots were added
# in SERO_BALPLOT_SPECIES (e.g.,  Yellowedge Grouper are the 
# representative species for Deep Water Grouper and Scamp for 
# Shallow Water Grouper) because the species compose the greatest amount
# of the total catch for the complex

# Stock assessment names (see SA_biomass_code.qmd)
SS_outputs_all   <- readRDS("data/intermediate/SS_outputs_all.rds")
assessment_names <- names(SS_outputs_all) 
filtered_names   <- assessment_names[!grepl("Assessment Report.sso files", assessment_names)]
ssname           <- gsub("_.*",'',filtered_names); ssname # paste into gemini


# TROPHIC LEVEL INFORMAITON ------------------------------------------------------- 


# COMMERCIAL SPECIES:
# There are 3 references on the 2017 Gulf ESR google drive and 1 on the 
# github ~BUT~ they are all different versions. I compared them in Gemini 
# and it appears that the landings_CONF_ref_2016update.csv version on
# the 2017 google drive is the most comprehensive reference

#com_ref1 <- read.csv('data/intermediate/landings_ref_MKedits.csv')
#com_ref2 <- read.csv("G:/Shared drives/NOAA Gulf-IEA/Ecosystem Status Reports/2017 Gulf ESR/ESR_2017_update/MTL_comm_landings_data/landings_ref_MKedits_2016update.csv")
# com_ref3 <- read.csv("G:/Shared drives/NOAA Gulf-IEA/Ecosystem Status Reports/2017 Gulf ESR/ESR_2017_update/MTL_comm_landings_data/landings_CONF_ref_2016update.csv")
# com_ref4 <- read.csv("G:/Shared drives/NOAA Gulf-IEA/Ecosystem Status Reports/2017 Gulf ESR/ESR_2017_update/MTL_comm_landings_data/landings_ref_MKedits.csv")

# 
# com_ref <- read.csv("G:/Shared drives/NOAA Gulf-IEA/Ecosystem Status Reports/2017 Gulf ESR/ESR_2017_update/MTL_comm_landings_data/landings_CONF_ref_2016update.csv")
# table(com_ref$GROUP,com_ref$GROUP2)
# table(com_ref$GROUP2)
# 
# 
# rec_ref <- read.csv("G:/Shared drives/NOAA Gulf-IEA/Ecosystem Status Reports/2017 Gulf ESR/ESR_2017_update/MTL_rec_landings_data/rec_spp_ref.csv")
# which(rec_ref)
ref <- read.csv("C:/Users/jill.thorr/Downloads/temp_cbd_speciesNameRef2_here_with_category_freshwater_v9.csv",
                na.strings = c("", " ", "NA"))

library(rfishbase)

# 1. Split reference names into species vs. family-level names
all_names <- ref %>%
  filter(!is.na(SCIENTIFIC_NAME_REF)) %>%
  pull(SCIENTIFIC_NAME_REF) %>%
  unique()

# Identify family names (single word ending in "idae")
family_list <- all_names[grepl("idae$", all_names, ignore.case = TRUE)]
species_list <- setdiff(all_names, family_list)

# 2. Pull SPECIES-level trophic data
name_map <- validate_names(species_list)

eco_species_raw <- ecology(
  species_list = unique(na.omit(name_map)),
  fields = c("Species", "FoodTroph", "FoodSeTroph", "DietTroph", "DietSeTroph")
)

eco_species <- eco_species_raw %>%
  group_by(Species) %>%
  summarize(
    FB_FOOD_TROPH    = mean(FoodTroph, na.rm = TRUE),
    FB_FOOD_SE_TROPH = mean(FoodSeTroph, na.rm = TRUE),
    FB_DIET_TROPH    = mean(DietTroph, na.rm = TRUE),
    FB_DIET_SE_TROPH = mean(DietSeTroph, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.), NA_real_, .))) %>%
  mutate(
    FB_TROPH_LEVEL = coalesce(FB_DIET_TROPH, FB_FOOD_TROPH),
    FB_TROPH_LEVEL_TYPE = "species"
  )

# 3. Pull FAMILY-level trophic data using load_taxa()
taxa <- load_taxa()

# Get all species belonging to the families in your reference table
family_species <- taxa %>%
  filter(Family %in% family_list) %>%
  select(Species, Family) %>%
  distinct()

# Pull ecology records for all species in those families
eco_family_raw <- ecology(
  species_list = unique(family_species$Species),
  fields = c("Species", "FoodTroph", "FoodSeTroph", "DietTroph", "DietSeTroph")
)

# Join Family name back on and average across all species in each family
eco_family <- eco_family_raw %>%
  left_join(family_species, by = "Species") %>%
  group_by(Family) %>%
  summarize(
    FB_FOOD_TROPH    = mean(FoodTroph, na.rm = TRUE),
    FB_FOOD_SE_TROPH = mean(FoodSeTroph, na.rm = TRUE),
    FB_DIET_TROPH    = mean(DietTroph, na.rm = TRUE),
    FB_DIET_SE_TROPH = mean(DietSeTroph, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.nan(.), NA_real_, .))) %>%
  mutate(
    FB_TROPH_LEVEL = coalesce(FB_DIET_TROPH, FB_FOOD_TROPH),
    FB_TROPH_LEVEL_TYPE = "family_mean"
  ) %>%
  rename(SCIENTIFIC_NAME_REF = Family)

# 4. Combine species and family summaries into one lookup table
eco_all <- bind_rows(
  eco_species %>% rename(SCIENTIFIC_NAME_REF = Species),
  eco_family
)

# 5. Join back onto your master reference table
ref_with_troph <- ref %>%
  left_join(eco_all, by = "SCIENTIFIC_NAME_REF")











# nanana <- ref_with_troph[which(is.na(ref_with_troph$FB_TROPH_LEVEL)),]
# table(nanana$CATEGORY)
# 
# # 4. Pull FishBase habitat/environment fields directly
# fb_env <- species(
#   species_list = unique(na.omit(name_map)),
#   fields = c("Species", "DemersPelag", "Fresh", "Brack", "Saltwater")
# )
# 
# # 5. Map FishBase fields -> your CATEGORY taxonomy
# fb_cat <- fb_env %>%
#   mutate(
#     FB_CATEGORY = case_when(
#       Fresh == 1 & Saltwater == 0 ~ "freshwater",
#       DemersPelag %in% c("pelagic-oceanic", "bathypelagic", "pelagic") ~ "marine_pelagic",
#       DemersPelag %in% c("pelagic-neritic") | (Brack == 1 & Saltwater == 1 & DemersPelag == "demersal") ~ "coastal",
#       DemersPelag %in% c("demersal", "reef-associated", "bathydemersal", "benthopelagic") ~ "marine_demersal",
#       TRUE ~ NA_character_
#     )
#   ) %>%
#   select(Species, FB_CATEGORY, FB_DEMERSPELAG = DemersPelag, Fresh, Brack, Saltwater) %>%
#   distinct(Species, .keep_all = TRUE)
# 
# 
# # Problems with two files having different info???
# library(dplyr)
# library(rfishbase)
# 

# # 2. Get unique binomial scientific names (skip family/genus-only names and NAs)
# species_list <- ref %>%
#   filter(!is.na(SCIENTIFIC_NAME_REF)) %>%
#   pull(SCIENTIFIC_NAME_REF) %>%
#   unique()
# 
# # 3. Validate names against FishBase (handles older synonyms automatically)
# name_map <- validate_names(species_list)
# 
# # 4. Pull trophic levels from the FishBase ecology table
# eco_raw <- ecology(
#   species_list = unique(na.omit(name_map)),
#   fields = c("Species", "FoodTroph", "FoodSeTroph", "DietTroph", "DietSeTroph")
# )
# 
# # 5. Summarize to 1 row per species (in case FishBase has multiple ecology records)
# eco_summary <- eco_raw %>%
#   group_by(Species) %>%
#   summarize(
#     FB_FOOD_TROPH    = mean(FoodTroph, na.rm = TRUE),
#     FB_FOOD_SE_TROPH = mean(FoodSeTroph, na.rm = TRUE),
#     FB_DIET_TROPH    = mean(DietTroph, na.rm = TRUE),
#     FB_DIET_SE_TROPH = mean(DietSeTroph, na.rm = TRUE),
#     .groups = "drop"
#   ) %>%
#   mutate(across(where(is.numeric), ~ ifelse(is.nan(.), NA_real_, .))) %>%
#   # Create a single preferred trophic level (DietTroph if available, else FoodTroph)
#   mutate(FB_TROPH_LEVEL = coalesce(FB_DIET_TROPH, FB_FOOD_TROPH))
# 
# # 6. Join back onto your master reference table
# ref_with_troph <- ref %>%
#   left_join(eco_summary, by = c("SCIENTIFIC_NAME_REF" = "Species"))
# 
# 
# 
# # # 7. Save updated CSV with literal NA for missing values
# # write.csv(ref_with_troph,
# #           "temp_cbd_speciesNameRef2_with_MH_exact-v11_trophic.csv",
# #           row.names = FALSE,
# #           na = "NA")
# # 
# # Quick check of coverage
# ref_with_troph %>%
#   summarize(
#     total_rows       = n(),
#     with_food_troph  = sum(!is.na(FB_FOOD_TROPH)),
#     with_diet_troph  = sum(!is.na(FB_DIET_TROPH)),
#     with_any_troph   = sum(!is.na(FB_TROPH_LEVEL))
#   )



# ref %>% mutate()
# 
uu <-oo %>%
  mutate(
    # Normalize species name to lowercase and strip special whitespace characters
    sp = str_to_lower(str_squish(gsub("\u00a0", " ", coalesce(NEW_COM, ""))))
  ) %>%
  mutate(
    category = case_when(
      # Empty / NA rows
      sp == "" ~ "other",

      # ------------------------------------------------------------------
      # 1. INVERTEBRATES
      # ------------------------------------------------------------------
      sp %in% c("chloeia viridis", "hypogastrura glancei") |
        grepl("crab|shrimp|lobster|squid|octopus|clam|oyster|scallop|snail|conch|worm", sp) &
        !grepl("eel|toadfish|blenny|goby|fish", sp) ~ "invertebrate",

      # ------------------------------------------------------------------
      # 2. OTHER / UNIDENTIFIED / AMBIGUOUS AGGREGATES
      # ------------------------------------------------------------------
      sp %in% c(
        "cartilaginous fishes", "bass genus", "trout family",
        "unidentified fish", "unidentified catfishes", "unidentified eel",
        "unidentified bottom fish", "unidentified surface fish",
        "unidentified sharks", "unidentified skate or ray",
        "unidentified flounder or sole", "NA", "unidentified grouper"
      ) ~ "other",

      # ------------------------------------------------------------------
      # 3. FRESHWATER TAXA
      # (Exclude coastal marine catfishes: gafftopsail & hardhead)
      # ------------------------------------------------------------------
      grepl("gafftopsail|hardhead", sp) ~ "coastal",
      sp %in% c(
        "largemouth bass", "smallmouth bass", "spotted bass", "warmouth",
        "bluegill", "black crappie", "crappie genus", "bowfin", "bigmouth buffalo",
        "chain pickerel", "common carp", "silver carp", "western mosquitofish",
        "inland silverside", "freshwater drum", "cichlid family"
      ) |
        grepl("catfish|bullhead", sp) |
        grepl("\\bgar\\b|gar family|gar genus", sp) |
        grepl("tilapia|sunfish", sp) ~ "freshwater",

      # ------------------------------------------------------------------
      # 4. MARINE PELAGIC (Open water / Oceanic / Epipelagic Migratory)
      # ------------------------------------------------------------------
      grepl("tuna|albacore|bluefin|yellowfin|blackfin|skipjack|bonito", sp) ~ "marine_pelagic",
      grepl("mackerel|wahoo|cero", sp) ~ "marine_pelagic",
      grepl("billfish|marlin|sailfish|spearfish|swordfish", sp) ~ "marine_pelagic",
      grepl("dolphin|mahi|pompano dolphin", sp) ~ "marine_pelagic",
      grepl("flyingfish|barracuda|sennet|escolar|oilfish|barrelfish|pomfret", sp) ~ "marine_pelagic",
      grepl("cobia|rainbow runner|blue runner|scad|pilotfish|rudderfish|almaco jack", sp) ~ "marine_pelagic",
      grepl("amberjack|cottonmouth jack|black jack", sp) ~ "marine_pelagic",
      grepl("blue shark|mako|thresher|oceanic whitetip|silky shark|dusky shark", sp) ~ "marine_pelagic",
      grepl("devil ray|manta|antenna codlet|ribbonfish|oarfish", sp) ~ "marine_pelagic",
      grepl("cutlassfish", sp) ~ "marine_pelagic",

      # ------------------------------------------------------------------
      # 5. COASTAL (Inshore, Estuarine, Surf, Bays, Salt Marsh)
      # ------------------------------------------------------------------
      grepl("red drum|black drum|spotted seatrout|sand seatrout|silver seatrout|seatrout", sp) ~ "coastal",
      grepl("croaker|spot|kingfish genus|southern kingfish|gulf kingfish|northern kingfish|silver perch|bairdiella", sp) ~ "coastal",
      grepl("snook|tarpon|ladyfish|bonefish|permit|florida pompano|palometa|irish pompano", sp) ~ "coastal",
      grepl("sheepshead|pinfish|pigfish|spadefish|tripletail|crevalle jack|leatherjack", sp) ~ "coastal",
      grepl("mullet|menhaden|thread herring|alewife|shad|silverside|anchovy|sardine|scaled sardine", sp) ~ "coastal",
      grepl("mojarra|killifish|topminnow|sheepshead minnow|molly|halfbeak|ballyhoo|balao", sp) ~ "coastal",
      grepl("needlefish|houndfish|pipefish|seahorse", sp) ~ "coastal",
      grepl("stingray|cownose ray|bullnose ray|eagle ray|guitarfish|sawfish", sp) ~ "coastal",
      grepl("blacktip shark|spinner shark|bonnethead|bull shark|sharpnose shark|finetooth shark|lemon shark", sp) ~ "coastal",

      # ------------------------------------------------------------------
      # 6. MARINE DEMERSAL (Reef, Shelf, Benthic & Slope Fishes)
      # ------------------------------------------------------------------
      grepl("snapper|grouper|sea bass|sand perch|scamp|gag|hind|coney|tatus|wenchman|schoolmaster", sp) ~ "marine_demersal",
      grepl("flounder|sole|tonguefish|whiff|halibut|flatfish", sp) ~ "marine_demersal",
      grepl("tilefish|grunt|margate|tomtate|cottonwick|porgy|scup|calamus", sp) ~ "marine_demersal",
      grepl("triggerfish|filefish|boxfish|trunkfish|cowfish|puffer|burrfish|balloonfish", sp) ~ "marine_demersal",
      grepl("searobin|lizardfish|toadfish|midshipman|batfish|frogfish|sargassumfish|stargazer", sp) ~ "marine_demersal",
      grepl("cusk-eel|moray|snake eel|worm eel|conger|academy eel|brotula|pearlfish|slimehead", sp) ~ "marine_demersal",
      grepl("angelfish|butterflyfish|damselfish|beaugregory|reeffish|wrasse|hogfish|razorfish|parrotfish", sp) ~ "marine_demersal",
      grepl("tang|surgeonfish|doctorfish|goby|blenny|jawfish|cardinalfish|soldierfish|squirrelfish|bigeye", sp) ~ "marine_demersal",
      grepl("hake|codlet|rosefish|scorpionfish|lionfish|cornetfish|trumpetfish|gurnard", sp) ~ "marine_demersal",
      grepl("skate|electric ray|torpedo|skate or ray|smoothhound|dogfish|nurse shark|cat shark|angel shark|sand tiger|hammerhead", sp) ~ "marine_demersal",

      # ------------------------------------------------------------------
      # DEFAULT FALLBACK
      # ------------------------------------------------------------------
      TRUE ~ "other"
    )
  ) %>%
  select(-sp)



















