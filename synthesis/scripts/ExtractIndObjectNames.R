load("C:/Users/jill.thorr/Downloads/ACEindex.RData")
extract_column_names("C:/Users/jill.thorr/Downloads/ACEindex.RData")


library(dplyr)

# Set the directory containing the .RData files
#indicator_dir <- "indicator_objects"
#indicator_dir <- "./data/formatted/final_objects/"
indicator_dir <- "./data/formatted/formatted_csvs/"
list.files(indicator_dir)



indicator_dir <- "./data/formatted/final_objects/"
readRDS(list.files(indicator_dir,full.names = TRUE)[44])
read.csv(list.files(indicator_dir,full.names = TRUE)[44])

readRDS(list.files(indicator_dir, full.names = T)[1])
indicator_dir <- "./data/formatted/formatted_csvs/"
test <- read.csv(list.files(indicator_dir, full.names = T)[3])
head(test)

filez <- list.files(indicator_dir, full.names = T)
filez <- filez[grep('\\.csv',filez)]
out <- list()
for(i in 1:length(filez)) {
  
  file     <- filez[i]
  dt       <- read.csv(file)
  ind_name <- colnames(dt)[-1]
  extent   <- if(dt[2,1] == 'extent'){dt[2,2:ncol(dt)]}  
  out[[i]]  <- cbind(gsub(indicator_dir,'',file), ind_name, extent)

}
do.call(rbind,out)

f_name   <- list.files(indicator_dir, full.names = F)[i]
ind_name <- colnames(test)[-1]
extent   <- if(test[2,1] == 'extent'){test[2,2:ncol(test)]}

cbind(list.files(indicator_dir, full.names = F)[3],
      colnames(test)[-1])


################


library(IEAnalyzeR)

# Create a table of the trends
trendz <- create_trend_table(
  folder_path = "data/formatted/formatted_csvs/",
  stmon_inds = NULL,
  min_max_year = 0,
  include_gt = FALSE
) 
