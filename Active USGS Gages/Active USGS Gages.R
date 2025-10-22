#The following code should be run in its own Rstudio Project Folder
library(dataRetrieval)
library(tidyverse)
library(openxlsx)
Huc<-read.xlsx("USGSSiteNoDRB_Baseflow.xlsx", sheet = "Gage") . #data found at https://water.usgs.gov/GIS/huc_name.html

#Filtering out all USGS gages by Huc8 level throughout the Delaware River Basin
for (j in 1:nrow(Huc)){
  sqw_mindailyT <- readNWISdata(huc=Huc$Cataloging.Units[j])
  form=sprintf('SQW/sqw_mindailyT.%s.csv', Huc$Cataloging.Units[j])
  write.csv(sqw_mindailyT, file = form,  row.names = FALSE ) }

##Scrubbing through each Huc8 output and inputting them into one master list
FilePath<-c('SQW/')
files <- list.files(path = FilePath, pattern = "*.csv", full.names = T)
tbl <- sapply(files, read_csv, simplify=FALSE) %>% bind_rows(.id = "id")

idsplit<-strsplit(tbl$id, ".", fixed=TRUE)
mat  <- matrix(unlist(idsplit), ncol=3, byrow=TRUE)
df   <- as.data.frame(mat)
df   <- cbind(df, tbl)
colnames(df) <- c("Directory","HUC","FileExt",paste0(colnames(tbl)))
df
write.csv(df,"SQW/Output/df.csv", row.names = FALSE)

##Reading site_no input for all USGS gages pulled from the HUC8 level and obtaining
#dec_lat_va
#dec_long_va
#site_tp_cd
#begin_date/end_date
datalist = list() #creating blank data list
for (j in 1:nrow(df)){
  dailyDataAvailable <- readNWISsite(siteNumbers=df$site_no[j])
  print(dailyDataAvailable)
  datalist[[j]]<- dailyDataAvailable    }

big_data = do.call('rbind', datalist)
big_data<-distinct(big_data,site_no, .keep_all = TRUE) #Removing duplicate records
write.csv(big_data,"USGSBigDataDRB.csv", row.names = FALSE)