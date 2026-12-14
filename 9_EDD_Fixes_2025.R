#a script for editing the EDD errors that appear once it goes into EDP
#comes after step 9
setwd("C:/Users/User/Dropbox/WLI (2)/CASSIE/ProcessingForHydroShare/HydroShare2025/FinalResults2025")
library(tidyverse)
library(ggplot2)
library(dplyr)
library(lubridate)          
library(readr)
library(janitor)
library(readxl)
library(openxlsx)
library(stringi)
#Function for removing NAs to leave empty cells
clear.na <- function(dataframe) {
  for(i in 1:length(colnames(dataframe))){
    
    list1 <- dataframe[, i]
    
    for(j in 1:length(list1)){
      
      if(is.na(list1[j])==TRUE){
        list1[j] <- ""
      }
    }
    
    dataframe[, i] <- list1
  }
  return(dataframe)
}




#upload data

#I've been putting the result sheet in this by hand
data <- read_excel("WQX_2025_EDD.xlsx", sheet = "Result")

activity<- read_excel("WQX_2025_EDD.xlsx", sheet = "Activity")




#remove duplicates for UPP-Still, UPP-WF has two duplicates, SWIFT-CRK-OLN has one
#removed 101 rows
data1<- data[!duplicated(data),]

#check to see the duplicates are the same as those found in Equis
dups<- data[duplicated(data),] #looks good


#tally is missing analytical methods??? -- just needs to be filled in with an NA

#COPY THIS CODE
#Start excel for this upload using project information
#put the new results sheet directly into the workbook 
#THIS WILL WORK THE SAME FOR ACTIVITY TOO
edd <- loadWorkbook("WQX_2025_EDD.xlsx")


#Fill results worksheet with results
writeData(wb= edd, sheet= "Result", x= data1)


writeData(wb= edd, sheet= "Activity", x= activity)
#Write final excel spreadsheet for NMLN field data
setwd("C:/Users/User/Dropbox/WLI (2)/CASSIE/ProcessingForHydroShare/HydroShare2025/FinalResults2025/EditedEDDs")
saveWorkbook(wb= edd, "WQX_2025_EDD_2.xlsx",
             overwrite = TRUE)




#just write out file alone, because above code does not replace result sheet
write.csv(data1, "Result.csv")







