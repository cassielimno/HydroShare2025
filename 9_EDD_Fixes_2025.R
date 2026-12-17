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
data <- read_excel("WQX_2025_EDD_2.xlsx", sheet = "Result")

activity<- read_excel("WQX_2025_EDD_2.xlsx", sheet = "Activity")




#remove duplicates for UPP-Still, UPP-WF has two duplicates, SWIFT-CRK-OLN has one
#removed 101 rows
data1<- data[!duplicated(data),]

#check to see the duplicates are the same as those found in Equis
dups<- data[duplicated(data),] #looks good


#tally is missing analytical methods??? -- just needs to be filled in with an NA

#fix station ID hellr_crk_mr and VIKING-CRK-MR ####
data2<-data1

activity1<-activity

activity1$Station_ID<- sub("HELLR_CRK_MR", "HELLR-CRK-T", activity1$Station_ID)
activity1$Station_ID<- sub("VIKING_CRK_MR", "VIKING-CRK-WA", activity1$Station_ID)

data2$Activity_ID<- sub("HELLR_CRK_MR", "HELLR-CRK-T", data2$Activity_ID)
data2$Activity_ID<- sub("VIKING_CRK_MR", "VIKING-CRK-WA", data2$Activity_ID)

#next fill in lower reporting limits, unit and lab name
#then take NAs out of lab result -- but for every blank result but not detected in sample detection condition
#she may have already done this???> so check her EDD !!!!!!!!!!!!!!!

data3<- data2 %>% mutate(Sample_Fraction = case_when(Characteristic_ID == "14265-44-2" ~ "Dissolved",
                                                               Characteristic_ID == "TP" ~ "Unfiltered",
                                                               Characteristic_ID == "TN" ~ "Unfiltered",
                                                               Characteristic_ID == "7631-86-9" ~ "Dissolved",
                                                               Characteristic_ID == "NN" ~ "Dissolved",
                                                               Characteristic_ID == "ORGANIC-C" ~ "Unfiltered",
                                                               Characteristic_ID == "7664-41-7" ~ "Dissolved",
                                                               .default = "NA"),
                                   Lower_Reporting_Limit_Value = case_when(Characteristic_ID == "14265-44-2" ~ .800,
                                                                           Characteristic_ID == "TP" ~ 1.50,
                                                                           Characteristic_ID == "TN" ~ 25.00,
                                                                           Characteristic_ID == "7664-41-7" ~ 1.50,
                                                                           Characteristic_ID == "NN" ~ 1.50,
                                                                           Characteristic_ID == "ORGANIC-C" ~ .100 ,
                                                                           Characteristic_ID == "7631-86-9" ~ .100,
                                                                           Characteristic_ID == "CHL-A-CP" ~ .200,
                                                                           TRUE ~ as.numeric(Lower_Reporting_Limit_Value)),
                                   Detection_Limit_Unit = case_when(Characteristic_ID == "14265-44-2" ~ "ug/L",
                                                                    Characteristic_ID == "TP" ~ "ug/L",
                                                                    Characteristic_ID == "TN" ~ "ug/L",
                                                                    Characteristic_ID == "7664-41-7" ~ "ug/L",
                                                                    Characteristic_ID == "NN" ~ "ug/L",
                                                                    Characteristic_ID == "ORGANIC-C" ~ "mg/L" ,
                                                                    Characteristic_ID == "7631-86-9" ~ "mg/L",
                                                                    Characteristic_ID == "CHL-A-CP" ~ "ug/L",
                                                                    TRUE ~ as.character(Detection_Limit_Unit)),
                                   Activity_Type = case_when(Characteristic_ID == "14265-44-2" ~ "S-ROUTINE",
                                                             Characteristic_ID == "TP" ~ "S-ROUTINE",
                                                             Characteristic_ID == "TN" ~ "S-ROUTINE",
                                                             Characteristic_ID == "7664-41-7" ~ "S-ROUTINE",
                                                             Characteristic_ID == "NN" ~ "S-ROUTINE",
                                                             Characteristic_ID == "ORGANIC-C" ~ "S-ROUTINE" ,
                                                             Characteristic_ID == "7631-86-9" ~ "S-ROUTINE",
                                                             Characteristic_ID == "CHL-A-CP" ~ "S-ROUTINE",
                                                             Characteristic_ID == "TSS" ~ "S-ROUTINE",
                                                             TRUE ~ "F-MSR/OBS"),
                                   Laboratory_Name = case_when(Activity_Type == "S-ROUTINE" ~ "FLBS",
                                                               TRUE ~ as.character(Laboratory_Name)),
                                   Result_Detection_Condition = case_when(Result_Value = is.na(Result_Value) ~ "Not Detected",
                                                                          TRUE ~ as.character(Result_Detection_Condition)),
                                   Method_Speciation_Name = case_when(Characteristic_ID == "ORGANIC-C" ~ "",
                                                                      TRUE ~ as.character(Method_Speciation_Name)),
                                   
                                   Analytical_Method_ID = case_when(Characteristic_ID == "14265-44-2" ~ "365.1",
                                                                    Characteristic_ID == "TP" ~ "365.1",
                                                                    Characteristic_ID == "TN" ~ "4500-N-C",
                                                                    Characteristic_ID == "7664-41-7" ~ "350.1",
                                                                    Characteristic_ID == "NN" ~ "353.2",
                                                                    Characteristic_ID == "ORGANIC-C" ~ "415.1" ,
                                                                    Characteristic_ID == "7631-86-9" ~ "370.1",
                                                                    Characteristic_ID == "CHL-A-CP" ~ "10200-H",
                                                                    Characteristic_ID == "TSS" ~ "2540-D",
                                                                    TRUE ~ as.character(Analytical_Method_ID)))







#Start excel for this upload using project information ####
#put the new results sheet directly into the workbook 
#THIS WILL WORK THE SAME FOR ACTIVITY TOO
edd <- loadWorkbook("WQX_2025_EDD_2.xlsx")


#Fill results worksheet with results
writeData(wb= edd, sheet= "Result", x= data3)


writeData(wb= edd, sheet= "Activity", x= activity1)
#Write final excel spreadsheet for NMLN field data
setwd("C:/Users/User/Dropbox/WLI (2)/CASSIE/ProcessingForHydroShare/HydroShare2025/FinalResults2025/EditedEDDs")
saveWorkbook(wb= edd, "WQX_2025_EDD_3.xlsx",
             overwrite = TRUE)




#just write out file alone, because above code does not replace result sheet
write.csv(data3, "Result.csv")

write.csv(activity1, "Activity.csv")






