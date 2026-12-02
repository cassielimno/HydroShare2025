 #fixing an issue from 2024 
setwd("C:/Users/User/Dropbox/WLI (2)/CASSIE/WhitefishFinalData")
#testing git
#trend graphs for haskill
library(tidyverse)
library(janitor)
library(dplyr)
library(ggplot2)
library(ggpubr)
library(rstatix)
library(readr)
library(readxl)
library(openxlsx)

#load data result qualifier wasn't loading correctly
data <- read_csv("HydroshareFinal2007-2025.csv", 
                                        col_types = cols(Result_Qualifier = col_character()))
unique(data$Result_Qualifier)

#LDO and temp issue
datafix<- data %>% mutate(Characteristic_ID = case_when((Characteristic_Name == "LDO"   & Characteristic_ID == "TEMP-W")~ "DO",
                                                        .default = data$Characteristic_ID),
                          Characteristic_Name = case_when(Characteristic_Name == "LDO" ~ "Dissolved oxygen (DO)",
                                                          Characteristic_ID == "TEMP-W" ~ "Temperature, water",
                          .default = data$Characteristic_Name))
                      
#test if this worked
unique(datafix$Characteristic_Name)
unique(data$Characteristic_Name)


#see if there are any other issues
unique(data$Characteristic_ID)

#fix ammonia char_id being mislabelled in april of 2014
#There was a switch between energy labs and FLBS after the first may sample in 2014 
#(FLBS was used for the second may sample and beyond)
#the same lab methods were used by both labs BUT the reporting limit is very different
#still it makes sense to match the char id for the 2014 data to the char id for the rest of the data

datafix2<- datafix %>% mutate(Characteristic_ID = case_when((Characteristic_Name == "Ammonia"   & Characteristic_ID == "NH3")~ "7664-41-7",
                                                            .default = datafix
                                                            $Characteristic_ID))

#check if this worked
unique(datafix2$Characteristic_ID)

#add depths to chl-a values in 2022 
glimpse(datafix2)

datafix3<- datafix2 %>% mutate(Result_Depth_Height_Measure = 
                                case_when(Activity_Start_Date == "2022-04-20" & 
                                            Characteristic_ID == "CHL-A-CP" & Station_ID == "WF-LK-IP1"~ 15,
                                          Activity_Start_Date == "2022-04-20" & 
                                            Characteristic_ID == "CHL-A-CP" & Station_ID == "WF-LK-IP2"~ 17,
                                          Activity_Start_Date == "2022-05-11" & 
                                            Characteristic_ID == "CHL-A-CP" ~ 12,
                                        Activity_Start_Date == "2022-06-14" & 
                                         Characteristic_ID == "CHL-A-CP" ~ 5,
                                        Activity_Start_Date == "2022-10-03" & 
                                         Characteristic_ID == "CHL-A-CP"~ 13,
                                  .default = datafix2$Result_Depth_Height_Measure))

                             

unique(datafix3$Characteristic_ID)


#SAVE NEW DATA FRAME
#EXPORT
setwd("C:/Users/User/Dropbox/WLI (2)/CASSIE/WhitefishFinalData")
write.csv(datafix3, "HydroshareFinal2007-2025.csv")


#other fixes needed NOW FIX THE EDDS
setwd("C:/Users/User/Dropbox/WLI (2)/CASSIE/WhitefishFinalData")
edd<- data.frame(read_excel("WQX_2024_EDD.xlsx",
                                          sheet= "Result"))


#test if this needs fixing too or if it got fixed in teh WQX upload process
unique(edd$Characteristic_Name)
#looks good its fixed













                          