library(tidyverse)

mci_data <-read_csv("major-capital-improvement-cases-master-v2.csv")
zipcodes <- read_csv("ZIP_Code_Tabulation_Areas_20261128.csv") %>% select(`Zip Code`)


MCI_per_bldg <- mci_data %>% 
  group_by(`BLDG ADDRESS`,`CLOSING DATE`) %>% 
  select(`BLDG ADDRESS`, `CLOSE CODE`, `MONTHLY MCI INCR PER ROOM`, `ALLOW COST`, `CLOSING DATE`) %>% 
  mutate(total_montly_increase = sum(`MONTHLY MCI INCR PER ROOM`),
         allowcost_num = as.numeric(`ALLOW COST`),
         total_allow_cost = sum(allowcost_num),
         zip = str_sub(`BLDG ADDRESS`, -5)) %>% 
  #remove any ny state zips
  filter(zip %in% zipcodes$`Zip Code`)

