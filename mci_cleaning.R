library(tidyverse)

mci_data <-read_csv("major-capital-improvement-cases-master-v2.csv")
#Zip Codes https://github.com/erikgregorywebb/nyc-housing/blob/master/Data/nyc-zip-codes.csv
zips <- read_csv("nyc-zip-codes.csv") %>% mutate(zip=as.character(ZipCode))
HCV_raw <- read_csv("Housing_Maintenance_Code_Violations_20261129.csv")


MCI_per_bldg <- mci_data %>% 
  group_by(`BLDG ADDRESS`,`CLOSING DATE`) %>% 
  select(`BLDG ADDRESS`, `CLOSE CODE`, `MONTHLY MCI INCR PER ROOM`, `ALLOW COST`, `CLOSING DATE`) %>% 
  mutate(total_montly_increase = sum(`MONTHLY MCI INCR PER ROOM`),
         allowcost_num = as.numeric(`ALLOW COST`),
         total_allow_cost = sum(allowcost_num),
         zip = str_sub(`BLDG ADDRESS`, -5)) %>%
  # Add Zip codes, neighborhood names, and boroughs
  merge(zips, by = "zip", all=TRUE) %>% 
  # Remove neighborhoods outside of the city limits (Yonkers, Long beach, etc),
  # Remove extra rows from the zips file (i.e. a zip code that just didnt have any MCIs)
  filter(!is.na(ZipCode), !is.na(`BLDG ADDRESS`))

## Where are MCIs most prevalent in NYC? (By boro, and status)
mcis_prevalence <- MCI_per_bldg %>% 
  group_by(Borough) %>% 
  mutate(MCIinboro = ))


class_C<-HCV_raw %>% filter(Class=="C")
class_B<-HCV_raw %>% filter(Class=="B")
class_A<-HCV_raw %>% filter(Class=="A")



