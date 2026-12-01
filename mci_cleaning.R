library(tidyverse)

mci_data <-read_csv("major-capital-improvement-cases-master-v2.csv")
#Zip Codes https://github.com/erikgregorywebb/nyc-housing/blob/master/Data/nyc-zip-codes.csv
zips <- read_csv("nyc-zip-codes.csv") %>% mutate(zip=as.character(ZipCode))
HCV_raw <- read_csv("Housing_Maintenance_Code_Violations_20261129.csv")


MCI_per_bldg <- mci_data %>% 
  group_by(`BLDG ADDRESS`,`CLOSING DATE`) %>% 
  select(`BLDG ADDRESS`, `CLOSE CODE`, `MONTHLY MCI INCR PER ROOM`, `ALLOW COST`, `CLOSING DATE`) %>% 
  # I filter out NA values in the sums below because sometimes a building requests several improvements, and some are denied and some are approved; we want to get the amount that was allowed, even if one repair will be listed as NA bc it was DE
  mutate(total_monthly_increase = sum(`MONTHLY MCI INCR PER ROOM`, na.rm = T),
         allowcost_num = as.numeric(`ALLOW COST`, na.rm = T),
         total_allow_cost = sum(allowcost_num),
         zip = str_sub(`BLDG ADDRESS`, -5)) %>%
  # Add Zip codes, neighborhood names, and boroughs
  merge(zips, by = "zip", all=TRUE) %>% 
  # Remove neighborhoods outside of the city limits (Yonkers, Long beach, etc),
  # Remove extra rows from the zips file (i.e. a zip code that just didnt have any MCIs)
  filter(!is.na(ZipCode), !is.na(`BLDG ADDRESS`))

## Where are MCIs most prevalent in NYC? (By boro, and status)
mci_total_per_boro <- MCI_per_bldg %>% 
  # We want the total allowed mci improvement and total rent increase for each building and each closing date (some buildings have multiple mci apps on diff dates, we want to capture this)
  group_by(`BLDG ADDRESS`, `CLOSING DATE`) %>% 
  select(`BLDG ADDRESS`, `CLOSING DATE`, total_allow_cost, total_monthly_increase, Borough, Neighborhood, `CLOSE CODE`) %>% 
  unique() %>% 
  ungroup() %>% 
  # Filter out denied apps; these have NAs for dollar values we're aggregating below (DE (denied), VO (void))
  filter(`CLOSE CODE` != "DE", `CLOSE CODE`!= 'VO') %>% 
  group_by(Borough) %>% 
  mutate(boro_total_increases = sum(total_monthly_increase, na.rm = T),
         boro_average_increases = mean(total_monthly_increase, na.rm = T),
         boro_total_allow_cost = sum(total_allow_cost, na.rm = T),
         boro_average_allow_cost = mean(total_allow_cost, na.rm = T)) %>%  
  select(Borough, boro_total_increases, boro_average_increases, boro_total_allow_cost, boro_average_allow_cost) %>% 
  unique()

# What are the most common MCIs per boro that are filed, approved? 

# Categorize messy titles of repairs; needs to still be done
repair_categories <- mci_data$`MCI ITEM` %>% unique() %>% as.data.frame()

# Figure out line of code to (1) map mci item to category, (2) count number in that category per boro
# CMS: I need to add in boro data; might be worth reorganizing the original dataset to only have to do this once
repair_types <- mci_data %>%
  mutate(zip = str_sub(`BLDG ADDRESS`, -5)) %>% 
  # Add Zip codes, neighborhood names, and boroughs
  merge(zips, by = "zip", all=TRUE) %>% 
  # Remove neighborhoods outside of the city limits (Yonkers, Long beach, etc),
  # Remove extra rows from the zips file (i.e. a zip code that just didnt have any MCIs)
  filter(!is.na(ZipCode), !is.na(`BLDG ADDRESS`)) %>% 
  select(`MCI ITEM`, `DOCKET NO`, `CLOSING DATE`, `CLOSE CODE`, Borough) %>%
  ungroup() %>% 
  group_by(Borough) #%>% 
#  mutate(repair_frequency = count(`MCI ITEM` #TKTKTKTK
                                  ))

class_C<-HCV_raw %>% filter(Class=="C")
class_B<-HCV_raw %>% filter(Class=="B")
class_A<-HCV_raw %>% filter(Class=="A")



