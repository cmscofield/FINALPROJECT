library(tidyverse)

# Import Housing Code Violation Data
HCV_raw <- read_csv("Housing_Maintenance_Code_Violations_20261129.csv")
geocoded <- read_csv("GEOCODED_major-capital-improvement-cases-master-v2.csv") %>% 
  rename(Latitude = `Geocodio Latitude`,
         Longitude = `Geocodio Longitude` )

# Separate by violation Class
class_C<-HCV_raw %>% filter(Class=="C")
class_B<-HCV_raw %>% filter(Class=="B")
class_A<-HCV_raw %>% filter(Class=="A")


# Bring HCV Violations Data to MCI Data 
mci_buildings_viols <- geocoded %>% merge(class_C, by = lat )
merged_df <- left_join(class_C, geocoded, by = c("Latitude", "Longitude"), relationship = "many-to-many")
