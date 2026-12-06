#### Overview ====
# This script cleans major capital improvement (MCI) data, incorporates geocoding, and summarizes claims based on 
# claim amount per borough and categorizes types of MCI repairs 
# We use the dataframe "MCI_per_bldg" in the script "mci_hcv_merge.R"
####        =====

library(tidyverse)

# Import Data
# Each major capital improvement (895 addresses -- includes DE/VO. Only accepted are 746 properties)
mci_data <-read_csv("major-capital-improvement-cases-master-v2.csv")
# 800??
coded_mci_address_bbls <- read_csv("mci_addresses_w_binbbl.csv") %>% 
  rename(BBL = '_bbl',
         BIN = '_bin',
         geoLatitude = '_latitude',
         geoLongitude = '_longitude') %>% 
  select(!`_status`) %>% 
  mutate(BBL = as.character(BBL),
         BIN = as.character(BIN)) %>% 
  filter(!is.na(`BLDG ADDRESS`)) %>% 
  filter(BBL != "?")
manual_mci_address_bbls <- read_csv('matched_mci_addresses.csv') %>% 
  mutate(BBL = as.character(pad_matched_bbl),
         BIN = as.character(pad_matched_bin),
         geoLatitude = "missing",
         geoLongitude = "missing",
         `_location` = "manual") %>% 
  select("BLDG ADDRESS", "_location", "geoLatitude", "geoLongitude", "BIN", "BBL" )
mci_address_bbls <- rbind(coded_mci_address_bbls, manual_mci_address_bbls) %>% 
  filter(!str_detect(BIN, fixed(";")))
#Zip Codes https://github.com/erikgregorywebb/nyc-housing/blob/master/Data/nyc-zip-codes.csv
zips <- read_csv("nyc-zip-codes.csv") %>% mutate(zip=as.character(ZipCode))
# Pluto Data for unit counts
unit_counts <- read_csv("pluto_26v2.csv") %>% mutate(BBL = as.character(bbl)) %>% select(BBL, address, unitstotal, latitude, longitude)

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
  filter(!is.na(ZipCode), !is.na(`BLDG ADDRESS`)) %>% 
  #Add in the BBL/latlong info for next steps
  merge(mci_address_bbls)

#write_csv(MCI_per_bldg, "MCI_per_bldg_SCRATCH.csv")

#### Where are MCIs most prevalent in NYC? (By boro, and status) ====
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

# Write out our list of MCI building BBLs: (721)
Approved_MCI_BBLS <- MCI_per_bldg %>% filter(`CLOSE CODE` != "DE", `CLOSE CODE`!= 'VO') %>% select(`BLDG ADDRESS`, BBL, BIN) %>% unique() %>% 
  full_join(unit_counts, by = 'BBL')
DENIED_MCI_BBLS <- MCI_per_bldg %>% filter(`CLOSE CODE` == "DE" | `CLOSE CODE` == 'VO') %>% select(`BLDG ADDRESS`, BBL, BIN) %>% unique()



#### What are the most common MCIs per boro that are filed, approved? ====

# Categorize messy titles of repairs;
repair_categories <- mci_data$`MCI ITEM` %>% unique() %>% as.data.frame() |> rename(`MCI ITEM` = .)

clean_repair_cat <- repair_categories |> 
  mutate(
    #assigning to categories - see MCI_Repair_Categories_KEY.xlsx for details on assignments
    repair_category = case_when(
      # Professional services
      str_detect(`MCI ITEM`, "ACHITECTURAL SERVICE|ARCH FEES STRUC WORK|ENG FEE STRUCT WORK|ARCHITECT|ENGINEER|CONSULTANT|FILINGS|EXPEDITING|ARCHITEC. FEES I|ARCHITEC. FEES II|ARCHITECURAL FEES|PERMIT SERVICES|SPECIAL INSPECTIONS|INSPECTION") ~
        "Architectural & Engineering Services",
      
      # Environmental remediation
      str_detect(`MCI ITEM`, "ASBESTOS|AIR MONITOR|ABSESTOS REMOVAL|ABSESTOSMONITORINGEX") ~
        "Asbestos & Environmental Remediation",
      
      # Scaffolding and temporary structures
      str_detect(`MCI ITEM`, "SCAFFOLD|SIDEWALK SHED|SIDEWALK BRIDGE|SWING STAGE|SHED") ~
        "Scaffolding & Sidewalk Sheds",
     
      # Elevators
      str_detect(`MCI ITEM`, "ELEVATOR|ELEV\\.") ~
        "Elevators",
      
      # Security and communication
      str_detect(`MCI ITEM`, "CAMERA|SECURITY|INTERCOM|SURVEILLANCE|MAILBOXES") ~
        "Security & Communication Systems",
      
      # Heating and boilers
      str_detect(`MCI ITEM`, "BOILER|BURNER|RADIATOR|HEAT TIMER|OIL CONVERSION|GAS CONVERSION|FUEL") ~
        "Heating & Boiler Systems",
      
      # Gas systems
      str_detect(`MCI ITEM`, "GAS REPIPE|GAS REPIP|GAS PIPING|GAS INSTALL|GAS RE-PIPE|GAS RE-PIPING|NEW SPARK IGNITION") ~
        "Gas Systems",
      
      # Plumbing and water
      str_detect(`MCI ITEM`, "PLUMB|WATER|SEWER|BACKFLOW|PUMP|POOL PIPING") ~
        "Plumbing & Water Systems",
      
      # Electrical
      str_detect(`MCI ITEM`, "WIRING|ELECTRIC|LIGHT") ~
        "Electrical Systems",
      
      # HVAC
      str_detect(`MCI ITEM`, "HVAC|AIR CONDITION|CHILLER|AIRDUCT|DAMPER|NEW AIR VENT VALVES") ~
        "HVAC & Cooling Systems",
      
      # Roofing
      str_detect(`MCI ITEM`, "ROOF|PARAPET|COPING|SKYLIGHT|FLASHING") ~
        "Roofing & Roof Structures",
      
      #Chimney 
      str_detect(`MCI ITEM`, "CHIMNEY|CHIMNEY LINER|CHIMNEY STACK|CHIMNEY STEEL LINER|NEW CHIMNEY LINER") ~
        "Chimney",
      
      # Facade
      str_detect(`MCI ITEM`, "FACADE|POINTING|BRICK|MASONRY|LINTEL|EXT.*WALL|RESURFACING EXTERIOR") ~
        "Facade",
      
      # Windows
      str_detect(`MCI ITEM`, "WINDOW|GLAZING") ~
        "Windows",
      
      # Doors and entrances
      str_detect(`MCI ITEM`, "DOOR|ENTRANCE|VESTIBULE|CANOPY|BUILDING ENTRY") ~
        "Doors & Entrances",
      
      # Sidewalks and paving
      str_detect(`MCI ITEM`, "SIDEWALK|PAVING|PARKING LOT") ~
        "Sidewalks & Paving",
      
      # Waste management
      str_detect(`MCI ITEM`, "COMPACTOR|CHUTE|WASTE COMPCTR RM DRS") ~
        "Waste Management",
      
      # Interior and common areas
      str_detect(`MCI ITEM`, "LOBBY|HALLWAY|FLOOR|FLOORING|PAINT|STAIR|SHEETROCK|LOCKER|BATHROOMS UPGRADE") ~
        "Interior & Common Areas",
      
      # Exterior structures and improvements
      str_detect(`MCI ITEM`, "REL. EXTERIOR REST.|BALCONY|TERRACE|RAILING|HANDRAIL|FENCE|COURTYARD|STOOP|ACCESSIBILITY RAMP|EXTERIOR RESTORATION|FIRE ESCAPES|CONCRETE|CEMENT|STRUCTURAL STEEL|RETAINING WALL") ~
        "Exterior Structures & Improvements",
      
      TRUE ~ "Other/Unclassified"))

#Checking the Other/Unclassified Category 
clean_repair_cat |> 
  filter(repair_category == "Other/Unclassified") |> 
  distinct(`MCI ITEM`) |> 
  arrange(`MCI ITEM`)

#Checking how the original categories were organized
clean_repair_cat |>
  distinct(`MCI ITEM`, repair_category) |>
  arrange(repair_category, `MCI ITEM`) |>
  group_by(repair_category) |>
  summarise(
    MCI_ITEMS = paste(`MCI ITEM`, collapse = ", "),
    .groups = "drop") |>
  print(n = 25)

#Join the clean categories to the mci_data
mci_by_cat <- mci_data |> 
  left_join(
    clean_repair_cat,
    by = "MCI ITEM") %>% 
  mutate(zip = str_sub(`BLDG ADDRESS`, -5)) %>% 
  # Add Zip codes, neighborhood names, and boroughs
  merge(zips, by = "zip", all=TRUE) %>% 
  group_by(Borough) %>% 
  select(`MCI ITEM`, repair_category, `DOCKET NO`, `CLOSING DATE`, `CLOSE CODE`, Borough)

category_counts <- mci_by_cat %>%
  filter(!is.na(repair_category), !is.na(Borough)) %>% # Remove empty/NA rows
  count(Borough, repair_category, sort = TRUE)









