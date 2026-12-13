#### Overview ====
# This script cleans major capital improvement (MCI) data, incorporates geocoding, and summarizes claims based on 
# claim amount per borough and categorizes types of MCI repairs 
# We use the dataframe "MCI_per_bldg" in the script "mci_hcv_merge.R"
####        =====
#Zip Codes from https://github.com/erikgregorywebb/nyc-housing/blob/master/Data/nyc-zip-codes.csv
zips <- read_csv("nyc-zip-codes.csv") %>% mutate(zip=as.character(ZipCode))
# Import Data
# Each major capital improvement (from HCR)
mci_data <-read_csv("major-capital-improvement-cases-master-v2.csv")
cat(sprintf("MCI Data contains %d unique addresses, including denied and voided. There are %d properties with accepted MCIs. In these counts, there's also 58 from outside of the five boroughs.", 
      (mci_data %>% select(`BLDG ADDRESS`) %>% unique() %>% count())$n, 
      (mci_data %>% mutate(zip = str_sub(`BLDG ADDRESS`, -5)) %>%   merge(zips, by = "zip", all=TRUE) %>% filter(!is.na(ZipCode)) %>% filter(!is.na(`BLDG ADDRESS`)) %>% filter(`CLOSE CODE` != "DE") %>% filter(`CLOSE CODE` != "VO") %>% select(`BLDG ADDRESS`) %>% unique() %>% count())$n))

# Coding the BBLs and BINs for each MCI                           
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
  select("BLDG ADDRESS", "_location", "geoLatitude", "geoLongitude", "BIN", "BBL" ) %>% 
  # TwoManual Entries 
  mutate(BBL = if_else(`BLDG ADDRESS` == "17-26 MADISON ST, FLUSHING, NY 11385", "4034600023", BBL),
         BBL = if_else(`BLDG ADDRESS` == "20-31 GATES AVE, RIDGEWOOD, NY 11385", "4034850067", BBL),
         
         BIN = if_else(`BLDG ADDRESS` == "17-26 MADISON ST, FLUSHING, NY 11385", "4082703", BIN),
         BIN = if_else(`BLDG ADDRESS` == "20-31 GATES AVE, RIDGEWOOD, NY 11385", "4083423", BIN))
  
    
mci_address_bbls <- rbind(coded_mci_address_bbls, manual_mci_address_bbls) 

cat(sprintf("Geocoding our data gives us %d unique properties.", 
            (mci_address_bbls %>% select(`BLDG ADDRESS`) %>% unique() %>% count())$n))

# Pluto Data for unit counts
unit_counts <- read_csv("pluto_26v2.csv") %>% mutate(BBL = as.character(bbl)) %>% select(BBL, address, unitstotal, latitude, longitude)

# We'll make a main dataframe of MCIs from HCR with their BBL and BIN numbers.
# This contains every requested repair, its date, address, bbl, bin, and lat/long -- it is NOT aggregated to the building level
# Also includes the weird BIN'ed 75 RD, West 97 St, and 84 Drive.
MCI_MAIN_FULL <- full_join(mci_data, mci_address_bbls, relationship = 'many-to-many') %>% inner_join(unit_counts, by = join_by("BBL"))
cat(sprintf(
  "There are %d unique buildings in this main dataset.",
  MCI_MAIN_FULL %>% select(`BLDG ADDRESS`) %>% distinct() %>% nrow()
))
#MCI_MAIN_FULL has 867 unique buildings, but the mci_address_bbls had 869 buildings. 
#This identifies the two duplicates in the mci_address_bbls
dupes_by_address <- mci_address_bbls %>%
  group_by(`BLDG ADDRESS`) %>%
  filter(n() > 1) %>%
  arrange(`BLDG ADDRESS`)

MCI_per_bldg <- MCI_MAIN_FULL %>% 
  group_by(`BLDG ADDRESS`,`CLOSING DATE`) %>% 
  select(`BLDG ADDRESS`, `CLOSE CODE`, `MONTHLY MCI INCR PER ROOM`, `ALLOW COST`, `CLOSING DATE`, BBL, BIN) %>% 
  # I filter out NA values in the sums below because sometimes a building requests several improvements, and some are denied and some are approved; we want to get the amount that was allowed, even if one repair will be listed as NA bc it was DE
  mutate(total_monthly_increase = sum(`MONTHLY MCI INCR PER ROOM`, na.rm = T),
         allowcost_num = as.numeric(`ALLOW COST`, na.rm = T),
         total_allow_cost = sum(allowcost_num),
         zip = str_sub(`BLDG ADDRESS`, -5)) %>%
  # Add Zip codes, neighborhood names, and boroughs
  merge(zips, by = "zip", all=TRUE) %>% 
  # Remove neighborhoods outside of the city limits (Yonkers, Long beach, etc),
  # Remove extra rows from the zips file (i.e. a zip code that just didnt have any MCIs)
  filter(!is.na(ZipCode)) %>% 
  filter(!is.na(`BLDG ADDRESS`))


#write_csv(MCI_per_bldg, "MCI_per_bldg_SCRATCH.csv")

#### Where are MCIs most prevalent in NYC? (By boro, approved only) ====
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

# Write out our list of MCI building BBLs: (721 ---> 718?)
# Contains the weird BIN'ed: 75th RD, WEST 97, and 84th ST
Approved_MCI_BBLS <- MCI_per_bldg %>% filter(`CLOSE CODE` != "DE", `CLOSE CODE`!= 'VO') %>% 
  select(`BLDG ADDRESS`, BBL, BIN) %>% unique()
# Since sometimes one bbl has many bins, we select the specific bins we'd like to use when filtering. 
Approved_MCI_BINS <- Approved_MCI_BBLS %>% 
  # Take out the existing entries for these two so that we can add individual rows of their multiple BINs.
  filter(BBL != "4067040001") %>%  # 75th RD
  filter(BBL != "4097450022") %>%  # 84th DRIVE
  select(BIN) %>% 
  rbind(data.frame(BIN = c("4448166", "4451536", # 150-41 TO 150-47 75TH RD, FLUSHING, NY 11367
                           "4208703", "4451814", "4451815" # 151-02 TO 151-10 84TH DR, JAMAICA, NY 11432 
              )))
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

mci_by_cat <- MCI_MAIN_FULL |> 
<<<<<<< HEAD
  left_join(
    clean_repair_cat,
    by = "MCI ITEM") %>% 
  mutate(zip = str_extract(`BLDG ADDRESS`, "\\b\\d{5}(?=-\\d{4}\\s*$|\\s*$)")) %>% 
  # inner_join(zips, by = "zip") %>%
  # Add Zip codes, neighborhood names, and boroughs
  merge(zips, by = "zip", all=TRUE) %>% 
  group_by(Borough) %>% 
  select(`MCI ITEM`, repair_category, `DOCKET NO`, `CLOSING DATE`, `CLOSE CODE`, Borough, `MONTHLY MCI INCR PER ROOM`, `CLAIM COST`, `ALLOW COST`)
=======
  left_join(clean_repair_cat, by = "MCI ITEM") |> 
  mutate(zip = str_extract(`BLDG ADDRESS`, "\\b\\d{5}(?=-\\d{4}\\s*$|\\s*$)")) |> 
  left_join(zips, by = "zip") |> 
  select(
    `MCI ITEM`, 
    repair_category, 
    `DOCKET NO`, 
    `CLOSING DATE`, 
    `CLOSE CODE`, 
    Borough, 
    `MONTHLY MCI INCR PER ROOM`, 
    `CLAIM COST`, 
    `ALLOW COST`
  )
>>>>>>> 20a541c5d219ab67676c0552c81d844868bd3c82

# Counts frequency of MCI Repair category in both denied/approved applications
category_counts <- mci_by_cat |> 
  mutate (`ALLOW COST` = as.numeric(`ALLOW COST`)) |> 
  group_by(Borough, repair_category) |> 
  summarize (
    n = n(),
    avg_claim_cost = mean(`CLAIM COST`, na.rm = TRUE),
    avg_allow_cost = mean(`ALLOW COST`, na.rm = TRUE),
    avg_monthly_inc_per_room = mean (`MONTHLY MCI INCR PER ROOM`, na.rm = TRUE),
    .groups = "drop"
  )

# Counts frequency of MCI Repair category in ONLY approved applications
APPROVED_category_counts <- mci_by_cat %>%
  filter(`CLOSE CODE` != "DE", `CLOSE CODE` != "VO") %>% 
  mutate (`ALLOW COST` = as.numeric(`ALLOW COST`)) |> 
  group_by(Borough, repair_category) |> 
  summarize (
    n = n(),
    avg_claim_cost = mean(`CLAIM COST`, na.rm = TRUE),
    avg_allow_cost = mean(`ALLOW COST`, na.rm = TRUE),
    avg_monthly_inc_per_room = mean(`MONTHLY MCI INCR PER ROOM`, na.rm = TRUE),
    .groups = "drop"
  )








