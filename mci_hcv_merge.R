#### Overview ====
# This script incorporates housing code violation data into this analysis. 

# First, we look at instances of open violations when an MCI was granted 
# Second, we build a balanced panel at +/- 5 years from close date to compare the incidence of violations before and after the MCI

####        =====
library(tidyverse)
library(lubridate)
library(panelr)

# Import Housing Code Violation Data
# This covers 01/01/2022 through 2026/11/29, is all types (A|B|C|I)
HCV_raw <- read_csv("Housing_Maintenance_Code_Violations_20261129.csv") %>% mutate(BIN = as.character(BIN), BBL = as.character(BBL))
# This covers 01/01/2018 through 2021/12/31, is all types (A|B|C|I)
HCV_older <- read_csv("Housing_Maintenance_Code_Violations_20261204.csv")%>% mutate(BIN = as.character(BIN), BBL = as.character(BBL))

# Smushing them together so we can have all the data for our panel later.
HCV_raw <- rbind(HCV_raw, HCV_older)

#### RQ 1: Are there any instances of open violations when an MCI was granted? ====

# Filter violations data for only the BBLs in our MCI data (here, including A|B|C violations)
# @CMS **** Remember to rerun this once we have all the MCI BBLs coded *****
# Since MCI data has some that give us an address range rather than individual building, we should use the tax lot (BBL) though ideally we'd be using BIN (but we dont get BINs from HCR's MCI data)
mci_hcvs <- HCV_raw %>% 
  filter(BBL %in% mci_address_bbls$BBL) %>% 
  mutate(insp_date = mdy(InspectionDate),
         cert_date = mdy(CertifiedDate),
         status_date = mdy(CurrentStatusDate),
         # get an end date for the violation: if its open, 2099, if it's closed, the certified date
         viol_end_date = case_when(
           ViolationStatus == "Open" ~ as.Date("2099-12-31"),
           !is.na(cert_date) ~ cert_date,
           TRUE ~ status_date))

# First, get cleaned one row per bldg per close date from MCIs, and ONLY granted MCIs
MCI_approved_unique <- MCI_per_bldg %>% filter(`CLOSE CODE` != "DE") %>% select(!c(`ALLOW COST`,`MONTHLY MCI INCR PER ROOM`,allowcost_num)) %>% unique()
# Summ Stat: How many buildings have more than one MCI app? There are 99 buildings that have more than 2 applications over different dates
print(MCI_approved_unique %>% count(`BLDG ADDRESS`) %>% filter(n>1))

# Now, we find instances where the MCI was approved while the violation was open : 
# This looks like Violation Inspection Date < MCI Close Date < Viol end date, merging in MCIs (wide)
# Merging by both bbl and bin to avoid instances of a singular building matching to the entire tax lot (like Peter Cooper Village)
mci_with_open_viol <- mci_hcvs %>% merge(MCI_approved_unique %>% mutate(`CLOSING DATE`=mdy(`CLOSING DATE`)), by = c("BBL", "BIN")) %>% 
  filter(`CLOSING DATE` < viol_end_date & `CLOSING DATE` > insp_date) %>% 
  filter(Class == "C")

# List of buildings with an MCI closing while a Class C was open:
list_of_builds_ClassC <- mci_with_open_viol %>% 
  group_by(`_location`, `CLOSING DATE`) %>% 
  count()


#### RQ 2: How does Class C incidence compare before and after the MCI?

# We'll construct a balanced panel covering each building
# Because there's 99 buildings with multiple MCI apps, we first look at buildings with only 1 app, and then incorporate the multiple-MCIs, counting only the first.

### @ CMS: SHould we be doing MCI Address first, so that HCVs match to the MCI and some MCI rows are non violations? yes? 
count_c_viols_year <- HCV_raw %>% filter(Class=="C") %>% 
  mutate(InspectionDate = mdy(InspectionDate),
         inspectionyear = year(InspectionDate),
         inspectionmonth = month(InspectionDate),
         inspectionYM = inspectionyear*100 + inspectionmonth) %>% 
  group_by(BBL, BIN, inspectionYM) %>% 
  summarise(
    n_violations = n(),
    n_rent_impairing = sum(RentImpairing == "Y", na.rm = T)
  ) %>% 
  filter(BBL %in% mci_address_bbls$BBL) %>% 
  filter(BIN %in% mci_address_bbls$BIN) %>% 
  ungroup()

panel_mcis <- panel_data(count_c_viols_year, id = BBL, wave = inspectionYM) %>%
  ungroup() %>% 
  complete(BBL, inspectionYM) %>% 
  group_by(BBL) %>% 
  fill(`BIN`, .direction = 'downup') %>%
  mutate(across(where(is.numeric), ~ replace_na(., 0)))

### THIS IS A PANEL OF ONLY THE BBLS WITH VIOLATIONS IN OUR MCI UNIVERSE
### WE SHOULD ADD BACK IN THE MCIS THAT DONT HAVE ANY VIOLATIONS ? 
