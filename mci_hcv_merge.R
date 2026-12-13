#### Overview ====
# This script incorporates housing code violation data into this analysis. 

# First, we look at instances of open violations when an MCI was granted 
# Second, we build a balanced panel at +/- 5 years from close date to compare the incidence of violations before and after the MCI

####        =====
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
# Merging by both bbl and bin to avoid instances of a singular building matching to the entire tax lot (like Peter Cooper Village)
mci_hcvs <- HCV_raw %>% 
  filter(BBL %in% Approved_MCI_BBLS$BBL) %>% 
  # Some BBLs have multiple BINs; there's specific ones we want.
  filter(BIN %in% Approved_MCI_BINS$BIN) %>% 
  mutate(insp_date = mdy(InspectionDate),
         cert_date = mdy(CertifiedDate),
         status_date = mdy(CurrentStatusDate),
         # get an end date for the violation: if its open, 2099, if it's closed, the certified date
         viol_end_date = case_when(
           ViolationStatus == "Open" ~ as.Date("2099-12-31"),
           !is.na(cert_date) ~ cert_date,
           TRUE ~ status_date))


# First, get cleaned one row per bldg per close date from MCIs, and ONLY granted MCIs
MCI_approved_unique <- MCI_per_bldg %>% filter(`CLOSE CODE` != "DE", `CLOSE CODE` != "VO") %>% select(!c(`ALLOW COST`,`MONTHLY MCI INCR PER ROOM`,allowcost_num)) %>% unique()
  
# Summ Stat: How many buildings have more than one MCI app? There are 80 buildings that have more than 2 applications over different dates
print(MCI_approved_unique %>% count(`BLDG ADDRESS`) %>% filter(n>1))

# Now, we find instances where the MCI was approved while the violation was open : 
# This looks like Violation Inspection Date < MCI Close Date < Viol end date, merging in MCIs (wide)
# Adding in unit counts to normalize to violations per unit
# (We have to add `MCI_approved_unique` here to get MCI characteristics; right now, `mci_hcvs` only has violations data)
mci_with_open_viol <- mci_hcvs %>% merge(MCI_approved_unique %>% mutate(`CLOSING DATE`=mdy(`CLOSING DATE`)), by = c("BBL")) %>% 
  filter(`CLOSING DATE` < viol_end_date & `CLOSING DATE` > insp_date) %>% 
  filter(Class == "C") %>% 
  inner_join(unit_counts, by = "BBL")


# List of buildings with an MCI closing while a Class C was open (total and by rate per unit):
list_of_builds_ClassC <- mci_with_open_viol %>% 
  group_by(`BLDG ADDRESS`, `CLOSING DATE`) %>% 
  mutate(n_viol = n(),
         n_viol_perunit = n_viol/unitstotal) %>% 
  select(`BLDG ADDRESS`, `CLOSING DATE`, n_viol, n_viol_perunit, unitstotal, BBL) %>% 
  unique()


#### RQ 2: How does Class C incidence compare before and after the MCI?
# Sometimes, there are buildings with more than one MCI application. In this case, we compare violations pre/post the FIRST approved MCI only.
mci_first_only <- MCI_approved_unique %>% arrange(`CLOSING DATE`) %>% distinct(`BLDG ADDRESS`, .keep_all = T)

# We'll construct a balanced panel covering each building
# Though there's 80 buildings with multiple MCI apps, we're counting only the first. Future work could look more closely at these 80 buildings.
count_c_viols_year <- HCV_raw %>% filter(Class=="C") %>% 
  filter(BBL %in% Approved_MCI_BBLS$BBL) %>% 
  filter(BIN %in% Approved_MCI_BBLS$BIN) %>% 
  mutate(InspectionDate = mdy(InspectionDate),
         inspectionyear = year(InspectionDate),
         inspectionmonth = month(InspectionDate),
         inspectionYM = inspectionyear*100 + inspectionmonth) %>% 
  group_by(BBL, BIN, inspectionYM) %>% 
  summarise(n_violations = n()) %>% 
  ungroup() %>% 
  # Define a unique identifier of cat(BBL, BIN) so that the panelization next works better
  mutate(BBLBIN = paste0(BBL, "-", BIN))

panel_mcis <- panel_data(count_c_viols_year, id = BBLBIN, wave = inspectionYM) %>% 
  ungroup() %>% 
  complete(BBLBIN, inspectionYM) %>% #Completing using our unique identifier (this fixed an issue of a bunch of NAs being improperly produced when we pivoted wider in L89)
  group_by(BBLBIN) %>% 
  fill(`BIN`, .direction = 'downup') %>%
  fill(`BBL`, .direction = 'downup') %>% 
  mutate(n_violations = if_else(is.na(n_violations), 0, n_violations)) %>% 
  pivot_wider(names_from = inspectionYM, values_from = n_violations) %>% 
  inner_join(unit_counts, by = "BBL") # If a building doesn't have any violations, it won't appear in this panel. It comes back into the mix to show zero obs later. This also means that buildings without violations don't get matched to their unit counts.


# Now, taking this wide panel and merging it into the dataframe of our MCI buildings with aggregated to a row per building and per closing date. (not at the individual repair level)
mcis_violations_wide <- mci_first_only %>% 
  full_join(panel_mcis, by = c("BBL", "BIN")) %>% 
  #filter(!is.na(`BLDG ADDRESS`)) %>%  # When we merged, we got 123 rows with BBLs but no Address. These were all BBLs of buildings that were denied MCIS so we filter them out.
  mutate(across(where(is.numeric), ~ replace_na(., 0))) %>% 
  mutate(MCI_Closing_Date = as.Date(`CLOSING DATE`, format = "%m/%d/%Y"),
         MCI_Close_Year = year(MCI_Closing_Date),
         MCI_Close_Month = month(as.Date(MCI_Closing_Date)),
         MCI_Close_YM = MCI_Close_Year*100 + MCI_Close_Month,
         mci_row_id = row_number())

#. Pivot longer to get pre/post counts (used w gemini)
pre_post_summary <- mcis_violations_wide %>%
  # Select just the row ID, MCI close date (formatted), and the wide selection of inspection years.
  select(mci_row_id, MCI_Close_YM, matches("^[0-9]{6}$")) %>%
  pivot_longer(
    cols = matches("^[0-9]{6}$"),
    names_to = "viol_ym",
    values_to = "viol_count"
  ) %>%
  mutate(
    viol_ym = as.integer(viol_ym),
    MCI_Close_YM = as.integer(MCI_Close_YM)
  ) %>%
  group_by(mci_row_id) %>%
  summarise(
    # Total violations recorded strictly before the MCI closing month
    viols_before = sum(viol_count[viol_ym < MCI_Close_YM], na.rm = TRUE),
    months_before = sum(viol_ym < MCI_Close_YM),
    
    # Total violations recorded in or after the MCI closing month
    viols_after = sum(viol_count[viol_ym >= MCI_Close_YM], na.rm = TRUE),
    months_after = sum(viol_ym >= MCI_Close_YM),
    
    # Normalize to monthly violation rates
    viols_per_month_before = viols_before / months_before,
    viols_per_month_after  = viols_after / months_after,
    
    # Change in monthly violation rate (negative = improvement / fewer violations)
    rate_diff = viols_per_month_after - viols_per_month_before,
    .groups = "drop"
    
  )

# 3. Join the summary columns back to your original MCI metadata
mci_results <- mcis_violations_wide %>%
  select(-matches("^[0-9]{6}$")) %>% # Drop the 107 monthly columns for a clean output table
  left_join(pre_post_summary, by = "mci_row_id") %>% 
  mutate(
    # Normalize to PERUNIT monthly violation rates
    viols_per_month_before_PERUNIT = (viols_before/unitstotal) / (months_before),
    viols_per_month_after_PERUNIT  = (viols_after/unitstotal) / (months_after),
    rate_diff_PERUNIT = viols_per_month_after_PERUNIT - viols_per_month_before_PERUNIT
  )

# Just raw Class C viols
summary(mci_results$rate_diff)
# Normalized to building's unit count.
summary(mci_results$rate_diff_PERUNIT)

# Double check that buildings with 0 violations before/after truly have no violations (and it's not a matching issue). 
zero_viols <- mci_results %>% filter(viols_before == 0 & viols_after == 0) %>% 
  select(`BLDG ADDRESS`, BBL, BIN, viols_before, viols_after, rate_diff, unitstotal, rate_diff_PERUNIT) %>% 
  mutate(is_in_hcv = (BBL %in% (HCV_raw %>% filter(Class == "C") %>% select(BBL))))
# Yes ! Bless. These are the same 75 values for which we hae NaN in the per unit rate diff. 
# Because we add unit counts to the buildings with violations, the buildings with no violations never get matched a unit count, so are assigned unitstotal=0, leading to the NaN. 
# If we want, we can make their per unit rate_diff = 0 


