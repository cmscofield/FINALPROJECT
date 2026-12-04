# After this, there are some that are still NA's: we remove these four observations

#`BLDG ADDRESS`               `CLOSING DATE` total_allow_cost total_monthly_increase Borough Neighborhood `CLOSE CODE`
# 30 POST AVE, NEW YORK, NY 1… 06/01/2023                   NA                   NA   Manhat… Inwood and … GP          
# 675 E 234TH ST, BRONX, NY 1… 07/21/2025                   NA                   NA   Bronx   Northeast B… GP          
# 178 OCEAN PKWY, BROOKLYN, N… 09/28/2023                   NA                   20.9 Brookl… Borough Park GR          
# 99 NASSAU AVE, BROOKLYN, NY… 04/10/2026                   NA                   NA   Brookl… Greenpoint   GR 





# Separate by violation Class
C_viols_by_bbl <- HCV_raw %>% filter(Class=="C") %>% 
  mutate(InspectionDate = (as.Date(InspectionDate, format = "%m/%d/%Y")),
         Inspection_MY = paste0(month(InspectionDate),'/', year(InspectionDate))) %>% 
  group_by(BBL, InspectionDate) %>% 
  add_count(InspectionDate, name = "num_viols") %>% 
  pivot_wider(names_from = Inspection_MY, values_from = num_viols)
write_csv(C_viols_by_bbl %>% head(100), "C_viols_by_bbl_SCRATCH.csv")
# B_viols_by_bbl<-HCV_raw %>% filter(Class=="B")%>% 
# group_by(BBL, InspectionDate) %>% 
#   count(name = "num_viols", HouseNumber, StreetName,Borough, Postcode)
# 
# A_viols_by_bbl<-HCV_raw %>% filter(Class=="A")%>% 
# group_by(BBL, InspectionDate) %>% 
#   count(name = "num_viols", HouseNumber, StreetName,Borough, Postcode)


# Bring HCV Violations Data to MCI Data 
merged_df <- left_join(C_viols_by_bbl, MCI_per_bldg, by = c("BBL"), relationship = "many-to-many")