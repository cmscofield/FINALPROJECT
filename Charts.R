
library(tidyverse)
library(scales)
library(dplyr)
library(readr)
library (janitor)

# Data Question: What are the most common Projects Approved for MCIs? (Chart 1)

#### Bar Chart of top 10 most common Approved MCI Application Categories ----
top_10_MCI_Cat <- APPROVED_category_counts |>
  group_by(repair_category) |>
  summarize(total = sum(n)) |>
  slice_max(order_by = total, n = 10)

top_10_MCI_Cat |> 
  ggplot(aes(x = reorder(repair_category, total), y = total)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Top 10 Most Common Repairs Approved for MCI",
    x = "Type of Repair",
    y = "Number of Applications",
  ) +
  theme_minimal()

write_csv(top_10_MCI_Cat, "DW_top_10_MCI_Cat.csv") #This was used to make a bar chart in Datawrapper

#Data Question: How much of the cost of work is recovered through MCIs? (Chart 2)

#### Dumbbell Chart of claimed vs approved cost ----
# CS Commented out this since it's not used later on, and we're redoing the way we calculate this to get the total per buidling rather than repair -level
# Avg_MCI_Costs <- MCI_MAIN_FULL |>
#   # 1. Filter for Closing Codes GR and GP
#   filter(`CLOSE CODE` %in% c("GR", "GP")) |>
#   # 2. Convert ALLOW COST from character to numeric
#   mutate(`ALLOW COST` = as.numeric(`ALLOW COST`)) |>
#   # 3. Calculate the average for each metric
#   summarize(
#     `Average Claim Cost` = mean(`CLAIM COST`, na.rm = TRUE),
#     `Average Allow Cost` = mean(`ALLOW COST`, na.rm = TRUE),
#     `Average Monthly MCI Increase / Room` = mean(`MONTHLY MCI INCR PER ROOM`, na.rm = TRUE))

# In another life, i would've used mci_results but I need claim cost too and dont want to rewrite the whole thing.
Avg_MCI_costs_boro <- mci_results |> 
  #Filter for Closing Codes GR and GP
  # filter(`CLOSE CODE` %in% c("GR", "GP")) |>
  # group_by(`BLDG ADDRESS`,`CLOSING DATE`) %>% 
  # mutate(total_monthly_increase = sum(`MONTHLY MCI INCR PER ROOM`, na.rm = T),
  #        allowcost_num = as.numeric(`ALLOW COST`, na.rm = T),
  #        total_allow_cost = sum(allowcost_num),
  #        total_claim_cost = sum(`CLAIM COST`)) %>% 
  # ungroup() %>% 
  # mutate(
  #   Borough = case_match(
  #     substr(as.character(BBL), 1, 1),
  #     "1" ~ "Manhattan",
  #     "2" ~ "Bronx",
  #     "3" ~ "Brooklyn",
  #     "4" ~ "Queens",
  #     "5" ~ "Staten Island",
  #     .default = NA_character_)) |> 
  group_by(Borough) |> 
  #Calculate the average for each metric
summarize(
  `Average Claim Cost` = mean(total_claim_cost, na.rm = TRUE),
  `Average Allow Cost` = mean(total_allow_cost, na.rm = TRUE),
  `Average Monthly MCI Increase / Room` = mean(total_monthly_increase, na.rm = TRUE))

  #Graphing Difference between Claimed and Allowed MCI costs 
Avg_MCI_costs_boro |>
  ggplot(aes(x = reorder(Borough, -`Average Claim Cost`))) +
  geom_segment(
    aes(xend = Borough, y = `Average Allow Cost`, yend = `Average Claim Cost`),
    color = "gray60",
    linewidth = 1.5
  ) +
  geom_point(aes(y = `Average Claim Cost`, color = "Average Claim Cost"), size = 4) +
  geom_point(aes(y = `Average Allow Cost`, color = "Average Allow Cost"), size = 4) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title = "Gap Between Claimed and Allowed MCI Costs by Borough",
    x = "Borough",
    y = "Average Cost",
    color = NULL
  ) +
  theme_minimal()

  #exporting this data to make plot in datawrapper
borough_order <- c("Manhattan", "Bronx", "Brooklyn", "Queens", "Staten Island") #I want all the charts to be in the same order

DW_costs_gap_boro <- Avg_MCI_costs_boro|>
  select(Borough, `Average Allow Cost`, `Average Claim Cost`) |>
  arrange(desc(`Average Claim Cost`)) |> #ignoring the arrange by borough here for aesthetic reasons 
  write_csv("DW_mci_cost_gap_by_borough.csv") #This is used to make a dumbbell Chart in Data Wrapper 


#Data Question: Whats the average approved rent increase per unit for MCIs (Chart 3)
#Bar graph of average rent increase per borough with reference line of citywide average
Avg_MCI_costs_boro |>
  ggplot(aes(x = reorder(Borough, -`Average Monthly MCI Increase / Room`), 
             y = `Average Monthly MCI Increase / Room`)) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = scales::dollar(`Average Monthly MCI Increase / Room`, accuracy = 0.01)),
    vjust = -0.4
  ) +
  scale_y_continuous(labels = scales::dollar_format(), expand = expansion(mult = c(0, 0.15))) +
  labs(
    title = "Average Monthly MCI Rent Increase per Room by Borough",
    x = "Borough",
    y = "Monthly Increase / Room"
  ) +
  theme_minimal()

  #exporting csv for datawrapper 
DW_rent_increase <- Avg_MCI_costs_boro |>
  select(Borough, `Average Monthly MCI Increase / Room`) |>
  arrange(match(Borough, borough_order)) |> #consisten borough order
  write_csv("DW_avg_monthly_mci_increase_per_room.csv") #This is used to make a bar chart in datawrapper 

  #calculate citywide average approved rent increase - manually add reference line to bar chart
mci_results |> 
  summarise(citywide_avg = mean(total_monthly_increase, na.rm = TRUE))

# Data Question: Does the rate of serious violations per unit decrease after an MCI? (Map and Chart 4) 

mci_results_classified <- mci_results |> 
  filter(!is.na(Borough)) |> 
  mutate(
    viols_per_month_before_PERUNIT = if_else(
      is.na(viols_per_month_before_PERUNIT) & viols_per_month_before == 0,
      0, #R had coded NA when there were 0 viols per month before. Replacing with 0
      viols_per_month_before_PERUNIT
    ),
    viols_per_month_after_PERUNIT = if_else(
      is.na(viols_per_month_after_PERUNIT) & viols_per_month_after == 0,
      0,#R had coded NA when there were 0 viols per month after. Replacing with 0
      viols_per_month_after_PERUNIT
    ),
    rate_diff_PERUNIT = viols_per_month_after_PERUNIT - viols_per_month_before_PERUNIT,
    outcome = case_when(
      viols_before == 0 & viols_after == 0 ~ "No Violations",
      rate_diff_PERUNIT > 0                ~ "Increased",
      rate_diff_PERUNIT < 0                ~ "Decreased",
      .default                             = "No Change" #This is different from No Violations (ie 0 before to 0 after is different from 3 before and 3 after)
    )
  )
  #create a csv comparing the number of cases per borough were violations increased vs decreased following an MCI for datawrapper 
DW_mci_results <- mci_results_classified |> 
  count(Borough, outcome) |> 
  pivot_wider(
    names_from = outcome, 
    values_from = n, 
    values_fill = 0
  ) |> 
  arrange(match(Borough, borough_order)) |> 
  select(Borough, `Increased`, `Decreased`, `No Violations`)

write_csv(DW_mci_results, "DW_mci_results_by_borough.csv") #This is used in datawrapper for paired bar chart

  #Create a csv of rate diff by zip for mapping in datawrapper
    # Summarize by ZipCode from mci_classified
DW_rate_diff_by_zip <- mci_results_classified |> 
  mutate(ZipCode = as.character(ZipCode)) |> 
  group_by(ZipCode) |> 
  summarise(
    mean_diff       = mean(rate_diff_PERUNIT[outcome != "No Violations"], na.rm = TRUE), #calculates the mean change in violation rate for the zip code, excluding cases where violations remained at 0
    median_diff     = median(rate_diff_PERUNIT[outcome != "No Violations"], na.rm = TRUE), #calculates the median change in violation rate for the zip code, excluding cases where violations remained at 0
    total_records   = n(), #Counts the number of each outcome
    n_increased     = sum(outcome == "Increased", na.rm = TRUE),
    n_decreased     = sum(outcome == "Decreased", na.rm = TRUE),
    n_no_change     = sum(outcome == "No Change", na.rm = TRUE),
    n_no_violations = sum(outcome == "No Violations", na.rm = TRUE),
    .groups         = "drop"
  ) |> 
  mutate(   #codes NaN as NA for datawrapper to interpret
    mean_diff   = if_else(is.nan(mean_diff), NA_real_, mean_diff),
    median_diff = if_else(is.nan(median_diff), NA_real_, median_diff))

write_csv(DW_rate_diff_by_zip, "DW_rate_diff_by_zip.csv") #This is used to make the map of average rate of change by zip code in Datawrapper




############ Not Used: 

# Option - Bar Chart of MCI Applications by Category
APPROVED_category_counts |> 
  ggplot(aes(x = reorder(repair_category, n), y = n)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Most Common Types of Repair Approved for MCIs",
    x = "Type of Repair",
    y = "Number of Applications"
  ) +
  theme_minimal()


#Option - Top MCI Type by Borough with average approved costs
#Top 5 approved repair categories within each borough with average approved costs 
top_5_per_boro <- APPROVED_category_counts |>
  filter(!is.na(Borough)) |> 
  group_by(Borough) |>
  slice_max(order_by = n, n = 5, with_ties = FALSE) |>
  ungroup()

boroughs <- unique(top_5_per_boro$Borough)

#bar chart for each borough
borough_plots <- map(boroughs, function(b) {
  top_5_per_boro |>
    filter(Borough == b) |>
    ggplot(aes(x = reorder(repair_category, n), y = n)) +
    geom_col(fill = "steelblue") +
    geom_text(
      aes(label = scales::dollar(avg_allow_cost, accuracy = 1)),
      hjust = -0.15,
      size = 3.5
    ) +
    coord_flip() +
    labs(
      title = paste("Top 5 Types of MCI Repairs in", b, "and Average Approved Cost"),
      x = "Type of Repair",
      y = "Number of Applications"
    ) +
    theme_minimal()})
names(borough_plots) <- boroughs #name each plot 
borough_plots #view plots

DW_top_5_per_boro <- top_5_per_boro |> 
  select(Borough, repair_category, n) |> 
  pivot_wider(
    names_from = Borough,
    values_from = n
  ) |> 
  # Order rows by total appearances/volume across boroughs
  mutate(total_n = rowSums(across(-repair_category), na.rm = TRUE)) |> 
  arrange(desc(total_n)) |> 
  select(-total_n)

write_csv(DW_top_5_per_boro, "DW_top_5_MCI_per_boro.csv") 


#Data Q: What are the most costly types of Repairs approved for MCIs? 
avg_cost_by_cat <- mci_by_cat |>
  filter(`CLOSE CODE` %in% c("GR", "GP"), !is.na(repair_category)) |>
  mutate(`ALLOW COST` = as.numeric(`ALLOW COST`)) |>
  group_by(repair_category) |>
  summarize(
    n_cases = n(),
    `Average Claim Cost` = mean(`CLAIM COST`, na.rm = TRUE),
    `Average Allow Cost` = mean(`ALLOW COST`, na.rm = TRUE),
    `Average Monthly Increase / Room` = mean(`MONTHLY MCI INCR PER ROOM`, na.rm = TRUE)
  ) |>
  arrange(desc(`Average Claim Cost`))

#export for datawrapper 
DW_avg_cost_by_cat <- mci_by_cat |>
  filter(`CLOSE CODE` %in% c("GR", "GP"), !is.na(repair_category)) |>
  mutate(`ALLOW COST` = as.numeric(`ALLOW COST`)) |>
  group_by(repair_category) |>
  summarize(
    n_cases = n(),
    `Average Claim Cost` = mean(`CLAIM COST`, na.rm = TRUE),
    `Average Allow Cost` = mean(`ALLOW COST`, na.rm = TRUE),
    `Average Monthly Increase / Room` = mean(`MONTHLY MCI INCR PER ROOM`, na.rm = TRUE)
  ) |>
  arrange(desc(`Average Claim Cost`))

write_csv(DW_avg_cost_by_cat, "DW_avg_cost_by_cat.csv") #This is used to make a bar graph in datawrapper 


#### Cristina's random shit to show rachel  ----
#Data Q: How does the size (dollar amount) of requested repairs compare to the change in violations?
allow_cost_vs_rate <- ggplot(mci_results) +
  geom_point(aes(x= rate_diff_PERUNIT, y = total_allow_cost), colour = "steelblue", fill = "steelblue")+
  labs(
    x = "Change in Class C Violations (per unit, per month)",
    y = "Total Repair Cost ($10,000s)",
    title = "Money spent on MCI Repairs have generally negligible impacts on immediately hazardous violation rates",
    subtitle = "Change in Class C violations per unit per month versus total repair cost"
  )+
  scale_y_continuous(
    labels = label_number(scale = 1e-4))+
  theme_minimal()
print(allow_cost_vs_rate)

#Data Q: How does the size (dollar amount) of allowed rent increases compare to the change in violations?
monthlyincrease_vs_rate <- ggplot(mci_results) +
  geom_point(aes(x=rate_diff_PERUNIT, y = total_monthly_increase), colour = "steelblue", fill = "steelblue")+
  labs(
    x = "Change in Class C Violations (per unit, per month)",
    y = "Allowed Monthly Increase",
    title = "Money money money -biebs",
    subtitle = "Change in Class C violations per unit per month versus allowable monthly rent increases per room"
  )+
  scale_y_continuous(
    labels = label_number(scale = 1e-4))+
  theme_minimal()
print(monthlyincrease_vs_rate)


#Data Q: How does the size of MCI approvals change over time
mci_over_time <- ggplot(mci_results) +
  geom_point(aes(x= MCI_Closing_Date, y = total_allow_cost), colour = "steelblue", fill = "steelblue")+
  labs(
    x = "Change in Class C Violations (per unit, per month)",
    y = "Allowed Monthly Increase",
    title = "Money money money -biebs",
    subtitle = "Change in Class C violations per unit per month versus allowable monthly rent increases per room"
  )+
  scale_y_continuous(
    labels = label_number(scale = 1e-4, suffix = "10000")) +
  theme_minimal()
print(mci_over_time)

