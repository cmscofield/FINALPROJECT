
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

Avg_MCI_costs_boro <- mci_results |> 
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

