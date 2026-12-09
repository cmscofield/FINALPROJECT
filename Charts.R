
library(tidyverse)
library(scales)
# Data Question: What are the most common Projects Approved for MCIs? 

    # Option - Bar Chart of MCI Applications by Category (Note, category_counts is not yet filtered for approved only)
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

  # Option - Bar Chart of top 10 most common MCI Application Categories 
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

  #Option - Top MCI Type by Borough with average approved costs

#Top 5 repair categories within each borough with average approved costs 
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

  #Percent MCI per borough 

top_5_per_boro_percent <- APPROVED_category_counts |>
  filter(!is.na(Borough)) |> 
  group_by(Borough) |>
  mutate(pct = n / sum(n)) |>
  slice_max(order_by = n, n = 5, with_ties = FALSE) |>
  ungroup()

#bar chart for each borough
borough_plots_percent <- map(boroughs, function(b) {
  top_5_per_boro_percent |>
    filter(Borough == b) |>
    ggplot(aes(x = reorder(repair_category, n), y = n)) +
    geom_col(fill = "steelblue") +
    coord_flip() +
    geom_text(
      aes(label = scales::dollar(avg_allow_cost, accuracy = 1)),
      hjust = -0.15,
      size = 3.5
    ) +
    labs(
      title = paste("5 Most Common MCI Repairs in", b),
      x = "Type of Repair",
      y = "Percent of Applications"
    ) +
    theme_minimal()})
names(borough_plots_percent) <- boroughs #name each plot 
borough_plots_percent #view plots


# Data Q: Does the rate of serious violations per unit decrease after an MCI? 
#This shows that in the Bronx, Brooklyn, Queens, and Staten Island, the rate of violations post MCI is more often greater than zero (increasing).
mci_results |> 
  filter(!is.na(rate_diff_PERUNIT), !is.na(Borough)) |> 
  count(Borough, decrease_viol = rate_diff_PERUNIT < 0) |> #counting cases where the difference between violation rate pre MCI and violation rate post MCI is negative (decreasing violations)
  ggplot(aes(x = Borough, y = n, fill = decrease_viol)) +
  geom_col(position = "dodge") +
  labs(
    title = "Rate Difference Per Unit (< 0) by Borough",
    x = "Borough",
    y = "Number of Applications",
    fill = "decrease_viol < 0"
  ) +
  theme_minimal()
      #Shows violations per unit per month 

#Data Q: Whats the average approved cost for MCIs
Avg_MCI_Costs <- MCI_MAIN_FULL |>
  # 1. Filter for Closing Codes GR and GP
  filter(`CLOSE CODE` %in% c("GR", "GP")) |>
  # 2. Convert ALLOW COST from character to numeric
  mutate(`ALLOW COST` = as.numeric(`ALLOW COST`)) |>
  # 3. Calculate the average for each metric
  summarize(
    `Average Claim Cost` = mean(`CLAIM COST`, na.rm = TRUE),
    `Average Allow Cost` = mean(`ALLOW COST`, na.rm = TRUE),
    `Average Monthly MCI Increase / Room` = mean(`MONTHLY MCI INCR PER ROOM`, na.rm = TRUE))

Avg_MCI_costs_boro <- MCI_MAIN_FULL |> 
  #Sort by borough
  mutate(
    Borough = case_match(
      substr(as.character(BBL), 1, 1),
      "1" ~ "Manhattan",
      "2" ~ "Bronx",
      "3" ~ "Brooklyn",
      "4" ~ "Queens",
      "5" ~ "Staten Island",
      .default = NA_character_)) |> 
  group_by(Borough) |> 
  #Filter for Closing Codes GR and GP
  filter(`CLOSE CODE` %in% c("GR", "GP")) |>
  #Convert ALLOW COST from character to numeric
  mutate(`ALLOW COST` = as.numeric(`ALLOW COST`)) |>
  #Calculate the average for each metric
summarize(
  `Average Claim Cost` = mean(`CLAIM COST`, na.rm = TRUE),
  `Average Allow Cost` = mean(`ALLOW COST`, na.rm = TRUE),
  `Average Monthly MCI Increase / Room` = mean(`MONTHLY MCI INCR PER ROOM`, na.rm = TRUE))

#Graphing average claim costs vs average allow cost 
Avg_MCI_costs_boro |>
  select(Borough, `Average Claim Cost`, `Average Allow Cost`) |>
  pivot_longer(
    cols = -Borough,
    names_to = "Cost_Type",
    values_to = "Amount"
  ) |>
  ggplot(aes(x = Borough, y = Amount, fill = Cost_Type)) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title = "Average Claimed vs. Allowed MCI Cost by Borough",
    x = "Borough",
    y = "Average Cost",
    fill = NULL
  ) +
  theme_minimal()

#Difference between Claimed and Allowed MCI costs 
##THIS WOULD BE INTERESTING TO LOOK AT PRE AND POST HSTPA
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

#Data Q: Whats the average approved rent increase per unit for MCIs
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

