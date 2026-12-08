
library(tidyverse)
# Data Question: What are the most common Projects Approved for MCIs? 

    # Option - Bar Chart of MCI Applications by Category (Note, category_counts is not yet filtered for approved only)
category_counts |> 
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
top_10_MCI_Cat <- category_counts |>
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

  #Option - Top MCI Type by Borough 

#Top 5 repair categories within each borough
top_5_per_boro <- category_counts |>
  filter(!is.na(Borough)) |> 
  group_by(Borough) |>
  slice_max(order_by = n, n = 5, with_ties = FALSE) |>
  ungroup()

boroughs <- unique(top_5_per_boro$Borough)

#bar chart for each borough
borough_plots <- map(boroughs, function(b) {
  top_5_MCI_per_boro |>
    filter(Borough == b) |>
    ggplot(aes(x = reorder(repair_category, n), y = n)) +
    geom_col(fill = "steelblue") +
    coord_flip() +
    labs(
      title = paste("Top 5 Types of MCI Repairs in", b),
      x = "Type of Repair",
      y = "Number of Applications"
    ) +
    theme_minimal()})
names(borough_plots) <- boroughs #name each plot 
borough_plots #view plots

  #Percent MCI per borough 

top_5_per_boro_percent <- category_counts |>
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




