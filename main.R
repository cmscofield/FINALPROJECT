library(tidyverse)

source("./mci_cleaning.R")
source("./mci_hcv_merge.R")
source("./Charts.R")
# 6 mins presentations
# Block of text on slide will get u points off
# Dont have to call out processees in QGIS like before
# Blog post should be double ish what you had for assignemtns 1, 2 (soft max of 15 mins)

# Print out numbers quoted in blog post:

# Total monthly rent increases
print(summary(mci_results$total_monthly_increase))
# Total allowed costs 
print(summary(mci_results$total_allow_cost))
# Claimed cost
print(summary(mci_results$total_claim_cost))

# Share of costs approved:
mean(mci_results$total_allow_cost/mci_results$total_claim_cost, na.rm = T)

# Share of buildings where violations increased:
(mci_results %>% filter(rate_diff_PERUNIT>0) %>% count())/(mci_results %>% count())


# Architectural and Engineering category averages:
summary((APPROVED_category_counts %>% filter(repair_category== "Architectural & Engineering Services"))$avg_allow_cost)
summary((APPROVED_category_counts %>% filter(repair_category== "Architectural & Engineering Services"))$avg_monthly_inc_per_room)
