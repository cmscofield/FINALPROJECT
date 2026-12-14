### About this repository
This repository contains the code used in the analysis for the article, ["What is the Rent (Increase) Even For?"](https://medium.com/@cms10172/what-is-the-rent-increase-even-for-943c39d6c584?sharedUserId=cms10172). We measure the impact of major capital improvements (MCIs) on housing safety, vis-a-vis the incidence of housing code violations following an approved MCI.
MCI data is provided in this repo, but you will need to download some open-source data yourself (details below). 

With questions/comments, please reach out to cristina.scofield@nyu.edu or rachel.boose@nyu.edu All errors are our own. 

### Data Information:

##### Major Capital Improvement Data
MCI Data (the Major Capital Improvement (MCI) Closed Case Report) can be found from NY State HCR [here](https://hcr.ny.gov/office-rent-administration-transparency-initiative). We used Google Gemini to convert these PDFs to usable CSV files. We used [geocoder.nyc](https://geocoder.nyc) to source Latitude/Longitude, BBL, and BINs for each of the buildings in our MCI dataset in addition to some manual coding.
We've provided this cleaned, usable, and coded MCI data in the file "mci_addresses_w_binbbl-cleaned-and-coded.csv".

##### Housing Code Violations Data
Housing Code Violations data is very large. You can download violations via [NYC Open Data's Housing Maintenance Code Violations](https://data.cityofnewyork.us/Housing-Development/Housing-Maintenance-Code-Violations/wvxf-dwi5/about_data) dataset. We use violations data from January 1, 2018 - November 29, 2026 in our analysis. To exactly replicate our analysis, you can download the vioaltions data we used [here](https://drive.google.com/file/d/16ErRlpyvGtiEgiXb1fF-MdLerWJiCeD9/view?usp=sharing) and [here](https://drive.google.com/file/d/1kRtUdrXWOX5o0Hdc66_n5oxZB4c_7U_5/view). You'll need both files, and they're both read in in 'mci_hcv_merge.R'.

##### NYC Primary Land Use Tax Lot Output (PLUTO) Data
The most recent PLUTO release is version 26v2, which was used in our analysis. All PLUTO and MapPLUTO files can be downloaded from the Department of City Planning [here](https://www.nyc.gov/content/planning/pages/resources/datasets/mappluto-pluto-change).

### Script Information:
After downloading necessary data listed above, you should source the "main.R" script. This will run:

1. "mci_cleaning.R" : Wrangles MCI data into the right format for analysis, writes the dataframe of approved MCIs used in later scripts. Also categorizes MCIs by their repair categories.
1. "mci_hcv_merge.R": This is where most of the data analysis happens. We find how many violations occurred in each approved MCI building before and after its first recorded MCI. There's also an additional unused analysis about the timing of violations relative to the MCI close date.
1. "Charts.R": Creates some mock-ups of charts and writes the relevant csvs used for the figures in the blog post.

