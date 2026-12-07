### About this repository
This repository contains the code used in the analysis for the article, [blog post](link here). We measure the impact of major capital improvements (MCIs) on housing safety, vis-a-vis the incidence of housing code violations following an approved MCI.
Most data is provided in this repo, but you will need to download housing code violations yourself (details below). 

With questions/comments, please reach out to cristina.scofield@nyu.edu or rachel.boose@nyu.edu All errors are our own. 

#### Data Information:

##### Major Capital Improvement Data
MCI Data (the Major Capital Improvement (MCI) Closed Case Report) can be found from NY State HCR [here](https://hcr.ny.gov/office-rent-administration-transparency-initiative).

We used Google Gemini to convert these PDFs to usable CSV files.

We used [geocoder.nyc](https://geocoder.nyc) to source Latitude/Longitude, BBL, and BINs for each of the buildings in our MCI dataset in addition to some manual coding.
The output of this is the file "mci_addresses_w_binbbl.csv".

##### Housing Code Violations Data
Housing Code Violations data is very large. You can download violations via [NYC Open Data's Housing Maintenance Code Violations](https://data.cityofnewyork.us/Housing-Development/Housing-Maintenance-Code-Violations/wvxf-dwi5/about_data) dataset. 

##### Property Address Directory
The Most recent Release of Property Address Data is version 26D, released in November 2026, which was used in our analysis. All PAD files can be downloaded from [NYC Open Data's Property Address Directory](https://data.cityofnewyork.us/City-Government/Property-Address-Directory/bc8t-ecyu/about_data).

##### NYC Primary Land Use Tax Lot Output (PLUTO) Data
The most recent PLUTO release is version 26v2, which was used in our analysis. All PLUTO and MapPLUTO files can be downloaded from the Department of City Planning [here](https://www.nyc.gov/content/planning/pages/resources/datasets/mappluto-pluto-change).

