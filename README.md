# Group 4
Ben, Katelyn, Carter, Madeline, Lauren

Our team agreement is [here](https://github.com/katecd/TeamagreementGroup4/blob/main/TeamAgreement.pdf)

Our data dictionary is [here](https://github.com/katecd/Group4/blob/main/docs/data_dictionary.pdf)

Our final paper is [here](https://github.com/katecd/Group4/blob/1fb072cf34e965a6277fe526758f65e110ec43e6/docs/Group4_FinalPaper.pdf)

# Project Description
We examined the effects of life history traits on the intrinsic vulnerability of Anadromous fishes. We selected four unique life history traits: longevity in the wild (years), age at maturity (years), fecundity (eggs per reproductive cycle), and body length (cm). We analyze how these four traits affect three vulnerability classes of fish. We raised 2 competing hypotheses and a null. First, we hypothesized that larger-bodied, slower-living fish are more vulnerable. Secondly, we hypothesized that the high fecundity of fishes with “slower” life history traits offsets their low population turnover, so smaller-bodied, faster-lived fishes with lower fecundity are more vulnerable. Lastly, we hypothesized that body size does not predict vulnerability. 

# Data Source
The data used for this study was sourced from FishBase, and obtained through the accompanying rfishbase package using Rstudio. Users can access the data by installing the rfishbase package directly from the package website (https://docs.ropensci.org/rfishbase/) into their R. Once downloaded, users can explore large, diverse datasets in Rstudio and select specific tables. FishBase is a global database containing many different fish related datasets including information on species, life history, morphology, and more. 

**FishBase Citation:** Froese, R., & Pauly, D. (Eds.). (2026). FishBase. World Wide Web electronic publication. https://www.fishbase.org/ (June 2026).

**rfishbase Citation:** C. Boettiger, D. T. Lang and P. C. Wainwright. "rfishbase: exploring, manipulating and visualizing FishBase data from R". In: _Journal of Fish Biology_ 81.6 (Nov. 2012), pp. 2030-2039. DOI: 10.1111/j.1095-8649.2012.03464.x

# Order to Run Scripts
The order in which to run our scripts to reproduce our study is as follows:

1. 01_download_data.R
    * Downloads FishBase records using rfishbase.

2. 02_clean_data.R
    * Cleans and filters species records.

3. 03_explore.R
    * Produces exploratory analyses and summary statistics.

4. 04_models.R
    * Fits statistical models testing the study hypotheses.

5. 05_figures.R
    * Generates figures and tables used in the report. 

# Required R Packages
The following R packages were used to access, clean, run analysis on, and visualize the data:

* broom
* dplyr
* flextable
* ggplot2
* Hmisc
* patchwork
* pwr
* rfishbase
* tidyverse

