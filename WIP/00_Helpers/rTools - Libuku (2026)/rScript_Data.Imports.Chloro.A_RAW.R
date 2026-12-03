### ### ###
# Author: LIBIKU Victor
# Created: 21/08/2026 - v01
# Updated: 21/08/2026 - v01
# Contributors: MALETKY Erich
### ### ###


### Project Identifier ... ####
nsScriptID <- "Import.ChlA.RAW"



### 3rd Party R Library Imports ... ####
vsReqLibs <- base::c(
  "devtools", "ggplot2", "readxl", "dplyr" # , "here", "tidyverse"
)
for(lib in vsReqLibs) {
  if (!base::require(lib, character.only = T, quietly = T)) {
    base::cat("--> Installing required R Prject Library [", lib, "] ...\n")
    utils::install.packages(lib, quiet = T)
    ## base::suppressPackageStartupMessages(
    ##   base::library(lib, character.only = T)
    ## )
  }
}


### Data Imports ... ####
nsFileChlaRAW <- "Chlorophyll-a at 23_S [Feb 2002 to Dec 2023].xlsx"
nsFilePathChlaRAW <- base::file.path(nsDirDATA, "rRAW", nsFileChlaRAW)
dfChlaRAW <- readxl::read_xlsx(
  nsFilePathChlaRAW, sheet = "R_Ready_Chl_a"
)

## # Data validation (minor data checks)
## str(dfChlaRAW)  
## head(dfChlaRAW, 14)
## summary(dfChlaRAW)



### Data Wrangling ... ####
# Clean data (remove any observation not needed for analysis) ...
dfChlaCLEAN <- dfChlaRAW |>
  dplyr::filter(Cal_Tot_Chl != -99)








