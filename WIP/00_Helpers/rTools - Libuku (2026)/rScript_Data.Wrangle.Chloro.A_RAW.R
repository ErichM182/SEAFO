### ### ###
# Author: LIBIKU Victor
# Created: 21/08/2026 - v01
# Updated: 21/08/2026 - v01
# Contributors: MALETKY Erich
### ### ###


### Project Identifier ... ####
nsScriptID <- "Wrangle.ChlA.RAW"


# 1 - Project Helpers (scripts & custom R functions) ...
# R Project Scripts ...

# R Functions ...
rcfCalcMeanStats <- "RCF_Stats.Calc.Mean.SE.SD.CI.R"
rcfRemOLsViaIQR  <- "RCF_Data.Remove.Outliers.Via.IQR.R"



### 2 - Third Party R Library Imports ... ####
vsReqLibs <- base::c(
  "devtools", "ggplot2", "readxl", "dplyr", "lubridate" #, "here", "tidyverse"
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



### 2 - Data Exploration ... ####
base::names(dfChlaCLEAN)
# base::summary(dfChlaCLEAN$Depth_m)

### 2.1 - Variable Normalization ... ####
dfChlaCleanNORM <- dfChlaCLEAN |>
  dplyr::mutate(
    Stations_nm = Station_nm * -1,
    Depths_m = base::round(Depth_m * -1, 0),
    Years = lubridate::year(lubridate::ymd(Sampling_Date)),
    Months = lubridate::month(lubridate::ymd(Sampling_Date))
  )
summary(dfChlaCleanNORM)


### 2.2 - DEPTH Bins ... ####
dfChlaBinsDEPTH <- dfChlaCleanNORM |>
  dplyr::mutate(
    Depth_Bins_5m = dplyr::case_when(
      Depths_m < 5 ~ 0, 
      Depths_m >= 5 &  Depths_m < 10 ~ 5,
      Depths_m >= 10 & Depths_m < 15 ~ 10,
      Depths_m >= 15 & Depths_m < 20 ~ 15,
      Depths_m >= 20 & Depths_m < 25 ~ 20,
      Depths_m >= 25 & Depths_m < 30 ~ 25,
      Depths_m >= 30 & Depths_m < 35 ~ 30,
      Depths_m >= 35 ~ 35
    ),
    Depth_Bins_10m = dplyr::case_when(
      Depths_m < 10 ~ 0, 
      Depths_m >= 10 & Depths_m < 20 ~ 10,
      Depths_m >= 20 & Depths_m < 30 ~ 20,
      Depths_m >= 30 ~ 30
    )
  )
## head(dfChlaBinsDEPTH, 14)
## hist(dfChlaBinsDEPTH$Depth_Bins_5m)
## hist(dfChlaBinsDEPTH$Depth_Bins_10m)
## summary(dfChlaBinsDEPTH$Depth_Bins_5m)
## summary(dfChlaBinsDEPTH$Depth_Bins_10m)
## table(dfChlaBinsDEPTH$Depth_Bins_5m)
## table(dfChlaBinsDEPTH$Depth_Bins_10m)


### 2.3 - Remove all ZERO Chl-A Observations ... ####
dfChlaSansZERO <- dfChlaBinsDEPTH |>
  dplyr::filter(
    Cal_Tot_Chl > 0
  )


### 2.4 - Remove Outliers from Chl-A Obs. ... ####
# TODO: Use inter-quartile range (best approach) !!!
base::source(base::file.path(nsDirUtils, rcfRemOLsViaIQR))
dfChlaSansOLs.via.IQR <- rcf_data.remove.outliers.via.iqr(
  dfIN = dfChlaSansZERO, ssVarY = "Cal_Tot_Chl", ssVarGRP = "Stations_nm"
)


### 2.5 - Calculate Central Tendency Statistics ... ####
base::class(dfChlaSansOLs.via.IQR)
base::names(dfChlaSansOLs.via.IQR)
base::source(base::file.path(nsDirUtils, rcfCalcMeanStats))
dfChlaStatsMeansYSD <- rcf_stats.calc.mean.se.sd.ci(
  dfIN = base::as.data.frame(dfChlaSansOLs.via.IQR), sMeanVar = "Cal_Tot_Chl", 
  sMeanVarShort = "Chla", vsGroupVars = c("Years", "Stations_nm", "Depth_Bins_10m"),
  iDeciPlaces = 7, bRemNA = F, bSortData = T, viSortTypeGroupVars = c(1, 1, 1)
)
dfChlaStatsMeansYSD



### 2.7 - Outputs Clean-up ... ####
rm(
  dfChlaRAW, dfChlaCleanNORM, dfChlaBinsDEPTH ## , dfChlaCLEAN
) 


