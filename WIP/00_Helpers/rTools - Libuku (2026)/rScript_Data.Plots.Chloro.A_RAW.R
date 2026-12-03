### ### ###
# Author: LIBIKU Victor
# Created: 21/08/2026 - v01
# Updated: 21/08/2026 - v01
# Contributors: MALETKY Erich
### ### ###


### Project Identifier ... ####
nsScriptID <- "Plots.ChlA.RAW"



### ### 1 - Third Party R Library Imports ... ####
### vsReqLibs <- base::c(
###   "devtools", "ggplot2", "readxl", "dplyr" # , "here", "tidyverse"
### )
### for(lib in vsReqLibs) {
###   if (!base::require(lib, character.only = T, quietly = T)) {
###     base::cat("--> Installing required R Prject Library [", lib, "] ...\n")
###     utils::install.packages(lib, quiet = T)
###     ## base::suppressPackageStartupMessages(
###     ##   base::library(lib, character.only = T)
###     ## )
###   }
### }



### 2 - Explore Plots - DEPTH ... ####

### 2.1 - Select Plots Data ... ####
dfChlaPLOTS <- dfChlaSansOLs.via.IQR
str(dfChlaPLOTS)
names(dfChlaPLOTS)
hist(dfChlaPLOTS$Cal_Tot_Chl)
table(dfChlaPLOTS$Cal_Tot_Chl)
summary(dfChlaPLOTS$Cal_Tot_Chl)



### 2.2 - BoxPlots Chl-A Conc.s by Station (years-pooled) ... ####
plt01a_ChlaStatsBins05m <- ggplot2::ggplot(data = dfChlaPLOTS) +
  ggplot2::geom_boxplot(
    notch = T,
    mapping = ggplot2::aes(
      x = base::as.factor(Stations_nm), y = Cal_Tot_Chl
    )
  )
base::print(plt01a_ChlaStatsBins05m)

plt01b_ChlaStatsBins10m <- ggplot2::ggplot(data = dfChlaPLOTS) +
ggplot2::geom_boxplot(
  notch = T,
  mapping = ggplot2::aes(x = base::as.factor(Depth_Bins_10m), y = Cal_Tot_Chl)
)
base::print(plt01b_ChlaStatsBins10m)



### 2.3 - BoxPlots Chl-A Conc.s by Year vs. Station (years-pooled) ... ####
names(dfChlaPLOTS)
table(dfChlaPLOTS$Years, dfChlaPLOTS$Depth_Bins_5m)
plt02a_ChlaStatsBins05m <- dfChlaPLOTS |> 
  dplyr::filter(Depth_Bins_5m == 0) |>   # Filter out ONLY surface layer ...
  ggplot2::ggplot() +  # <- Create GGPLOT Canvas ...
  ggplot2::geom_boxplot(
    notch = F,
    mapping = ggplot2::aes(x = base::as.factor(Stations_nm), y = Cal_Tot_Chl)
  ) +
  ggplot2::facet_wrap(
    . ~ Years
  )
base::print(plt02a_ChlaStatsBins05m)


plt02b_ChlaStatsBins10m <- dfChlaPLOTS |> 
  dplyr::filter(Depth_Bins_10m == 0) |>   # Filter out ONLY surface layer ...
  ggplot2::ggplot() +  # <- Create GGPLOT Canvas ...
  ggplot2::geom_boxplot(
    notch = F,
    mapping = ggplot2::aes(x = base::as.factor(Stations_nm), y = Cal_Tot_Chl)
  ) +
  ggplot2::facet_wrap(
    . ~ Years
  )
base::print(plt02b_ChlaStatsBins10m)



### 2.3 - Means Plot Chl-A Conc.s by Year vs. Station (years-pooled) ... ####
dfMeanStats <- dfChlaStatsMeansYSD
base::names(dfMeanStats)
plt03a_ChlaYRvST <- dfMeanStats |> 
  # dplyr::filter(Depth_Bins_10m == 0) |>
  ggplot2::ggplot(
    mapping = ggplot2::aes(y = Mean_Chla, x = Stations_nm)
  ) + ggplot2::theme_bw() +
  ggplot2::geom_point(stat = "identity") +
  ggplot2::geom_errorbar(
    width = 0.45,
    mapping = ggplot2::aes(
      ymin = Mean_Chla - StdErr, ymax = Mean_Chla + StdErr
    )
  ) + 
  ggplot2::facet_grid(Depth_Bins_10m ~ Years) +
  ggplot2::scale_x_continuous() +
  ggplot2::labs(
    title = "Namibian Commercial SWORDFISH CPUEs by YEAR (2003-2025)", 
    y = "Chlorophyll-a Concentration (ug/l) +- StdErr", x = "Stations (nm)"
  ); base::print(plt03a_ChlaYRvST)

### 2.7 - Outputs Clean-up ... ####



