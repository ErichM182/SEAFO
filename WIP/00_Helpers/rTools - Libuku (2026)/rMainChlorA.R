### ### ###
# Author: LIBIKU Victor
# Created: 21/08/2026 - v01
# Updated: 21/08/2026 - v01
# Contributors: MALETZKY Erich
### ### ### ### ### ### ###


### Project Identifier ... ####
nsProjID <- "ChlorA"



### Project Structure ... ####
# Project Directories (required ) ...
nsDirDATA  <- "./rFiles/rData"
nsDirUtils <- "./rFiles/rUtils"
nsDirPlots <- "./rFiles/rPlots"
# nsDirMaps <- "./rFiles/rMaps"


# Project Helpers (scripts & custom R functions) ...
# R Project Scripts ...
nsFileDataPlots   <- "rScript_Data.Plots.Chloro.A_RAW.R"
nsFileDataImport  <- "rScript_Data.Imports.Chloro.A_RAW.R"
nsFileDataWrangle <- "rScript_Data.Wrangle.Chloro.A_RAW.R"

# R Functions ...
rcfRemOLsViaIQR   <- "RCF_Data.Remove.Outliers.Via.IQR.R"



### Project Routine ... ####
### Step 1 - Import RAW Data ... ####
base::source(base::file.path(nsDirUtils, nsFileDataImport))


### Step 2 - Explore RAW Data ... ####
base::source(base::file.path(nsDirUtils, nsFileDataWrangle))


### Step 3 - Plot PROC Data ... #### 
base::source(base::file.path(nsDirUtils, nsFileDataPlots))
