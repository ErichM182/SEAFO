#--- [Author: Erich MALETZKY] ---------- [Created: 07 Feb 2021] ---------- [Last Updated: 29 Oct 2021] ---#
##                                                                                                       ##
#### >     R Function - Mean, Std. Error, Std. Deviation & Confidence Intervals Data frame Creator     ####
##                                                                                                       ##
#--- [Email: erichm@protonmail.com] --------------------------------------------- [Twitter: @erichm82] ---#

###-###################################################################################################-###
# > FUNCTION INFORMATION                                                                              #####
# DESC:   Function takes an input data frame and calculates the sample count (i.e. sample size [n]), the  #
#         standard deviation [StdDev], standard error [StdErr] and Confidence intervals [ConfInts] of the #
#         sample mean [u] for the specified response variable 'sMeanVar' of the input data frame. The     #
#         response variable 'sMeanVar' cannot be a categorical or factor data type, but should only be a  #
#         continuous numeric data type.                                                                   #
# NOTES:  The function returns or outputs a complete (descriptive stats) data frame to the function call. #
# SOURCE: < none used & thus not applicable >                                                             #
# OUTPUTS: This custom function outputs the following R objects to the main function call:                #
#          [ data ] : a data frame with a maximum of 16 columns that contain all the descriptive stats    #
#                     that this custom function calculated for the input data. NOTE: The total number of  #
#                     columns vary depending on the number of input grouping variables 'vsGroupVars'.     #
# ####################################################################################################### #

###-###################################################################################################-###
# > Status of (custom, main) function: [ Work-in-Progress ] ( function name ends in [ _wip ] ).       #####
#   - still need to validate the 'ModeFreq' calculation of this function (currently it is incorrect) !!   #
# ####################################################################################################### #

'rcf_stats.calc.mean.se.sd.ci' <- function(
  dfIN=NULL, sMeanVar=NULL, sMeanVarShort=NULL, vsGroupVars=NULL, bRemNA=TRUE,
  dConfInt=0.95, iDeciPlaces=3, bSortData=FALSE, viSortTypeGroupVars=c(1,1,1)
) {

  # =========================================================================================================== #
  #   FUNCTION ARGUMENTS (i.e. function "input parameters" explained in detail):                             ####
  #    - dfIN                : [dataframe] the input data (i.e. data set) to be used inside this function (must # 
  #                            be in the form of a data frame - i.e. 'class(dfIN) == data.frame').              #
  #    - sMeanVar            : [string] the string identifier (i.e. name) of the response variable (i.e. column #
  #                            name of dependent variable from the 'dfIN' data frame to be summarized).         #
  #    - sMeanVarShort       : [string] the shortened (i.e. abbreviated) string identifier (i.e. name) of the   #
  #                            response variable (i.e. column name of dependent variable from the 'dfIN' data   #
  #                            frame to be summarized). Use this if the response variable name is too long !!   #
  #    - vsGroupVars         : [vector of strings] a vector or list containing the string identifiers of the    #
  #                            predictor variables (i.e. column names of the grouping variables from the 'dfIN' #
  #                            data frame) that are to be used as the categorizing or sub-grouping variable[s]  #
  #                            of the response variable 'sMeanVar'. NOTE: List the grouping variable names in   #
  #                            their order of importance (e.g. c('Year', 'Month', 'Site'), and NEVER USE MORE   #
  #                            THAN 3 grouping variables (levels) per assessment (or per function execution).   #
  #    - bRemNA              : [boolean] a boolean or logical that indicates whether to remove 'NA' values.     #
  #    - dConfInt            : [decimal or double] the percent range for the confidence interval defined as a   #
  #                            decimal number (default is 95% - i.e. 0.95).                                     #
  #    - iDeciPlaces         : [decimal or double] the decimal places precision level to be used for all values #
  #                            that need to be rounded off within this function (default: 3 decimal places).    #
  #    - bSortData           : [boolean] a boolean or logical that indicates whether to sort the input data.    #
  #    - viSortTypeGroupVars : [vector of integers] a list of integers indicating the data type of the grouping #
  #                            variables 'vsGroupVars' for sorting purposes. The integers are pointers to the   #
  #                            internal vector / list of data types 'vsSortTypes' that correctly identifies the #
  #                            grouping variables' data types and how they should be treating during sorting.   #
  # =========================================================================================================== #
  
  
  ####--- STEP 1 - Run Initialization Processes here !! ---####
  ####--- 1.1 - Define the Identifier TAGs for this Custom Script ---####
  TAG_FUNC_ID = "DSDFC"   # 'DSDFC' is short for 'Descriptive Stats Data Frame Creator'.
  TAG_FUNC_ID_FULL = "Descriptive Stats Data Frame Creator"
  
  
  ####--- 1.2 - 1st Script Editor Gutter Line Number Marker  ( MAIN / START ) ---####
  segLNM01 <- 65
  
  
  ####--- 1.3 - Capture Function START DateTime ---####
  #   Capture Function START DateTime   ####
  startDateTime = Sys.time()
  formatDateTime = '%a, %d %b %Y - %X'
  
  
  ####--- 1.4 - Required Libraries ---####
  ####  | - NOTES: Install or activate required libraries (packages)   ####
  reqLibs <- c("crayon", "plyr")   # Defines a list of required libraries 'reqLibs'.
  for (lib in reqLibs) {   # Iterates through 'reqLibs' assessing list items one-by-one with the code below.
    if (!require(lib, character.only=TRUE)) { install.packages(lib) }   # Checks if library is not already installed & executes a new install if required.
    library(lib, character.only=TRUE)    # Loads each library after installation.
  }
  message(cat(blue(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 16), ' | ', 'Loading (and/or installing) required libraries.'))))
  message(cat(cyan(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 17), ' | ', "EXECUTION of CUSTOM FUNCTION '", TAG_FUNC_ID_FULL, " [ ", TAG_FUNC_ID, " ] ", "' STARTED [ ", format(startDateTime, formatDateTime)," ]."))))
  
  
  ####--- 1.5 - NB Internal Vectors, Variables & Constants  ---####
  vsSortTypes <- c('NUMERIC', 'STRING', 'MONTH', 'DATE', 'TIME', 'DATE_TIME')   # 6 Data Types / Levels (for data sorting purposes) !!
  
  
  ####--- 1.6 - Special [ internally used ] Functions ---####
  # New version of length function that can handle 'NA' values (if 'bRemNA' == TRUE -> don't count 'NA' values)
  'f.calc.sample.size_' <- function(x, na.rm=bRemNA) {
    if (na.rm) { length(!is.na(x)) } else { length(x) }
  }
  
  # Function to correctly calculate the 'mode' statistic for the input data.
  'f.calc.sample.mode_' <- function(varY) {
    dfTblVarY <- as.data.frame(table(varY))                                             # Count the frequencies of all observation occurring in 'varY'.
    colnames(dfTblVarY) <- c('VarObs', 'Freqs')
    dfTblVarY$FreqPerc <- (dfTblVarY$Freqs / sum(dfTblVarY$Freqs)) * 100
    dfTblVarYSortVars <- dfTblVarY[order(dfTblVarY$VarObs, decreasing=FALSE), ]                      # First sort [order] the observation of 'varY' in ascending order.
    dfTblVarYSortFreqs <- dfTblVarYSortVars[order(dfTblVarYSortVars$Freqs, decreasing=TRUE),]        # Then sort [order] the frequencies of the observations in descending order.
    modeObs <- as.numeric(as.vector(dfTblVarYSortFreqs$VarObs[1]))                                   # Extract the mode (i.e. the 1st value of 'VarObs' column (variable) to the function call.
    modeFreq <- as.numeric(as.vector(dfTblVarYSortFreqs$Freqs[1]))                                   # Extract the mode (i.e. the 1st value of 'VarObs' column (variable) to the function call.
    modePerc <- as.numeric(as.vector(dfTblVarYSortFreqs$FreqPerc[1]))                                # Extract the mode (i.e. the 1st value of 'VarObs' column (variable) to the function call.
    return(list(data=dfTblVarYSortFreqs, modeValue=modeObs, modeFreq=modeFreq, modePerc=modePerc))   # Finally - return the 1st value of 'VarObs' column (variable) to the function call.
  }
  
  # Function the easily & correctly sorts [orders] MONTH categorical variables of full-length and abbreviated types.
  'f.sort.months_' <- function(vectMonths, dfMonths=NULL) {
    tagMonth <- data.frame(m1 = month.name, m2 = month.abb, n = 1:12)
    matchedMonths <- if(max(nchar(vectMonths)) == 3) match(vectMonths, tagMonth[, 'm2']) else match(vectMonths, tagMonth[, 'm1'])
    vectMonths <- if(is.null(dfMonths)) vectMonths else dfMonths
    h <- data.frame(matchedMonths, vectMonths)
    h[order(matchedMonths), ][, -1]
  }
  
  
  ####--- STEP 2 - Run CRITICAL Input Argument Checks & Validations !! ---####
  message(cat(blue(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 54), ' | ', 'Running CRITICAL INPUT DATA VALIDATION CHECKS ...'))))
  ####--- 2.1 - Input Data Frame NULL Check ---####
  if (is.null(dfIN)) {
    message(cat(red(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 57),' | INPUT DATASET [ dfIN ] CANNOT BE NULL !!!'))))
    stop(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 57), ' | ', tagFull,' script terminated [ reason: INPUT DF == NULL ] !!!'))
  } else {
    if (class(dfIN) != 'data.frame') {
      message(cat(red(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 61),' | INPUT DATASET [ dfIN ] IS NOT A DATAFRAME !!!'))))
      stop(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 61), ' | ', tagFull,' script terminated [ reason: class(dfIN) != data.frame ] !!!'))
    }
  }
  
  ####--- 2.2 - Response Variable NULL Check ---####
  if (is.null(sMeanVar)) {
    message(cat(red(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 68),' | RESPONSE VARIABLE [ sMeanVar ] CANNOT BE NULL !!!'))))
    stop(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 68), ' | ', tagFull, " script terminated [ reason: 'sMeanVar' == NULL ] !!!"))
  }
  
  ####--- 2.3 - Response Variable Name Accuracy Check ---####
  if (!(sMeanVar %in% names(dfIN))) {
    message(cat(red(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 74),' | RESPONSE VARIABLE [ sMeanVar ] NOT FOUND IN [ dfIN ] DATAFRAME !!!'))))
    stop(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 74), ' | ', tagFull, " script terminated [ reason: 'sMeanVar' spelled incorrectly ] !!!"))
  }
  
  ####--- 2.4 - Grouping Variables NULL Check ---####
  if (is.null(vsGroupVars)) {
    message(cat(red(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 80),' | GROUPING VARIABLES VECTOR [ vsGroupVars ] CANNOT BE NULL !!!'))))
    stop(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 80), ' | ', tagFull, " script terminated [ reason: 'vsGroupVars' == NULL ] !!!"))
  }
  
  ####--- 2.5 - Facet Variable Names Accuracy Check ---####
  if (!is.null(vsGroupVars)) {
    if (length(vsGroupVars) > 3) {
      message(cat(red(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 87),' | FACET VARIABLES [ vsGroupVars ] NUMBER MAY NOT EXCEED A MAX OF 3 !!!'))))
      stop(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 87), ' | ', tagFull, " script terminated [ reason: 'vsGroupVars' > 3 levels ] !!!"))
    } else if (length(vsGroupVars) == 1) {
      if (!(vsGroupVars[1] %in% names(dfIN))) {
        message(cat(red(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 92),' | FACET VARIABLE [ vsGroupVars ] NOT FOUND IN [ dfIN ] DATAFRAME !!!'))))
        stop(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 92), ' | ', tagFull, " script terminated [ reason: 'vsGroupVars' spelled incorrectly ] !!!"))
      }
    } else if (length(vsGroupVars) == 2) {
      if (!(vsGroupVars[1] %in% names(dfIN))) {
        message(cat(red(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 97),' | FACET VARIABLE 1 [ vsGroupVars[1] ] NOT FOUND IN [ dfIN ] DATAFRAME !!!'))))
        stop(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 97), ' | ', tagFull, " script terminated [ reason: 'vsGroupVars[1]' spelled incorrectly ] !!!"))
      }
      if (!(vsGroupVars[2] %in% names(dfIN))) {
        message(cat(red(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 101),' | FACET VARIABLE 2 [ vsGroupVars[2] ] NOT FOUND IN [ dfIN ] DATAFRAME !!!'))))
        stop(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 101), ' | ', tagFull, " script terminated [ reason: 'vsGroupVars[2]' spelled incorrectly ] !!!"))
      }
    } else if (length(vsGroupVars) == 3) {
      if (!(vsGroupVars[1] %in% names(dfIN))) {
        message(cat(red(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 106),' | FACET VARIABLE 1 [ vsGroupVars[1] ] NOT FOUND IN [ dfIN ] DATAFRAME !!!'))))
        stop(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 106), ' | ', tagFull, " script terminated [ reason: 'vsGroupVars[1]' spelled incorrectly ] !!!"))
      }
      if (!(vsGroupVars[2] %in% names(dfIN))) {
        message(cat(red(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 110),' | FACET VARIABLE 2 [ vsGroupVars[2] ] NOT FOUND IN [ dfIN ] DATAFRAME !!!'))))
        stop(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 110), ' | ', tagFull, " script terminated [ reason: 'vsGroupVars[2]' spelled incorrectly ] !!!"))
      }
      if (!(vsGroupVars[3] %in% names(dfIN))) {
        message(cat(red(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 114),' | FACET VARIABLE 3 [ vsGroupVars[3] ] NOT FOUND IN [ dfIN ] DATAFRAME !!!'))))
        stop(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 114), ' | ', tagFull, " script terminated [ reason: 'vsGroupVars[3]' spelled incorrectly ] !!!"))
      }
    }
  }
  message(cat(blue(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM01 + 119), ' | ', 'CRITICAL INPUT DATA VALIDATION CHECKS COMPLETED.'))))
  
  
  ####--- STEP 3 - Sort Data [ if requested ] !! ---####
  ####--- 3.1 - 2nd Script Editor Gutter Line Number Marker ---####
  segLNM02 <- 188
  
  
  ####--- 3.2 - Prime the 'vsGroupVars' Data Sorting Type Parameter[s] ---####
  if (length(vsGroupVars) == 1) {
    if (viSortTypeGroupVars[1] < 1 || viSortTypeGroupVars[1] > length(vsSortTypes)) {   # Checks if the supplied 'iSortTypeVarX' input argument is less than 1, or greater than 6 !!
      sSortTypeGroupVar1 <- vsSortTypes[1]   # ...activates the default 'Data Sorting Type' setting (i.e. 'NUMERIC') !! 
    } else {
      sSortTypeGroupVar1 <- vsSortTypes[viSortTypeGroupVars[1]]   # ... or else it simply activates the user requested 'Grouping Function' accordingly.
    }
    message(cat(cyan(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM02 + 10), " | DATA SORTING TYPE for [ vsGroupVars 1 ] APPLIED == '", sSortTypeGroupVar1, "'."))))
  } else if (length(vsGroupVars) == 2) {
    if (viSortTypeGroupVars[1] < 1 || viSortTypeGroupVars[1] > length(vsSortTypes)) {   # Checks if the supplied 'iSortTypeVarX' input argument is less than 1, or greater than 6 !!
      sSortTypeGroupVar1 <- vsSortTypes[1]   # ...activates the default 'Data Sorting Type' setting (i.e. 'NUMERIC') !! 
    } else {
      sSortTypeGroupVar1 <- vsSortTypes[viSortTypeGroupVars[1]]   # ... or else it simply activates the user requested 'Grouping Function' accordingly.
    }
    message(cat(cyan(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM02 + 17), " | DATA SORTING TYPE for [ vsGroupVars 1 ] APPLIED == '", sSortTypeGroupVar1, "'."))))
    
    if (viSortTypeGroupVars[2] < 1 || viSortTypeGroupVars[2] > length(vsSortTypes)) {   # Checks if the supplied 'iSortTypeVarX' input argument is less than 1, or greater than 6 !!
      sSortTypeGroupVar2 <- vsSortTypes[1]   # ...activates the default 'Data Sorting Type' setting (i.e. 'NUMERIC') !! 
    } else {
      sSortTypeGroupVar2 <- vsSortTypes[viSortTypeGroupVars[2]]   # ... or else it simply activates the user requested 'Grouping Function' accordingly.
    }
    message(cat(cyan(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM02 + 24), " | DATA SORTING TYPE for [ vsGroupVars 2 ] APPLIED == '", sSortTypeGroupVar2, "'."))))
  } else if (length(vsGroupVars) == 3) {
    if (viSortTypeGroupVars[1] < 1 || viSortTypeGroupVars[1] > length(vsSortTypes)) {   # Checks if the supplied 'iSortTypeVarX' input argument is less than 1, or greater than 6 !!
      sSortTypeGroupVar1 <- vsSortTypes[1]   # ...activates the default 'Data Sorting Type' setting (i.e. 'NUMERIC') !! 
    } else {
      sSortTypeGroupVar1 <- vsSortTypes[viSortTypeGroupVars[1]]   # ... or else it simply activates the user requested 'Grouping Function' accordingly.
    }
    message(cat(cyan(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM02 + 31), " | DATA SORTING TYPE for [ vsGroupVars 1 ] APPLIED == '", sSortTypeGroupVar1, "'."))))
    
    if (viSortTypeGroupVars[2] < 1 || viSortTypeGroupVars[2] > length(vsSortTypes)) {   # Checks if the supplied 'iSortTypeVarX' input argument is less than 1, or greater than 6 !!
      sSortTypeGroupVar2 <- vsSortTypes[1]   # ...activates the default 'Data Sorting Type' setting (i.e. 'NUMERIC') !! 
    } else {
      sSortTypeGroupVar2 <- vsSortTypes[viSortTypeGroupVars[2]]   # ... or else it simply activates the user requested 'Grouping Function' accordingly.
    }
    message(cat(cyan(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM02 + 38), " | DATA SORTING TYPE for [ vsGroupVars 2 ] APPLIED == '", sSortTypeGroupVar2, "'."))))
    
    if (viSortTypeGroupVars[3] < 1 || viSortTypeGroupVars[3] > length(vsSortTypes)) {   # Checks if the supplied 'iSortTypeVarX' input argument is less than 1, or greater than 6 !!
      sSortTypeGroupVar3 <- vsSortTypes[1]   # ...activates the default 'Data Sorting Type' setting (i.e. 'NUMERIC') !! 
    } else {
      sSortTypeGroupVar3 <- vsSortTypes[viSortTypeGroupVars[3]]   # ... or else it simply activates the user requested 'Grouping Function' accordingly.
    }
    message(cat(cyan(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM02 + 45), " | DATA SORTING TYPE for [ vsGroupVars 3 ] APPLIED == '", sSortTypeGroupVar3, "'."))))
  }
  
  
  ####--- 3.3 - Create PLACEHOLDER Data Frame ---####
  lvlsGroupVars <- length(vsGroupVars)   # Count the 'vsGroupVars' variable levels.
  sMeanTitle <- ifelse(is.null(sMeanVarShort), sMeanVar, sMeanVarShort)
  if (lvlsGroupVars == 1) {
    dfHeight <- length(unique(dfIN[[vsGroupVars[1]]]))   # Count the number of levels (i.e. unique values) in the input dataframe's predictor variable.
    colNames <- c(vsGroupVars[1], 'n', 'Min', 'Max', 'Range', paste0('Sum_', sMeanTitle), paste0('Mean_', sMeanTitle), 'ModeValue', 'ModeFreq', 'ModePerc', 'Median', 'StdErr', 'StdDev', 'ConfInts')   # Create a full list of column names for output dataframe.
    assign('tempDF', setNames(data.frame(matrix(nrow=dfHeight, ncol=length(colNames))), colNames))   # Create the actual data.frame !!
  } else if (lvlsGroupVars == 2) {
    dfHeight <- length(unique(dfIN[[vsGroupVars[1]]])) * length(unique(dfIN[[vsGroupVars[2]]]))   # Count the number of levels (i.e. unique values) in the input dataframe's predictor variable.
    colNames <- c(vsGroupVars[1], vsGroupVars[2], 'n', 'Min', 'Max', 'Range', paste0('Sum_', sMeanTitle), paste0('Mean_', sMeanTitle), 'ModeValue', 'ModeFreq', 'ModePerc', 'Median', 'StdErr', 'StdDev', 'ConfInts')   # Create a full list of column names for output dataframe.
    assign('tempDF', setNames(data.frame(matrix(nrow=dfHeight, ncol=length(colNames))), colNames))   # Create the actual data.frame !!
  } else if (lvlsGroupVars == 3) {
    dfHeight <- length(unique(dfIN[[vsGroupVars[1]]])) * length(unique(dfIN[[vsGroupVars[2]]])) * length(unique(dfIN[[vsGroupVars[3]]]))   # Count the number of levels (i.e. unique values) in the input dataframe's predictor variable.
    colNames <- c(vsGroupVars[1], vsGroupVars[2], vsGroupVars[3], 'n', 'Min', 'Max', 'Range', paste0('Sum_', sMeanTitle), paste0('Mean_', sMeanTitle), 'ModeValue', 'ModeFreq', 'ModePerc', 'Median', 'StdErr', 'StdDev', 'ConfInts')   # Create a full list of column names for output dataframe.
    assign('tempDF', setNames(data.frame(matrix(nrow=dfHeight, ncol=length(colNames))), colNames))   # Create the actual data.frame !!
  }
  message(cat(blue(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM02 + 65), ' | ', 'PLACEHOLDER DATAFRAME CREATED'))))
  
  
  ####--- 3.4 - Remove 'NA' rows from 'dfIN' ---####
  if (bRemNA) {   # Checks if 'bRemNA' function argument value is set to 'TRUE'
    dfINOrig <- dfIN
    # dfIN <- dfIN[complete.cases(dfIN), ]   # This is a very powerful exclusion function 'complete.cases()' - but it didn't work as needed here.
    dfIN <- dfIN[rowSums(dfIN == "") == 0, , drop = FALSE];   # Identify & Replace all blank "" cell values with "NA" values.
    dfIN <- na.omit(dfIN)                                     # Remove all rows containing "NA" values.
    deltaRemRows <- nrow(dfINOrig) - nrow(dfIN)
    message(cat(cyan(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM02 + 75), ' | ', 'Removed ', deltaRemRows, ifelse(deltaRemRows == 1, " row ", " rows "), "containing 'NA' and blank '' values !!!"))))
    message(cat(cyan(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM02 + 75), ' | ', "Set the [ bRemNA ] Function Argument to 'FALSE' if you don't want the 'NA' rows to be deleted !!!"))))
  }
  
  
  ####--- STEP 4 - Execute Function Specific Code Logic !! ---####
  ####--- 4.1 - 3rd Script Editor Gutter Line Number Marker ---####
  segLNM03 <- 272
  
  
  ####--- 4.2 - Calculate DESCRIPTIVE STATS & populate PLACEHOLDER DATAFRAME ---####
  if (lvlsGroupVars == 1) {
    
    # 4.2.1 Sort data for Grouping Variable 1 (if so requested)...
    if (bSortData) {   # Checks if 'bSortData' function argument value is set to 'TRUE' !!
      if (sSortTypeGroupVar1 == vsSortTypes[1] || sSortTypeGroupVar1 == vsSortTypes[2]) {
        dfIN <- dfIN[order(dfIN[[vsGroupVars[1]]]),]
      } else if (sSortTypeGroupVar1 == vsSortTypes[3]) {
        dfIN <- f.sort.months_(dfIN[[vsGroupVars[1]]], dfIN)
      }
      message(cat(blue(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM03 + 13), ' | ', 'DATA SORTING APPLIED FOR [ vsGroupVars[1] ].'))))
    }
    
    
    # 4.2.2 Calculate Descriptive Statistics...
    message(cat(blue(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM03 + 18), ' | ', 'CALCULATING DESCRIPTIVE STATS FOR [ vsGroupVars == 1 ].'))))
    rowIter <- 0   # Create a row counter (or iterator) to keep track of row iterations.
    for (lvlVar1 in unique(dfIN[[vsGroupVars[1]]])) {
      
      rowIter <- rowIter + 1                                                             # Increment 'rowIter' at each level of 'vsGroupVars[1]'.
      dfLvlVar1 <- subset(dfIN, dfIN[[vsGroupVars[1]]] == lvlVar1)                       # Subset the input data frame and extract only data for current 'vsGroupVars[1]' value.
      
      # Calculate the respective Descriptive Statistics...
      dfLvlVar1_n      <- nrow(dfLvlVar1)                                                                                           # Calculate the Sample Size (n).
      dfLvlVar1_Min    <- round(min(as.numeric(dfLvlVar1[[sMeanVar]])), iDeciPlaces)                                              # Calculate the smallest value of the mean variable (min).
      dfLvlVar1_Max    <- round(max(as.numeric(dfLvlVar1[[sMeanVar]])), iDeciPlaces)                                              # Calculate the largest value of the mean variable (max).
      dfLvlVar1_Range  <- round(max(as.numeric(dfLvlVar1[[sMeanVar]])) - min(as.numeric(dfLvlVar1[[sMeanVar]])), iDeciPlaces)   # Calculate the difference between the smallest and largest values (range).
      dfLvlVar1_Sum    <- round(sum(as.numeric(dfLvlVar1[[sMeanVar]])), iDeciPlaces)                                              # Calculate the total [combined] value of the mean variable (sum).
      dfLvlVar1_Mean   <- round(mean(as.numeric(dfLvlVar1[[sMeanVar]])), iDeciPlaces)                                            # Calculate the average value of the mean variable (mean).
      dfLvlVar1_StdDev <- round(sd(as.numeric(dfLvlVar1[[sMeanVar]])), iDeciPlaces)                                            # Calculate the standard deviation around the mean variable value (standard deviation).
      dfLvlVar1_Median <- round(median(as.numeric(dfLvlVar1[[sMeanVar]])), iDeciPlaces)                                        # Calculate the middle (central / most-centered) value of the mean variable observations (median).
      dfLvlVar1_StdErr <- round(as.numeric(dfLvlVar1_StdDev) / sqrt(as.numeric(dfLvlVar1_n)), digits=iDeciPlaces)              # Calculate the standard error around the mean variable value (standard error).
      
      # Calculate the Mode for the input data ...
      # list(data=dfTblVarYSortFreqs, modeValue=modeObs, modeFreq=modeFreq, modePerc=modePerc)
      dfLvlVar1_ModeDF <- f.calc.sample.mode_(varY=as.numeric(dfLvlVar1[[sMeanVar]]))    # Calculate the most frequently encountered value of the response variable (mode).
      dfLvlVar1_ModeVal <- round(dfLvlVar1_ModeDF$modeValue, iDeciPlaces)    # Extract the 'mode value' from the ordered [sorted] response variable (mode).
      dfLvlVar1_ModeFreq <- round(dfLvlVar1_ModeDF$modeFreq, iDeciPlaces)    # Extract the 'mode frequency' from the ordered [sorted] response variable (mode).
      dfLvlVar1_ModePerc <- round(dfLvlVar1_ModeDF$modePerc, iDeciPlaces)    # Extract the 'mode percentage of the mode frequency' from the ordered [sorted] response variable (mode).
      
      # Calculate the Confidence Intervals around your mean ...
      ciMult <- qt(dConfInt/2 + 0.5, as.numeric(dfLvlVar1_n) - 1)                  # Confidence Interval Multiplier 'ciMult' for standard error.
      dfLvlVar1_ConfInts <- round(dfLvlVar1_StdErr * ciMult, digits=iDeciPlaces)   # Calculate the Confidence Interval 'ci'.
      
      # Populate the PLACEHOLDER Data frame with the Cumulative Frequency Statistics...
      # colNames <- c(vsGroupVars[1], 'n', 'Min', 'Max', 'Range', paste0('Sum_', sMeanTitle), paste0('Mean_', sMeanTitle), 'ModeValue', 'ModeFreq', 'ModePerc', 'Median', 'StdErr', 'StdDev', 'ConfInts')   # Create a full list of column names for output dataframe.
      tempDF[rowIter, 1] <- lvlVar1
      tempDF[rowIter, 2] <- dfLvlVar1_n
      tempDF[rowIter, 3] <- dfLvlVar1_Min
      tempDF[rowIter, 4] <- dfLvlVar1_Max
      tempDF[rowIter, 5] <- dfLvlVar1_Range
      tempDF[rowIter, 6] <- dfLvlVar1_Sum
      tempDF[rowIter, 7] <- dfLvlVar1_Mean
      tempDF[rowIter, 8] <- dfLvlVar1_ModeVal
      tempDF[rowIter, 9] <- dfLvlVar1_ModeFreq
      tempDF[rowIter, 10] <- dfLvlVar1_ModePerc
      tempDF[rowIter, 11] <- dfLvlVar1_Median
      tempDF[rowIter, 12] <- dfLvlVar1_StdErr
      tempDF[rowIter, 13] <- dfLvlVar1_StdDev
      tempDF[rowIter, 14] <- dfLvlVar1_ConfInts
    }
    
  } else if (lvlsGroupVars == 2) {
    
    message(cat(blue(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM03 + 66), ' | ', 'CALCULATING DESCRIPTIVE STATS FOR [ vsGroupVars == 2 ].'))))
    
    # 4.2.1 Sort data for Grouping Variable 1 (if so requested)...
    if (bSortData) {   # Checks if 'bSortData' function argument value is set to 'TRUE' !!
      if (sSortTypeGroupVar1 == vsSortTypes[1] || sSortTypeGroupVar1 == vsSortTypes[2]) {
        dfIN <- dfIN[order(dfIN[[vsGroupVars[1]]]), ]
      } else if (sSortTypeGroupVar1 == vsSortTypes[3]) {
        dfIN <- f.sort.months_(dfIN[[vsGroupVars[1]]], dfIN)
      }
      message(cat(blue(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM03 + 75), ' | ', 'DATA SORTING APPLIED FOR [ vsGroupVars[1] ].'))))
    }
    
    # 4.2.2 Iterate through the 'vsGroupVar1' levels / factors...
    rowIter <- 0   # Create a row counter (or iterator) to keep track of row iterations.
    for (lvlVar1 in unique(dfIN[[vsGroupVars[1]]])) {
      
      # 4.2.2.1 Extract only the data that matches the 'lvlVar1' value...
      dfLvlVar1 <- subset(dfIN, dfIN[[vsGroupVars[1]]] == lvlVar1)
      
      # 4.2.2.2 Sort data, again, based on the Grouping Variable 2 requirements (if so requested)...
      if (bSortData) {   # Checks if 'bSortData' function argument value is set to 'TRUE' !!
        if (sSortTypeGroupVar2 == vsSortTypes[1] || sSortTypeGroupVar1 == vsSortTypes[2]) {
          dfLvlVar1 <- dfLvlVar1[order(dfLvlVar1[[vsGroupVars[2]]]), ]
        } else if (sSortTypeGroupVar2 == vsSortTypes[3]) {
          dfLvlVar1 <- f.sort.months_(dfLvlVar1[[vsGroupVars[2]]], dfLvlVar1)
        }
        message(cat(blue(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM03 + 92), ' | ', 'DATA SORTING APPLIED FOR [ vsGroupVars[2] ].'))))
      }
      
      # 4.2.2.3 Calculate Descriptive Statistics...
      rowIter02 <- 0   # Create a row counter (or iterator) to keep track of row iterations.
      for (lvlVar2 in unique(dfLvlVar1[[vsGroupVars[2]]])) {
        
        rowIter <- rowIter + 1  # Increment 'rowIter' at each level of 'vsGroupVars[1]'.
        
        dfLvlVar2 <- subset(dfLvlVar1, dfLvlVar1[[vsGroupVars[2]]] == lvlVar2)   # Subset the input data frame and extract only data for current 'vsGroupVars[1]' value.
        
        # Calculate the respective Descriptive Statistics...
        dfLvlVar2_n <- nrow(dfLvlVar2)                                                                                # Calculate the Sample Size (n).
        dfLvlVar2_Min <- round(min(as.numeric(dfLvlVar2[[sMeanVar]])), iDeciPlaces)                                               # Calculate the smallest value of the mean variable (min).
        dfLvlVar2_Max <- round(max(as.numeric(dfLvlVar2[[sMeanVar]])), iDeciPlaces)                                               # Calculate the largest value of the mean variable (max).
        dfLvlVar2_Range <- round(max(as.numeric(dfLvlVar2[[sMeanVar]])) - min(as.numeric(dfLvlVar2[[sMeanVar]])), iDeciPlaces)                # Calculate the difference between the smallest and largest values (range).
        dfLvlVar2_Sum <- round(sum(as.numeric(dfLvlVar2[[sMeanVar]])), iDeciPlaces)                                               # Calculate the total [combined] value of the mean variable (sum).
        dfLvlVar2_Mean <- round(mean(as.numeric(dfLvlVar2[[sMeanVar]])), iDeciPlaces)                                             # Calculate the average value of the mean variable (mean).
        dfLvlVar2_StdDev <- round(sd(as.numeric(dfLvlVar2[[sMeanVar]])), iDeciPlaces)                                             # Calculate the standard deviation around the mean variable value (standard deviation).
        dfLvlVar2_Median <- round(median(as.numeric(dfLvlVar2[[sMeanVar]])), iDeciPlaces)                                         # Calculate the middle (central / most-centered) value of the mean variable observations (median).
        dfLvlVar2_StdErr <- round(as.numeric(dfLvlVar2_StdDev) / sqrt(as.numeric(dfLvlVar2_n)), digits=iDeciPlaces)   # Calculate the standard error around the mean variable value (standard error).
        
        # Calculate the Mode for the input data...
        # list(data=dfTblVarYSortFreqs, modeValue=modeObs, modeFreq=modeFreq, modePerc=modePerc)
        dfLvlVar2_ModeDF <- f.calc.sample.mode_(varY=as.numeric(dfLvlVar2[[sMeanVar]]))    # Calculate the most frequently encountered value of the response variable (mode).
        dfLvlVar2_ModeVal <- round(dfLvlVar2_ModeDF$modeValue, iDeciPlaces)    # Extract the 'mode value' from the ordered [sorted] response variable (mode).
        dfLvlVar2_ModeFreq <- round(dfLvlVar2_ModeDF$modeFreq, iDeciPlaces)    # Extract the 'mode frequency' from the ordered [sorted] response variable (mode).
        dfLvlVar2_ModePerc <- round(dfLvlVar2_ModeDF$modePerc, iDeciPlaces)    # Extract the 'mode percentage of the mode frequency' from the ordered [sorted] response variable (mode).
        
        # Calculate the Confidence Intervals around your mean ...
        ciMult <- qt(dConfInt/2 + 0.5, as.numeric(dfLvlVar2_n) - 1)                  # Confidence Interval Multiplier 'ciMult' for standard error.
        dfLvlVar2_ConfInts <- round(dfLvlVar2_StdErr * ciMult, digits=iDeciPlaces)   # Calculate the Confidence Interval 'ci'.
        
        # Populate the PLACEHOLDER Data frame with the Cumulative Frequency Statistics...
        # colNames <- c(vsGroupVars[1], vsGroupVars[2], 'n', 'Min', 'Max', 'Range', paste0('Sum_', sMeanTitle), paste0('Mean_', sMeanTitle), 'ModeValue', 'ModeFreq', 'ModePerc', 'Median', 'StdErr', 'StdDev', 'ConfInts')   # Create a full list of column names for output dataframe.
        tempDF[rowIter, 1] <- lvlVar1
        tempDF[rowIter, 2] <- lvlVar2
        tempDF[rowIter, 3] <- dfLvlVar2_n
        tempDF[rowIter, 4] <- dfLvlVar2_Min
        tempDF[rowIter, 5] <- dfLvlVar2_Max
        tempDF[rowIter, 6] <- dfLvlVar2_Range
        tempDF[rowIter, 7] <- dfLvlVar2_Sum
        tempDF[rowIter, 8] <- dfLvlVar2_Mean
        tempDF[rowIter, 9] <- dfLvlVar2_ModeVal
        tempDF[rowIter, 10] <- dfLvlVar2_ModeFreq
        tempDF[rowIter, 11] <- dfLvlVar2_ModePerc
        tempDF[rowIter, 12] <- dfLvlVar2_Median
        tempDF[rowIter, 13] <- dfLvlVar2_StdErr
        tempDF[rowIter, 14] <- dfLvlVar2_StdDev
        tempDF[rowIter, 15] <- dfLvlVar2_ConfInts
      }
    }
    
  } else if (lvlsGroupVars == 3) {
    
    message(cat(blue(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM03 + 147), ' | ', 'CALCULATING DESCRIPTIVE STATS FOR [ vsGroupVars == 3 ].'))))
    
    # 4.2.1 Sort data for Grouping Variable 1 (if so requested)...
    if (bSortData) {   # Checks if 'bSortData' function argument value is set to 'TRUE' !!
      if (sSortTypeGroupVar1 == vsSortTypes[1] || sSortTypeGroupVar1 == vsSortTypes[2]) {
        dfIN <- dfIN[order(dfIN[[vsGroupVars[1]]]), ]
      } else if (sSortTypeGroupVar1 == vsSortTypes[3]) {
        dfIN <- f.sort.months_(dfIN[[vsGroupVars[1]]], dfIN)
      }
      message(cat(blue(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM03 + 156), ' | ', 'DATA SORTING APPLIED FOR [ vsGroupVars[1] ].'))))
    }
    
    # 4.2.2 Iterate through the 'vsGroupVar1' levels / factors...
    rowIter <- 0   # Create a row counter (or iterator) to keep track of row iterations.
    for (lvlVar1 in unique(dfIN[[vsGroupVars[1]]])) {
      
      # 4.2.2.1 Extract only the data that matches the 'lvlVar1' value...
      dfLvlVar1 <- subset(dfIN, dfIN[[vsGroupVars[1]]] == lvlVar1)
      
      # 4.2.2.2 Sort data, again, based on the Grouping Variable 2 requirements (if so requested)...
      if (bSortData) {   # Checks if 'bSortData' function argument value is set to 'TRUE' !!
        if (sSortTypeGroupVar2 == vsSortTypes[1] || sSortTypeGroupVar1 == vsSortTypes[2]) {
          dfLvlVar1 <- dfLvlVar1[order(dfLvlVar1[[vsGroupVars[2]]]), ]
        } else if (sSortTypeGroupVar2 == vsSortTypes[3]) {
          dfLvlVar1 <- f.sort.months_(dfLvlVar1[[vsGroupVars[2]]], dfLvlVar1)
        }
        message(cat(blue(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM03 + 173), ' | ', 'DATA SORTING APPLIED FOR [ vsGroupVars[2] ].'))))
      }
      
      # 4.2.2.3 Extract the 'vsGroupVar2' data set...
      for (lvlVar2 in unique(dfLvlVar1[[vsGroupVars[2]]])) {
        
        # 4.2.2.1 Extract only the data that matches the 'lvlVar2' value...
        dfLvlVar2 <- subset(dfIN, dfIN[[vsGroupVars[2]]] == lvlVar2)
        
        # 4.2.2.2 Sort data, again, based on the Grouping Variable 2 requirements (if so requested)...
        if (bSortData) {   # Checks if 'bSortData' function argument value is set to 'TRUE' !!
          if (sSortTypeGroupVar2 == vsSortTypes[1] || sSortTypeGroupVar1 == vsSortTypes[2]) {
            dfLvlVar2 <- dfLvlVar2[order(dfLvlVar2[[vsGroupVars[3]]]), ]
          } else if (sSortTypeGroupVar2 == vsSortTypes[3]) {
            dfLvlVar2 <- f.sort.months_(dfLvlVar2[[vsGroupVars[3]]], dfLvlVar2)
          }
          message(cat(blue(paste0(' --> ', TAG_FUNC_ID, ' ', (segLNM03 + 189), ' | ', 'DATA SORTING APPLIED FOR [ vsGroupVars[3] ].'))))
        }
        
        # 4.2.2.3 Calculate Descriptive Statistics based on the 'vsGroupVar3' levels...
        for (lvlVar3 in unique(dfLvlVar2[[vsGroupVars[3]]])) {
          
          rowIter <- rowIter + 1   # Increment 'rowIter' at each level of 'vsGroupVars[3]'.
          
          base::print(
            base::paste0(" -> Index at Levels: Grp 1 = '", lvlVar1, "'   |   Grp 2 = '", lvlVar2, "'   |  Grp 3 = '", lvlVar3, "' !!!" )
          );
          
          dfLvlVar3 <- subset(dfLvlVar2, dfLvlVar2[[vsGroupVars[3]]] == lvlVar3)   # Subset the input data frame and extract only data for current 'vsGroupVars[1]' value.
          
          # Calculate the respective Descriptive Statistics...
          dfLvlVar3_n      <- nrow(dfLvlVar3)                                                                                # Calculate the Sample Size (n).
          dfLvlVar3_Min    <- round(min(as.numeric(dfLvlVar3[[sMeanVar]])), iDeciPlaces)                                               # Calculate the smallest value of the mean variable (min).
          dfLvlVar3_Max    <- round(max(as.numeric(dfLvlVar3[[sMeanVar]])), iDeciPlaces)                                               # Calculate the largest value of the mean variable (max).
          dfLvlVar3_Range  <- round(max(as.numeric(dfLvlVar3[[sMeanVar]])) - min(as.numeric(dfLvlVar3[[sMeanVar]])), iDeciPlaces)                # Calculate the difference between the smallest and largest values (range).
          dfLvlVar3_Sum    <- round(sum(as.numeric(dfLvlVar3[[sMeanVar]])), iDeciPlaces)                                               # Calculate the total [combined] value of the mean variable (sum).
          dfLvlVar3_Mean   <- round(mean(as.numeric(dfLvlVar3[[sMeanVar]])), iDeciPlaces)                                             # Calculate the average value of the mean variable (mean).
          dfLvlVar3_StdDev <- round(sd(as.numeric(dfLvlVar3[[sMeanVar]])), iDeciPlaces)                                             # Calculate the standard deviation around the mean variable value (standard deviation).
          dfLvlVar3_Median <- round(median(as.numeric(dfLvlVar3[[sMeanVar]])), iDeciPlaces)                                         # Calculate the middle (central / most-centered) value of the mean variable observations (median).
          dfLvlVar3_StdErr <- round(as.numeric(dfLvlVar3_StdDev) / sqrt(as.numeric(dfLvlVar3_n)), digits=iDeciPlaces)   # Calculate the standard error around the mean variable value (standard error).
          
          # Calculate the Mode for the input data...
          # list(data=dfTblVarYSortFreqs, modeValue=modeObs, modeFreq=modeFreq, modePerc=modePerc)
          dfLvlVar3_ModeDF   <- f.calc.sample.mode_(varY=as.numeric(dfLvlVar3[[sMeanVar]]))    # Calculate the most frequently encountered value of the response variable (mode).
          dfLvlVar3_ModeVal  <- round(dfLvlVar3_ModeDF$modeValue, iDeciPlaces)    # Extract the 'mode value' from the ordered [sorted] response variable (mode).
          dfLvlVar3_ModeFreq <- round(dfLvlVar3_ModeDF$modeFreq, iDeciPlaces)    # Extract the 'mode frequency' from the ordered [sorted] response variable (mode).
          dfLvlVar3_ModePerc <- round(dfLvlVar3_ModeDF$modePerc, iDeciPlaces)    # Extract the 'mode percentage of the mode frequency' from the ordered [sorted] response variable (mode).
          
          # Calculate the Confidence Intervals around your mean...
          ciMult <- qt(dConfInt/2 + 0.5, as.numeric(dfLvlVar3_n) - 1)                  # Confidence Interval Multiplier 'ciMult' for standard error.
          dfLvlVar3_ConfInts <- round(dfLvlVar3_StdErr * ciMult, digits=iDeciPlaces)   # Calculate the Confidence Interval 'ci'.
          
          # Populate the PLACEHOLDER Data frame with the Cumulative Frequency Statistics...
          # colNames <- c(vsGroupVars[1], vsGroupVars[2], vsGroupVars[3], 'n', 'Min', 'Max', 'Range', paste0('Sum_', sMeanTitle), paste0('Mean_', sMeanTitle), 'ModeValue', 'ModeFreq', 'ModePerc', 'Median', 'StdErr', 'StdDev', 'ConfInts')   # Create a full list of column names for output dataframe.
          tempDF[rowIter, 1] <- lvlVar1
          tempDF[rowIter, 2] <- lvlVar2
          tempDF[rowIter, 3] <- lvlVar3
          tempDF[rowIter, 4] <- dfLvlVar3_n
          tempDF[rowIter, 5] <- dfLvlVar3_Min
          tempDF[rowIter, 6] <- dfLvlVar3_Max
          tempDF[rowIter, 7] <- dfLvlVar3_Range
          tempDF[rowIter, 8] <- dfLvlVar3_Sum
          tempDF[rowIter, 9] <- dfLvlVar3_Mean
          tempDF[rowIter, 10] <- dfLvlVar3_ModeVal
          tempDF[rowIter, 11] <- dfLvlVar3_ModeFreq
          tempDF[rowIter, 12] <- dfLvlVar3_ModePerc
          tempDF[rowIter, 13] <- dfLvlVar3_Median
          tempDF[rowIter, 14] <- dfLvlVar3_StdErr
          tempDF[rowIter, 15] <- dfLvlVar3_StdDev
          tempDF[rowIter, 16] <- dfLvlVar3_ConfInts
        }
      }
    }
  }
  
  
  # Capture Function END DateTime   ####
  endDateTime <- Sys.time()
  funcExeDur <- difftime(endDateTime, startDateTime, units="secs")
  message(cat(blue(paste0(' --> ', TAG_FUNC_ID, " 520 | FUNCTION EXECUTION DURATION: ", round(funcExeDur, 3), " seconds."))))
  message(cat(cyan(paste0(' --> ', TAG_FUNC_ID, ' ', "521", ' | ', "EXECUTION of CUSTOM FUNCTION '", TAG_FUNC_ID_FULL, " [ ", TAG_FUNC_ID, " ] ", "' STOPPED [ ", format(endDateTime, formatDateTime)," ]."))))
  
  
  # Returns the computed results to the function call instance...
  return(na.omit(tempDF))
}
