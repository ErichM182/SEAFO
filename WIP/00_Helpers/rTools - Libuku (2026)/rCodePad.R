'rcf_utils.windows.update.r' <- function(bFast=TRUE, bGUI=TRUE) {
  
  # NB NOTE: Only works on Windows Operating Systems !!
  
  # Prints current R version info to Console...
  print("Your currently installed R version information:"); print(version);
  
  # Installs and/or Loads required R Packages for easily updating R...
  reqPacks = c('installr', 'pacman')   # Update 'reqPacks' list accordingly.
  for (p in reqPacks) {   # Iterates through 'reqPacks' assessing list items one-by-one with the code below.
    if (!require(p, character.only=TRUE)) { install.packages(p) }   # Checks if library is not already installed & executes a new install if required.
    library(p, character.only=TRUE)    # Loads each library after installation.
  }
  
  # Execute the R Updating function...
  installr::updateR(fast=bFast, GUI=bGUI)
  
  # RECOMMENDATION:
  #  - You should select 'No' - 'Option 2' when prompted to "run updateR()
  #    from Rgui" and not from within RStudio !!
  
}

# Execute the function once read into the R Session Memory !!
rcf_utils.windows.update.r()


dfSub <- base::subset(
  x = dfChlaSansZERO, dfChlaSansZERO$Stations_nm == 2
)



# DEPTH Binning via Mutate ... (original idea)
### Depth_Bins_5m = base::cut(
###   Depth_Integer_m, 
###   breaks = c(0, 5, 10, 15, 20, 25, 30, 35, 40) # , 
###   # labels = c("Surf", "5m", "10m", "15m", "20m", "25m", "30m", "35m", "40m")
### ),
### Depth_Bins_10m = base::cut(
###   Depth_Integer_m, 
###   breaks = c(0, 10, 20, 30, 40) # , 
###   # labels = c("Surf", "10m", "20m", "30m", "40m")
### ),
