### ###|       ->   NEVER DELETE THE FIRST 15 LINES OF THIS < Code-Pad > R SCRIPT   <-      |### ###
####|   -> Use this R Script <file> for Random Coding Tasks during Code Development Cycle !!!   ####
### ### ~ ### ~ ### ~ ### ~ ### ~ ### ~ ### ~ ### ~ ### ~ ### ~ ### ~ ### ~ ### ~ ### ~ ### ~### ###


###   R Project Development <Run-Time Mode> Trackers   ###
RCT_IS_DEBUG_RT_MODE_   <- FALSE;   # <- The `DEBUG` <dev> Run-Time Mode Tracker ...
RCT_IS_VERBOSE_RT_MODE_ <- FALSE;   # <- The `VERBOSE` <dev> Run-Time Mode Tracker ...


### R Library CRAN Code and Documentation Checking Function ...
SEAFO::devs.check.code.specs(
  sbCheckCRAN = T,   # <- Set this to `FALSE` if you only want to update the documentation !!!
  sbIsProdRel = F    # <- Set this to `TRUE` if you are running a PRODUCTION Release <test> !!!
);



# base::assign(SEAFO::RENV_FSID$CONSTS_BOOL_IS_DEBUG, FALSE)
#
# base::get0(SEAFO::RENV_FSID$CONSTS_BOOL_IS_DEBUG)
#
#
#
# ssTestVAR_ <- "129";
# is.numeric(ssTestVAR_);
# is.character(ssTestVAR_);
# nchar(ssTestVAR_);
#
#
#
# SEAFO::info.post.note(sbPostAlways = T, sbRunByForce = F)
# SEAFO::info.post.func.self.id(
#   sbRunSelfID = T, sbPrintPretty = T, siFuncMode01L = 0L
# )
#
#
#
# vsListNames_ <- base::c("VAR_A", "VAR_B", "VAR_C", "VAR_X", "VAR_Y", "VAR_Z", "VAR_G")
# lsListVals_  <- base::list(
#   1982, "Value for VAR_B", "R-Object for VAR_C", FALSE,
#   "Value for VAR_Y", TRUE, "R-List for VAR_G"
# ); base::class(lsListVals_); base::typeof(lsListVals_)
# ### lsListVals_  <- c(
# ###   1982, "Value for VAR_B", "R-Object for VAR_C", FALSE,
# ###   "Value for VAR_Y", TRUE, "R-List for VAR_G"
# ### )
# dfListCON_ <- base::data.frame(
#   VarA = vsListNames_,
#   VarB = lsListVals_
# )
# dfListCON_[1:3, ]
#
#
#
# ### Function-use OPTION 1 (main purpose) -> Create Immutable R List Objects ...
# rlsListEnvLOCKD_ <- SEAFO::code.return.renv.list(
#   vsListNames = vsListNames_, lsListVals = lsListVals_,
#   sbLockList = T, sbRunByForce = T, sbPostAlways = T, sbRunSelfID = T
# )
# rlsListEnvLOCKD_$VAR_A
# rlsListEnvLOCKD_$VAR_G
# rlsListEnvLOCKD_$VAR_X
#
#
# SEAFO::devs.create.r.function(
#   ssFuncName = "CODE.New.R.FUNC.r",
#   ssFuncPath = "./W",
#   sbForceCreate = T,
#   sbIsLibrFunc = T
#   # sbForceFuncPath = T
# )
#
#
#
#
# dfProjFiles <- file.info(list.files(path = "./R", full.names = TRUE))
# file_info <- dfProjFiles[!dfProjFiles$isdir, ]    # 3. Filter out directories (keep only files)
# file_dates <- data.frame(
#   file_name = rownames(file_info),
#   modification_time = file_info$mtime
# )
# ordered_files <- file_dates[order(file_dates$modification_time, decreasing = TRUE), ]
# rownames(ordered_files) <- NULL
#
# class(file_info)
# class(dfProjFiles)
#
#
# enPlotsThemesD01 <- SEAFO::code_enums.create.renv.enum(
#   ### vsEnumVals = base::c("black_WHite", "ClasSIC",   # -> Observe how the input character values do
#   ###                "dark", "gRAY", "lighT", "LINE_draw",      #    not have a standard (i.e. uniform) case !!!
#   ###                "MiNiMAL", "voiD")
# );
# enPlotsThemesD01$BLACK_WHITE
#
#
# SEAFO::devs.find.code.instances(
#   ssFindText = "devs.find.code.instances", vsTargetLibs = c("SEAFO"), sbIgnoreCase = T
# )
#
#
#
# SEAFO::info.post.note(
#   sbPostAlways = T,
#   csIconCarat = "~>",                           # <- Sets the leading <start> icon to a "~>".
#   ssHead = "My-CUST-FUNC",                      # <- Sets the HEADER text of the notification ...
#   ssBody = "This is my COOL NOTE -> YaY !!!",   # <- Sets the MAIN <body> text of notification.
#   sbShowTail = FALSE                            # <- Hides the trailing <tail> icon object !!!
# )
#
#
#
#
#
#
#
# "my.custom.r.func" <- function(x=7, y=3, z=28) {
#
#   RCT_TAG_FUNC_ID <- "my.custom.r.func";  # <- ALWAYS TAG (ID) Custom R Functions accordingly !!!
#
#   valSUM <- sum(x, y, z);
#   cat(
#     paste0(
#       " \u279C ", RCT_TAG_FUNC_ID, " " ,
#       SEAFO::code_editor.fetch.celn(
#         RCT_TAG_FUNC_ID,   # <- Provide the Function ID (tag) for the Custom R Function ...
#         TRUE,              # <- <force> Run function even if DEBUG tracking is not activated !!!
#         1L                 # <- Define the call order <call sequence> for the `code_editor.fetch.celn()`
#       ),                   #    function calls inside the custom function code. This is the 1st
#       #    time the `code_editor.fetch.celn()` function is called inside this custom
#       #    function so the `siCallIndex` value here should == `1L`.
#       " | Summed all 3 input values < result: ", valSUM," > !!! \n"
#     )
#   );
#
#   valMEAN <- mean(x, y, z) / 3;
#   cat(
#     paste0(
#       " \u279C ", RCT_TAG_FUNC_ID, " " ,
#       SEAFO::code_editor.fetch.celn(
#         RCT_TAG_FUNC_ID,   # <- Provide the Function ID (tag) for the Custom R Function ...
#         TRUE,              # <- <force> Run function even if DEBUG tracking is not activated !!!
#         2L                 # <- Define the call order <call sequence> for the `code_editor.fetch.celn()`
#       ),                   #    function calls inside the custom function code. This is the 2nd
#       #    time the `code_editor.fetch.celn()` function is called inside this custom
#       #    function so the `siCallIndex` value here should == `2L`.
#       " | Averaged the 3 input values < result: ", round(valMEAN, 1)," > !!! \n"
#     )
#   );
#
#   # Notify function's SUCCESSFUL COMPLETION ( <- is only needed for code illustration) ...
#   cat(
#     paste0(
#       " \u279C ", RCT_TAG_FUNC_ID, " " ,
#       SEAFO::code_editor.fetch.celn(
#         RCT_TAG_FUNC_ID,   # <- Provide the Function ID (tag) for the Custom R Function ...
#         TRUE,              # <- <force> Run function even if DEBUG tracking is not activated !!!
#         3L                 # <- Define the call order <call sequence> for the `code_editor.fetch.celn()`
#       ),                   #    function calls inside the custom function code. This is the 3rd
#       #    time the `code_editor.fetch.celn()` function is called inside this custom
#       #    function so the `siCallIndex` value here should == `3L`.
#       " | CUSTOM R-FUNC `", tolower(RCT_TAG_FUNC_ID), "()` SUCESSFULLY EXECUTED !!! \n\n"
#     )
#   );
#
#   return(
#     list("SUM" = valSUM, "MEAN" = valMEAN)
#   );
# }
#
# ## Execute the custom R Function ...
# my.custom.r.func()
#


### #### -> Re-save <compressed> versions of legacy data sets !!!  ####
### dfSEAFO_EEZv11 <- base::readRDS(
###   file = "./data/01_EEZ_v11_(2019)_WGS84_Transformed_(HIGH_RES)_AFRICA.rds"
### )
### utils::head(dfSEAFO_EEZv11); base::class(dfSEAFO_EEZv11); base::typeof(dfSEAFO_EEZv11)
### base::format(utils::object.size(dfSEAFO_EEZv11), units = "auto")
###
### #### Save file as new output ...
### ssFilePath_ <- base::file.path(
###   ".", "data", base::paste0("dfSEAFO_EEZv11", ".rda")
### )
###
### #### Read file as new input ...
### base::load(file = ssFilePath_)
###
### base::save(
###   dfSEAFO_EEZv11, file = ssFilePath_, compress = "xz"
### )
###
### base::format(utils::object.size(dfSEAFO_EEZv11), units = "auto")
###
### ### Read file Size -> Format into readable units (KB, MB, GB)
### utils:::format.object_size(
###   x = base::file.size(ssFilePath_), units = "auto"
### )
###
### ### Preserve topology while reducing vertex density (adjust dTolerance in degrees/meters as needed)
### base::names(dfSEAFO_EEZv11)
### base::levels(base::as.factor(dfSEAFO_EEZv11$ISO_TER1))
### base::levels(base::as.factor(dfSEAFO_EEZv11$ISO_SOV1))
### base::levels(base::as.factor(dfSEAFO_EEZv11$TERRITORY1))
### base::levels(base::as.factor(dfSEAFO_EEZv11$SOVEREIGN1))
### ## base::table(dfSEAFO_EEZv11$SOVEREIGN1 == dfSEAFO_EEZv11$TERRITORY1)
### base::levels(base::as.factor(dfSEAFO_EEZv11$ISO_SOV1))[1:39] ==
### base::levels(base::as.factor(dfSEAFO_EEZv11$ISO_TER1))[1:39]
###
###
### #### Reduce SIZE of EEZ File ...
### dfSEAFO_EEZv11 <- dfSEAFO_EEZv11[
###   !(dfSEAFO_EEZv11$TERRITORY1 %in%
###       base::c(
###         "Comores", "Madagascar", "Seychelles", "Cape Verde", "Western Sahara", "Morocco",
###         "Canary Islands", "Algeria", "Tunisia", "Egypt", "Libya"
###       )
###    ),
### ]
### base::levels(base::as.factor(dfSEAFO_EEZv11_v02$TERRITORY1))
###
### base::save(
###   dfSEAFO_EEZv11, file = ssFilePath_, compress = "xz"
### )

### #### -> Check which data compression works best (i.e. is recommended) ...
### tools::checkRdaFiles("data/")
### tools::resaveRdaFiles(paths = "./data", compress = "xz")


#
# ### Set up a HexSticker for the SEAFO R Package Project ...
# sysfonts::font_add_google("Montserrat", "montserrat");
# showtext::showtext_auto();
# hexSticker::sticker(
#   subplot  = "./WIP/00_Helpers/SEAFO_icon.png",   # Your ggplot object OR "path/to/image.png"
#   package  = "SEAFO",                             # Package name displayed on the sticker
#
#   # Package title styling
#   p_size   = 22,                                  # Font size of "SEAFO"
#   p_color  = "#FFFFFF",                           # Text color
#   p_family = "montserrat",                        # Font family (remove if not using showtext)
#   p_y      = 1.45,                                # Vertical position of title (1 = center)
#
#   # Subplot sizing & placement
#   s_x      = 1,                                   # Horizontal center of graphic (1 = center)
#   s_y      = 0.85,                                # Vertical center of graphic
#   s_width  = 1.3,                                 # Width of graphic (use ~0.5 for external PNGs)
#   s_height = 0.8,                                 # Height of graphic (only needed for ggplot objects)
#
#   # Hexagon background & border
#   h_fill   = "#023E8A",                           # Deep ocean navy fill
#   h_color  = "#00B4D8",                           # Bright cyan border
#   h_size   = 1.5,                                 # Border thickness
#
#   # Optional: Add your GitHub or pkgdown URL along the bottom edge
#   url      = "https://github.com/ErichM182/SEAFO",
#   u_size   = 4.5,
#   u_color  = "#CAF0F8",
#
#   # Output settings
#   filename = "./WIP/00_Helpers/seafo_hex_raw.png",
#   dpi      = 300                                  # High resolution for clean scaling
# )
#




coBaseMapLM_ <- SEAFO::maps_dynamic.compile.basemap(
  sbHideWCL = FALSE
); coBaseMapLM_
### coBaseMapSM_ <- SEAFO::maps_static.compile.basemap(); coBaseMapSM_



#### Special Script for SC-specific work (non-anonymized input data set) ...
dfSEAFO_VMS_Raw_ <- utils::read.csv(
  file = base::file.path(
    ".", "WIP", "00_Helpers", "data", "dfSEAFO_GPS_VMS_SC_Work.csv"
  )
); base::names(dfSEAFO_VMS_Raw_); utils::head(dfSEAFO_VMS_Raw_, 7);

coBaseMapLM_VMS_ <- SEAFO::maps_dynamic.add.layer.points.data.vms(
  ssVarShipIDs = "NAME", ssLabelVarShipIDs = "Vessel ID",
  ssVarShipFlag = "FS", ssLabelVarShipFlag = "Vessel Flag",
  dfVMS = dfSEAFO_VMS_Raw_, lmMapObj = coBaseMapLM_, snSpeedSplit = 1.25,
  sbPlotOnlyFishingVMS = F, sbShowToggleMonth = T, sbShowShipFlag = T,
  vsShipColors = base::c("orange", "red", "magenta", "black", "yellow")
); coBaseMapLM_VMS_



coBaseMapLM_CPUE_ <- SEAFO::maps_dynamic.add.layer.points.cpue(

)



### ### dfSEAFO_VMS_ <- utils::read.csv("./data/dfSEAFO_GPS_VMS.csv");
### ### base::names(dfSEAFO_VMS_);
### coBaseMapLM_VMS_ <- SEAFO::maps_dynamic.add.layer.points.data.vms(
###   lmMapObj = coBaseMapLM_, snSpeedSplit = 1.25,
###   sbPlotOnlyFishingVMS = F, sbShowToggleMonth = T, sbShowShipFlag = T,
###   vsShipColors = base::c("orange", "red", "magenta", "black", "yellow")
### ); coBaseMapLM_VMS_






#
# "rcf_convert.shape.file.seafo" <- function(
#   ssPathToShape=base::file.path(
#     "WIP", "00_Helpers", "data", "SEAFO_Shapes",
#     "Fishing_Footprint_(all_gears)", "bottom_fishing_areas_all_gears.shp"
#   ), ssNotesGears="ALL Fishing Gear Types Allowed", sbSaveAsRDA=FALSE,
#   ssSaveFilePath="./data/dfSEAFO_FF_All_Gears.rda", ssSaveFileID="dfSEAFO_FF_All_Gears"
# ) {
#
#   ### STEP 01 - Read Shapefile Data into the active R Session memory ...
#   dfShapeData_ <- sf::st_read(   # <- Read GIS Shapefile into R ...
#     dsn = ssPathToShape
#   );
#
#   ### base::names(dfShapeData_);
#   ### base::attributes(dfShapeData_);
#   ### base::attributes(dfShapeData_)["Geodetic CRS"];
#
#   ### ### STEP 02 - Transform the Spatial Data projection (default: WGS84 [EPSG:4326]) ...
#   ### dfShapeData_WGS84_ <- sf::st_transform(   # <- Transform projection to WGS84 (EPSG:4326) ...
#   ###   x = dfShapeData_, crs = 4326
#   ### );
#
#   ### STEP 03 - Add new Variables (as needed) ...
#   dfShapeData_[["NotesGears"]]  <- ssNotesGears;
#   dfShapeData_[["ColorAsText"]] <- base::ifelse(
#     dfShapeData_[["Color"]] == 1, "green", "yellow"
#   );
#   dfShapeData_[["Projection"]]  <- sf::st_crs(dfShapeData_)$Name;
#
#   dfShapeData_ <- sfheaders::sf_to_df(
#     sf = dfShapeData_, fill = TRUE
#   )
#
#   if (sbSaveAsRDA) {
#     base::assign(
#       x = ssSaveFileID, value = dfShapeData_
#     );
#
#     ### STEP 04 - Save output Spatial File (if requested) ...
#     if (sbSaveAsRDA) {
#       base::save(
#         ssSaveFileID,
#         file = ssSaveFilePath
#       );
#     }
#   }
#
#   ### STEP 05 - Return output Spatial File (to function call) ...
#   base::return(dfShapeData_);
#
# }
#
#
# vsVarsToKeep_ <- base::c(
#   "OBJECTID", "Id", "File_ID", "Color", "Shape_Leng", "Shape_Area",
#   "NotesGears", "ColorAsText", "Projection", "sfg_id", "polygon_id", "linestring_id", "x", "y"
# );
#
# dfSEAFO_FF_All_Gears_ <- rcf_convert.shape.file.seafo(
#   ssPathToShape = base::file.path(
#     "WIP", "00_Helpers", "data", "SEAFO_Shapes",
#     "Fishing_Footprint_(all_gears)", "bottom_fishing_areas_all_gears.shp"
#   ), ssNotesGears = "ALL Fishing GEAR Types ALLOWED"
# );
# base::names(dfSEAFO_FF_All_Gears_);
# dfSEAFO_FF_All_Gears_$sfg_id == dfSEAFO_FF_All_Gears_$multipolygon_id;
# dfSEAFO_FF_All_Gears_v02_ <- dfSEAFO_FF_All_Gears_[ , vsVarsToKeep_];
# base::names(dfSEAFO_FF_All_Gears_v02_);
#
#
# dfSEAFO_FF_Pots_Gear_ <- rcf_convert.shape.file.seafo(
#   ssPathToShape = base::file.path(
#     "WIP", "00_Helpers", "data", "SEAFO_Shapes",
#     "Fishing_Footprint_(only_longline_gear)", "bottom_fishing_areas_longlines.shp"
#   ), ssNotesGears = "ONLY Longline & POT GEAR ALLOWED"
# );
# base::names(dfSEAFO_FF_Pots_Gear_);
# dfSEAFO_FF_Pots_Gear_$sfg_id == dfSEAFO_FF_Pots_Gear_$polygon_id;
# dfSEAFO_FF_Pots_Gear_v02_ <- dfSEAFO_FF_Pots_Gear_[ , vsVarsToKeep_];
# base::names(dfSEAFO_FF_Pots_Gear_v02_);
# dfSEAFO_FF_Pots_Gear_v03_ <- dfSEAFO_FF_Pots_Gear_v02_;
# dfSEAFO_FF_Pots_Gear_v03_$sfg_id <- base::ifelse(
#   dfSEAFO_FF_Pots_Gear_v03_$sfg_id %in% base::c(1, 2),
#   base::max(dfSEAFO_FF_All_Gears_v02_$sfg_id) + dfSEAFO_FF_Pots_Gear_v03_$sfg_id,
#   dfSEAFO_FF_Pots_Gear_v03_$sfg_id
# );
# base::summary(dfSEAFO_FF_Pots_Gear_v03_$sfg_id)
#
#
# base::names(dfSEAFO_FF_All_Gears_v02_) == base::names(dfSEAFO_FF_Pots_Gear_v03_);
# dfSEAFO_Fish_Foot_Print_Latest <- base::rbind(
#   dfSEAFO_FF_All_Gears_v02_, dfSEAFO_FF_Pots_Gear_v03_
# )
#
#
# base::save(
#   dfSEAFO_Fish_Foot_Print_Latest,
#   file = base::file.path("./data/dfSEAFO_Fish_Foot_Print_Latest.rda")
# )
#
# base::load(
#   file = base::file.path("./data/dfSEAFO_Fish_Foot_Print_Latest.rda")
# )
# base::names(dfSEAFO_Fish_Foot_Print_Latest)
# base::table(dfSEAFO_Fish_Foot_Print_Latest$OBJECTID)
#
#
# dfSEAFO_Fish_Foot_Print_Latest_v02_ <- dfSEAFO_Fish_Foot_Print_Latest[
#   base::order(dfSEAFO_Fish_Foot_Print_Latest$sfg_id),
# ];
#
#
#

dfRawCPUE_ <- readxl::read_xlsx(
  path = base::file.path(
    "C:/Users/Administrator/Documents", "00. SEAFO", "2026 - SC", "DataComm",
    "2026_SEAFO_SC_GER_Assessment", "Commercial_Catch_Data", "CPUE_GER_2005-2026.xlsx"
  ),
  sheet = "GER_CPUE_GPS_Data_R_FORMAT"
); base::names(dfRawCPUE_); utils::str(dfRawCPUE_); base::summary(dfRawCPUE_)
dfRawCPUE_[ dfRawCPUE_[["Set_Year"]] == 2010, c("Set_ID", "Vessel_ID","Set_Year", "Set_Tot_Catch_Kg")]

### ("Set_ID" %in% base::names(dfRawCPUE_))

dfStatsCATCH_ <- SEAFO::data_stats_calc.mean.stats(
  dfIN = dfRawCPUE_, ssVarY = "Set_Tot_Catch_Kg", ssVarYShort = "Catch_kg", sbSortData = T,
  vsGroupVars = c("Set_Year", "Set_Month", "Vessel_ID"), viSortTypeGroupVars = c(1, 1, 2),
  sbVerbose = F, sbRunSelfId = T
)
base::unique(dfStatsCATCH_$Set_Year)

coResHRCv01_ <- SEAFO::data_hcrs_calc.tac.via.v01.hcr(
  snCurrTAC = 162 , snSlopeCPUE = -0.0026758,
  sbCalcSlope = T, dfRawCPUEs = dfRawCPUE_,
  ssVarYear = "Set_Year", ssVarCatch = "Set_Tot_Catch_Kg", ssVarEffort = "Set_Tot_Pots_Count"
)
base::cat(coResHRCv01_$HCR_FORM)
coResHRCv01_$HCR_FUNC
coResHRCv01_$TAC_2026
coResHRCv01_$TAC_UNITS
coResHRCv01_$TAC_CAP_APPLIED
coResHRCv01_$TAC_2027_CAPPED
coResHRCv01_$TAC_2027_UNCAPPED
base::cat(coResHRCv01_$TAC_CAP_PERC)

dfCrabCPUE_ <- coResHRCv01_$DATA_FRAME
base::names(dfCrabCPUE_)
base::summary(dfCrabCPUE_)




