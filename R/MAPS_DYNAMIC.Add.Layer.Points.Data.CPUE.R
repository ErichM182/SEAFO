#? ### ### ### ### ### ### ###
#' @title Add a CPUE Points Layer to a SEAFO Leaflet BaseMap
#' @name maps_dynamic.add.layer.points.cpue
#' @family MAPS Functions (SEAFO)
#'
#'
#' @description
#' A Work-in-Progress (WIP) SEAFO Maps Function that overlays a set of georeferenced
#' catch-effort (CPUE / GPS) records, read from a CSV file, on an <already compiled> interactive
#' `leaflet` BaseMap (i.e. one returned by [SEAFO::maps_dynamic.compile.basemap()]). The records
#' are filtered to a single species, split into one `leaflet` overlay group per level of a
#' chosen grouping column (by default `Year`), and drawn as coloured circle markers (or as
#' hexagonal bins when `sbShowHexGrid = TRUE`). A Layers control listing the overlay groups -
#' captioned with `ssTitleLyrCntrlr` - is attached when `sbShowLyrCntrlr = TRUE`, and the compiled
#' widget is printed to the RStudio Viewer pane. <br> <br>
#'
#' NB: the function is still being built. Several of its arguments are accepted for future
#' compatibility but are not yet consumed by the body (see the *Work-in-progress status*
#' section of `@details`); the documentation below records the behaviour of the code as it
#' currently stands.
#'
#'
#' @param coLeafMap ([leaflet]) a `leaflet` map object (i.e. an `htmlwidget`) to which the points
#'                layer must be added. In the plotting path the argument may NOT be `NULL`: the
#'                function stops with an informative error (`stop()`) when it is (default:
#'                `NULL`). Typically the widget returned by
#'                [SEAFO::maps_dynamic.compile.basemap()]. NB: the modified widget is printed
#'                to the Viewer pane, not returned (see `@returns`).
#' @param ssFileGPS ([character]) a String or Text (i.e. [character]) value that specifies the
#'                 file name of the CSV data file holding the records (default: `NULL`). In
#'                 the plotting path the argument may NOT be `NULL`: the function stops with
#'                 an informative error when it is. The file is read with `utils::read.csv()`
#'                 from `file.path(ssPathData, ssFileGPS)`.
#' @param ssPathData ([character]) a String or Text (i.e. [character]) value that specifies the
#'                 directory (folder) in which `ssFileGPS` is located. When `NULL` (the
#'                 default) the function sets it to `"./02. Map Inputs/01. GPS Data/"` and
#'                 reports the fallback with blue and yellow console notes.
#' @param ssVarY ([character]) a String or Text (i.e. [character]) value that specifies the
#'              numeric column of the records used by the hex-bin branch - i.e. the value
#'              summarised as `HexVal` and passed to `leaflethex::addHexbin(colorvar = ...)`
#'              (default: `"Total_Catch_Weight_kg"`). It is only read when `sbShowHexGrid = TRUE`
#'              and a single-species selection is plotted (see `vsPlotSPP`); the circle-marker
#'              branch does not use it.
#' @param ssVarLAT ([character]) a String or Text (i.e. [character]) value that specifies the
#'                column holding the latitude of each record (default: `"Start_Set_Latitude"`).
#'                It is read with `as.numeric()` and drives the vertical position of the
#'                markers (and the `lat` column of the hex-bin frame). The column name is
#'                matched literally (no alias resolution).
#' @param ssVarLON ([character]) a String or Text (i.e. [character]) value that specifies the
#'                column holding the longitude of each record (default:
#'                `"Start_Set_Longitude"`). It is read with `as.numeric()` and drives the
#'                horizontal position of the markers (and the `lng` column of the hex-bin
#'                frame). The column name is matched literally (no alias resolution).
#' @param vsGroupBySelect ([character]) a String or Text (i.e. [character]) value that selects
#'                       how the grouping records are filtered before plotting. Only
#'                       `"NONE"` (the default) is currently implemented: the complete data
#'                       frame is used and no grouping filter is applied. Any other value
#'                       enters an empty branch and adds nothing to the map.
#' @param enModeHexAggr an enumerated value from the `enModeHexAGGR` enum (i.e. one of
#'                     `"COUNT"`, `"SUM"`, `"MAX"`, `"MIN"`, `"MEAN"`, `"MEDIAN"`; default:
#'                     `enModeHexAGGR$SUM`) that is intended to choose the hex-bin aggregation
#'                     function. RESERVED: the argument is currently NOT consumed - the body
#'                     hard-codes `"max"` (and the intended `switch()` is commented out).
#' @param sbShowHexGrid ([logical]) a Boolean value that specifies whether, in addition to the
#'                    circle markers, the selected records are summarised into hexagonal bins
#'                    with `leaflethex::addHexbin()` (default: `FALSE`). The branch only runs
#'                    inside the single-species selection (see `vsPlotSPP`): it computes
#'                    `HexVal` (the `ssVarY` value as a percentage of its total, printed row by
#'                    row), sets `lat`/`lng`, and adds the hexbin layer (radius 28, opacity
#'                    0.28, `uniformSize = TRUE`, red-to-green colour ramp, aggregation
#'                    hard-coded to `"max"`).
#' @param enTypeGPS an enumerated value from the `enTypeGPS` enum (i.e. one of `"BOTH"`,
#'                  `"CATCH"`, `"VMS"`; default: `enTypeGPS$CATCH`) that is intended to select
#'                  which GPS record type is plotted. RESERVED: the argument is currently NOT
#'                  consumed - every `enTypeGPS` branch in the body is commented out.
#' @param vsPlotSPP ([character]) a Character (i.e. [character]) vector describing the species
#'                  selection, taken from the `lstCodeSPP` list of key-species codes (default:
#'                  `lstCodeSPP$YHI`, i.e. `"Chaceon erytheiae"`, `"Deep-sea red crab"` and
#'                  `"YHI"`). Only the first and third elements are read: `vsPlotSPP[1]` is
#'                  compared with `lstCodeSPP$ALL[1]` (`"All Spp."`); when it differs the
#'                  records are subset on the literal column `SP_Scientific_Name` matched to
#'                  `vsPlotSPP[1]` - so that column must exist in the data - and the third
#'                  element `vsPlotSPP[3]` is used as the prefix of each overlay group id
#'                  (`"<vsPlotSPP[3]> - <level>"`). For `lstCodeSPP$TOP[1]` and
#'                  `lstCodeSPP$YHI[1]` the control caption is overridden (see
#'                  `ssTitleLyrCntrlr`). When `vsPlotSPP[1] == lstCodeSPP$ALL[1]` only an
#'                  "ALL" console message is printed and no points are added.
#' @param ssGroupBy ([character]) a String or Text (i.e. [character]) value that names the
#'                 column used to split the selected records into overlay groups (default:
#'                 `lstGroupBY$YEAR`, i.e. `"Year"`). One `leaflet` overlay group is created
#'                 per unique level of that column (ordered decreasing), each with its own
#'                 colour taken from `hcl.colors()` (`palette = "viridis"`). The `lstGroupBY`
#'                 list also offers `AREA = "SEAFO_Div"`, `MONTH = "Month"`,
#'                 `VESSEL = "VesselName"` and `SPECIES = "SP_Scientific_Name"`. The column
#'                 must exist in the input data.
#' @param ssTitleLyrCntrlr ([character]) a String or Text (i.e. [character]) value that
#'                        specifies the caption (title) prepended to the Leaflet Layers control
#'                        box via `htmlwidgets::onRender()` (default: `"SEAFO CA Map Layers"`).
#'                        In the single-species selection it is overridden to
#'                        `"SEAFO - Patagonian toothfish"` for `lstCodeSPP$TOP[1]` and to
#'                        `"SEAFO - Deep-sea red crab"` for `lstCodeSPP$YHI[1]`.
#' @param lsLocControls ([character]) a String or Text (i.e. [character]) value that gives the
#'                       placement of the Leaflet Layers control (default: `"left"`). Despite
#'                       the `ls` prefix it is a single string and is passed directly to
#'                       `position` in `leaflet::addLayersControl()`.
#' @param sbSaveMap ([logical]) a Boolean value that specifies whether the (otherwise
#'                 compiled) output map is saved (default: `FALSE`). The plotting and Layers
#'                 control logic only runs when `sbSaveMap = FALSE`; when `TRUE` the function
#'                 currently enters an empty branch and adds no layer to `coLeafMap`.
#'                 RESERVED: the save step is not implemented yet.
#' @param sbSingleMap ([logical]) a Boolean value intended to select single-map versus
#'                  multiple-map output (default: `TRUE`). RESERVED: the argument is not
#'                  referenced anywhere in the function body, so it currently has no effect.
#' @param ssPlotRate an enumerated value from the `enShowRTE` enum (i.e. one of `"NONE"`,
#'                  `"CATCH"`, `"CPUE"`, `"SPEED"`; default: `enShowRTE$NONE`) that is intended
#'                  to select the plotted rate. Only `"NONE"` is currently implemented: when
#'                  it matches, each group is drawn with `leaflet::addCircleMarkers()` (radius
#'                  3.15, fill opacity 1, outline weight 1.75 in black, fill colour from the
#'                  group palette, label = group id). Any other value enters an empty `else`
#'                  branch and adds nothing.
#' @param sbShowLabels ([logical]) a Boolean value that is intended to show the SEAFO area
#'                    labels on the map (default: `TRUE`). RESERVED: the argument is only
#'                    referenced in a commented-out block, so it currently has no effect.
#' @param sLabelsFull ([logical]) a Boolean value that is intended to choose full rather than
#'                   abbreviated SEAFO area labels (default: `FALSE`). RESERVED: the argument
#'                   is only referenced in a commented-out block, so it currently has no
#'                   effect. NB: despite the `s` prefix it is a logical value.
#' @param sbShowLyrCntrlr ([logical]) a Boolean value that specifies whether the Leaflet
#'                      Layers control is attached to the map (default: `TRUE`). When `TRUE`,
#'                      `leaflet::addLayersControl()` is called with
#'                      `overlayGroups = vsCntrlLYRs_` (the vector of group ids),
#'                      `position = lsLocControls` and
#'                      `options = layersControlOptions(collapsed = FALSE)`, piped into
#'                      `htmlwidgets::onRender()` to prepend the `ssTitleLyrCntrlr` caption.
#'                      When `FALSE` no Layers control is attached.
#' @param sbPrintInfoRF ([logical]) a Boolean value that tells the function to print the
#'                    full (complete) information block for the custom R function instead of
#'                    plotting (default: `FALSE`). When any of `sbPrintInfoRF`, `sbPrintArgsRF`
#'                    or `sbPrintStatusRF` is `TRUE`, the plotting code is skipped: the block
#'                    is printed to the console in cyan and a `list` is returned. Precedence
#'                    is `sbPrintInfoRF`, then `sbPrintStatusRF`, then `sbPrintArgsRF`.
#' @param sbPrintArgsRF ([logical]) a Boolean value that tells the function to print the
#'                     complete list of input arguments (only) for the custom R function
#'                     instead of plotting (default: `FALSE`). NB: the printed text is still
#'                     the inherited base-map argument template and does not yet describe
#'                     the arguments of this function.
#' @param sbPrintStatusRF ([logical]) a Boolean value that tells the function to print the
#'                       completion status (only) of the custom R function instead of plotting
#'                       (default: `FALSE`). NB: the printed status text is still the inherited
#'                       work-in-progress template and does not reflect this function's state.
#'
#'
#' @returns
#' The behaviour depends on the three print switches: <br>
#' * when `sbPrintInfoRF`, `sbPrintArgsRF` and `sbPrintStatusRF` are all `FALSE` (the default)
#'   the compiled `leaflet` widget is printed to the RStudio Viewer pane with `print()`, and
#'   the function returns the `lstDataOUT_` placeholder - i.e. `NULL`. The widget is NOT
#'   returned to the caller; <br>
#' * when `sbPrintInfoRF = TRUE` it returns `list(Info = ..., Status = ..., Args = ...)`
#'   (the three console text blocks); <br>
#' * when `sbPrintStatusRF = TRUE` (and `sbPrintInfoRF = FALSE`) it returns
#'   `list(Status = ...)`; <br>
#' * when `sbPrintArgsRF = TRUE` (and the other two are `FALSE`) it returns `list(Args = ...)`.
#'
#'
#' @details
#' ### Work-in-progress status
#' The function is under active development and several code paths are stubbed out or
#' commented out. In summary: <br>
#' * **Active** - `coLeafMap`, `ssFileGPS`, `ssPathData`, `ssVarY`, `ssVarLAT`, `ssVarLON`,
#'   `vsPlotSPP`, `ssGroupBy`, `ssTitleLyrCntrlr`, `lsLocControls`, `sbShowLyrCntrlr`,
#'   `sbPrintInfoRF`, `sbPrintArgsRF`, `sbPrintStatusRF`; <br>
#' * **Partially active** - `vsGroupBySelect` (only `"NONE"`), `sbShowHexGrid` (single-species
#'   branch only, aggregation hard-coded to `"max"`), `sbSaveMap` (only `FALSE` plots),
#'   `ssPlotRate` (only `enShowRTE$NONE` draws markers); <br>
#' * **RESERVED / no-op** - `enModeHexAggr`, `enTypeGPS`, `sbSingleMap`, `sbShowLabels`,
#'   `sLabelsFull`.
#'
#' ### Execution flow
#' 1. **Print bypass** - when any `sbPrint*RF` switch is `TRUE`, the inherited
#'    information/status/arguments templates are printed and a list is returned (see
#'    `@returns`); no map work or argument check is performed.
#' 2. **Argument checks** - in the plotting path `coLeafMap` and `ssFileGPS` may not be `NULL`
#'    (informative `stop()` with a red console message); a `NULL` `ssPathData` falls back to
#'    `"./02. Map Inputs/01. GPS Data/"` with blue and yellow notes.
#' 3. **Data import** - the CSV file is read with
#'    `utils::read.csv(file.path(ssPathData, ssFileGPS))`.
#' 4. **Species selection** - inside the `sbSaveMap = FALSE` and `vsGroupBySelect = "NONE"`
#'    path, when `vsPlotSPP[1]` differs from `lstCodeSPP$ALL[1]` the data are subset on
#'    `SP_Scientific_Name == vsPlotSPP[1]`; otherwise only the "ALL" console message is
#'    printed.
#' 5. **Group layers** - the selected records are split by the unique levels of
#'    `ssGroupBy`; within each level the rows are ordered by `ssVarLAT` (descending) and
#'    then `ssVarLON` (ascending). Each group is added with
#'    `leaflet::addCircleMarkers()` (when `ssPlotRate == enShowRTE$NONE`) under id
#'    `"<vsPlotSPP[3]> - <level>"` and coloured from `hcl.colors(n, palette = "viridis")`.
#' 6. **Hex-bin layer** - when `sbShowHexGrid = TRUE` a hex-bin summary is also added with
#'    `leaflethex::addHexbin()` (see `@param sbShowHexGrid`).
#' 7. **Layers control and output** - when `sbShowLyrCntrlr = TRUE` the control is attached
#'    with its caption; the widget is then printed to the Viewer pane.
#'
#' ### Column-name resolution
#' Unlike the VMS sibling function, this function does NO alias resolution for the data
#' columns: `ssVarLAT`, `ssVarLON`, `ssVarY`, `ssGroupBy` and (in the species subset)
#' `SP_Scientific_Name` are matched literally against the column names of the CSV file.
#'
#' ### External constants
#' The defaults reference the `lstCodeSPP`, `lstGroupBY`, `enTypeGPS`, `enModeHexAGGR` and
#' `enShowRTE` objects (the `en*` objects are created with
#' [SEAFO::code_enums.create.renv.enum()]). These helper objects are currently staged in
#' `WIP/00_Helpers/rCodeDEMO.R` rather than shipped under `R/` or `data/`, so the
#' package namespace cannot resolve them yet.
#'
#'
#' @examples
#' \dontrun{
#' ### Print the inherited function information (no map needed) ...
#' SEAFO::maps_dynamic.add.layer.points.cpue(sbPrintInfoRF = TRUE)
#'
#'
#' ### Add records to a compiled base map. The CSV file must carry the species column
#' ### 'SP_Scientific_Name' plus 'Start_Set_Latitude' and 'Start_Set_Longitude' ...
#' coMap <- SEAFO::maps_dynamic.compile.basemap()
#' SEAFO::maps_dynamic.add.layer.points.cpue(
#'   coLeafMap   = coMap,
#'   ssFileGPS  = "myCPUE.csv",
#'   ssPathData = "data",
#'   vsPlotSPP = c("Chaceon erytheiae", "Deep-sea red crab", "YHI")   # <- species selection ...
#' )
#'
#'
#' ### Group the points by month instead of the default Year ...
#' SEAFO::maps_dynamic.add.layer.points.cpue(
#'   coLeafMap  = coMap,
#'   ssFileGPS = "myCPUE.csv",
#'   ssGroupBy = "Month"
#' )
#' }
#'
#'
#'
#' @export
#? ### ### ###
"maps_dynamic.add.layer.points.cpue" <- function(
  coLeafMap=NULL, ssFileGPS=NULL, ssPathData=NULL, ssVarY='Total_Catch_Weight_kg',
  ssVarLAT='Start_Set_Latitude', ssVarLON='Start_Set_Longitude', vsGroupBySelect='NONE',
  enModeHexAggr=enModeHexAGGR$SUM, sbShowHexGrid=FALSE, enTypeGPS=enTypeGPS$CATCH,
  vsPlotSPP=lstCodeSPP$YHI, ssGroupBy=lstGroupBY$YEAR, ssTitleLyrCntrlr="SEAFO CA Map Layers",
  lsLocControls="left", sbSaveMap=FALSE, sbSingleMap=TRUE, ssPlotRate=enShowRTE$NONE,
  sbShowLabels=TRUE, sLabelsFull=FALSE, sbShowLyrCntrlr=TRUE, sbPrintInfoRF=FALSE,
  sbPrintArgsRF=FALSE, sbPrintStatusRF=FALSE
) {
  startEGLN_ <- 101;   # <- DO NOT DELETE OR MOVE !! <- Must ALWAYS BE on the very 1st line of the function body !!
  # lstMapLOC$TOPLEFT
  ###   Define the number of Editor lines (i.e. 'LineQTY') taken up by the Function Arguments ...   ###
  funcArgsLineQTY_ <- 4;   # <- DO NOT DELETE OR MOVE !!!



  ###   < --- --- --- --- --- --- ---  >   ####



  ####---   SECTION 1 - Run Function Init Processes   ---####
  ####---   1.1 - Identifier TAGs for Function   ---####
  base::gc();   # <- Clear any unused RAM before executing function ...
  TAG_FUNC_ID_SHORT_ <- 'SEAFO Maps Points';
  TAG_FUNC_ID_LONG_ <- 'SEAFO Maps Points Plotter ( SEAFO Map Points )';


  ####---   1.2 - Required Libraries   ---####
  ####   | - NOTES: Install or activate required libraries (packages)   ####
  if (FEET_SEAFO_MAP_PP_IS_INIT_RUN) {
    vsReqPacks <- c('crayon', 'beepr', 'RColorBrewer', 'leaflet', 'leafem', 'sfheaders', 'leaflethex');   # Update 'vsReqPacks' list accordingly.
    base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 123, ' | ', 'Loading required libraries { ', base::paste0(vsReqPacks, collapse = ", "), ' }'))))
    for (p in vsReqPacks) {   # Iterates through 'vsReqPacks' assessing list items one-by-one with the code below.
      if (base::suppressMessages(!base::require(p, character.only = TRUE))) {   # Checks if library is not already installed & executes a new install ...
        base::print(base::paste0(' > ', TAG_FUNC_ID_SHORT_, ' ', 126, ' -> ', 'Installing required library [ ', p, ' ] and dependencies !!'));
        if (p == 'leaflethex') {
          devtools::install_github("rpruim/leaflethex");
        } else {
          utils::install.packages(p);
        }
      }
      base::suppressPackageStartupMessages(base::suppressMessages(base::suppressWarnings(base::library(p, character.only = TRUE, quietly = TRUE))))    # Loads each library after installation - silently.
    }
    base::assign("FEET_SEAFO_MAP_PP_IS_INIT_RUN", FALSE, envir = base::globalenv());
  }


  ####---   1.3 - Capture Function START DateTime   ---####
  #   Capture Function START DateTime   #
  sDateTimeSTART_ <- base::Sys.time();
  sDateTimeFormat_ <- '%a, %d %b %Y - %X';   # Datetime Format:

  # Announce the Function Execution - START - to the user ...
  if (!sbPrintInfoRF && !sbPrintStatusRF && !sbPrintArgsRF) {   # <- Checks that ALL 3 Function Information Arguments are FALSE !!
    base::message((base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 146, ' | ', 'CUSTOM FUNCTION [ ', TAG_FUNC_ID_LONG_, ' ] ', 'STARTED [ ', base::format(sDateTimeSTART_, sDateTimeFormat_),' ].')));
  }


  ####---   1.4 - Function Information ( detailed )   ---####
  maxInfoChars_ <- 107;   # <- DO NOT CHANGE, DELETE OR MOVE !!! ( the maximum number of characters in the 'FUNCTION INFORMATION' Section line of code ) ...
  infoLine3Spaces_ <- maxInfoChars_ - (11 + nchar(TAG_FUNC_ID_LONG_));
  funcInfo_ <- base::paste0('\n',
                            '###-####################################################################################################-###', '\n',
                            '# > FUNCTION INFORMATION:                                                                              #####', '\n',
                            '# ID:      ', TAG_FUNC_ID_LONG_, strrep(' ', (infoLine3Spaces_)), '#', '\n',
                            '# INFO:    This custom R function compiles a stand-alone base map for the South Eastern Atlantic           #', '\n',
                            '#          Fisheries Organisation (SEAFO) Convention Area (CA).                                            #', '\n',
                            '# NOTES:   < no important usage notes required for this custom R function >                                #', '\n',
                            '# SOURCES: - https://www.leafletjs.com/           ( general [JavaScript] info )                            #', '\n',
                            '#          - https://rstudio.github.io/leaflet/   ( R specific info )                                      #', '\n',
                            '#          - https://leaflet-extras.github.io/leaflet-providers/preview/   ( Leaflet Tile Providers List)  #', '\n',
                            '# OUTPUTS: This custom function outputs (returns) a list containing the following R data objects:          #', '\n',
                            '#          [ BaseMap ] : a static base map (image) of the SEAFO CA.                                        #', '\n',
                            '#          [ coLeafMap ] : an interactive Leaflet map (SEAFO Base Map) for use with other custom functions.  #', '\n',
                            '# ######################################################################################################## #', '\n\n'
  );


  ####---   1.5 - Function Status ( explained )   ---####
  funcStatus_ <- base::paste0('\n',
                              '###-####################################################################################################-###', '\n',
                              '# > Status of (custom, main) function: [ Work-in-Progress ] ( function name ends in "_wip" ).          #####', '\n',
                              '#   - still need to implement the code logic for vsGroupVars[3] sorting and stats calculation.             #', '\n',
                              '#   - finally ... still need to ensure the Script Editor Gutter Line Numbering is correctly coded.         #', '\n',
                              '# ######################################################################################################## #', '\n\n'
  );


  ####---   1.6 - Function Arguments ( explained )   ---####
  funcArgs_ <- base::paste0('\n',
                            '# ======================================================================================================== #', '\n',
                            '# > FUNCTION ARGUMENTS: ( n = 31 )                                                                      ####', '\n',
                            '#    - sPathUtils     : [string] the absolute (directory) path to the "Map Utils" folder on the local      #', '\n',
                            '#                                computer where all the important base map (input) layer data sets are     #', '\n',
                            '#                                stored or located. [ default: NULL ]                                      #', '\n',
                            '#    - enMapSource    : [enum - MapSRC] the base layer (image) source as defined by the options of the     #', '\n',
                            '#                                       "MapSRC" enumerated data object. [ default: MapSRC$OCEAN ]         #', '\n',
                            '#    - enMapType      : [enum - MapTPE] the storage format for the static base map as defined by the       #', '\n',
                            '#                                        "MapTPE" enumerated data object. [ default: MapType$PNG ]         #', '\n',
                            '#    - bShowCA        : [boolean] a logical value that defines whether the SEAFO Convention Area (CA)      #', '\n',
                            '#                                 boundary should be plotted on the base map. [ default: TRUE ]            #', '\n',
                            '#    - bShowEEZs      : [boolean] a logical value that defines whether the African and SEAFO Economic      #', '\n',
                            '#                                 Exclusive Zones (EEZs) should be shown on the map. [ default: TRUE ]     #', '\n',
                            '#    - bShowCLAs      : [boolean] a logical value that defines whether the SEAFO Closed Areas should       #', '\n',
                            '#                                 be plotted on the base map. [ default: TRUE ]                            #', '\n',
                            '#    - sColrFillCA    : [string] the fill colour text value for the SEAFO Convention Area (CA) polygon     #', '\n',
                            '#                                layer. [ default: "transparent" ]                                         #', '\n',
                            '#    - sColrFillEEZs  : [string] fill colour text value for the Exclusive Economic Zones (EEZs) polygon    #', '\n',
                            '#                                layer. [ default: "white" ]                                               #', '\n',
                            '#    - sColrFillCLAs  : [string] fill colour text value for the SEAFO Closed Areas (CLAs) polygon layer.   #', '\n',
                            '#                                [ default: "red" ]                                                        #', '\n',
                            '#    - nFillAlphaCA   : [numeric] the transparency ( alpha ) decimal value for the SEAFO Convention        #', '\n',
                            '#                                 Area (CA) polygon layer. [ default: 1.00 ( i.e. "100%" ) ]               #', '\n',
                            '#    - nFillAlphaEEZs : [numeric] transparency ( alpha ) decimal value for the Exclusive Economic Zones    #', '\n',
                            '#                                 (EEZs) polygon layer. [ default: 0.28 ( i.e. "28%" ) ]                   #', '\n',
                            '#    - nFillAlphaCLAs : [numeric] transparency ( alpha ) decimal value for the SEAFO Closed Areas (CLAs)   #', '\n',
                            '#                                 polygon layer. [ default: 0.28 ( i.e. "28%" ) ]                          #', '\n',
                            '#    - sColrLineCA    : [string] the line colour text value for the SEAFO Convention Area (CA) polygon     #', '\n',
                            '#                                layer. [ default: "black" ]                                               #', '\n',
                            '#    - sColrLineEEZs  : [string] line colour text value for the Exclusive Economic Zones (EEZs) polygon    #', '\n',
                            '#                                layer. [ default: "white" ]                                               #', '\n',
                            '#    - sColrLineCLAs  : [string] line colour text value for the SEAFO Closed Areas (CLAs) polygon layer.   #', '\n',
                            '#                                [ default: "red" ]                                                        #', '\n',
                            '#    - enLineTypeCA   : [enum - LineTPE] the line type for the SEAFO Convention Area (CA) polygon layer    #', '\n',
                            '#                                        as defined by the "LineTPE" enum [ default: LineTPE$SOLID ]       #', '\n',
                            '#    - enLineTypeEEZs : [enum - LineTPE] line type for the Exclusive Economic Zones (EEZs) polygon layer   #', '\n',
                            '#                                        as defined by the "LineTPE" enum [ default: LineTPE$SOLID ]       #', '\n',
                            '#    - enLineTypeCLAs : [enum - LineTPE] line type for the SEAFO Closed Areas (CLAs) polygon layer as      #', '\n',
                            '#                                        defined by the "LineTPE" enum [ default: LineTPE$SOLID ]          #', '\n',
                            '#    - nLineWidthCA   : [numeric] line width decimal value for the SEAFO Convention Area (CA) polygon      #', '\n',
                            '#                                 layer outline or boundary (stroke). [ default: 1.00 ( i.e. "100%" ) ]    #', '\n',
                            '#    - nLineWidthEEZs : [numeric] line width decimal value for Exclusive Economic Zones (EEZs) polygon     #', '\n',
                            '#                                 layer outline or boundary (stroke). [ default: 1.00 ( i.e. "100%" ) ]    #', '\n',
                            '#    - nLineWidthCLAs : [numeric] line width decimal value for the SEAFO Closed Areas (CLAs) polygon       #', '\n',
                            '#                                 layer outline or boundary (stroke). [ default: 1.00 ( i.e. "100%" ) ]    #', '\n',
                            '#    - nLineAlphaCA   : [numeric] the transparency ( alpha ) decimal value for the SEAFO Convention        #', '\n',
                            '#                                 Area (CA) polygon layer outline. [ default: 1.00 ( i.e. "100%" ) ]       #', '\n',
                            '#    - nLineAlphaEEZs : [numeric] transparency ( alpha ) decimal value for the Exclusive Economic Zones    #', '\n',
                            '#                                 (EEZs) polygon layer outline. [ default: 1.00 ( i.e. "100%" ) ]          #', '\n',
                            '#    - nLineAlphaCLAs : [numeric] the transparency ( alpha ) decimal value for the SEAFO Closed Areas      #', '\n',
                            '#                                 (CLAs) polygon layer outline. [ default: 1.00 ( i.e. "100%" ) ]          #', '\n',
                            '#    - sbShowLabels    : [boolean] a logical value that defines whether the SEAFO Convention Area labels    #', '\n',
                            '#                                 should be plotted on the base map or not. [ default: TRUE ]              #', '\n',
                            '#    - bLabelsFull    : [boolean] a logical value that defines whether the SEAFO Convention Area labels    #', '\n',
                            '#                                 should be abbreviated ( short ) or not ( full ). [ default: FALSE ]      #', '\n',
                            '#    - bShowControls  : [boolean] a logical value that defines whether the SEAFO Leaflet Base Map Layer    #', '\n',
                            '#                                 Controls should be activated or not. [ default: FALSE ]                  #', '\n',
                            '#    - lsLocControls : [list] placement of the SEAFO Leaflet Base Map Layer Controls as defined by the    #', '\n',
                            '#                              "MapLoc" list options [ default: MapLoc$TOPLEFT ]                           #', '\n',
                            '#    - sbPrintInfoRF   : [boolean] a logical value that tells the function to print the full ( complete )   #', '\n',
                            '#                                 information for the custom R function. [ default: FALSE ]                #', '\n',
                            '#    - sbPrintArgsRF   : [boolean] a logical value that tells the function to print the complete list of    #', '\n',
                            '#                                 input arguments ( only ) for the custom R function. [ default: FALSE ]   #', '\n',
                            '#    - sbPrintStatusRF : [boolean] a logical value that tells the function to print the completion status   #', '\n',
                            '#                                 ( only ) of the custom R function. [ default: FALSE ]                    #', '\n',
                            '# ======================================================================================================== #', '\n\n'
  );


  ####---   1.7 - NB Internal Vectors, Variables & Constants    ---####
  # vsFuncMode_ <- c('SUM', 'COUNT');


  ####---   1.8 - Internal Helper Functions   ---####
  ###   Function that suppresses the default R (non-assignment) function 'output print' behaviour ...   ###
  rf_suppress.output <- function(varIN=NULL) {
    if (is.null(varIN)) {
      base::message(base::cat(crayon::red(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 457,' | ARGUMENT [ varIN ] CANNOT BE NULL !!!'))))
      base::stop(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 458, ' | ', TAG_FUNC_ID_LONG_," script terminated [ reason: 'varIN' == NULL ]."))
      # base::stop(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(), ' | ', TAG_FUNC_ID_LONG_," script terminated [ reason: 'varIN' == NULL ]."))
    } else {
      sink(nullfile());   # suppress output behaviour ( 'nullfile()' should work on both Linux and Windows systems ) ...
      varIN;              # simply return the input variable to the function call ...
      sink();             # deactivate output suppression ...
    }
  }


  ###   Function that extracts the Editor Gutter Line Number - EGLN (at the line location from which the function was called) ...   ###
  rf_get.egln <- function (nScriptStartEGLN=startEGLN_) {
    x <- base::.traceback(x = 1);
    editorGutterLineNumber_ <- if (!is.null(srcref <- attr(x[[1]], 'srcref'))) {
      srcfile <- base::attr(srcref, 'srcfile');
      srcref[1];   # + nScriptStartEGLN - (funcArgsLineQTY_ + 1);
    }
    base::return(editorGutterLineNumber_);
  }


  ###   Function that easily & correctly sorts MONTH categorical data of full and abbreviated length types ...   ###
  # 'f.sort.months' <- function(vectMonths, dfMonths=NULL) {
  #   tagMonth <- data.frame(m1 = month.name, m2 = month.abb, n = 1:12)
  #   matchedMonths <- if(max(nchar(vectMonths)) == 3) match(vectMonths, tagMonth[, 'm2']) else match(vectMonths, tagMonth[, 'm1'])
  #   vectMonths <- if(is.null(dfMonths)) vectMonths else dfMonths
  #   h <- data.frame(matchedMonths, vectMonths)
  #   h[order(matchedMonths), ][, -1]
  # }



  # Turn off 3rd Party Warnings while this function executes !!
  suppressWarnings({   # All R code executed beyond this line will NOT THROW 3rd Party Error Messages !!



    ###   < --- --- --- --- --- --- ---  >   ####



    # Create the Ouput Data List Object here already ...
    lstDataOUT_ <- NULL;

    if (sbPrintInfoRF || sbPrintArgsRF || sbPrintStatusRF) {

      if (sbPrintInfoRF) {

        # Print the Function Information ...
        base::cat(crayon::cyan(funcInfo_))

        # Print the Function Status ...
        base::cat(crayon::cyan(funcStatus_))

        # Print the Function Arguments ...
        base::cat(crayon::cyan(funcArgs_))

        # Compile the output data object ..
        lstDataOUT_ <- base::list('Info'=funcInfo_, 'Status'=funcStatus_, 'Args'=funcArgs_)

      } else if (sbPrintStatusRF) {

        # Print the Function Status ...
        base::cat(crayon::cyan(funcStatus_))

        # Compile the output data object ...
        lstDataOUT_ <- base::list('Status'=funcStatus_)

      } else if (sbPrintArgsRF) {

        # Print the Function Arguments ...
        base::cat(crayon::cyan(funcArgs_))

        # Compile the output data object ...
        lstDataOUT_ <- base::list('Args'=funcArgs_)
      }

    } else {

      ####---   SECTION 2 - Run CRITICAL Priming Code Logic   ---####
      beepr::beep(2)   # <- Notify user of FUNCTION EXECUTION START with an audio cue ...

      # Check that the Leaflet Map [argument] is not NULL ...
      if (base::is.null(coLeafMap)) {
        base::message(base::cat(crayon::red(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 542,' | ARGUMENT [ coLeafMap ] CANNOT BE NULL !!!'))));
        base::stop(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 543, ' | ', TAG_FUNC_ID_LONG_," script terminated [ reason: 'coLeafMap' == NULL ]."));
      }

      # Check that the GPS Data File [argument] is not NULL ...
      ssFileGPS_ <- ssFileGPS;
      if (base::is.null(ssFileGPS)) {
        base::message(base::cat(crayon::red(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 549,' | ARGUMENT [ ssFileGPS ] CANNOT BE NULL !!!'))));
        base::stop(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 550, ' | ', TAG_FUNC_ID_LONG_," script terminated [ reason: 'ssFileGPS' == NULL ]."));
      }

      # Check that the GPS Data File Path [argument] is not NULL ...
      ssPathData_ <- ssPathData;
      if (base::is.null(ssPathData)) {
        ssPathData_ <- "./02. Map Inputs/01. GPS Data/";
        base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 557,' | ARGUMENT [ ssPathData ] WAS NULL !!!'))));
        base::message(base::cat(crayon::yellow(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 558,' | ARGUMENT [ ssPathData ] SET TO DEFAULT VALUE -> "', ssPathData_,'" !!!'))));
      }



      ###   < --- --- --- --- --- --- ---  >   ####



      ####---   SECTION 3 - Execute Function Code Logic   ---####
      ####---   3.1 - Import GPS Input Data   ---####
      base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 569,' | READ INPUT GPS DATA SET ...'))));
      dfInGPS_ <- utils::read.csv(base::file.path(ssPathData_, ssFileGPS));


      ###   < --- --- --- >   ####


      ####---   3.2 - Compile the Actual Map[s]   ---####
      coLeafMapOut_ <- coLeafMap; vsCntrlLYRs_ <- NULL; lyrId_FINAL_ <- NULL; ssTitleLyrCntrlr_ <- ssTitleLyrCntrlr;
      base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 578,' | CHECK GPS DATA TYPE ...'))))
      ###? if (enTypeGPS == enTypeGPS$CATCH) {
      base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 580,' | CHECK MAP SAVE LOGICAL STATE ...'))))
      if (!sbSaveMap) {   # <- DO NOT SAVE the final (output) map[s] to the appropriate locations (has implication for plotting on a SINGLE MAP or not) ...
        base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 582,' | CHECK HEX GRID LOGICAL STATE ...'))))

        base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 584,' | CHECK GROUP BY SELECT STATUS ...'))))
        if (vsGroupBySelect == 'NONE') {   # <- DO NOT SELECT or FILTER any of the 'GroupBy' variable levels or values (i.e. USE THE FULL GROUPBY DATA SET) ...
          if (vsPlotSPP[1] != lstCodeSPP$ALL[1]) {
            base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 587,' | APPLY SPECIES DATA SELECTION REQUEST [ SINGLE ] ...'))))
            dfInGPS_ <- subset(dfInGPS_, dfInGPS_[["SP_Scientific_Name"]] == vsPlotSPP[1])

            if (vsPlotSPP[1] == lstCodeSPP$TOP[1]) {
              ssTitleLyrCntrlr_ <- 'SEAFO - Patagonian toothfish'
            } else if (vsPlotSPP[1] == lstCodeSPP$YHI[1]) {
              ssTitleLyrCntrlr_ <- 'SEAFO - Deep-sea red crab'
            }

            base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 596,' | APPLY GROUP BY CODE LOGIC - PART 1 of 3 ...'))))
            vssGroupByVars_ <- unique(as.factor(dfInGPS_[[ssGroupBy]]))
            vsColrs_ <-  grDevices::hcl.colors(length(vssGroupByVars_), palette = "viridis", alpha = NULL, rev = FALSE, fixup = TRUE)
            vssGroupByVars_ <- vssGroupByVars_[order(vssGroupByVars_, na.last=TRUE, decreasing=T)]
            # print(paste0(paste0('Group By Levels [ ', vsPlotSPP[3],' ]: { ' , vssGroupByVars_, ' }'), collapse = ", "))

            base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 602,' | APPLY GROUP BY CODE LOGIC - PART 2 of 3 ...'))))
            itrColrs_ <- 0;
            for (lvl in vssGroupByVars_) {

              itrColrs_ <- itrColrs_ + 1
              lyrId_FINAL_ <- paste0(vsPlotSPP[3], ' - ', lvl)
              vsCntrlLYRs_ <- base::append(vsCntrlLYRs_, lyrId_FINAL_)
              dfInGPS_Sub_ <-  subset(dfInGPS_, dfInGPS_[[ssGroupBy]] == lvl)
              dfInGPS_Sub_ <- dfInGPS_Sub_[order(as.numeric(dfInGPS_Sub_[[ssVarLAT]]), decreasing = T), ]
              dfInGPS_Sub_ <- dfInGPS_Sub_[order(as.numeric(dfInGPS_Sub_[[ssVarLON]]), decreasing = F), ]

              base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 613,' | APPLY GROUP BY CODE LOGIC - PART 3 of 3 ...'))))
              if (ssPlotRate == enShowRTE$NONE) {

                coLeafMapOut_ <- leaflet::addCircleMarkers(
                  map = coLeafMapOut_, data = dfInGPS_Sub_, group = lyrId_FINAL_,
                  lat = ~as.numeric(dfInGPS_Sub_[[ssVarLAT]]), lng = ~as.numeric(dfInGPS_Sub_[[ssVarLON]]),
                  radius = 3.15, fillOpacity = 1.0, weight = 1.75, color = 'black', fillColor = vsColrs_[itrColrs_], label = lyrId_FINAL_
                );
                # coLeafMapOut_ <- leaflet::addCircles(
                #   map = coLeafMapOut_, data = dfInGPS_,
                #   lat = ~as.numeric(.data[[ssVarLAT]]), lng = ~as.numeric(.data[[ssVarLON]]),
                #   radius = nRadius_VMS_Circles_, fillOpacity = 1.0, weight = nStrokeW_VMS_, color = strStrokeColr_VMS_,
                #   group = lyrId_VMS_Canan_02_, fillColor = ~FillColrs, label = ~paste0(Name, " ( ", GPS_Date, " ) | Speed: ", Speed_kts, " kts")
                # )

              } else {

              }
              # print(head(dfInGPS_Sub_[[ssGroupBy]], 1))
            }



            base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 636,' | COMPILING HEX-BINNED DATA - PART 1 of 3 !!!'))))
            if (sbShowHexGrid) {

              for (row in 1:nrow(dfInGPS_)) {
                # dfInGPS_$HexVal <- round((as.numeric(dfInGPS_[[ssVarY]][row]) / 260000) * 100, 2)
                dfInGPS_$HexVal <- base::round((base::as.numeric(dfInGPS_[[ssVarY]][row]) / sum(as.numeric(dfInGPS_[[ssVarY]]))) * 100, 2)
                base::print(dfInGPS_$HexVal[row])
              }

              base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 645,' | COMPILING HEX-BINNED DATA - PART 2 of 3 !!!'))))
              dfInGPS_$lat <- dfInGPS_[[ssVarLAT]]
              dfInGPS_$lng <- dfInGPS_[[ssVarLON]]

              # enModeHexAGGR$MAX
              # nHexAggregationMODE_ <- enModeHexAggr;
              sHexAggrMode_ <- "max";
              ### sHexAggrMode_ <- NULL;
              ### base::switch(
              ###   enModeHexAggr,
              ###   1 = sHexAggrMode_ <- "count",
              ###   2 = sHexAggrMode_ <- "sum",
              ###   3 = sHexAggrMode_ <- "max",
              ###   4 = sHexAggrMode_ <- "min",
              ###   5 = sHexAggrMode_ <- "mean",
              ###   6 = sHexAggrMode_ <- "median",
              ###   sHexAggrMode_ <- "sum"
              ### );

              base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 664,' | COMPILING HEX-BINNED DATA - PART 3 of 3 !!!'))))
              coLeafMapOut_ <- leaflethex::addHexbin(
                duration = 28,
                map = coLeafMapOut_, data = dfInGPS_, uniformSize = TRUE, opacity = 0.28, # group = lyrId_FINAL_,
                radius = 28, colorvar = ssVarY, highEndColor = "red", lowEndColor = "green", colorSummaryFunction = sHexAggrMode_
                # sizevar = "SP_Scientific_Name", # sizeSummaryFunction = "sum",
              );
            }

          } else {
            base::message(
              base::cat(
                crayon::blue(
                  base::paste0(
                    ' --> ', TAG_FUNC_ID_SHORT_, ' ', 678,
                    ' | APPLY SPECIES DATA SELECTION REQUEST [ ALL ] ...'
                  )
                )
              )
            );
          }
        } else {   # <- APPLY SELECT or FILTER to the 'GroupBy' variable levels or values (i.e. USE ONLY SPECIFIED GROUPBY VALUES or LEVELS) ...

        }

      } else {    # <- SAVE the final (output) map[s] - only return a Leaflet Map Object to the function call ...

      }
      ###? } else if (enTypeGPS == enTypeGPS$VMS) {

      ###? } else if (enTypeGPS == enTypeGPS$BOTH) {

      ###? }
      # dfSeafoCA_ <- base::readRDS(file=file.path(sPathUtils, '00_SEAFO_Convention_Area_WGS84_Transformed.rds'))
      # base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(),' | Imported SEAFO Convention Area (SEAFO CA) Polygon Data !!!'))))


      ####---   3.1 B - Import Polygon _ SEAFO Closed Areas _   ---####
      # dfSeafoCLAs_ <- base::readRDS(file=file.path(sPathUtils, '01_SEAFO_Closed_Areas_WGS84_Transformed.rds'))
      # base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(),' | Imported SEAFO Closed Areas (CLAs) Polygon Data !!!'))))

      ####---   3.1 C - Import Polygon _ Africa & SEAFO EEZs _   ---####
      # dfSeafoEEZs_ <- base::readRDS(file=file.path(sPathUtils, '02_EEZ_v11_(2019)_WGS84_Transformed_(HIGH_RES)_AFRICA_SEAFO.rds'))
      # base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(),' | Imported Exclusive Economic Zones (EEZs) Polygon Data !!!'))))


      ###   < --- --- --- >   ####


      ####---   3.2 - Convert Polygon Data into Map Layers   ---####
      base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 714,' | CONVERT IMPORTED POLYGON DATA INTO MAP LAYERS ...'))))

      ####---   3.2 A - Sort the SEAFO CA Data Layer by Area ID   ---####
      # dfSeafoCA_ <- dfSeafoCA_[base::order(dfSeafoCA_$ET_ID), ]   # Sorts the row data in Alpha-Numeric (ascending order) based on the 'ET_ID' Variable [column] Values !!

      ####---   3.2 B - Add 'Special Variable Tags' as required   ---####
      # dfSeafoCA_$AreaTag <- ifelse(base::nchar(dfSeafoCA_$ET_ID) == 1, base::paste0('SEAFO CA - Sub-Area ', dfSeafoCA_$ET_ID), base::paste0('SEAFO CA - Division ', dfSeafoCA_$ET_ID))

      ####---   3.2 C - Add 'SF' Headers to Polygon Data Frames _ EEZs _   ---####
      # Benguela Current Convention - BCC - Member States ONLY !!
      # base::names(dfSeafoEEZs_)
      # raster::head(dfSeafoEEZs_, 7)
      # sfLyr_EEZs_ <- sfheaders::sf_polygon(
      #   y = "lat",
      #   x = "long",
      #   keep = TRUE,   # Preserves ALL the columns from the original input data frame (into the output 'sf' data object) !!
      #   obj = dfSeafoEEZs_,
      #   polygon_id = 'group'   # "id",
      # )
      # base::class(sfLyr_EEZs_)
      # raster::head(sfLyr_EEZs_, 7)
      base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 735,' | Converted Exclusive Economic Zones (EEZs) Data to Map Layer !!!'))))

      ####---   3.2 D - Add 'SF' Headers to Polygon Data Frames _ SEAFO CA _   ---####
      # base::names(dfSeafoCA_)
      # raster::head(dfSeafoCA_, 7)
      # base::summary(dfSeafoCA_$piece)
      # sfLyr_SEAFO_CA_ <- sfheaders::sf_polygon(
      #   y = "lat",
      #   x = "long",
      #   keep = TRUE,   # Preserves ALL the columns from the original input data frame (into the output 'sf' data object) !!
      #   obj = dfSeafoCA_,
      #   polygon_id = 'group' # "id",
      # )
      # base::class(sfLyr_SEAFO_CA_)
      # raster::head(sfLyr_SEAFO_CA_, 7)
      base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 750,' | Converted SEAFO Convention Area (SEAFO CA) Data to Map Layer !!!'))))

      ####---   3.2 D - Add 'SF' Headers to Polygon Data Frames _ SEAFO Closed Areas _   ---####
      # base::names(dfSeafoCLAs_)
      # raster::head(dfSeafoCLAs_, 7)
      # base::summary(dfSeafoCLAs_$piece)
      # sfLyr_SEAFO_CLAs_ <- sfheaders::sf_polygon(
      #   y = "lat",
      #   x = "long",
      #   keep = TRUE,   # Preserves ALL the columns from the original input data frame (into the output 'sf' data object) !!
      #   obj = dfSeafoCLAs_,
      #   polygon_id = 'group', # "id",
      # )
      # base::class(sfLyr_SEAFO_CLAs_)
      # base::head(sfLyr_SEAFO_CLAs_, 7)
      base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 765,' | Converted SEAFO CLosed Areas (SEAFO CLAs) Data to Map Layer !!!'))))


      ###   < --- --- --- >   ####


      ####--- 3.3 - Prime SEAFO CA Division & Sub-Area Tags ---####
      # vsTagsSEAFO_ <- c(   'A',   'A1',    'B',   'B1',    'C',   'C1',    'D',   'D1')
      # vsTagsSEAFO_FULL_ <- c(   'Division A',   'Sub-Area A1',    'Division B',   'Sub-Area B1',    'Division C',   'Sub-Area C1',    'Division D',   'Sub-Area D1')
      # vnTagsLATs_  <- c(-01.15, -06.15, -21.15, -21.15, -29.15, -29.15, -41.15, -45.85)
      # vnTagsLONs_  <- c(-19.50,  -4.35, -19.50,   3.35, -19.50,   3.35, -19.50,   7.45)


      ###   < --- --- --- >   ####


      ####---   3.4 - Compile Leaflet Base Map   ---####
      base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 782,' | COMPILE LEAFLET BASEMAP ...'))))

      ####---   3.4 A - Initialize Map Control Layers Vector   ---####
      # lyrId_CA_ <- 'SEAFO CA (v01, 2008)'
      # vsCntrlLYRs_ <- c(lyrId_CA_)   # <- Prime the vector with the 1st entry -> 'SEAFO CA' !!

      ####---   3.4 B - Initialize the Leaflet Map Object   ---####
      # coLeafMap_ <- leaflet();
      # coLeafMapSansZoom_ <- leaflet(options = leafletOptions(zoomControl = FALSE));
      # base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(),' | Leaflet Map Object intialized ...'))))

      ####---   3.4 C - Add Scale Bar Map Object   ---####
      # addGraticule() %>%
      # coLeafMap_ <- addScaleBar(map=coLeafMap_, "bottomleft")
      # coLeafMapSansZoom_ <- addScaleBar(map=coLeafMapSansZoom_, "bottomleft")
      # base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(),' | Leaflet Map Scale Bar Object added ...'))))

      ####---   3.4 D - Set Maps [ init ] View Port Bounds   ---####
      # setView(lng = 5.00114, lat = -24.97204, zoom = 3.49)
      # coLeafMap_ <- fitBounds(map=coLeafMap_, lng1 = -25.25, lat1 = 2.75, lng2 = 31.25, lat2 = -52.05)
      # coLeafMapSansZoom_ <- fitBounds(map=coLeafMapSansZoom_, lng1 = -25.25, lat1 = 2.75, lng2 = 31.25, lat2 = -52.05)
      # base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(),' | Leaflet Map [viewport] bounds set ...'))))

      ####---   3.4 E - Add Measurement Tool Map Object   ---####
      # Only add the Measure Control the the Main Leaflet Map - no need to add it to the 'sansZoom' map...
      # coLeafMap_ <- addMeasure(map=coLeafMap_, localization="na", position="topleft", activeColor="#3D535D", completedColor="#7D4479",
      #                        primaryAreaUnit="hectares", secondaryAreaUnit="sqmeters", primaryLengthUnit="kilometers")
      # base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(),' | Leaflet Map Measurement Tool added ...'))))

      ####---   3.4 F - Add Mouse Pointer Real-time Tracker Map Object   ---####
      # Add the Mouse Point Co-ordinate Real-time Tracking Information...
      # coLeafMap_ <- coLeafMap_ %>% leafem::addMouseCoordinates(epsg = "EPSG:4326", proj4string = "+proj=utm +zone=32 +ellps=WGS84 +datum=WGS84 +units=m +no_defs")
      # base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(),' | Leaflet Map Mouse Pointer Tracking Tool added ...'))))

      ####---   3.4 G - Add Base Map Tiles & Attributes   ---####
      # addTiles() %>% addProviderTiles("Esri.WorldTopoMap", group = "ESRI Topo") %>%
      # addProviderTiles("Esri.WorldImagery", group = "ESRI Aerial") %>%
      # addProviderTiles("Esri.OceanBasemap", group = "ESRI World Ocean") %>%
      # zoomMin_ <- 0; zoomMax_ <- 12;
      # urlBaseMap_ <- NULL; attrBaseMap_ <- NULL; grpBaseMap_ <- NULL;
      # if (enMapSource == MapSRC$OCEAN) {
      #   zoomMin_ <- 2; zoomMax_ <- 10;
      #   grpBaseMap_ <- 'ESRI OceanBaseMap'
      #   urlBaseMap_ <- paste0("https://server.arcgisonline.com/ArcGIS/rest/services/Ocean_Basemap/MapServer/tile/{z}/{y}/{x}")
      #   attrBaseMap_ <- paste0("Tiles &copy; Esri &mdash; Sources: GEBCO, NOAA, CHS, OSU, UNH, CSUMB, National Geographic, DeLorme, NAVTEQ, and Esri")
      # } else if (enMapSource == MapSRC$NATGEO) {
      #   zoomMin_ <- 2; zoomMax_ <- 14;
      #   grpBaseMap_ <- 'ESRI NatGeoWorldMap'
      #   urlBaseMap_ <- paste0('https://server.arcgisonline.com/ArcGIS/rest/services/NatGeo_World_Map/MapServer/tile/{z}/{y}/{x}')
      #   attrBaseMap_ <- paste0('Tiles &copy; Esri &mdash; National Geographic, Esri, DeLorme, NAVTEQ, UNEP-WCMC, USGS, NASA, ESA, METI, NRCAN, GEBCO, NOAA, iPC')
      # }
      # coLeafMap_ <- addTiles(map=coLeafMap_, group=grpBaseMap_, urlTemplate = urlBaseMap_, attribution = attrBaseMap_, options = providerTileOptions(minZoom = zoomMin_, maxZoom = zoomMax_))
      # coLeafMapSansZoom_ <- addTiles(map=coLeafMapSansZoom_, group=grpBaseMap_, urlTemplate = urlBaseMap_, attribution = attrBaseMap_, options = providerTileOptions(minZoom = zoomMin_, maxZoom = zoomMax_))
      # base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(),' | Leaflet Map base map tiles selected & added ...'))))


      ###   < --- --- --- >   ####


      ####---   3.5 - Add Base Map Layers   ---####
      base::message(base::cat(crayon::blue(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 842,' | FINALIZE LEAFLET BASEMAP LAYERS ...'))))

      ####---   3.5 A - Add Map Layer _ SEAFO CA _   ---####
      # if (bShowCA) {
      #   # lyrId_CA_ <- 'SEAFO CA (v01, 2008)'
      #   coLeafMap_ <- addPolygons(map=coLeafMap_, data=sfLyr_SEAFO_CA_, weight=nLineWidthCA, fillColor=sColrFillCA, col=sColrLineCA,
      #                           fillOpacity=nFillAlphaCA, opacity = nLineAlphaCA, label=~AreaTag, popup=~AreaTag, group=lyrId_CA_)
      #   coLeafMapSansZoom_ <- addPolygons(map=coLeafMapSansZoom_, data=sfLyr_SEAFO_CA_, weight=nLineWidthCA, fillColor=sColrFillCA, col=sColrLineCA,
      #                                   fillOpacity=nFillAlphaCA, opacity = nLineAlphaCA, label=~AreaTag, popup=~AreaTag, group=lyrId_CA_)
      #   base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(),' | Added Map Layer - SEAFO Convention Area ...'))))
      # }

      ####---   3.5 B - Add Map Layer _ Africa & SEAFO EEZs _   ---####
      # if (bShowEEZs) {
      #   lyrId_EEZs_ <- 'EEZs - Africa & SEAFO (v11, 2019)'
      #   vsCntrlLYRs_ <- base::append(vsCntrlLYRs_, lyrId_EEZs_)
      #   coLeafMap_ <- addPolygons(map=coLeafMap_, data=sfLyr_EEZs_, weight=nLineWidthEEZs, col=sColrLineEEZs, opacity = nLineAlphaEEZs,
      #                           fillColor=sColrFillEEZs, fillOpacity=nFillAlphaEEZs, label=~EezTag, popup=~EezTag, group=lyrId_EEZs_)
      #   coLeafMapSansZoom_ <- addPolygons(map=coLeafMapSansZoom_, data=sfLyr_EEZs_, weight=nLineWidthEEZs, col=sColrLineEEZs, opacity = nLineAlphaEEZs,
      #                                   fillColor=sColrFillEEZs, fillOpacity=nFillAlphaEEZs, label=~EezTag, popup=~EezTag, group=lyrId_EEZs_)
      #   base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(),' | Added Map Layer - Exclusive Economic Zones (EEZs) ...'))))
      # }

      ####---   3.5 C - Add Map Layer _ SEAFO Closed Areas _   ---####
      # if (bShowCLAs) {
      #   lyrId_CLAs_ <- 'SEAFO Closed Areas'
      #   vsCntrlLYRs_ <- base::append(vsCntrlLYRs_, lyrId_CLAs_)
      #   coLeafMap_ <- addPolygons(map=coLeafMap_, data=sfLyr_SEAFO_CLAs_, weight=nLineWidthCLAs, col=sColrLineCLAs, opacity = nLineAlphaCLAs,
      #                           fillColor=sColrFillCLAs, fillOpacity=nFillAlphaCLAs, label=~Name, popup=~Name, group=lyrId_CLAs_)
      #   coLeafMapSansZoom_ <- addPolygons(map=coLeafMapSansZoom_, data=sfLyr_SEAFO_CLAs_, weight=nLineWidthCLAs, col=sColrLineCLAs, opacity = nLineAlphaCLAs,
      #                                   fillColor=sColrFillCLAs, fillOpacity=nFillAlphaCLAs, label=~Name, popup=~Name, group=lyrId_CLAs_)
      #   base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(),' | Added Map Layer - SEAFO Closed Areas (CLAs) ...'))))
      # }

      ####---   3.5 D - Add Map Layer _ SEAFO Area Tags _   ---####
      # if (sbShowLabels) {
      #   vsAreaTagsFINAL_ <- NULL
      #   lyrId_AreaTags_ <- 'SEAFO Labels'
      #   vsCntrlLYRs_ <- base::append(vsCntrlLYRs_, lyrId_AreaTags_)
      #   if (sLabelsFull) {
      #     vsAreaTagsFINAL_ <- vsTagsSEAFO_FULL_
      #   } else {
      #     vsAreaTagsFINAL_ <- vsTagsSEAFO_
      #   }
      #   coLeafMap_ <- addLabelOnlyMarkers(map=coLeafMap_, lng=vnTagsLONs_, lat=vnTagsLATs_, label=vsAreaTagsFINAL_,
      #                                   group=lyrId_AreaTags_, labelOptions=labelOptions(
      #                                     noHide=T, textOnly=T, # textsize=85,
      #                                     style = list(
      #                                       "color" = "gray30",
      #                                       "font-weight" = "bold",
      #                                       # "font-family" = "serif",
      #                                       # "font-style" = "italic",
      #                                       # "box-shadow" = "3px 3px rgba(0,0,0,0.25)",
      #                                       "font-size" = "14px"
      #                                       # "border-color" = "rgba(0,0,0,0.5)"
      #                                       )
      #                                     )
      #                                   )
      #   coLeafMapSansZoom_ <- addLabelOnlyMarkers(map=coLeafMapSansZoom_, lng=vnTagsLONs_, lat=vnTagsLATs_, label=vsAreaTagsFINAL_,
      #                                           group=lyrId_AreaTags_, labelOptions=labelOptions(
      #                                             noHide=T, textOnly=T, # textsize=85,
      #                                             style = list(
      #                                               "color" = "gray30",
      #                                               "font-weight" = "bold",
      #                                               # "font-family" = "serif",
      #                                               # "font-style" = "italic",
      #                                               # "box-shadow" = "3px 3px rgba(0,0,0,0.25)",
      #                                               "font-size" = "14px"
      #                                               # "border-color" = "rgba(0,0,0,0.5)"
      #                                               )
      #                                             )
      #                                           )
      #   base::message(base::cat(crayon::cyan(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', rf_get.egln(),' | Added Map Layer - SEAFO Area Labels ...'))))
      # }

      ####---   3.5 E - Add Map Layer Controller Object   ---####
      print(vsCntrlLYRs_)
      if (sbShowLyrCntrlr) {
        coLeafMapOut_ <- htmlwidgets::onRender(   # Adds a Header ( title ) to the Layer Control Box !!
          leaflet::addLayersControl(
            # baseGroups = vsBaseLayers,       # The BASE Layers Control Vector (with 3 BASE Layers included)
            overlayGroups = vsCntrlLYRs_,      # The Layers Control Vector (with all active layers included)
            map = coLeafMapOut_, position = lsLocControls,
            options = leaflet::layersControlOptions(collapsed = FALSE)
          ),
          base::paste0(" function() { $('.leaflet-control-layers-overlays').prepend('<label style=\"text-align:center\">", ssTitleLyrCntrlr_,"</label>'); } ")
        )
      }

      ####---   3.5 F - Compile Final Map Result   ---####
      print(coLeafMapOut_)   # <- Outputs the 'coLeafMap' to the R Studio Viewer window ...
      # lstDataOUT_ <- base::list('BaseMap'=coLeafMapSansZoom_, 'coLeafMap'=coLeafMap_);

    }



    ###   < --- --- --- --- --- --- ---  >   ####



    ####---   SECTION 4 - FUNCTION OUTPUTS - Define any required function outputs here   ---####
    #   Capture Function END DateTime   #
    if (!sbPrintInfoRF && !sbPrintStatusRF && !sbPrintArgsRF) {
      beepr::beep(2)   # <- Notify user of FUNCTION EXECUTION END with an audio cue ...
      sDateTimeSTOP_ <- base::Sys.time();
      funcExeDur_ <- base::difftime(sDateTimeSTOP_, sDateTimeSTART_, units='secs');
      infoExecTime_ <- base::paste0('FUNCTION EXECUTION TIME: ', base::round(funcExeDur_, 3), ' seconds');
      base::message(base::paste0(' --> ', TAG_FUNC_ID_SHORT_, ' ', 949, ' | ', 'CUSTOM FUNCTION [ ', TAG_FUNC_ID_LONG_, ' ] ', 'STOPPED [ ', base::format(sDateTimeSTOP_, sDateTimeFormat_),' - ', infoExecTime_, ' ]'));
    }

    # Hand over the final result[s] to the function call ...
    if (!sbPrintInfoRF && !sbPrintStatusRF && !sbPrintArgsRF) {
      base::return(lstDataOUT_);
    } else {
      base::return(rf_suppress.output(lstDataOUT_));
    }

  });   # The 'suppressWarnings({})' closure bracket or brace !!

}


