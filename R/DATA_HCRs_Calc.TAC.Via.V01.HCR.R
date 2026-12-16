#? ### ### ### ### ### ### ###
#' @title Calculate TAC via v01 HCR
#' @name data_hcrs_calc.tac.via.v01.hcr
#' @family DATA Functions (`SEAFO`)
#'
#'
#' @description
#' A SEAFO Data Function that calculates the Total Allowable Catch (TAC) for subsequent years on the
#' basis of the first Harvest Control Rule (HCR) defined for SEAFO fisheries. Known as the "v01 HCR"
#' or "Version 1 Harvest Control Rule", this HCR was first adopted by SEAFO in 2015 from the
#' Northern Atlantic Fisheries Organization (NAFO) where it formed part of the Greenland Halibut
#' fishery management toolkit. After adoption in 2015 this HCR was applied to all commercially
#' exploited fish stocks of the SEAFO CA (i.e. Patagonian toothfish, Deep-sea red crab, Alfonsino,
#' Orange roughy & Pelagic armourhead/Southern boarfish). The HCR follows a simple concept of using
#' the Catch per unit effort (CPUE) slope (from the five most recent fishing years) as a directional
#' scalar, and applying this scalar to the current TAC (alongside a magnifier) to determine the TAC
#' for the subsequent year. <br> <br>
#'
#' **Formula**: `TACy+1 = TACy * (1 + lambda * slope)` <br>
#' - If slope is zero or positive then lambda fixed to a value of 1
#' (`slope >= 0 ... lambda == 1`). <br>
#' - If slope is negative then lambda fixed to a value of 2 (`slope < 0 ... lambda == 2`)
#' to signify more responsive management action. <br> <br>
#'
#' The function operates in two modes: <br>
#' 1. `Basic Mode` (`sbCalcSlope = FALSE`): 1A - the user provides the CPUE slope value (via
#'    `snSlopeCPUE`) and the current TAC (via `snCurrTAC`) and runs the function. The function
#'    applies the v01 HCR to that slope, returns the result as an output and prints the result to
#'    the R console as well. <br>
#' 2. `Advanced Mode` (`sbCalcSlope = TRUE`): 2A - the user provides an input data frame (via
#'    `dfRawCPUEs`) containing the raw (i.e. complete & unprocessed set-by-set) catch and effort
#'    data; 2B - the user defines the `catch`, `effort` & `year` variable names of the input data
#'    frame via `ssVarCatch`, `ssVarEffort` & `ssVarYear`, respectively; 2C - the user sets the
#'    `sbCalcSlope` function argument to a value of `TRUE` and runs the function. The function
#'    will then: 1. compile the annually aggregated CPUE results for the entire `ssVarYear` series
#'    provided; 2. calculate the slope on the tail-end (i.e. terminal five fishing years) of the
#'    time series, and 3. run the HCR calculation using the computed CPUE slope value. In
#'    `Advanced Mode` the function also compiles & outputs (returns) two `ggplot2` plots: <br>
#'    - CPUE Plot: the computed CPUE series (with optional trend line across terminal five fishing
#'      years of plot); and <br>
#'    - HCR Plot: the computed HCR slope (terminal five fishing year CPUEs) with slope statistics.
#'
#'
#' @details
#' ### Annual CPUE aggregation (`Advanced Mode`)
#' The raw set-by-set data supplied via `dfRawCPUEs` is aggregated to one record per value of
#' `ssVarYear`, and the CPUE of each fishing year is computed as the *ratio of totals*
#' (i.e. `sum(catch) / sum(effort)` for that year), not as the mean of the set-level ratios. A
#' year whose summed effort is zero - or whose summed effort is `NA` - yields an `NA` CPUE, and
#' such years are excluded from the trend fit but still appear in the returned `CPUE_TABLE`. The
#' values of `ssVarYear` must be numeric (or numeric-coercible), because the HCR slope is a slope
#' *per year* and a non-numeric year axis would make it a slope per position in the series.
#'
#' ### Terminal-five rule
#' The v01 HCR defines the slope over the *five most recent* fishing years. The slope is therefore
#' fitted (by ordinary least squares) to the terminal `min(5, n)` rows of the aggregated CPUE
#' series. When fewer than five fishing years are available all of them are used and a [warning] is
#' raised; fewer than two usable terminal years is an error and the function returns `NULL`.
#'
#' ### The current TAC (`TACy`)
#' The formula needs a base TAC, supplied through `snCurrTAC`. When `snCurrTAC` is `NULL` the
#' function falls back to the *total catch of the terminal fishing year* in `dfRawCPUEs` (the
#' standard data-limited proxy for the TAC in force), and records that choice in the `TAC_Y_SOURCE`
#' component of the result. When neither a `snCurrTAC` value nor catch data is available (i.e. a
#' `Basic Mode` call that supplies only a slope) the HCR scalar is still computed and returned, but
#' `TAC_Y` and `TAC_Y1` are returned as `NA_real_` and the console note says so. No cap is applied
#' to the year-on-year change, so a strongly negative slope can produce a non-positive multiplier
#' (and hence a non-positive TAC); that situation is reported with a [warning].
#'
#' ### Plots (`Advanced Mode`)
#' The two plots are assembled with \pkg{ggplot2} and are *always* built in `Advanced Mode`, then
#' returned as `ggplot` objects in the `PLOT_CPUE` and `PLOT_HCR` components of the result so that
#' they can be re-printed, saved (e.g. via [ggplot2::ggsave()]) or restyled afterwards. The *CPUE
#' Plot* shows the full aggregated CPUE series as points, overlaid with a dashed trend line
#' spanning only the terminal five years, and the *HCR Plot* zooms in on the terminal-five CPUEs
#' and carries the fitted trend line plus the slope, lambda, multiplier, R-squared, `TACy` and
#' `TACy+1` statistics in its caption. Both objects are printed to the active graphics device when
#' `sbPrintPlots = TRUE` (they are built but *not* printed when it is `FALSE`).
#' `ssColorPoints` colours the observed CPUE points and `ssColorLine` colours the fitted trend
#' line; `vsPlotTitles[1]` and `vsPlotTitles[2]` title the two plots and `ssLabelAxisX` /
#' `ssLabelAxisY` label their axes. In `Basic Mode` both plot components are `NULL` (there is no
#' aggregated series to draw), and `sbPrintPlots` has no effect.
#'
#'
#' @param dfRawCPUEs ([data.frame]) a [data.frame] that holds the raw (i.e. complete & unprocessed
#'                   set-by-set) catch and effort data used by `Advanced Mode`. It must contain at
#'                   least the three columns named by `ssVarCatch`, `ssVarEffort` and `ssVarYear`.
#'                   It is ignored in `Basic Mode` (default: `NULL`).
#' @param sbCalcSlope ([logical]) a Boolean value that selects the operating mode. When `FALSE`
#'                       the function runs in `Basic Mode` and applies the CPUE slope handed to it
#'                       via `snSlopeCPUE`; when `TRUE` it runs in `Advanced Mode` and derives the
#'                       slope from `dfRawCPUEs` (default: `FALSE`).
#' @param ssVarCatch ([character]) a String or Text (i.e. [character] [vector]) value that specifies
#'                   the name of the `catch` variable (column) in `dfRawCPUEs` (default:
#'                   `"Catch_t"`). Only used in `Advanced Mode`.
#' @param ssVarEffort ([character]) a String or Text (i.e. [character] [vector]) value that
#'                    specifies the name of the `effort` variable (column) in `dfRawCPUEs` (default:
#'                    `"Effort_pots"`). Only used in `Advanced Mode`.
#' @param ssVarYear ([character]) a String or Text (i.e. [character] [vector]) value that specifies
#'                  the name of the `year` variable (column) in `dfRawCPUEs`. Its values must be
#'                  numeric or numeric-coercible (default: `"Years"`). Only used in `Advanced Mode`.
#' @param snCurrTAC ([numeric]) a Numeric value that specifies the current TAC (i.e. `TACy`, the
#'                 TAC in force for the terminal year of the series) to which the HCR scalar is
#'                 applied. When set to `NULL` the function falls back to the total catch of the
#'                 terminal fishing year in `dfRawCPUEs`, when that data is available (default:
#'                 `NULL`).
#' @param snSlopeCPUE ([numeric]) a Numeric value that specifies the CPUE slope to which the v01 HCR
#'                    is applied in `Basic Mode` (default: `-0.0026871`). This value is ignored in
#'                    `Advanced Mode`, where the slope is computed from `dfRawCPUEs`.
#' @param sbPrintPlots ([logical]) a Boolean value that specifies whether the two `Advanced Mode`
#'                     plots (i.e. the CPUE Plot and the HCR Plot) should be printed to the active
#'                     graphics device (default: `TRUE`). The plots are built either way and are
#'                     always returned in the `PLOT_CPUE` / `PLOT_HCR` components.
#' @param vsPlotTitles ([character]) a Text (i.e. [character] [vector]) value that specifies the
#'                    titles of the CPUE Plot (`vsPlotTitles[1]`) and the HCR Plot
#'                    (`vsPlotTitles[2]`). A single value is used to derive both titles (default:
#'                    `c("Plot01", "Plot02")`).
#' @param ssColorPoints ([character]) a String or Text (i.e. [character] [vector]) value that
#'                     specifies the colour of the observed CPUE points on both plots (default:
#'                     `"black"`).
#' @param ssColorLine ([character]) a String or Text (i.e. [character] [vector]) value that
#'                   specifies the colour of the fitted CPUE trend line on both plots (default:
#'                   `"black"`).
#' @param ssLabelAxisY ([character]) a String or Text (i.e. [character] [vector]) value that
#'                    specifies the label of the Y axis on both plots (default: `"Catch (t)"`).
#' @param ssLabelAxisX ([character]) a String or Text (i.e. [character] [vector]) value that
#'                    specifies the label of the X axis on both plots (default: `"Years"`).
#' @param snLimFlucPercTAC ([numeric]) a Numeric value that specifies the percentage limit
#'                        (i.e. fluctuation cap) applied to the year-on-year change in TAC.
#'                        The cap value is `(snLimFlucPercTAC / 100) * snCurrTAC`; when the
#'                        uncapped HCR output exceeds it the reported TAC is capped to
#'                        `snCurrTAC * (1 +/- snLimFlucPercTAC / 100)` (default: `5`).
#' @param enUnitsCatch ([character]) a Character label from [SEAFO::RENV_UNITS] that specifies
#'                     the catch/TAC unit written in the console notes, the `TAC_UNITS`
#'                     result and the CPUE column name (default:
#'                     `SEAFO::RENV_UNITS$KILOGRAM`, i.e. `"kg"`).
#' @param enUnitsEffort ([character]) a Character label from [SEAFO::RENV_UNITS] that specifies
#'                      the effort unit used in the CPUE column name
#'                      (`CPUE_<enUnitsCatch>.<enUnitsEffort>`) (default:
#'                      `SEAFO::RENV_UNITS$FG_TYPE_POT`, i.e. `"pot"`).
#' @param snCurrYear ([numeric]) a Numeric value that specifies the current (input) fishing year
#'                   (`TACy`) used in the console notes and to build the year-indexed result
#'                   names (`TAC_<snCurrYear>` and `TAC_<snCurrYear + 1>_UNCAPPED/_CAPPED`)
#'                   (default: `2026`).
#' @param ... Fall-through (i.e. "DotsArgs") arguments passed on to the internal `SEAFO`
#'            helpers and nested notifications (e.g. `sbRunSelfID` for
#'            [SEAFO::info.post.func.self.id()] and display options for
#'            [SEAFO::info.post.note()]).
#'
#'
#' @returns
#' A named [list] (returned visibly) holding the complete v01 HCR computation:
#' * `FUNCTION_ID` / `MODE` - the function identifier and the operating mode (`"Basic"` or
#'   `"Advanced"`) that was used;
#' * `SLOPE_CPUE` / `LAMBDA` / `MULTIPLIER` - the CPUE slope applied, the "magnifier" (i.e. `1` for
#'   a non-negative slope, `2` for a negative slope) and the resulting HCR scalar
#'   (i.e. `1 + lambda * slope`);
#' * `TAC_Y` / `TAC_Y1` / `TAC_Y_SOURCE` - the base TAC, the subsequent-year TAC (i.e.
#'   `TAC_Y * MULTIPLIER`) and where the base TAC came from (`"USER-SUPPLIED"`, `"TERMINAL-YEAR
#'   CATCH"` or `"NONE"`);
#' * `YEARS_TERMINAL` / `CPUE_TABLE` / `CPUE_TERMINAL` - the fishing years used for the slope, the
#'   full annually aggregated CPUE table and its terminal-five subset (both are `NULL` in
#'   `Basic Mode`);
#' * `SLOPE_STATS` - a [list] with the number of points fitted (`N`), the coefficient of
#'   determination (`R2`), the standard error of the slope (`SE`) and its p-value (`PVALUE`);
#' * `PLOT_CPUE` / `PLOT_HCR` - the two `Advanced Mode` plots as [ggplot2::ggplot()] objects (both
#'   are `NULL` in `Basic Mode`); they are printed to the active graphics device when
#'   `sbPrintPlots = TRUE` and are always returned so that they can be saved or restyled.
#'
#' The function also prints a one-line summary to the active R console (via
#' [SEAFO::info.post.note()]), and returns `NULL` invisibly - after raising a [warning] - when a
#' required argument is invalid (e.g. `sbCalcSlope = TRUE` without a usable `dfRawCPUEs`).
#'
#'
#' @examples
#' \dontrun{
#' ### BASIC MODE: apply the v01 HCR to a KNOWN CPUE slope ...
#' library(SEAFO)   # <- Loads the `SEAFO` library (if <already> installed locally).
#'
#' SEAFO::data_hcrs_calc.tac.via.v01.hcr(
#'   snSlopeCPUE = -0.0026871,   # <- The CPUE slope (negative -> lambda == 2) ...
#'   snCurrTAC   = 2500          # <- The current TAC (t) -> TAC(y+1) = 2486.56 t !!!
#' )
#'
#'
#' ### BASIC MODE with only a slope: the HCR scalar is returned, TACy/TACy+1 are NA ...
#' SEAFO::data_hcrs_calc.tac.via.v01.hcr(snSlopeCPUE = 0.004)
#'
#'
#' ### ADVANCED MODE: derive the slope from the packaged demonstration CPUE data ...
#' ### (NB: the demonstration file has no `Effort_pots` column, so the effort column is
#' ###  mapped onto the number of hooks - replace it with your own effort variable.)
#' dfCPUE <- utils::read.csv("data/dfSEAFO_GPS_CPUE.csv", check.names = FALSE)
#' dfCPUE$Effort_hooks <- 1   # <- Stand-in effort so that the example runs end-to-end !!!
#'
#' coHCR <- SEAFO::data_hcrs_calc.tac.via.v01.hcr(
#'   dfRawCPUEs     = dfCPUE,
#'   sbCalcSlope = TRUE,
#'   ssVarCatch     = "Total Catch Weight kg",
#'   ssVarEffort    = "Effort_hooks",
#'   ssVarYear      = "Year",
#'   snCurrTAC      = 2500,                       # <- Current TAC (t) ...
#'   vsPlotTitles   = c("CPUE series", "HCR slope"),
#'   ssLabelAxisY   = "CPUE (kg per hook)"
#' )
#' coHCR$SLOPE_CPUE     # <- The slope fitted to the terminal five fishing years ...
#' coHCR$MULTIPLIER     # <- The v01 HCR scalar ...
#' coHCR$TAC_Y1         # <- The TAC for the subsequent year !!!
#' coHCR$PLOT_CPUE      # <- The CPUE Plot (a `ggplot` object) ...
#' coHCR$PLOT_HCR       # <- The HCR Plot (a `ggplot` object) !!!
#' }
#'
#'
#' @export
#? ### ### ###
"data_hcrs_calc.tac.via.v01.hcr" <- function(
  dfRawCPUEs=NULL, sbCalcSlope=FALSE, snCurrTAC=NULL, snSlopeCPUE=NULL, sbPrintPlots=TRUE,
  ssVarCatch="Catch_t", ssVarEffort="Effort_pots", ssVarYear="Years", ssColorPoints="black",
  ssColorLine="black", ssLabelAxisY="CPUE (kg/pot)", ssLabelAxisX="Years", snLimFlucPercTAC=5,
  enUnitsCatch=SEAFO::RENV_UNITS$KILOGRAM, enUnitsEffort=SEAFO::RENV_UNITS$FG_TYPE_POT,
  vsPlotTitles=c("Title - Plot01", "Title - Plot02"), snCurrYear=2026, ...
) {

  base::suppressWarnings({


    ####   STEP 01 - Define "Function Self-ID" R Objects   ####
    RCT_RUNTIME_FUNC_START_ <- base::Sys.time();                  # <- Capture <active> DateTime !!!
    RCT_TAG_FUNC_LIBR_ID_   <- "SEAFO";                           # <- R Library Identifier !!!
    RCT_TAG_FUNC_ID_SHORT_  <- "TAC.v01.HCR";                     # <- Function ID - SHORT !!!
    RCT_TAG_FUNC_ID_121_    <- "data_hcrs_calc.tac.via.v01.hcr";  # <- Function ID - 1:1 (121) !!!
    RCT_TAG_FUNC_ID_LONG_   <- "SEAFO::DATA_HCRs_Calc.TAC.Via.v01.HCR";   # <- Func-ID - LONG !!!

    RCT_INT_CELN_START_ <- 216L;   # <- The Code Editor Line Number (CELN) at which the function
                                   #    OPENING <normal> brace/bracket "(" is located !!!
    RCT_INT_CELN_STOP_  <- 628L;   # <- The Code Editor Line Number (CELN) at which the function
                                   #    CLOSING <curly> brace/bracket "}" is located !!!



    ####   STEP 02 - Internalize all Function Arguments <Func-Args>   ####
    snCurrTAC_        <- snCurrTAC;
    ssVarYear_        <- ssVarYear;
    snCurrYear_       <- snCurrYear;
    dfRawCPUEs_       <- dfRawCPUEs;
    ssVarCatch_       <- ssVarCatch;
    sbCalcSlope_      <- sbCalcSlope;
    snSlopeCPUE_      <- snSlopeCPUE;
    ssVarEffort_      <- ssVarEffort;
    ssColorLine_      <- ssColorLine;
    vsPlotTitles_     <- vsPlotTitles;
    sbPrintPlots_     <- sbPrintPlots;
    ssLabelAxisX_     <- ssLabelAxisX;
    ssLabelAxisY_     <- ssLabelAxisY;
    enUnitsCatch_     <- enUnitsCatch;
    enUnitsEffort_    <- enUnitsEffort;
    ssColorPoints_    <- ssColorPoints;
    snLimFlucPercTAC_ <- snLimFlucPercTAC;

    coDotsArgs_ <- base::list(...);   # <- Capture all the "DotsArgs" values here !!!



    ###   Run Function Self-ID (ENTRY) Notification here !!!
    SEAFO::info.post.func.self.id(
      ssFuncSelfID = RCT_TAG_FUNC_ID_LONG_,
      csTimeStart = RCT_RUNTIME_FUNC_START_, siFuncMode01L = 1L,
      siStartCELN = RCT_INT_CELN_START_, siStopCELN = RCT_INT_CELN_STOP_,
      sbRunSelfID = coDotsArgs_[[SEAFO::RENV_FSID$F_ARGS_BOOL_RUN_SELF_ID]]
    );



    ####   STEP 03 - Define "Local Aliases" for Key Functions   ####
    ###    NOTES: Local aliases enable greppable names. This also serves as a concise inventory of
    ###           external functions used in this R function; while at the same time shielding these
    ###           calls from R's infamous search-path (name) masking behaviour.
    rasBaseC                <- base::c;
    rasBaseABS              <- base::abs;
    rasBaseANY              <- base::any;
    rasBaseREP              <- base::rep;
    rasBaseSUM              <- base::sum;
    rasBaseMIN              <- base::min;
    rasBaseLIST             <- base::list;
    rasBaseSTOP             <- base::stop;
    rasBaseNROW             <- base::nrow;
    rasBaseNAMES            <- base::names;
    rasBaseIsNA             <- base::is.na;
    rasBaseORDER            <- base::order;
    rasBaseROUND            <- base::round;
    rasBaseRANGE            <- base::range;
    rasBasePRINT            <- base::print;
    rasBaseASSIGN           <- base::assign;
    rasBaseUNIQUE           <- base::unique;
    rasBaseNZCHAR           <- base::nzchar;
    rasBaseFORMAT           <- base::format;
    rasBaseRETURN           <- base::return;
    rasBaseIfELSE           <- base::ifelse;
    rasBasePASTE0           <- base::paste0;
    rasBaseLENGTH           <- base::length;
    rasBaseIsNULL           <- base::is.null;
    rasBaseNUMERIC          <- base::numeric;
    rasBaseWARNING          <- base::warning;
    rasBaseSUMMARY          <- base::summary;
    rasBaseToLOWER          <- base::tolower;
    rasBaseSEQLEN           <- base::seq_len;
    rasBaseSysTIME          <- base::Sys.time;
    rasBaseIsFINITE         <- base::is.finite;
    rasBaseINVISIBLE        <- base::invisible;
    rasBaseDataFRAME        <- base::data.frame;
    rasBaseAsNUMERIC        <- base::as.numeric;
    rasBaseIsLOGICAL        <- base::is.logical;
    rasBaseIsNUMERIC        <- base::is.numeric;
    rasBaseAsCHARACTER      <- base::as.character;
    rasBaseIsCHARACTER      <- base::is.character;
    rasBaseIsDATAFRAME      <- base::is.data.frame;

    rasGgplot2AES           <- ggplot2::aes;
    rasGgplot2LABS          <- ggplot2::labs;
    rasGgplot2THEME         <- ggplot2::theme;
    rasGgplot2GGPLOT        <- ggplot2::ggplot;
    rasGgplot2GEOM.LINE     <- ggplot2::geom_line;
    rasGgplot2GEOM.POINT    <- ggplot2::geom_point;
    rasGgplot2ELEMENT.TEXT  <- ggplot2::element_text;
    rasGgplot2THEME.MINIMAL <- ggplot2::theme_minimal;

    rasStatsLM   <- stats::lm;
    rasStatsCOEF <- stats::coef;

    rasBaseIsTIBBLE  <- tibble::is_tibble;

    rasSeafoCOLORS   <- SEAFO::RENV_COLOURS;
    rasSeafoPostNOTE <- SEAFO::info.post.note;
    rasSeafoPostFSID <- SEAFO::info.post.func.self.id;
    rasSeafoGetCELN  <- SEAFO::code_editor.fetch.celn;



    ####   STEP 04 - Compile <internal> Helper Functions   ####
    rcf_hcr_v01.calc.tac <- function(snCurrTAC=NULL, snSlope=NULL) {
      ###   Formula: TACy+1 = TACy * (1 + lambda * slope)   ###
      ###                      (slope >= 0 : lambda == 1)   ###
      ###                      (slope < 0  : lambda == 2)   ###
      rasBaseRETURN(
        snCurrTAC * (1 + rasBaseIfELSE(snSlope >= 0, 1, 2) * snSlope)
      )
    }



    ####   STEP 05 - Sequential Function Code Logic   ####
    ####   5.1 - Critical NULL Checks   ####
    sbExitOnError_ <- FALSE;
    if (rasBaseIsNULL(snCurrTAC_)) {   # <- Current TAC null check !!!
      sbExitOnError_ <- TRUE;
      rasSeafoPostNOTE(
        siCallCELN = rasSeafoGetCELN(
          ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
          sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 1L
        ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
        csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
        ssBody = "FUNCTION ARGUMENT [ snCurrTAC ] is NULL !!!", ...
      );
    }

    if (!sbCalcSlope_ && rasBaseIsNULL(snSlopeCPUE_)) {   # <- Input Slope null check !!!
      sbExitOnError_ <- TRUE;
      rasSeafoPostNOTE(
        siCallCELN = rasSeafoGetCELN(
          ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
          sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 2L
        ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
        csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
        ssBody = "FUNCTION ARGUMENT [ snSlopeCPUE ] is NULL !!!", ...
      );
    }

    if (sbCalcSlope_ && rasBaseIsNULL(dfRawCPUEs_)) {   # <- Input CPUE Data.Frame null check !!!
      sbExitOnError_ <- TRUE;
      rasSeafoPostNOTE(
        siCallCELN = rasSeafoGetCELN(
          ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
          sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 3L
        ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
        csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
        ssBody = "FUNCTION ARGUMENT [ dfRawCPUEs ] is NULL !!!", ...
      );
    }



    ####   5.2 - Run MAIN Function Logic   ####
    if (!sbExitOnError_) {

      ### Prime the required output R objects ...
      lsFuncRES_ <- NULL;

      #### Execute the TWO MODES (Basic and Advance) of HCR accordingly ...
      if (!sbCalcSlope_) {   # <- Run Basic Mode (i.e. DO NOT CALCULATE SLOPE) ...

        ### Calculate the new (y+1) TAC for subsequent year ...
        snOutTAC_RAW_ <- rcf_hcr_v01.calc.tac(
          snCurrTAC = snCurrTAC_, snSlope = snSlopeCPUE_
        );

        ### Calculate the TAC Fluctuation (variability) Limit or Cap (value) ...
        snCapTAC_ <- rasBaseROUND(
          (snLimFlucPercTAC_ / 100) * snCurrTAC_, 0
        );

        ### Calculate difference (delta) between old and new TACs ...
        snDeltaTAC_ <- rasBaseABS(snCurrTAC_ - snOutTAC_RAW_);

        ### Determine if TAC Change exceeds TAC Fluctuation Cap ...
        sbExceedsCapTAC_ <- rasBaseIfELSE(snDeltaTAC_ > snCapTAC_, TRUE, FALSE);

        ### Calculate NEW vs. OLD TAC Delta Percentage ...
        snDeltaPERC_v01_ <- (snDeltaTAC_ / snCurrTAC_) * 100;
        snDeltaPERC_v02_ <- rasBaseROUND(
          snDeltaPERC_v01_, rasBaseIfELSE(snDeltaPERC_v01_ > 99, 0, 2)
        );

        ### Post the results ...
        rasSeafoPostNOTE(
          siCallCELN = rasSeafoGetCELN(
            ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
            sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 4L
          ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
          ssBody = rasBasePASTE0(
            "RESULTS: Input  ", snCurrYear_, "  TAC: ", snCurrTAC_, enUnitsCatch_
          ), ...
        );
        rasSeafoPostNOTE(
          siCallCELN = rasSeafoGetCELN(
            ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
            sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 5L
          ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
          ssBody = rasBasePASTE0(
            "RESULTS: Input CPUE Slope: ", rasBaseIfELSE(snSlopeCPUE_ >= 0 , "+", ""),
            snSlopeCPUE_, " ", rasBaseIfELSE(snSlopeCPUE_ >= 0 , "(incr.)", "(decr.)")
          ), ...
        );
        rasSeafoPostNOTE(
          siCallCELN = rasSeafoGetCELN(
            ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
            sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 6L
          ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
          ssBody = rasBasePASTE0(
            "RESULTS: TAC Change Limit: ", snLimFlucPercTAC_, "% (", snCapTAC_, "t)"
          ), ...
        );
        rasSeafoPostNOTE(
          siCallCELN = rasSeafoGetCELN(
            ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
            sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 7L
          ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
          ssBody = rasBasePASTE0(
            "RESULTS: Output ", snCurrYear_ + 1, "  TAC: ",
            rasBaseROUND(snOutTAC_RAW_, 3), enUnitsCatch_, " (sans cap)"
          ), ...
        );

        rasSeafoPostNOTE(
          siCallCELN = rasSeafoGetCELN(
            ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
            sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 8L
          ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
          ssBody = rasBasePASTE0(
            "INFO: ", snCurrYear_ + 1," TAC is ", snDeltaPERC_v02_, "%", " ",
            rasBaseIfELSE(snSlopeCPUE_ >= 0, "more than", "less than"), " ", snCurrYear_,
            " TAC."
          )
        );

        ### Apply TAC Fluctuation Cap (limitation) if exceeding TAC-Fluc-Limit ...
        if (sbExceedsCapTAC_) {

          ### Calculate NEW TAC under the Fluctuation Cap or Limit ...
          snOutTAC_CAPD_ <- rasBaseROUND(
            snCurrTAC_ * rasBaseIfELSE(
              snSlopeCPUE_ >= 0,
              1 + (snLimFlucPercTAC_ / 100),
              1 - (snLimFlucPercTAC_ / 100)
            ), 3
          );

          rasSeafoPostNOTE(
            siCallCELN = rasSeafoGetCELN(
              ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
              sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 9L
            ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
            ssBody = rasBasePASTE0(
              "RESULTS: Output ", snCurrYear_ + 1, "  TAC: ",
              snOutTAC_CAPD_, enUnitsCatch_, " (with cap)"
            ), ...
          );

        }

        ### Compile the output List R Object ...
        lsFuncRES_ <- rasBaseLIST(
          "TAC_UNITS" = enUnitsCatch_,
          "CPUE_SLOPE" = snSlopeCPUE_,
          "HCR_FUNC" = rcf_hcr_v01.calc.tac,
          "TAC_CAP_APPLIED" = sbExceedsCapTAC_,
          "TAC_CAP_PERC" = rasBasePASTE0(snLimFlucPercTAC_, "%"),
          "HCR_FORM" = "TACy+1 = TACy * (1 + lambda<2|1> * slope)"
        );
        lsFuncRES_[[rasBasePASTE0("TAC_", snCurrYear_)]] <- snCurrTAC_;
        lsFuncRES_[[rasBasePASTE0("TAC_", snCurrYear_ + 1, "_UNCAPPED")]] <- snOutTAC_RAW_;
        lsFuncRES_[[rasBasePASTE0("TAC_", snCurrYear_ + 1, "_CAPPED")]] <- rasBaseIfELSE(
          sbExceedsCapTAC_, snOutTAC_CAPD_, snOutTAC_RAW_
        );

      } else {

        ### Check that Input CPUE Data Set is indeed a Data.Frame or Tibble R Object ...
        if (!rasBaseIsDATAFRAME(dfRawCPUEs_) || !rasBaseIsTIBBLE(dfRawCPUEs_)) {
          sbExitOnError_ <- TRUE;
          rasSeafoPostNOTE(
            siCallCELN = rasSeafoGetCELN(
              ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
              sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 10L
            ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
            csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
            ssBody = "INPUT OBJECT [ dfRawCPUEs ] is NOT a DATA FRAME or TIBBLE !!!", ...
          );
        }


        ### Check that Specified Variables actually exists within the Input Data Object ...
        if (!(ssVarCatch_ %in% rasBaseNAMES(dfRawCPUEs_))) {
          sbExitOnError_ <- TRUE;
          rasSeafoPostNOTE(
            siCallCELN = rasSeafoGetCELN(
              ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
              sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 11L
            ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
            csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
            ssBody = "FUNCTION ARGUMENT [ ssVarCatch ] NOT FOUND in data set !!!", ...
          );
        }

        if (!(ssVarEffort_ %in% rasBaseNAMES(dfRawCPUEs_))) {
          sbExitOnError_ <- TRUE;
          rasSeafoPostNOTE(
            siCallCELN = rasSeafoGetCELN(
              ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
              sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 12L
            ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
            csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
            ssBody = "FUNCTION ARGUMENT [ ssVarEffort ] NOT FOUND in data set !!!", ...
          );
        }

        if (!(ssVarYear_ %in% rasBaseNAMES(dfRawCPUEs_))) {
          sbExitOnError_ <- TRUE;
          rasSeafoPostNOTE(
            siCallCELN = rasSeafoGetCELN(
              ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
              sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 13L
            ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
            csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
            ssBody = "FUNCTION ARGUMENT [ ssVarYear ] NOT FOUND in data set !!!", ...
          );
        }

        if (!sbExitOnError_) {   # <- Execute code logic if no errors were recorded thus far !!!

          ### Extract only relevant Variables (columns) from Input Data Set ...
          dfRawCPUEs_ <- dfRawCPUEs_[
            , rasBaseC(ssVarYear_, ssVarCatch_, ssVarEffort_)
          ];


          ### Calculate the CPUE accordingly ...
          dfRawCPUEs_[[
            rasBasePASTE0("CPUE_", enUnitsCatch_, ".", enUnitsEffort_)
          ]] <- dfRawCPUEs_[[ssVarCatch_]] / dfRawCPUEs_[[ssVarEffort_]];



          ### Compile the output List R Object ...
          lsFuncRES_ <- rasBaseLIST(
            "DATA_FRAME" = dfRawCPUEs_
            ### "TAC_UNITS" = enUnitsCatch_,
            ### "CPUE_SLOPE" = snSlopeCPUE_,
            ### "HCR_FUNC" = rcf_hcr_v01.calc.tac,
            ### "TAC_CAP_APPLIED" = sbExceedsCapTAC_,
            ### "TAC_CAP_PERC" = rasBasePASTE0(snLimFlucPercTAC_, "%"),
            ### "HCR_FORM" = "TACy+1 = TACy * (1 + lambda<2|1> * slope)"
          );
          ### lsFuncRES_[[rasBasePASTE0("TAC_", snCurrYear_)]] <- snCurrTAC_;
          ### lsFuncRES_[[rasBasePASTE0("TAC_", snCurrYear_ + 1, "_UNCAPPED")]] <- snOutTAC_RAW_;
          ### lsFuncRES_[[rasBasePASTE0("TAC_", snCurrYear_ + 1, "_CAPPED")]] <- rasBaseIfELSE(
          ###   sbExceedsCapTAC_, snOutTAC_CAPD_, snOutTAC_RAW_
          ### );

        }

      }

    }



    ### Run Function Self-ID (EXIT) Notification here !!!
    RCT_RUNTIME_FUNC_STOP_ <- base::Sys.time();                  # <- Capture <active> DateTime !!!
    SEAFO::info.post.func.self.id(
      ssFuncSelfID = RCT_TAG_FUNC_ID_LONG_,  siFuncMode01L = 0L,
      siStartCELN = RCT_INT_CELN_START_, siStopCELN = RCT_INT_CELN_STOP_,
      sbRunSelfID = coDotsArgs_[[SEAFO::RENV_FSID$F_ARGS_BOOL_RUN_SELF_ID]],
      csTimeStart = RCT_RUNTIME_FUNC_START_, csTimeStop = RCT_RUNTIME_FUNC_STOP_
    );




    ####   5.2 - Return Result to Function Call   ####
    if (sbExitOnError_) {
       rasBaseRETURN(rasBaseINVISIBLE(NULL));   # <- Exit function run-time gracefully !!!
    } else {
       rasBaseRETURN(rasBaseINVISIBLE(lsFuncRES_));   # <- Exit function run-time with results !!!
    }

  });

}


