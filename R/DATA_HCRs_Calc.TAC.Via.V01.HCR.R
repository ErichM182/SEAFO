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

    RCT_INT_CELN_START_ <- 195L;   # <- The Code Editor Line Number (CELN) at which the function
                                   #    OPENING <normal> brace/bracket "(" is located !!!
    RCT_INT_CELN_STOP_  <- 697L;   # <- The Code Editor Line Number (CELN) at which the function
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
          ]] <- dfRawCPUEs_[[ssVarCatch_]] / dfRawCPUE_[[ssVarEffort_]];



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



    # ####   STEP 04 - Compile <internal> Helper Functions   ####
    # ##  Define custom functions (only) used <internally> by this R function !!!
    # rcf_is.scalar.logical <- function(voVal) {
    #   rasBaseIsLOGICAL(voVal) && rasBaseLENGTH(voVal) == 1L && !rasBaseIsNA(voVal);
    # }
    #
    # rcf_is.scalar.numeric <- function(voVal) {
    #   rasBaseIsNUMERIC(voVal) && rasBaseLENGTH(voVal) == 1L && !rasBaseIsNA(voVal) &&
    #     rasBaseIsFINITE(voVal);
    # }
    #
    # rcf_is.scalar.character <- function(voVal) {
    #   rasBaseIsCHARACTER(voVal) && rasBaseLENGTH(voVal) == 1L && !rasBaseIsNA(voVal) &&
    #     rasBaseNZCHAR(voVal);
    # }
    #
    # rcf_fmt.num <- function(snVal) {
    #   if (rasBaseLENGTH(snVal) != 1L || rasBaseIsNA(snVal)) {
    #     rasBaseRETURN("NA");
    #   }
    #   rasBaseRETURN(rasBaseFORMAT(snVal, digits = 7L, scientific = FALSE));
    # }
    #
    #
    #
    # ####   STEP 04 - Internalize ALL Function Arguments   ####
    # ##  NOTES: hand-over all func-args to func-local <internal> variables ...
    # coDataRAW_      <- dfRawCPUEs;
    # sbAdvancedMode_ <- sbCalcSlope;
    # ssVarCatch_     <- ssVarCatch;
    # ssVarEffort_    <- ssVarEffort;
    # ssVarYear_      <- ssVarYear;
    # snCurrTACIN_    <- snCurrTAC;
    # snSlopeIN_      <- snSlopeCPUE;
    # sbPrintPlots_   <- sbPrintPlots;
    # vsPlotTitles_   <- vsPlotTitles;
    # ssColorPoints_  <- ssColorPoints;
    # ssColorLine_    <- ssColorLine;
    # ssLabelAxisY_   <- ssLabelAxisY;
    # ssLabelAxisX_   <- ssLabelAxisX;
    #
    # ##  Prime ALL the <final> function outputs / <internal> result holders !!!
    # dfCPUE_           <- NULL;
    # dfTERM_           <- NULL;
    # dfTermLINE_       <- NULL;
    # coFit_            <- NULL;
    # coPlotCPUE_       <- NULL;
    # coPlotHCR_        <- NULL;
    # snSlope_          <- NA_real_;
    # snLambda_         <- NA_real_;
    # snMultiplier_     <- NA_real_;
    # snCurrTACBASE_    <- NA_real_;
    # snCurrTAC1_       <- NA_real_;
    # ssCurrTACSOURCE_  <- "NONE";
    # snRsq_            <- NA_real_;
    # snSlopeSE_        <- NA_real_;
    # snSlopePV_        <- NA_real_;
    #
    #
    #
    # ####   STEP 05 - Run Function Argument NULL & Type Checks   ####
    # ##   5.1 - Validate the <user-supplied> scalar & text arguments <up-front> ...
    # ssArgERROR_ <- NULL;
    #
    # if (!rcf_is.scalar.logical(sbAdvancedMode_)) {
    #   ssArgERROR_ <- "`sbCalcSlope` must be a single <non-NA> logical value";
    # }
    # if (rasBaseIsNULL(ssArgERROR_) && !rcf_is.scalar.logical(sbPrintPlots_)) {
    #   ssArgERROR_ <- "`sbPrintPlots` must be a single <non-NA> logical value";
    # }
    # if (rasBaseIsNULL(ssArgERROR_) && !rcf_is.scalar.character(ssVarCatch_)) {
    #   ssArgERROR_ <- "`ssVarCatch` must be a single <non-NA> character value";
    # }
    # if (rasBaseIsNULL(ssArgERROR_) && !rcf_is.scalar.character(ssVarEffort_)) {
    #   ssArgERROR_ <- "`ssVarEffort` must be a single <non-NA> character value";
    # }
    # if (rasBaseIsNULL(ssArgERROR_) && !rcf_is.scalar.character(ssVarYear_)) {
    #   ssArgERROR_ <- "`ssVarYear` must be a single <non-NA> character value";
    # }
    # if (rasBaseIsNULL(ssArgERROR_) && !rcf_is.scalar.numeric(snSlopeIN_)) {
    #   ssArgERROR_ <- "`snSlopeCPUE` must be a single <non-NA> numeric value";
    # }
    # if (rasBaseIsNULL(ssArgERROR_) && !rcf_is.scalar.character(ssColorPoints_)) {
    #   ssArgERROR_ <- "`ssColorPoints` must be a single <non-NA> character value";
    # }
    # if (rasBaseIsNULL(ssArgERROR_) && !rcf_is.scalar.character(ssColorLine_)) {
    #   ssArgERROR_ <- "`ssColorLine` must be a single <non-NA> character value";
    # }
    # if (rasBaseIsNULL(ssArgERROR_) && !rcf_is.scalar.character(ssLabelAxisY_)) {
    #   ssArgERROR_ <- "`ssLabelAxisY` must be a single <non-NA> character value";
    # }
    # if (rasBaseIsNULL(ssArgERROR_) && !rcf_is.scalar.character(ssLabelAxisX_)) {
    #   ssArgERROR_ <- "`ssLabelAxisX` must be a single <non-NA> character value";
    # }
    #
    # ## 5.2 - Validate the <optional> current TAC (it may legitimately be NULL) ...
    # if (rasBaseIsNULL(ssArgERROR_) && !rasBaseIsNULL(snCurrTACIN_)) {
    #   if (!rcf_is.scalar.numeric(snCurrTACIN_) || snCurrTACIN_ <= 0) {
    #     ssArgERROR_ <- "`snCurrTAC` must be `NULL` or a single <positive> numeric value";
    #   }
    # }
    #
    # ## 5.3 - Validate the plot titles ...
    # if (rasBaseIsNULL(ssArgERROR_)) {
    #   if (!rasBaseIsCHARACTER(vsPlotTitles_) || rasBaseLENGTH(vsPlotTitles_) == 0L ||
    #       rasBaseANY(rasBaseIsNA(vsPlotTitles_))) {
    #     ssArgERROR_ <- "`vsPlotTitles` must be a <non-NA> character vector of length >= 1";
    #   }
    # }
    #
    # ## 5.4 - Fail SOFT (never let a bad argument corrupt the call stack) ...
    # if (!rasBaseIsNULL(ssArgERROR_)) {
    #   rasBaseWARNING(
    #     rasBasePASTE0(" [", RCT_TAG_FUNC_ID_SHORT_, "] ", ssArgERROR_, " -> returning NULL !!!"),
    #     call. = FALSE
    #   );
    #   rasBaseRETURN(rasBaseINVISIBLE(NULL));
    # }
    #
    # ## 5.5 - Normalise the plot titles (ALWAYS two titles so both plots are labelled) ...
    # vsPlotTitles_ <- rasBaseAsCHARACTER(vsPlotTitles_);
    # if (rasBaseLENGTH(vsPlotTitles_) == 1L) {
    #   vsPlotTitles_ <- rasBaseC(vsPlotTitles_[1L], rasBasePASTE0(vsPlotTitles_[1L], " (HCR)"));
    # }
    #
    #
    #
    # ####   STEP 06 - Validate & Aggregate the RAW CPUE Data (Advanced Mode ONLY)   ####
    # if (sbAdvancedMode_) {
    #
    #   ####   6.1 - Check that a usable input data frame was supplied !!!
    #   if (rasBaseIsNULL(coDataRAW_) || !rasBaseIsDATAFRAME(coDataRAW_) ||
    #       rasBaseNROW(coDataRAW_) == 0L) {
    #     rasBaseWARNING(
    #       rasBasePASTE0(
    #         " [", RCT_TAG_FUNC_ID_SHORT_, "] `sbCalcSlope = TRUE` requires a non-empty ",
    #         "`dfRawCPUEs` data frame -> returning NULL !!!"
    #       ),
    #       call. = FALSE
    #     );
    #     rasBaseRETURN(rasBaseINVISIBLE(NULL));
    #   }
    #
    #   ####   6.2 - Check that ALL three <user-named> columns are actually present !!!
    #   vssColsNEEDED_  <- rasBaseC(ssVarCatch_, ssVarEffort_, ssVarYear_);
    #   vssColsMISSING_ <- vssColsNEEDED_[!(vssColsNEEDED_ %in% rasBaseNAMES(coDataRAW_))];
    #   if (rasBaseLENGTH(vssColsMISSING_) > 0L) {
    #     rasBaseWARNING(
    #       rasBasePASTE0(
    #         " [", RCT_TAG_FUNC_ID_SHORT_, "] `dfRawCPUEs` is missing the column(s): ",
    #         rasBasePASTE0("'", vssColsMISSING_, "'", collapse = ", "),
    #         " -> returning NULL !!!"
    #       ),
    #       call. = FALSE
    #     );
    #     rasBaseRETURN(rasBaseINVISIBLE(NULL));
    #   }
    #
    #   ####   6.3 - Prime the <fishing year> series (numeric - the slope is PER YEAR) !!!
    #   vssYearRAW_ <- rasBaseAsCHARACTER(coDataRAW_[[ssVarYear_]]);
    #   vssYearUNIQ_ <- rasBaseUNIQUE(vssYearRAW_);
    #   vnsYearNUM_  <- rasBaseSuppressWARNINGS(rasBaseAsNUMERIC(vssYearUNIQ_));
    #   if (rasBaseANY(rasBaseIsNA(vnsYearNUM_))) {
    #     rasBaseWARNING(
    #       rasBasePASTE0(
    #         " [", RCT_TAG_FUNC_ID_SHORT_, "] `", ssVarYear_, "` must be numeric (or numeric-",
    #         "coercible) so that the HCR slope is a slope PER YEAR -> returning NULL !!!"
    #       ),
    #       call. = FALSE
    #     );
    #     rasBaseRETURN(rasBaseINVISIBLE(NULL));
    #   }
    #   voiYearORDER_ <- rasBaseORDER(vnsYearNUM_);
    #   vssYearUNIQ_  <- vssYearUNIQ_[voiYearORDER_];
    #   vnsYearNUM_   <- vnsYearNUM_[voiYearORDER_];
    #
    #   ####   6.4 - Aggregate catch & effort per fishing year -> CPUE (ratio of totals) !!!
    #   siNYearUNIQ_ <- rasBaseLENGTH(vssYearUNIQ_);
    #   vnsCatchSUM_  <- rasBaseNUMERIC(siNYearUNIQ_);
    #   vnsEffortSUM_ <- rasBaseNUMERIC(siNYearUNIQ_);
    #   for (siIdxYEAR_ in rasBaseSEQLEN(siNYearUNIQ_)) {
    #     vbsIsYEAR_ <- !rasBaseIsNA(vssYearRAW_) & vssYearRAW_ == vssYearUNIQ_[siIdxYEAR_];
    #     vnsCatchSET_  <- rasBaseSuppressWARNINGS(
    #       rasBaseAsNUMERIC(coDataRAW_[[ssVarCatch_]][vbsIsYEAR_])
    #     );
    #     vnsEffortSET_ <- rasBaseSuppressWARNINGS(
    #       rasBaseAsNUMERIC(coDataRAW_[[ssVarEffort_]][vbsIsYEAR_])
    #     );
    #     vnsCatchSUM_[siIdxYEAR_]  <- rasBaseSUM(vnsCatchSET_,  na.rm = TRUE);
    #     vnsEffortSUM_[siIdxYEAR_] <- rasBaseSUM(vnsEffortSET_, na.rm = TRUE);
    #   }
    #   vnsCPUECALC_ <- rasBaseIfELSE(
    #     vnsEffortSUM_ > 0, vnsCatchSUM_ / vnsEffortSUM_,
    #     rasBaseREP(NA_real_, siNYearUNIQ_)
    #   );
    #
    #   dfCPUE_ <- rasBaseDataFRAME(
    #     "Year"   = vnsYearNUM_,
    #     "Catch"  = vnsCatchSUM_,
    #     "Effort" = vnsEffortSUM_,
    #     "CPUE"   = vnsCPUECALC_,
    #     stringsAsFactors = FALSE
    #   );
    #
    #   ####   6.5 - Extract the TERMINAL FIVE fishing years (as defined by the v01 HCR) !!!
    #   siNYearTOTAL_ <- rasBaseNROW(dfCPUE_);
    #   siNYearTERM_  <- rasBaseMIN(5L, siNYearTOTAL_);
    #   if (siNYearTERM_ < 5L) {
    #     rasBaseWARNING(
    #       rasBasePASTE0(
    #         " [", RCT_TAG_FUNC_ID_SHORT_, "] only ", siNYearTOTAL_, " fishing year(s) available - ",
    #         "the v01 HCR specifies the terminal FIVE, so ALL ", siNYearTERM_,
    #         " were used for the slope !!!"
    #       ),
    #       call. = FALSE
    #     );
    #   }
    #   dfTERM_ <- dfCPUE_[
    #     (siNYearTOTAL_ - siNYearTERM_ + 1L):siNYearTOTAL_, , drop = FALSE
    #   ];
    #   dfTERM_ <- dfTERM_[!rasBaseIsNA(dfTERM_[["CPUE"]]), , drop = FALSE];
    #   if (rasBaseNROW(dfTERM_) < 2L) {
    #     rasBaseWARNING(
    #       rasBasePASTE0(
    #         " [", RCT_TAG_FUNC_ID_SHORT_, "] fewer than two terminal fishing years carry a usable ",
    #         "CPUE - the v01 HCR slope cannot be fitted -> returning NULL !!!"
    #       ),
    #       call. = FALSE
    #     );
    #     rasBaseRETURN(rasBaseINVISIBLE(NULL));
    #   }
    #
    #   ####   6.6 - Fit the CPUE trend (ordinary least squares) on the terminal five years !!!
    #   vnsYearTERM_ <- dfTERM_[["Year"]];
    #   vnsCPUETERM_ <- dfTERM_[["CPUE"]];
    #   coFit_       <- rasStatsLM(vnsCPUETERM_ ~ vnsYearTERM_);
    #   coFitCOEF_   <- rasStatsCOEF(coFit_);
    #   snSlope_     <- rasBaseAsNUMERIC(coFitCOEF_[[2L]]);
    #   coFitSUM_    <- rasBaseSUMMARY(coFit_);
    #   snRsq_       <- rasBaseAsNUMERIC(coFitSUM_[["r.squared"]]);
    #   snSlopeSE_   <- rasBaseAsNUMERIC(coFitSUM_[["coefficients"]][2L, 2L]);
    #   snSlopePV_   <- rasBaseAsNUMERIC(coFitSUM_[["coefficients"]][2L, 4L]);
    #
    # }
    #
    #
    #
    # ####   STEP 07 - Apply the v01 HCR to the CPUE Slope   ####
    # ##   7.1 - Resolve the CPUE slope (Advanced Mode computed it, Basic Mode was handed it) ...
    # if (!sbAdvancedMode_) {
    #   snSlope_ <- snSlopeIN_;
    # }
    #
    # ## 7.2 - Resolve lambda (the "magnifier"): 1L for a flat/rising slope, 2L for a falling one ...
    # ##       NB: a slope that could NOT be fitted (i.e. `NA`) propagates -> lambda & multiplier NA.
    # if (rasBaseIsNA(snSlope_)) {
    #   rasBaseWARNING(
    #     rasBasePASTE0(
    #       " [", RCT_TAG_FUNC_ID_SHORT_, "] the CPUE slope could not be fitted (or is `NA`) - ",
    #       "the v01 HCR scalar is undefined !!!"
    #     ),
    #     call. = FALSE
    #   );
    #   snLambda_     <- NA_real_;
    #   snMultiplier_ <- NA_real_;
    # } else {
    #   if (snSlope_ >= 0) {
    #     snLambda_ <- 1;   # <- Flat or rising stock -> NO magnifier !!!
    #   } else {
    #     snLambda_ <- 2;   # <- Falling stock -> MORE responsive management action !!!
    #   }
    #   snMultiplier_ <- 1 + (snLambda_ * snSlope_);
    # }
    #
    # ## 7.3 - Resolve the CURRENT TAC (`TACy`): user-supplied first, terminal-year catch second ...
    # if (!rasBaseIsNULL(snCurrTACIN_)) {
    #   snCurrTACBASE_   <- snCurrTACIN_;
    #   ssCurrTACSOURCE_ <- "USER-SUPPLIED";
    # } else if (sbAdvancedMode_ && !rasBaseIsNULL(dfCPUE_) && rasBaseNROW(dfCPUE_) > 0L) {
    #   snCurrTACBASE_   <- dfCPUE_[["Catch"]][rasBaseNROW(dfCPUE_)];
    #   ssCurrTACSOURCE_ <- "TERMINAL-YEAR CATCH";
    # }
    #
    # ## 7.4 - Apply the HCR -> TAC for the subsequent year (ONLY when a base TAC is known) !!!
    # if (!rasBaseIsNA(snCurrTACBASE_)) {
    #   snCurrTAC1_ <- snCurrTACBASE_ * snMultiplier_;
    # }
    #
    # ## 7.5 - Flag any HCR outcome that would not be a viable TAC (never fail - just warn) !!!
    # if (!rasBaseIsNA(snMultiplier_) && snMultiplier_ <= 0) {
    #   rasBaseWARNING(
    #     rasBasePASTE0(
    #       " [", RCT_TAG_FUNC_ID_SHORT_, "] the v01 HCR multiplier (", rcf_fmt.num(snMultiplier_),
    #       ") is <= 0, so the subsequent TAC would not be positive !!!"
    #     ),
    #     call. = FALSE
    #   );
    # }
    #
    #
    #
    # ####   STEP 08 - Compile the Advanced Mode Plots (ggplot2)   ####
    # ##   8.1 - NOTES: BOTH plots are <always> built in Advanced Mode so that they can be returned,
    # ##               saved or restyled by the caller; `sbPrintPlots` only controls whether they are
    # ##               additionally printed to the <active> graphics device (Step 8.5 below) !!!
    # if (sbAdvancedMode_ && !rasBaseIsNULL(dfTERM_) && !rasBaseIsNULL(dfCPUE_)) {
    #
    #   ####   8.2 - Prime the <terminal five> trend-line end-points (for BOTH plots) !!!
    #   vnsTermXRANGE_  <- rasBaseRANGE(dfTERM_[["Year"]]);
    #   vnsTermYFITTED_ <- rasBaseAsNUMERIC(coFitCOEF_[[1L]]) + (snSlope_ * vnsTermXRANGE_);
    #   dfTermLINE_     <- rasBaseDataFRAME(
    #     "Year" = vnsTermXRANGE_,
    #     "Fit"  = rasBaseAsNUMERIC(vnsTermYFITTED_),
    #     stringsAsFactors = FALSE
    #   );
    #
    #   ####   8.3 - CPUE Plot: full aggregated series + the terminal-five trend line !!!
    #   coPlotCPUE_ <- rasGgplot2GGPLOT(
    #     data = dfCPUE_, mapping = rasGgplot2AES(x = Year, y = CPUE)
    #   ) +
    #     rasGgplot2GEOM.POINT(colour = ssColorPoints_, size = 2.2) +
    #     rasGgplot2GEOM.LINE(
    #       data = dfTermLINE_, mapping = rasGgplot2AES(x = Year, y = Fit),
    #       colour = ssColorLine_, linewidth = 1, linetype = "dashed"
    #     ) +
    #     rasGgplot2LABS(title = vsPlotTitles_[1L], x = ssLabelAxisX_, y = ssLabelAxisY_) +
    #     rasGgplot2THEME.MINIMAL() +
    #     rasGgplot2THEME(plot.title = rasGgplot2ELEMENT.TEXT(hjust = 0.5));
    #
    #   ####   8.4 - HCR Plot: the terminal-five CPUEs + fitted trend + slope statistics !!!
    #   coPlotHCR_ <- rasGgplot2GGPLOT(
    #     data = dfTERM_, mapping = rasGgplot2AES(x = Year, y = CPUE)
    #   ) +
    #     rasGgplot2GEOM.POINT(colour = ssColorPoints_, size = 2.8) +
    #     rasGgplot2GEOM.LINE(
    #       data = dfTermLINE_, mapping = rasGgplot2AES(x = Year, y = Fit),
    #       colour = ssColorLine_, linewidth = 1
    #     ) +
    #     rasGgplot2LABS(
    #       title = vsPlotTitles_[2L], x = ssLabelAxisX_, y = ssLabelAxisY_,
    #       caption = rasBasePASTE0(
    #         "CPUE slope = ", rcf_fmt.num(snSlope_), " | lambda = ", rcf_fmt.num(snLambda_),
    #         " | multiplier = ", rcf_fmt.num(snMultiplier_), " | R-squared = ",
    #         rcf_fmt.num(snRsq_), "\nTAC (y) = ", rcf_fmt.num(snCurrTACBASE_),
    #         " | TAC (y + 1) = ", rcf_fmt.num(snCurrTAC1_)
    #       )
    #     ) +
    #     rasGgplot2THEME.MINIMAL() +
    #     rasGgplot2THEME(
    #       plot.title   = rasGgplot2ELEMENT.TEXT(hjust = 0.5),
    #       plot.caption = rasGgplot2ELEMENT.TEXT(hjust = 0)
    #     );
    #
    #   ####   8.5 - Print BOTH plots to the <active> graphics device (only if asked to) !!!
    #   if (sbPrintPlots_) {
    #     rasBasePRINT(coPlotCPUE_);
    #     rasBasePRINT(coPlotHCR_);
    #   }
    #
    # }
    #
    #
    #
    # ####   STEP 09 - Post the HCR Outcome & Return the Function Outputs   ####
    # ##   9.1 - Post the computed TAC <summary> to the active R console !!!
    # rasSeafoPostNOTE(
    #   sbPostAlways = TRUE,
    #   ssHead = RCT_TAG_FUNC_ID_121_,
    #   ssBody = rasBasePASTE0(
    #     "v01 HCR [", rasBaseIfELSE(sbAdvancedMode_, "Advanced", "Basic"), " Mode] | CPUE slope = ",
    #     rcf_fmt.num(snSlope_), " | lambda = ", rcf_fmt.num(snLambda_),
    #     " | multiplier = ", rcf_fmt.num(snMultiplier_),
    #     " | TAC(y) = ", rcf_fmt.num(snCurrTACBASE_), " [", ssCurrTACSOURCE_, "]",
    #     " | TAC(y + 1) = ", rcf_fmt.num(snCurrTAC1_)
    #   )
    # );
    #
    # ## 9.2 - Compile the <terminal five> year list (Advanced Mode ONLY) ...
    # vnsYearsTERM_ <- NULL;
    # if (!rasBaseIsNULL(dfTERM_)) {
    #   vnsYearsTERM_ <- dfTERM_[["Year"]];
    # }
    #
    # ## 9.3 - Run Function Self-ID (EXIT) Notification here !!!
    # RCT_RUNTIME_FUNC_STOP_ <- base::Sys.time();
    # rasSeafoPostFSID(
    #   ssFuncSelfID = RCT_TAG_FUNC_ID_LONG_, siFuncMode01L = 0L,
    #   csTimeStart = RCT_RUNTIME_FUNC_START_, csTimeStop = RCT_RUNTIME_FUNC_STOP_,
    #   siStartCELN = RCT_INT_CELN_START_, siStopCELN = RCT_INT_CELN_STOP_
    # );
    #
    # ## 9.4 - Return the complete v01 HCR result set to the function call !!!
    # rasBaseRETURN(
    #   rasBaseLIST(
    #     "FUNCTION_ID"    = RCT_TAG_FUNC_ID_121_,
    #     "MODE"           = rasBaseIfELSE(sbAdvancedMode_, "Advanced", "Basic"),
    #     "SLOPE_CPUE"     = snSlope_,
    #     "LAMBDA"         = snLambda_,
    #     "MULTIPLIER"     = snMultiplier_,
    #     "TAC_Y"          = snCurrTACBASE_,
    #     "TAC_Y1"         = snCurrTAC1_,
    #     "TAC_Y_SOURCE"   = ssCurrTACSOURCE_,
    #     "YEARS_TERMINAL" = vnsYearsTERM_,
    #     "CPUE_TABLE"     = dfCPUE_,
    #     "CPUE_TERMINAL"  = dfTERM_,
    #     "SLOPE_STATS"    = rasBaseLIST(
    #       "N"      = if (rasBaseIsNULL(dfTERM_)) 0L else rasBaseNROW(dfTERM_),
    #       "R2"     = snRsq_,
    #       "SE"     = snSlopeSE_,
    #       "PVALUE" = snSlopePV_
    #     ),
    #     "PLOT_CPUE"      = coPlotCPUE_,
    #     "PLOT_HCR"       = coPlotHCR_
    #   )
    # );

  });

}


