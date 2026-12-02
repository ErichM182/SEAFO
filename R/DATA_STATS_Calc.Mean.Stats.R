#? ### ### ### ### ### ### ###
#' @title Classify R functions on the basis of Code-Base-Weights (CBWs)
#' @name data_stats_calc.mean.stats
#' @family SEAFO DATA Functions
#'
#'
#' @description
#' A <tiny> Helper Function that classifies a custom R function on the basis
#' of the size of code that defines that functions (i.e. on the basis of the
#' number of lines of code that constitutes the function itself). This custom
#' function was intended to mainly support the MFMR Suite of R Functions, but
#' can be utilized as a standalone function in other R packages.
#'
#'
#' @param siStartCELN an integer that denotes the START of the function's block
#'                    of code. The Code Editor Line Number ("CELN") of the first
#'                    line of code that defines a custom function.
#' @param siStopCELN an integer that denotes the STOP (end) of the function's
#'                   block of code. The Code Editor Line Number ("CELN") of the
#'                   last line of code that defines a custom function - usually
#'                   identified by a closing curly brace.
#'
#'
#' @returns
#' This function returns a single <abbreviated> character value that categorizes functions into five
#' size classes based on their code base size (number of lines of code contained in function body):
#'    * "TNY" -> a "Tiny" R Function (less than 28 lines of code);
#'    * "SML" -> a "Small" R Function (between 28 & 280 lines of code);
#'    * "MED" -> a "Medium" R Function (between 280 & 2800 lines of code);
#'    * "LRG" -> a "Large" R Function (between 2800 & 28000 lines of code);
#'    * "MSV" -> a "Massive" R Function (greater than 28000 lines of code);
#'
#'
#' @examples
#' ### Classify your Custom R Function as follows:
#' require(SEAFO)   ### -> Ensures the "SEAFO" library is installed & loaded
#'
#' "myCustFuncR" <- function() {   ### <- Set this Code Editor Line Number "CELN"
#'                                 ###    as the "siStartCELN" argument value !!!
#'
#'    # Define your custom function code logic here !!!
#'
#'    # Classify your custom function ...
#'    ssFuncType <- SEAFO::code.classify.func(1L, 14L)
#'    base::cat(
#'     base::paste0(
#'       " => My Custom R Function Class == ", ssFuncType, " !!!\n"
#'     )
#'    )
#'
#' }   ### <- Set this Code Editor Line Number "CELN" as the "siStopCELN" arg value !!!
#'
#'
#' @export
#? ### ### ###
"data_stats_calc.mean.stats" <- function(
  siStartCELN=NULL, siStopCELN=NULL, ...
) {

  base::suppressMessages({


    ####   STEP 01 - Define "Function Self-ID" R Objects   ####
    RCT_RUNTIME_FUNC_START_ <- base::Sys.time();                  # <- Capture <active> DateTime !!!
    RCT_TAG_FUNC_LIBR_ID_   <- "SEAFO";                           # <- R Library Identifier !!!
    RCT_TAG_FUNC_ID_SHORT_  <- "TAC.v01.HCR";                     # <- Function ID - SHORT !!!
    RCT_TAG_FUNC_ID_121_    <- "data_stats_calc.mean.stats";      # <- Function ID - 1:1 (121) !!!
    RCT_TAG_FUNC_ID_LONG_   <- "SEAFO::DATA_STATS_Calc.Mean.Stats";   # <- Func-ID - LONG !!!

    RCT_INT_CELN_START_ <- 55L;   # <- The Code Editor Line Number (CELN) at which the function
                                  #    OPENING <normal> brace/bracket "(" is located !!!
    RCT_INT_CELN_STOP_  <- 123L;   # <- The Code Editor Line Number (CELN) at which the function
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

  });

}


