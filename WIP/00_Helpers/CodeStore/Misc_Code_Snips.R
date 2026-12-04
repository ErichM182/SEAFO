

### < These code snippets may still be useful in the future hence the reason they are stored here >


### LEGACY Code extracted from the "SEAFO::DATA_HCRs_Calc.TAC.Via.V01.HCR.R" function !!!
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
