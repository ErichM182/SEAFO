#? ### ### ### ### ### ### ###
#' @title Calculate Descriptive Statistics (Mean, SE, SD & CI) by Grouping Variable(s)
#' @name data_stats_calc.mean.stats
#' @family DATA Functions (`SEAFO`)
#'
#'
#' @description
#' A SEAFO Data Function that compiles a one-row-per-group <descriptive statistics> table for a
#' single continuous response variable. The response variable (`ssVarY`) is summarised either in
#' total (i.e. at single grouping level) or within **one to five** categorical grouping variables
#' (`vsGroupVars`). <br> <br>
#'
#' For every group the function compiles the sample size (`n`), the minimum, maximum and range,
#' the sum and the mean, the mode (with its frequency and percentage), the median, the standard
#' deviation, the standard error of the mean and the confidence interval around the mean. A final
#' `DescFlag` column records every diagnostic raised for a group (e.g. an undefined confidence
#' interval, or a mode that had to fall back to the smallest observed value). <br> <br>
#'
#' The response variable cannot be a categorical or factor data type - it should be a continuous
#' numeric data type (any non-numeric column is coerced with [base::as.numeric()] before the
#' statistics are calculated). <br> <br>
#'
#'
#' @details
#' ### Statistics returned
#' For each grouping level the function returns: <br>
#' - `n` - the sample size (number of rows in the group); <br>
#' - `Min` / `Max` / `Range` - the smallest, largest and the difference between them; <br>
#' - `Sum_<x>` / `Mean_<x>` - the total and the arithmetic mean, where `<x>` is
#'   `ssVarYShort` (or `ssVarY` when no short name is supplied); <br>
#' - `ModeValue` / `ModeFreq` / `ModePerc` - the most frequently observed value, the number of
#'   times it occurs and that count as a percentage of the group; <br>
#' - `Median` - the central value of the group; <br>
#' - `StdDev` / `StdErr` - the standard deviation and the standard error of the mean
#'   (i.e. `StdDev / sqrt(n)`); <br>
#' - `ConfInts` - the confidence interval **half-width** around the mean
#'   (i.e. `StdErr * qt(sdConfInt / 2 + 0.5, n - 1)`), not the lower and upper bounds; <br>
#' - `DescFlag` - a text flag that is `""` when no diagnostic was raised, or a `"; "`-separated
#'   list of the diagnostics detected for that group (see *Diagnostics* below).
#'
#' All statistics are rounded to `siDeciPlaces` decimal places, in the same order as the legacy
#' script (i.e. `StdErr` is computed from the **rounded** `StdDev`, and `ConfInts` from the
#' **rounded** `StdErr`).
#'
#' ### The mode
#' The mode is derived from a frequency table of the observed values. Ties in frequency are
#' resolved by a *stable* sort (ascending value, then descending frequency), so a tie always
#' resolves to the **smallest** of the tied values. NB: for a truly continuous response variable
#' every value may occur once, in which case the "mode" degenerates to the smallest value in the
#' group. Both of those fall-back situations are recorded in `DescFlag` (i.e.
#' `"Mode NOT FOUND - Defaulted to MIN VALUE"` when no value repeats, and
#' `"Mode TIED (k values) - Defaulted to MIN VALUE"` when `k > 1` values share the peak
#' frequency). (This is the `ModeFreq` behaviour that the legacy script still listed as
#' *work-in-progress*.)
#'
#' ### Missing values
#' When `sbRemNA = TRUE` the function screens **only the response variable**: every row whose
#' `ssVarY` value is `NA` (or a blank `""` when that column is character) is removed before the
#' statistics are calculated. No other column - and in particular none of the grouping variables -
#' is screened, so an `NA` that appears under `vsGroupVars` simply forms its own grouping level.
#' When `sbRemNA = FALSE` the rows are kept as they are, and any `NA` in the response variable
#' propagates into that group's statistics.
#'
#' ### Diagnostics
#' Every issue detected while the descriptive statistics of a group are compiled is recorded in
#' the `DescFlag` column. A clean group carries `""`; a group with more than one issue carries
#' every diagnostic joined with `"; "`. The diagnostics are: <br>
#' - `"Mode NOT FOUND - Defaulted to MIN VALUE"` - no value repeats, so the reported mode is
#'   simply the smallest value; <br>
#' - `"Mode TIED (k values) - Defaulted to MIN VALUE"` - `k` values share the peak frequency and
#'   the tie was resolved to the smallest of them; <br>
#' - `"LOW (n = 2): very wide CI"` - the interval is technically defined, but `t(df = 1)` inflates
#'   it roughly eightfold; <br>
#' - `"LOW (n = 1): SD/SE/CI undefined"` - a single observation cannot produce a standard
#'   deviation, so `StdDev`, `StdErr` and `ConfInts` are `NA` (the group is still returned); <br>
#' - `"NO DATA (response all NA)"` - the group holds rows but not a single usable response value.
#'
#' The diagnostics are produced defensively: a group with `n == 1` never calls [stats::qt()] with
#' `df = 0`, so no `NaN` warning is emitted; the group is reported with `NA` deviation statistics
#' and its `DescFlag` diagnostic instead.
#'
#' ### Sorting
#' When `sbSortData = TRUE` the records are ordered by the grouping variables **from left to
#' right** - i.e. `vsGroupVars[1]` is the primary key, `vsGroupVars[2]` the secondary key,
#' `vsGroupVars[3]` the tertiary key, and so on up to `vsGroupVars[5]`. Each variable is sorted
#' **on the basis of its declared data type**, taken positionally from `viSortTypeGroupVars`: <br>
#' - `"NUMERIC"` (1) - coerced with [base::as.numeric()], so numeric-looking text such as
#'   `"10"` and `"2"` sorts as `2` then `10`; <br>
#' - `"STRING"` (2) - plain alphabetical text; <br>
#' - `"MONTH"` (3) - full month names (`"March"`) or three-letter abbreviations (`"Mar"`), sorted
#'   chronologically (January first) rather than alphabetically; <br>
#' - `"DATE"` (4) - parsed to a calendar date (ISO `2020-01-31`, `31/01/2020`, `31-01-2020`,
#'   `31.01.2020`, `2020/01/31` and `20200131` are recognised); <br>
#' - `"TIME"` (5) - parsed to a time of day (`"14:30"`, `"14:30:15"`); <br>
#' - `"DATE_TIME"` (6) - parsed to a date-time (`"2020-01-31 14:30:00"`, `"31/01/2020 14:30"`).
#'
#' An index that is missing, `NA` or outside the `1..6` range falls back to `"NUMERIC"`. Whenever
#' a value cannot be parsed under its declared type, the original column is used as text instead,
#' so sorting always succeeds and never raises an `if (NA)` error.
#'
#' The returned `data.frame` always reports its groups **grouping-variable-1-major**:
#' `vsGroupVars[1]` is the primary key, `vsGroupVars[2]` the secondary key, `vsGroupVars[3]` the
#' tertiary key, and so on up to `vsGroupVars[5]`. With `sbSortData = TRUE` that hierarchy follows
#' the declared data types above; with `sbSortData = FALSE` it falls back to *first appearance*
#' order (i.e. the order in which each value is first encountered in `dfIN`), which mirrors the
#' nest of loops in the legacy script. Either way the hierarchy is resolved in a **single**
#' hierarchical sort, so an incomplete combination grid (i.e. a year that occurs with only *some*
#' of the gear types) cannot interleave the levels of a lower-ranking variable.
#'
#' ### Row order
#' The returned table is ordered *grouping-variable-1 major* (i.e. variable 1 first, then 2, 3, 4
#' and 5), each variable in the order in which its values are first encountered in the (optionally
#' sorted) input data.
#'
#' ### Legacy corrections
#' This recode corrects four defects of the 2021 script: (1) the sorting type of grouping
#' variables 2 and 3 is now resolved from its *own* `viSortTypeGroupVars` element (the legacy
#' code re-used element 1); (2) the three-variable branch now sub-sets the correct parent frame
#' (the legacy code sub-setted `dfIN` instead of `dfLvlVar1`); (3) a missing or `NA` sorting-type
#' index no longer raises an `if (NA)` error; and (4) the grouping columns keep their original
#' R data type (the legacy pre-allocated placeholder data frame turned them all into `character`).
#' In addition - and by design - `NA` screening is restricted to the response variable, so a
#' missing value in an unrelated column no longer removes a row from the statistics.
#'
#'
#' @param dfIN ([data.frame]) a [data.frame] holding the data (i.e. the data set) to be summarised.
#'             It must contain the response variable named by `ssVarY` and every grouping
#'             variable named by `vsGroupVars` (default: `NULL`).
#' @param ssVarY ([character]) a String or Text (i.e. [character] [vector]) value that specifies
#'               the name of the response variable (i.e. the column of `dfIN` that holds the
#'               continuous numeric variable for which the descriptive statistics are required)
#'               (default: `NULL`).
#' @param ssVarYShort ([character]) a String or Text (i.e. [character] [vector]) value that
#'                    specifies a shortened (i.e. abbreviated) identifier for the response
#'                    variable, used to build the `Sum_<x>` and `Mean_<x>` column names when
#'                    `ssVarY` itself is too long (default: `NULL`, i.e. use `ssVarY`).
#' @param vsGroupVars ([character]) a Text (i.e. [character] [vector]) value that specifies the
#'                    names of one to five grouping (i.e. predictor) variables of `dfIN` that
#'                    categorise the response variable. List them in their order of importance
#'                    (e.g. `c("Year", "Month", "Site")`) and **never use more than five**
#'                    (default: `NULL`).
#' @param sbRemNA ([logical]) a Boolean value that specifies whether rows whose response variable
#'                (`ssVarY`) value is `NA` (or blank `""` when that column is character) should be
#'                removed from `dfIN` before the statistics are calculated. No other column - and
#'                in particular no grouping variable - is screened (default: `TRUE`).
#' @param sdConfInt ([numeric]) a Numeric value that specifies the confidence level of the
#'                  interval around the mean, expressed as a decimal (i.e. `0.95` for a 95%
#'                  confidence interval) (default: `0.95`).
#' @param siDeciPlaces ([integer]) an Integer value that specifies the number of decimal places to
#'                     which every statistic is rounded (default: `3L`).
#' @param sbSortData ([logical]) a Boolean value that specifies whether `dfIN` should be sorted on
#'                   the grouping variables before the statistics are calculated (default:
#'                   `FALSE`).
#' @param viSortTypeGroupVars ([integer]) an Integer (i.e. [integer] [vector]) value that
#'                            specifies the data type of **each grouping variable**, positionally
#'                            (i.e. element `1` describes `vsGroupVars[1]`, element `2` describes
#'                            `vsGroupVars[2]` and so on). The integers are pointers into the
#'                            `c("NUMERIC", "STRING", "MONTH", "DATE", "TIME", "DATE_TIME")` list
#'                            (i.e. `1` == `"NUMERIC"`, `3` == `"MONTH"`). Sorting always proceeds
#'                            from left to right: the first variable is the primary key, the
#'                            second the secondary key, the third the tertiary key, and so on
#'                            (default: `c(1, 1, 1, 1, 1)`).
#' @param sbVerbose ([logical]) a Boolean value that specifies whether the per-grouping-level
#'                  progress trace (i.e. `" -> Index: Grp 1 = '...'  |  Grp 2 = '...'"`) is
#'                  printed to the R console while the statistics are compiled (default: `FALSE`).
#' @param ... Fall-through (i.e. "DotsArgs") arguments passed on to the internal `SEAFO` helpers.
#'            The most useful of these is `sbRunSelfID`, which switches the Function Self-ID
#'            console tracing on or off.
#'
#'
#' @returns
#' A [data.frame] (returned visibly) with one row per grouping level and `14 + n` columns, where
#' `n` is the number of grouping variables supplied: <br>
#' - the `vsGroupVars` columns themselves, in the order supplied; <br>
#' - `n`, `Min`, `Max`, `Range`; <br>
#' - `Sum_<x>`, `Mean_<x>`; <br>
#' - `ModeValue`, `ModeFreq`, `ModePerc`, `Median`, `StdErr`, `StdDev`, `ConfInts`; <br>
#' - `DescFlag` - a text flag listing every diagnostic raised for the group (`""` when clean).
#'
#' A one-variable request therefore returns 15 columns, and each additional grouping variable adds
#' one more (i.e. 16, 17, 18 and 19 columns for two, three, four and five grouping variables).
#' Every grouping level is retained: a group whose sample size is too small for a confidence
#' interval (e.g. `n == 1`), or whose mode had to fall back to the smallest value, is returned
#' with the relevant statistics and a `DescFlag` diagnostic rather than being dropped. <br> <br>
#'
#' When an input argument is invalid (e.g. `dfIN = NULL` or a `vsGroupVars` value that is not a
#' column of `dfIN`) the function posts a red diagnostic to the R console (via
#' [SEAFO::info.post.note()]) and returns `NULL` invisibly - it never calls [base::stop()], so a
#' bad call cannot corrupt the call stack.
#'
#'
#' @examples
#'
#' ### ONE grouping variable: self-contained README-style CPUE demo rows ...
#' library(SEAFO)   # <- Loads the `SEAFO` library (if <already> installed locally).
#'
#' dfCPUE <- base::data.frame(   # <- Self-contained rows (no external file needed).
#'   Year                   = base::c(base::rep(2009L, 4L), base::rep(2010L, 4L)),
#'   `SEAFO Div`            = base::c(base::rep("D0", 4L), base::rep("D1", 4L)),
#'   species_code           = base::rep("TOP", 8L),
#'   gear_id_fk             = base::rep("LLS", 8L),
#'   cat_Is_discard         = base::rep(base::c(FALSE, FALSE, TRUE, TRUE), 2L),
#'   `Total Catch Weight kg` = base::c(38, 40, 2, 1, 120.5, 80, 0, 3),
#'   `Total Catch Number`   = base::c(12L, 10L, 1L, 0L, 40L, 25L, 0L, 1L),
#'   check.names = FALSE
#' )
#'
#' coStats <- SEAFO::data_stats_calc.mean.stats(
#'   dfIN         = dfCPUE,
#'   ssVarY       = "Total Catch Weight kg",
#'   ssVarYShort  = "Catch_kg",
#'   vsGroupVars  = "Year",
#'   sbRemNA      = TRUE,
#'   sdConfInt    = 0.95,
#'   siDeciPlaces = 2L
#' )
#' coStats   # <- One row per fishing year ===
#'
#'
#' ### TWO grouping variables, sorted NUMERIC (1) then STRING (2) ...
#' coStats2 <- SEAFO::data_stats_calc.mean.stats(
#'   dfIN                = dfCPUE,
#'   ssVarY              = "Total Catch Number",
#'   ssVarYShort         = "Catch_n",
#'   vsGroupVars         = c("Year", "species_code"),
#'   sbSortData          = TRUE,
#'   viSortTypeGroupVars = c(1, 2)
#' )
#' coStats2
#'
#'
#' ### THREE grouping variables ...
#' coStats3 <- SEAFO::data_stats_calc.mean.stats(
#'   dfIN        = dfCPUE,
#'   ssVarY      = "Total Catch Weight kg",
#'   vsGroupVars = c("Year", "species_code", "gear_id_fk")
#' )
#' coStats3
#'
#'
#' ### FIVE grouping variables (the maximum allowed), sorted left to right ...
#' coStats5 <- SEAFO::data_stats_calc.mean.stats(
#'   dfIN                = dfCPUE,
#'   ssVarY              = "Total Catch Weight kg",
#'   ssVarYShort         = "Catch",
#'   vsGroupVars         = c("Year", "SEAFO Div", "species_code", "gear_id_fk",
#'                           "cat_Is_discard"),
#'   sbSortData          = TRUE,
#'   viSortTypeGroupVars = c(1, 2, 2, 2, 2)
#' )
#' coStats5
#'
#'
#'
#' @export
#? ### ### ###
"data_stats_calc.mean.stats" <- function(
  dfIN=NULL, ssVarY=NULL, ssVarYShort=NULL, vsGroupVars=NULL, sbRemNA=TRUE, sdConfInt=0.95,
  siDeciPlaces=3L, sbSortData=FALSE, viSortTypeGroupVars=c(1, 1, 1, 1, 1), sbVerbose=FALSE, ...
) {

  base::suppressMessages({


    ####   STEP 01 - Define "Function Self-ID" R Objects   ####
    RCT_RUNTIME_FUNC_START_ <- base::Sys.time();                  # <- Capture <active> DateTime !!!
    RCT_TAG_FUNC_LIBR_ID_   <- "SEAFO";                           # <- R Library Identifier !!!
    RCT_TAG_FUNC_ID_SHORT_  <- "Calc.Mean.Stats";                 # <- Function ID - SHORT !!!
    RCT_TAG_FUNC_ID_121_    <- "data_stats_calc.mean.stats";      # <- Function ID - 1:1 (121) !!!
    RCT_TAG_FUNC_ID_LONG_   <- "SEAFO::DATA_STATS_Calc.Mean.Stats";   # <- Func-ID - LONG !!!

    RCT_INT_CELN_START_ <- 257L;   # <- The Code Editor Line Number (CELN) at which the function
                                   #    OPENING <normal> brace/bracket "(" is located !!!
    RCT_INT_CELN_STOP_  <- 845L;   # <- The Code Editor Line Number (CELN) at which the function
                                   #    CLOSING <curly> brace/bracket "}" is located !!!



    ####   STEP 02 - Internalize all Function Arguments <Func-Args>   ####
    dfIN_                <- dfIN;
    ssVarY_              <- ssVarY;
    sbRemNA_             <- sbRemNA;
    sdConfInt_           <- sdConfInt;
    sbVerbose_           <- sbVerbose;
    sbSortData_          <- sbSortData;
    ssVarYShort_         <- ssVarYShort;
    vsGroupVars_         <- vsGroupVars;
    siDeciPlaces_        <- siDeciPlaces;
    viSortTypeGroupVars_ <- viSortTypeGroupVars;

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
    rasBaseANY              <- base::any;
    rasBaseREP              <- base::rep;
    rasBaseSUM              <- base::sum;
    rasBaseMIN              <- base::min;
    rasBaseMAX              <- base::max;
    rasBaseMEAN             <- base::mean;
    rasBaseSQRT             <- base::sqrt;
    rasBaseLIST             <- base::list;
    rasBaseNROW             <- base::nrow;
    rasBaseNCOL             <- base::ncol;
    rasBaseNAMES            <- base::names;
    rasBaseMATCH            <- base::match;
    rasBaseNCHAR            <- base::nchar;
    rasBaseTABLE            <- base::table;
    rasBaseIsNA             <- base::is.na;
    rasBaseORDER            <- base::order;
    rasBaseROUND            <- base::round;
    rasBasePRINT            <- base::print;
    rasBaseDoCALL           <- base::do.call;
    rasBaseUNIQUE           <- base::unique;
    rasBaseRETURN           <- base::return;
    rasBaseIfELSE           <- base::ifelse;
    rasBasePASTE0           <- base::paste0;
    rasBaseLENGTH           <- base::length;
    rasBaseIsNULL           <- base::is.null;
    rasBaseSEQLEN           <- base::seq_len;
    rasBaseINVISIBLE        <- base::invisible;
    rasBaseAsNUMERIC        <- base::as.numeric;
    rasBaseAsCHARACTER      <- base::as.character;
    rasBaseIsCHARACTER      <- base::is.character;
    rasBaseIsDATAFRAME      <- base::is.data.frame;
    rasBaseAsDATE           <- base::as.Date;
    rasBaseSTRPTIME         <- base::strptime;
    rasBaseSuppressWARNINGS <- base::suppressWarnings;

    rasStatsSD              <- stats::sd;
    rasStatsQT              <- stats::qt;
    rasStatsMEDIAN          <- stats::median;

    rasSeafoCOLORS          <- SEAFO::RENV_COLOURS;
    rasSeafoPostNOTE        <- SEAFO::info.post.note;
    rasSeafoPostFSID        <- SEAFO::info.post.func.self.id;
    rasSeafoGetCELN         <- SEAFO::code_editor.fetch.celn;



    ####   STEP 04 - Compile <internal> Helper Functions   ####
    ##  Define custom functions (only) used <internally> by this R function !!!
    RCT_SORT_TYPES_ <- rasBaseC(   # <- The 6 data sorting types (level pointers) !!!
      "NUMERIC", "STRING", "MONTH", "DATE", "TIME", "DATE_TIME"
    );

    rcf_get.sort.type <- function(siIdx=NULL) {
      ###  Resolve a `viSortTypeGroupVars` index into a <data sorting type> name. An index that
      ###  is missing, `NA` or outside the 1..6 range falls back to the DEFAULT ("NUMERIC") !!!
      if (rasBaseLENGTH(siIdx) != 1L || rasBaseIsNA(siIdx) ||
          siIdx < 1L || siIdx > rasBaseLENGTH(RCT_SORT_TYPES_)) {
        rasBaseRETURN(RCT_SORT_TYPES_[1L]);
      }
      rasBaseRETURN(RCT_SORT_TYPES_[siIdx]);
    }

    rcf_get.month.number <- function(vsMonths=NULL) {
      ###  Convert full month names ("January") or their 3-letter abbreviations ("Jan") into the
      ###  ordinal month number (i.e. 1..12) so that they can be sorted chronologically !!!
      vsMonths_ <- rasBaseAsCHARACTER(vsMonths);
      if (rasBaseLENGTH(vsMonths_) == 0L) {
        rasBaseRETURN(rasBaseAsNUMERIC(vsMonths_));
      }
      if (rasBaseMAX(rasBaseNCHAR(vsMonths_)) == 3L) {
        rasBaseRETURN(rasBaseMATCH(vsMonths_, base::month.abb));
      }
      rasBaseRETURN(rasBaseMATCH(vsMonths_, base::month.name));
    }

    rcf_parse.first <- function(vsValues=NULL, vssFormats=NULL) {
      ###  Parse a text vector against several date-time formats and keep the FIRST success per
      ###  value (base::strptime honours only ONE format per call, hence the explicit loop) !!!
      vnOUT_ <- rasBaseREP(NA_real_, rasBaseLENGTH(vsValues));
      for (ssFMT_ in vssFormats) {
        vnTRY_   <- rasBaseAsNUMERIC(rasBaseSTRPTIME(vsValues, format = ssFMT_, tz = "UTC"));
        vbiFILL_ <- rasBaseIsNA(vnOUT_) & !rasBaseIsNA(vnTRY_);
        vnOUT_[vbiFILL_] <- vnTRY_[vbiFILL_];
      }
      rasBaseRETURN(vnOUT_);
    }

    rcf_get.sort.key <- function(voCol=NULL, ssSortType=NULL) {
      ###  Build the SORT KEY of one grouping variable from its DECLARED data type. The key is
      ###  returned in a form that `base::order()` sorts directly (numeric for NUMERIC, MONTH,
      ###  DATE, TIME & DATE_TIME; text for STRING). If the declared type cannot be parsed at
      ###  all, the ORIGINAL column is returned as text so that sorting still succeeds !!!
      if (ssSortType == RCT_SORT_TYPES_[2L]) {                   # <- "STRING" (plain text) !!!
        rasBaseRETURN(rasBaseAsCHARACTER(voCol));
      }
      if (ssSortType == RCT_SORT_TYPES_[3L]) {                   # <- "MONTH" (chronological) !!!
        vnKEY_ <- rcf_get.month.number(voCol);
      } else if (ssSortType == RCT_SORT_TYPES_[4L]) {            # <- "DATE" (days) !!!
        vnKEY_ <- rasBaseSuppressWARNINGS(rasBaseAsNUMERIC(
          rasBaseAsDATE(
            rasBaseAsCHARACTER(voCol), optional = TRUE,
            tryFormats = rasBaseC(
              "%Y-%m-%d", "%d/%m/%Y", "%m/%d/%Y", "%d-%m-%Y",
              "%d.%m.%Y", "%Y/%m/%d", "%Y%m%d"
            )
          )
        ));
      } else if (ssSortType == RCT_SORT_TYPES_[5L]) {            # <- "TIME" (seconds) !!!
        vnKEY_ <- rcf_parse.first(
          vsValues = rasBasePASTE0("1970-01-01 ", rasBaseAsCHARACTER(voCol)),
          vssFormats = rasBaseC("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%Y-%m-%d %H")
        );
      } else if (ssSortType == RCT_SORT_TYPES_[6L]) {            # <- "DATE_TIME" (seconds) !!!
        vnKEY_ <- rcf_parse.first(
          vsValues = rasBaseAsCHARACTER(voCol),
          vssFormats = rasBaseC(
            "%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%d/%m/%Y %H:%M:%S",
            "%d/%m/%Y %H:%M", "%Y/%m/%d %H:%M:%S"
          )
        );
      } else {                                                   # <- "NUMERIC" (the DEFAULT) !!!
        vnKEY_ <- rasBaseSuppressWARNINGS(rasBaseAsNUMERIC(rasBaseAsCHARACTER(voCol)));
      }
      if (rasBaseANY(!rasBaseIsNA(vnKEY_))) {
        rasBaseRETURN(vnKEY_);
      }
      rasBaseRETURN(rasBaseAsCHARACTER(voCol));   # <- Unparseable -> sort as plain text !!!
    }

    rcf_is.group.row <- function(voCol=NULL, voVal=NULL) {
      ###  TRUE for every element of `voCol` that matches the single grouping value `voVal`
      ###  (i.e. `NA` values are matched to `NA` values) !!!
      if (rasBaseLENGTH(voVal) == 0L || rasBaseIsNA(voVal)) {
        rasBaseRETURN(rasBaseIsNA(voCol));
      }
      rasBaseRETURN(!rasBaseIsNA(voCol) & voCol == voVal);
    }

    rcf_calc.mode <- function(voVarY=NULL) {
      ###  Compile the mode (i.e. the most frequent value), its frequency, its percentage and a
      ###  <diagnostic> flag that records whether the mode had to fall back to the MINIMUM !!!
      coTBL_ <- rasBaseTABLE(voVarY);
      if (rasBaseLENGTH(coTBL_) == 0L) {   # <- No usable (non-NA) value in this group !!!
        rasBaseRETURN(
          rasBaseLIST(
            "MODE_VALUE" = NA_real_, "MODE_FREQ" = NA_real_,
            "MODE_PERC" = NA_real_, "MODE_FLAG" = ""
          )
        );
      }
      vnVALS_  <- rasBaseAsNUMERIC(rasBaseNAMES(coTBL_));
      vnFREQS_ <- rasBaseAsNUMERIC(coTBL_);
      vnPERCS_ <- (vnFREQS_ / rasBaseSUM(vnFREQS_)) * 100;
      ###  Sort by <value> ascending first and by <frequency> descending second (a STABLE sort,
      ###  so that a tie in frequency always resolves to the SMALLEST observed value) !!!
      voiORDER_ <- rasBaseORDER(vnVALS_, method = "radix");
      vnVALS_   <- vnVALS_[voiORDER_];
      vnFREQS_  <- vnFREQS_[voiORDER_];
      vnPERCS_  <- vnPERCS_[voiORDER_];
      voiORDER_ <- rasBaseORDER(vnFREQS_, decreasing = TRUE, method = "radix");
      ###  Record whether the reported mode is a <fall-back> (i.e. no repeat or a frequency tie) !!!
      snMAXFREQ_ <- rasBaseMAX(vnFREQS_);
      siNTIED_   <- rasBaseSUM(vnFREQS_ == snMAXFREQ_);
      ssFLAG_    <- "";
      if (snMAXFREQ_ == 1 && rasBaseLENGTH(vnFREQS_) > 1L) {
        ssFLAG_ <- "Mode NOT FOUND - Defaulted to MIN VALUE";
      } else if (siNTIED_ > 1L) {
        ssFLAG_ <- rasBasePASTE0("Mode TIED (", siNTIED_, " values) - Defaulted to MIN VALUE");
      }
      rasBaseRETURN(
        rasBaseLIST(
          "MODE_VALUE" = vnVALS_[voiORDER_[1L]],
          "MODE_FREQ"  = vnFREQS_[voiORDER_[1L]],
          "MODE_PERC"  = vnPERCS_[voiORDER_[1L]],
          "MODE_FLAG"  = ssFLAG_
        )
      );
    }

    rcf_calc.desc.stats <- function(
      dfData=NULL, ssVarY=NULL, snConfInt=NULL, siDeciPlaces=NULL
    ) {
      ###  Compile the <descriptive statistics> of ONE grouping level of the response variable !!!
      ###  NB: the rounding <order> is the same as the legacy script (i.e. `StdErr` is derived
      ###      from the ROUNDED `StdDev`, and `ConfInts` from the ROUNDED `StdErr`) !!!
      vnVals_   <- rasBaseAsNUMERIC(dfData[[ssVarY]]);
      siN_      <- rasBaseNROW(dfData);
      if (siN_ < 2L) {   # <- One observation cannot yield a deviation statistic (avoids qt NaN) !!!
        snSTDEV_  <- NA_real_;
        snSTDERR_ <- NA_real_;
        snCONFNT_ <- NA_real_;
      } else {
        snSTDEV_  <- rasBaseROUND(rasStatsSD(vnVals_), siDeciPlaces);
        snSTDERR_ <- rasBaseROUND(snSTDEV_ / rasBaseSQRT(siN_), siDeciPlaces);
        snCONFNT_ <- rasBaseROUND(
          snSTDERR_ * rasStatsQT((snConfInt / 2) + 0.5, siN_ - 1L), siDeciPlaces
        );
      }
      coMODE_   <- rcf_calc.mode(vnVals_);
      rasBaseRETURN(
        rasBaseLIST(
          "N"         = siN_,
          "MIN"       = rasBaseROUND(rasBaseMIN(vnVals_), siDeciPlaces),
          "MAX"       = rasBaseROUND(rasBaseMAX(vnVals_), siDeciPlaces),
          "RANGE"     = rasBaseROUND(rasBaseMAX(vnVals_) - rasBaseMIN(vnVals_), siDeciPlaces),
          "SUM"       = rasBaseROUND(rasBaseSUM(vnVals_), siDeciPlaces),
          "MEAN"      = rasBaseROUND(rasBaseMEAN(vnVals_), siDeciPlaces),
          "MODEVALUE" = rasBaseROUND(coMODE_[["MODE_VALUE"]], siDeciPlaces),
          "MODEFREQ"  = rasBaseROUND(coMODE_[["MODE_FREQ"]], siDeciPlaces),
          "MODEPERC"  = rasBaseROUND(coMODE_[["MODE_PERC"]], siDeciPlaces),
          "MEDIAN"    = rasBaseROUND(rasStatsMEDIAN(vnVals_), siDeciPlaces),
          "STDERR"    = snSTDERR_,
          "STDEV"     = snSTDEV_,
          "CONFINT"   = snCONFNT_,
          "MODE_FLAG" = coMODE_[["MODE_FLAG"]]
        )
      );
    }



    ####   STEP 05 - Sequential Function Code Logic   ####
    ####   5.1 - Critical NULL Checks   ####
    sbExitOnError_ <- FALSE;
    if (rasBaseIsNULL(dfIN_)) {   # <- Input data frame null check !!!
      sbExitOnError_ <- TRUE;
      rasSeafoPostNOTE(
        siCallCELN = rasSeafoGetCELN(
          ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
          sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 1L
        ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
        csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
        ssBody = "INPUT DATA FRAME [ dfIN ] CANNOT BE NULL !!!", ...
      );
    }

    if (!sbExitOnError_ && !rasBaseIsDATAFRAME(dfIN_)) {   # <- Input data frame class check !!!
      sbExitOnError_ <- TRUE;
      rasSeafoPostNOTE(
        siCallCELN = rasSeafoGetCELN(
          ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
          sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 2L
        ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
        csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
        ssBody = "INPUT DATA FRAME [ dfIN ] IS NOT A DATA FRAME !!!", ...
      );
    }

    if (!sbExitOnError_ && rasBaseIsNULL(ssVarY_)) {   # <- Response variable null check !!!
      sbExitOnError_ <- TRUE;
      rasSeafoPostNOTE(
        siCallCELN = rasSeafoGetCELN(
          ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
          sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 3L
        ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
        csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
        ssBody = "RESPONSE VARIABLE [ ssVarY ] CANNOT BE NULL !!!", ...
      );
    }

    if (!sbExitOnError_ && rasBaseIsNULL(vsGroupVars_)) {   # <- Grouping vars null check !!!
      sbExitOnError_ <- TRUE;
      rasSeafoPostNOTE(
        siCallCELN = rasSeafoGetCELN(
          ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
          sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 4L
        ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
        csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
        ssBody = "GROUPING VARIABLES VECTOR [ vsGroupVars ] CANNOT BE NULL !!!", ...
      );
    }



    ####   5.2 - Structural Checks (i.e. variable names & grouping-variable count)   ####
    if (!sbExitOnError_ && !(ssVarY_ %in% rasBaseNAMES(dfIN_))) {   # <- Name accuracy !!!
      sbExitOnError_ <- TRUE;
      rasSeafoPostNOTE(
        siCallCELN = rasSeafoGetCELN(
          ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
          sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 5L
        ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
        csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
        ssBody = rasBasePASTE0(
          "RESPONSE VARIABLE [ ssVarY ] NOT FOUND IN [ dfIN ] DATAFRAME ('",
          ssVarY_, "') !!!"
        ), ...
      );
    }

    if (!sbExitOnError_ && rasBaseLENGTH(vsGroupVars_) > 5L) {   # <- Maximum of 5 groupings !!!
      sbExitOnError_ <- TRUE;
      rasSeafoPostNOTE(
        siCallCELN = rasSeafoGetCELN(
          ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
          sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 6L
        ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
        csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
        ssBody = rasBasePASTE0(
          "GROUPING VARIABLES [ vsGroupVars ] NUMBER MAY NOT EXCEED A MAX OF 5 (got ",
          rasBaseLENGTH(vsGroupVars_), ") !!!"
        ), ...
      );
    }

    vssGroupsMISSING_ <- NULL;
    if (!sbExitOnError_) {
      vssGroupsMISSING_ <- vsGroupVars_[!(vsGroupVars_ %in% rasBaseNAMES(dfIN_))];
    }
    if (!sbExitOnError_ && rasBaseLENGTH(vssGroupsMISSING_) > 0L) {   # <- Names accuracy !!!
      sbExitOnError_ <- TRUE;
      rasSeafoPostNOTE(
        siCallCELN = rasSeafoGetCELN(
          ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
          sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 7L
        ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
        csColorBody = rasSeafoCOLORS$RedFORE, csColorHead = rasSeafoCOLORS$RedFORE,
        ssBody = rasBasePASTE0(
          "GROUPING VARIABLE(S) [ vsGroupVars ] NOT FOUND IN [ dfIN ] DATAFRAME ('",
          rasBasePASTE0(vssGroupsMISSING_, collapse = "', '"), "') !!!"
        ), ...
      );
    }



    ####   5.3 - Run MAIN Function Code Logic   ####
    if (!sbExitOnError_) {

      ####   5.3.1 - Remove rows with a missing RESPONSE value (if requested) !!!
      siRowsBEFORE_ <- rasBaseNROW(dfIN_);
      if (sbRemNA_) {
        ###  NB: ONLY the response variable is screened for missing values - the grouping
        ###      variables and every other column of `dfIN` are left completely untouched !!!
        vbiIsMISSING_ <- rasBaseIsNA(dfIN_[[ssVarY_]]);
        if (rasBaseIsCHARACTER(dfIN_[[ssVarY_]])) {
          vbiIsMISSING_ <- vbiIsMISSING_ | (dfIN_[[ssVarY_]] == "");
        }
        dfIN_ <- dfIN_[!vbiIsMISSING_, , drop = FALSE];
        siRowsREMOVED_ <- siRowsBEFORE_ - rasBaseNROW(dfIN_);
        rasSeafoPostNOTE(
          siCallCELN = rasSeafoGetCELN(
            ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
            sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 8L
          ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
          ssBody = rasBasePASTE0(
            "REMOVED ", siRowsREMOVED_,
            rasBaseIfELSE(siRowsREMOVED_ == 1L, " row ", " rows "),
            "with a missing response value [ ", ssVarY_, " ] -> ",
            rasBaseNROW(dfIN_), " row(s) remain !!!"
          ), ...
        );
      }

      ####   5.3.2 - Resolve the <data sorting types> of the grouping variables !!!
      ###  NB: resolved ALWAYS (i.e. even when `sbSortData = FALSE`) because the returned
      ###      group combinations are always reported <grouping-variable-1-major> !!!
      vssSortTYPES_ <- rasBaseREP(RCT_SORT_TYPES_[1L], rasBaseLENGTH(vsGroupVars_));
      for (siIdxVAR_ in rasBaseSEQLEN(rasBaseLENGTH(vsGroupVars_))) {
        vssSortTYPES_[siIdxVAR_] <- rcf_get.sort.type(viSortTypeGroupVars_[siIdxVAR_]);
      }

      ####   5.3.3 - Sort the input data set on the grouping variables (if requested) !!!
      if (sbSortData_) {
        dfSortKEYS_ <- dfIN_[, vsGroupVars_, drop = FALSE];
        ###  NB: sort LEFT to RIGHT (variable 1 = primary key) - each column is replaced by the
        ###      <sort key> of its DECLARED data type (see `rcf_get.sort.key`) !!!
        for (siIdxVAR_ in rasBaseSEQLEN(rasBaseLENGTH(vsGroupVars_))) {
          dfSortKEYS_[[siIdxVAR_]] <- rcf_get.sort.key(
            voCol = dfIN_[[vsGroupVars_[siIdxVAR_]]], ssSortType = vssSortTYPES_[siIdxVAR_]
          );
        }
        dfIN_ <- dfIN_[rasBaseDoCALL(rasBaseORDER, dfSortKEYS_), , drop = FALSE];
        rasSeafoPostNOTE(
          siCallCELN = rasSeafoGetCELN(
            ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
            sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 9L
          ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
          ssBody = rasBasePASTE0(
            "DATA SORTING APPLIED: ",
            rasBasePASTE0(
              "'", vsGroupVars_, "' (", vssSortTYPES_, ")", collapse = ", "
            ), " !!!"
          ), ...
        );
      }

      ####   5.3.4 - Compile the <unique> grouping variable combinations !!!
      dfGROUPS_ <- rasBaseUNIQUE(dfIN_[, vsGroupVars_, drop = FALSE]);
      ###  Report the group combinations <grouping-variable-1-major> (i.e. variable 1 first, then
      ###  2, then 3) with a SINGLE hierarchical `base::order()` call over one <sort key> per
      ###  grouping variable. NB: sequencing the keys one variable at a time (as the legacy
      ###  script nested its loops) destroys the hierarchy, and ranking by <first appearance>
      ###  is WRONG whenever the combination grid is incomplete (i.e. when a lower-ranking value
      ###  first appears only in a later top-level group) !!!
      dfGroupKEYS_ <- dfGROUPS_;
      for (siIdxVAR_ in rasBaseSEQLEN(rasBaseLENGTH(vsGroupVars_))) {
        if (sbSortData_) {   # <- Declared data type (i.e. NUMERIC, MONTH, DATE, ...) !!!
          dfGroupKEYS_[[siIdxVAR_]] <- rcf_get.sort.key(
            voCol = dfGROUPS_[[siIdxVAR_]], ssSortType = vssSortTYPES_[siIdxVAR_]
          );
        } else {             # <- Legacy <first appearance> order (i.e. as encountered) !!!
          dfGroupKEYS_[[siIdxVAR_]] <- rasBaseMATCH(
            dfGROUPS_[[siIdxVAR_]], rasBaseUNIQUE(dfGROUPS_[[siIdxVAR_]])
          );
        }
      }
      dfGROUPS_ <- dfGROUPS_[rasBaseDoCALL(rasBaseORDER, dfGroupKEYS_), , drop = FALSE];

      ####   5.3.5 - Prime the <descriptive stats> output data frame !!!
      siNGROUPS_    <- rasBaseNROW(dfGROUPS_);
      ssVarYTITLE_  <- rasBaseIfELSE(
        rasBaseIsNULL(ssVarYShort_), ssVarY_, ssVarYShort_
      );
      vssColsCOUNTS_ <- rasBaseC(
        "n", "Min", "Max", "Range",
        rasBasePASTE0("Sum_", ssVarYTITLE_), rasBasePASTE0("Mean_", ssVarYTITLE_)
      );
      vssColsSTATS_  <- rasBaseC(
        "ModeValue", "ModeFreq", "ModePerc", "Median", "StdErr", "StdDev", "ConfInts"
      );
      vssColsALL_    <- rasBaseC(vssColsCOUNTS_, vssColsSTATS_);

      dfStatsOUT_ <- dfGROUPS_;   # <- Keeps the grouping columns & their original R data types !!!
      dfStatsOUT_[["n"]] <- rasBaseREP(NA_integer_, siNGROUPS_);
      for (ssVarCOL_ in vssColsALL_[-1L]) {
        dfStatsOUT_[[ssVarCOL_]] <- rasBaseREP(NA_real_, siNGROUPS_);
      }
      dfStatsOUT_[["DescFlag"]] <- rasBaseREP("", siNGROUPS_);   # <- Diagnostics indicator !!!

      ####   5.3.6 - Calculate the descriptive statistics for every grouping level !!!
      for (siRow_ in rasBaseSEQLEN(siNGROUPS_)) {

        ###  Extract only the data that matches this <grouping> combination !!!
        vbiKEEP_ <- rasBaseREP(TRUE, rasBaseNROW(dfIN_));
        for (ssVarGROUP_ in vsGroupVars_) {
          vbiKEEP_ <- vbiKEEP_ & rcf_is.group.row(
            voCol = dfIN_[[ssVarGROUP_]], voVal = dfGROUPS_[[ssVarGROUP_]][siRow_]
          );
        }
        dfSUBSET_ <- dfIN_[vbiKEEP_, , drop = FALSE];

        ###  Post the <current> grouping level index to the R console (legacy debug trace) !!!
        vssLevels_ <- rasBaseREP("", rasBaseLENGTH(vsGroupVars_));
        for (siIdxVAR_ in rasBaseSEQLEN(rasBaseLENGTH(vsGroupVars_))) {
          vssLevels_[siIdxVAR_] <- rasBasePASTE0(
            "Grp ", siIdxVAR_, " = '", rasBaseAsCHARACTER(dfGROUPS_[siRow_, siIdxVAR_]), "'"
          );
        }
        if (sbVerbose_) {
          rasBasePRINT(
            rasBasePASTE0(
              " -> Index: ", rasBasePASTE0(vssLevels_, collapse = "  |  "), "."
            )
          );
        }

        ###  Calculate the <descriptive statistics> of this grouping combination !!!
        coSTATS_ <- rcf_calc.desc.stats(
          dfData = dfSUBSET_, ssVarY = ssVarY_,
          snConfInt = sdConfInt_, siDeciPlaces = siDeciPlaces_
        );

        ###  Compile EVERY diagnostic raised for this group (joined with "; " into `DescFlag`) !!!
        siN_       <- rasBaseNROW(dfSUBSET_);
        sbHasDATA_ <- rasBaseANY(!rasBaseIsNA(dfSUBSET_[[ssVarY_]]));
        vssFLAGS_  <- rasBaseC(coSTATS_[["MODE_FLAG"]]);
        if (siN_ == 1L) {
          vssFLAGS_ <- rasBaseC(vssFLAGS_, "LOW (n = 1): SD/SE/CI undefined");
        } else if (siN_ == 2L) {
          vssFLAGS_ <- rasBaseC(vssFLAGS_, "LOW (n = 2): very wide CI");
        }
        if (!sbHasDATA_) {   # <- A group with no usable response value overrides all others !!!
          vssFLAGS_ <- "NO DATA (response all NA)";
        }
        vssFLAGS_ <- vssFLAGS_[vssFLAGS_ != ""];          # <- Drop the <no issue> placeholder !!!
        ssFlag_   <- rasBasePASTE0(vssFLAGS_, collapse = "; ");

        ###  Populate the <pre-allocated> output data frame columns !!!
        dfStatsOUT_[siRow_, "n"]                <- siN_;
        dfStatsOUT_[siRow_, "Min"]              <- coSTATS_[["MIN"]];
        dfStatsOUT_[siRow_, "Max"]              <- coSTATS_[["MAX"]];
        dfStatsOUT_[siRow_, "Range"]            <- coSTATS_[["RANGE"]];
        dfStatsOUT_[siRow_, vssColsCOUNTS_[5L]] <- coSTATS_[["SUM"]];
        dfStatsOUT_[siRow_, vssColsCOUNTS_[6L]] <- coSTATS_[["MEAN"]];
        dfStatsOUT_[siRow_, "ModeValue"]        <- coSTATS_[["MODEVALUE"]];
        dfStatsOUT_[siRow_, "ModeFreq"]         <- coSTATS_[["MODEFREQ"]];
        dfStatsOUT_[siRow_, "ModePerc"]         <- coSTATS_[["MODEPERC"]];
        dfStatsOUT_[siRow_, "Median"]           <- coSTATS_[["MEDIAN"]];
        dfStatsOUT_[siRow_, "StdErr"]           <- coSTATS_[["STDERR"]];
        dfStatsOUT_[siRow_, "StdDev"]           <- coSTATS_[["STDEV"]];
        dfStatsOUT_[siRow_, "ConfInts"]         <- coSTATS_[["CONFINT"]];
        dfStatsOUT_[siRow_, "DescFlag"]         <- ssFlag_;

      }

      ####   5.3.7 - Post the <completed> results note !!!
      siFLAGGED_ <- rasBaseSUM(dfStatsOUT_[["DescFlag"]] != "");
      rasSeafoPostNOTE(
        siCallCELN = rasSeafoGetCELN(
          ssFuncName = RCT_TAG_FUNC_ID_121_, sbRunByForce = TRUE,
          sbUseAlias = TRUE, ssAliasValue = "rasSeafoGetCELN\\(", siCallIndex = 10L
        ), sbShowTail = FALSE, sbPostAlways = TRUE, ssHead = RCT_TAG_FUNC_ID_SHORT_,
        ssBody = rasBasePASTE0(
          "COMPLETED: ", rasBaseNROW(dfStatsOUT_), " row(s) x ",
          rasBaseNCOL(dfStatsOUT_), " column(s) | ", rasBaseLENGTH(vsGroupVars_),
          " grouping variable(s) | confidence level = ", sdConfInt_ * 100,
          "% | flagged rows = ", siFLAGGED_
        ), ...
      );

    }



    ### Run Function Self-ID (EXIT) Notification here !!!
    RCT_RUNTIME_FUNC_STOP_ <- base::Sys.time();                  # <- Capture <active> DateTime !!!
    rasSeafoPostFSID(
      ssFuncSelfID = RCT_TAG_FUNC_ID_LONG_,  siFuncMode01L = 0L,
      siStartCELN = RCT_INT_CELN_START_, siStopCELN = RCT_INT_CELN_STOP_,
      sbRunSelfID = coDotsArgs_[[SEAFO::RENV_FSID$F_ARGS_BOOL_RUN_SELF_ID]],
      csTimeStart = RCT_RUNTIME_FUNC_START_, csTimeStop = RCT_RUNTIME_FUNC_STOP_
    );



    ####   5.4 - Return Result to Function Call   ####
    if (sbExitOnError_) {
      rasBaseRETURN(rasBaseINVISIBLE(NULL));          # <- Exit run-time gracefully (no result) !!!
    } else {
      rasBaseRETURN(dfStatsOUT_);                     # <- Hand-over the <stats> data frame !!!
    }

  });

}


