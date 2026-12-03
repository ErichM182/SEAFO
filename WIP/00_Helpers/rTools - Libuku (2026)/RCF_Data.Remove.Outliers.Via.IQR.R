"rcf_data.remove.outliers.via.iqr" <- function(
  dfIN=rdfCPTs_SWO_SO_v02_, ssVarY="SWOkg", ssVarGRP="YEAR", snBotIQR=0.25, snTopIQR=0.75, sbUseBothIQRs=F
) {
  
  dfCleanViaIQR_ <- NULL;
  vsGrpVar_ <- base::unique(
    dfIN[[ssVarGRP]]
    ## rdfCPTs_SWO_SO_v02_$YEAR
  )
  for (anyGrp in vsGrpVar_) {
    
    ### base::print(
    ###   base::paste0(" -> Selected '", vsGrpVar_, "' level == '", anyGrp, "' !!!")
    ### )
    
    ## Extract only <active> YEar observations ...
    dfYearSWO_ <- base::subset(x = dfIN, dfIN[[ssVarGRP]] == anyGrp);
    
    ### base::print(
    ###   base::paste0(" -> Selected DATA obs. count == '", base::nrow(dfYearSWO_), "' !!!")
    ### )
    
    ## Find IQR ...
    ssIQR_ <- stats::IQR(dfYearSWO_[[ssVarY]]);   # <- Number of obs within the Inter-Quantile Range !!!
    dfQuantiles_ <- stats::quantile(
      x = dfYearSWO_[[ssVarY]], probs = c(snBotIQR, snTopIQR), na.rm = FALSE
    );
    
    
    ## Calculate Upper Limit for Outliers ...
    limUpper_ <- dfQuantiles_[2] + 1.5 * ssIQR_;   # Upper Range  
    limLower_ <- dfQuantiles_[1] - 1.5 * ssIQR_;   # Lower Range
    
    ### base::print(
    ###   base::paste0(" -> ", ssVarGRP, " Upper IQR Limit for Level '", anyGrp, "' is '", limUpper_, "' !!!")
    ### )
    ### base::print(
    ###   base::paste0(" -> ", ssVarGRP, " Lower IQR Limit for Level '", anyGrp, "' is '", limLower_, "' !!!")
    ### )
    
    ### base::print(dfYearSWO_$YEAR)
    
    # Filter on conditional IQR limit application ...
    if (sbUseBothIQRs) {   # <- TRUE - so use both the UPPER and LOWER IQR Limits / levels to filter data ...
      dfDataCLEAN_ <- base::subset(x = dfYearSWO_, dfYearSWO_[[ssVarY]] <= limUpper_);
      dfDataCLEAN_ <- base::subset(x = dfDataCLEAN_, dfYearSWO_[[ssVarY]] >= limLower_);
    } else {   # <- FALSE - so use ONLY the UPPER IQR Limit / level to filter data ...
      dfDataCLEAN_ <- base::subset(x = dfYearSWO_, dfYearSWO_[[ssVarY]] <= limUpper_);
    }
    ### dfDataCLEAN_ <- dfYearSWO_ |>
    ###   dplyr::filter(
    ###     ssVarY <= limUpper_
    ###   );
    
    snRowsORIG_ <- base::nrow(dfYearSWO_);
    snRowsCLEAN_ <- base::nrow(dfDataCLEAN_);
    snRwosDELTA_ <- snRowsORIG_ - snRowsCLEAN_
    base::print(
      base::cat(
        base::paste0(
          " -> For ", anyGrp, " | Outliers <obs> removed (n): ", snRwosDELTA_, " !!!",
          " -> For ", anyGrp, " | Outliers <obs> removed (%): ", 
          base::round((snRwosDELTA_ / snRowsORIG_) * 100, 2), "% of ",  snRowsORIG_, " obs !!!",
          " "
        )
      )
    );
    dfCleanViaIQR_ <- base::rbind(dfCleanViaIQR_, dfDataCLEAN_);
  }
  base::return(dfCleanViaIQR_)
}