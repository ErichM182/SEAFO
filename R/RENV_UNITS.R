#? ### ### ### ### ### ### ###
#' @title The "SEAFO" List of Useful SI Units
#' @name RENV_UNITS
#' @family SEAFO CONSTANTS
#'
#'
#' @description
#' A collection of useful SI UNITS that are utilized throughout the "MFMR Suite of R Packages"
#' (i.e. "SEAFO"). This Environment-LOCKED R List standardizes and improves the use of key
#' values required by multiple "SEAFO" functions.
#'
#'
#' @returns
#' This R Object returns an R Environment-Locked List of CONSTANTS (encapsulating character,
#' numeric and other R Objects <values>) used extensively throughout the "SEAFO" R Project.
#'
#'
#' @examples
#' ### Install the required R Library ...
#' require(SEAFO)   # <- Loads the "SEAFO" library (if already installed locally) !!!
#'
#' ### ... then easily use as follows ...
#' RENV_UNITS$METRIC_TONNE   # -> Returns "nm" as a character value.
#'
#' ### ... or use with the direct-access R operator "::" from anywhere ...
#' SEAFO::RENV_UNITS$METRIC_TONNE   # -> Returns "nm" as a character value.
#'
#'
#' @export
#? ### ### ###
"RENV_UNITS" <- {   # <- MUST BE LIKE THIS ... DO NOT use `function(){}` !!!

  # -> Define a static list of "ANSI" Text Formats !!!
  envList_ <- base::list2env(
    base::list(
      ###   Weight - SI Units   ###
      MILLIGRAM    = "mg",
      GRAM         = "g",
      KILOGRAM     = "kg",
      TONNE        = "t",
      KILOTONNE    = "kt",
      METRIC_TONNE = "mt",

      ###   Length - SI Units   ###
      MILLIMETER    = "mm",
      CENTIMETER    = "cm",
      METER         = "m",
      KILOMETER     = "km",
      NAUTICAL_MILE = "nm",

      ###   Fishing Gear - Units   ###
      FG_TYPE_POT  = "pot",
      FG_TYPE_HOOK = "hook"
    )
  );

  # Set R Environment Bindings = TRUE makes the bindings immutable ...
  base::lockEnvironment(envList_, bindings = TRUE);

  # Return (export) the env-locked list ...
  envList_;   # <- MUST BE LIKE THIS -> DO NOT use `base::return(envList_)` !!!

}
