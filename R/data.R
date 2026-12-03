
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# --- DOCUMENTATION of Package Data ---
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# FREDAModule.P21.rda
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' The FREDA Module for P21 data
#'
#' @format ## `FREDAModule.P21`
#' @return The structure of FREDA Modules is described in \code{\link{Freda::FREDAModule.Template}}.
#' @author Bastian Reiter
"FREDAModule.P21"



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Meta.EDS.rda
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' Meta data: Table names, feature names and eligible values in EnrichedDataSet (EDS)
#'
#' A \code{tibble} containing meta data
#'
#' @format ## `Meta.EDS`
#' \code{tibble}
#' \describe{
#'   \item{TableName}{Table name}
#'   \item{FeatureName}{Feature name}
#'   \item{ScaleLevel}{Scale level of feature}
#'   \item{Value}{Eligible value}
#'   \item{Label}{Label for values}
#'   \item{HasEligibleValueSet}{logical}
#'   \item{FeatureIsFromCDS}{logical}
#' }
#' @author Bastian Reiter
"Meta.EDS"



#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Set.Privacy.rda
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

#' Privacy settings for FredaP21
#'
#' A \code{list} containing settings concerning data privacy and disclosure mitigation
#'
#' @format ## `Set.Privacy`
#' \code{list}
#' \describe{
#'    \item{Profile}{Can be 'strict' or 'loose'}
#'    \item{NThreshold}{The minimum sample size required for transmission of aggregated data to client}
#' }
"Set.Privacy"
