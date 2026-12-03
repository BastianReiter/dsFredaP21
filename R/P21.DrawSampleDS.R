
#' P21.DrawSampleDS
#'
#' Draws a sample (subset) from Source Data Set
#'
#' Server-side ASSIGN method
#'
#' @param SourceDataSetName.S \code{string} - Name of Source Data Set object (list) on server - Default: 'P21.SourceDataSet'
#' @param SampleSize.S \code{count} - Number of patients in sample
#'
#' @return A \code{list} containing a subset of Source Data Set
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
P21.DrawSampleDS <- function(SourceDataSetName.S = "P21.SourceDataSet",
                             SampleSize.S = 100)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- Argument Validation ---
  assert_that(is.string(SourceDataSetName.S),
              is.count(SampleSize.S))

#-------------------------------------------------------------------------------

  # Evaluate input argument
  SourceDataSet <- eval(parse(text = SourceDataSetName.S), envir = parent.frame())

#-------------------------------------------------------------------------------

  # Get all available PatientIDs
  AllPatientIDs <- unique(SourceDataSet$Case$PatientID)
  AvailableNumberPatients <- length(unique(AllPatientIDs))

  # Reduce SampleSize if necessary
  if (SampleSize.S > AvailableNumberPatients) { SampleSize.S <- AvailableNumberPatients }

  # Get a random sample of PatientIDs
  SamplePatientIDs <- sample(AllPatientIDs,
                             size = SampleSize.S)

  # Get the corresponding CaseIDs
  SampleCaseIDs <- SourceDataSet$Case %>%
                        filter(PatientID %in% SamplePatientIDs) %>%
                        pull(CaseID) %>%
                        unique()

  # Subset SDS tables with sampled PatientIDs
  SourceDataSetSample <- SourceDataSet %>%
                            imap(function(Table, tablename)
                                 {
                                    if (length(Table) > 0 && nrow(Table) > 0)
                                    {
                                        return(Table %>% filter(CaseID %in% SampleCaseIDs))
                                    }
                                    else { return(NULL) }
                                 })

#-------------------------------------------------------------------------------
  return(SourceDataSetSample)
}
