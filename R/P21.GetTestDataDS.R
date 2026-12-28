
#' P21.GetTestDataDS
#'
#' Get randomized test data from servers (only possible in 'developer' mode).
#'
#' Server-side AGGREGATE method
#'
#' @param DataSetName.S \code{string} - Name of a \code{list} of \code{data.frames} representing a data set
#' @param TableName.S \code{string} - Name of a specific \code{data.frame}
#'
#' @return A
#'
#' @export
#'
#' @author Bastian Reiter
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
P21.GetTestDataDS <- function(DataSetName.S = NA_character_,
                              TableName.S = NA_character_,
                              SampleSize.S,
                              Shuffle.S = TRUE)
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
{
  # --- For Testing Purposes ---
  # DataSetName.S <- "P21.SourceDataSet"
  # TableName.S <- NA_character_
  # SampleSize.S <- 50
  # Shuffle.S <- FALSE

  # --- Argument Validation ---
  assert_that(is.string(DataSetName.S),
              is.string(TableName.S),
              is.count(SampleSize.S),
              is.flag(Shuffle.S))

#-------------------------------------------------------------------------------

  # Get fixed Freda privacy settings
  PrivacyProfile <- dsFreda::Set.PrivacyProfile.Chosen
  PrivacySettings <- dsFreda::Set.PrivacyProfiles[[PrivacyProfile]]

  # Get local object: Parse expression and evaluate
  DataSet <- eval(parse(text = DataSetName.S), envir = parent.frame())

#-------------------------------------------------------------------------------

  AllCaseIDs <- DataSet$Case$CaseID
  AvailableNumberCases <- length(unique(AllCaseIDs))

  # Reduce SampleSize.S if necessary
  if (SampleSize.S > AvailableNumberCases) { SampleSize.S <- AvailableNumberCases }

  # Get a random sample of CaseIDs
  SampleIDs <- sample(AllCaseIDs,
                      size = SampleSize.S)

  # Subset SDS tables with sampled CaseIDs
  DataSetSample <- DataSet %>%
                        imap(function(Table, tablename)
                             {
                                if (length(Table) > 0 && nrow(Table) > 0)
                                {
                                    if (Shuffle.S == TRUE)
                                    {
                                        # Randomly shuffle all column vectors
                                        Table <- Table %>% mutate(across(everything(), ~ sample(.x)))
                                    }

                                    return(filter(Table, Table$CaseID %in% SampleIDs))
                                }
                                else { return(NULL) }
                             })

#-------------------------------------------------------------------------------

  if (PrivacyProfile == "Development")
  {
      return(DataSetSample)
  } else {
      return(NULL)
  }
}
