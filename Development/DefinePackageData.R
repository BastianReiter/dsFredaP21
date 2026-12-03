
library(dplyr)
library(readxl)
library(stringr)
library(usethis)


#===============================================================================
# Read in FREDA Module data from xlsx-file
#===============================================================================

FREDAModule.P21 <- Freda::MakeFREDAModule(ExcelFilePath = file.path(".", "Development", "FREDAModule_P21.xlsx"))

usethis::use_data(FREDAModule.P21, overwrite = TRUE)


#===============================================================================
# Add EligibleValueSets for EDS tables
#===============================================================================

# Extract table and feature names from EDS tables
Meta.EDS <- EDS %>%
              imap(\(Table, tablename) tibble(TableName = tablename,
                                              FeatureName = names(Table))) %>%
              list_rbind()

# Get eligible values and labels from RDS features
RDSValues <- Meta.Values %>%
                  select(FeatureName.Refined,
                         ScaleLevel,
                         Value.Refined,
                         Label.Refined) %>%
                  rename(c("FeatureName" = "FeatureName.Refined",
                           "Value" = "Value.Refined",
                           "Label" = "Label.Refined")) %>%
                  mutate(HasEligibleValueSet = TRUE,
                         FeatureIsFromRDS = TRUE)

# Attach eligible values and labels to EDS features
Meta.EDS <- Meta.EDS %>%
                left_join(RDSValues,
                          by = join_by(FeatureName),
                          relationship = "many-to-many") %>%
                distinct()

# Save data in .rda-file and make it part of package
usethis::use_data(Meta.EDS, overwrite = TRUE)



#===============================================================================
# Resource data from TinkerLab
#===============================================================================

Res.CancerGrouping <- TinkerLab::Res.CancerGrouping
use_data(Res.CancerGrouping, overwrite = TRUE)

Res.CancerSurgery <- TinkerLab::Res.CancerSurgery
use_data(Res.CancerSurgery, overwrite = TRUE)

Res.HIVCoding.Diseases <- TinkerLab::Res.HIVCoding.Diseases
use_data(Res.HIVCoding.Diseases, overwrite = TRUE)

Res.HIVCoding.Status <- TinkerLab::Res.HIVCoding.Status
use_data(Res.HIVCoding.Status, overwrite = TRUE)

Res.OPSCodes <- TinkerLab::Res.OPSCodes
use_data(Res.OPSCodes, overwrite = TRUE)

Res.P21.AdmissionCauses <- TinkerLab::Res.P21.AdmissionCauses
use_data(Res.P21.AdmissionCauses, overwrite = TRUE)

Res.P21.DischargeReasons <- TinkerLab::Res.P21.DischargeReasons
use_data(Res.P21.DischargeReasons, overwrite = TRUE)

Res.P21.Departments <- TinkerLab::Res.P21.Departments
use_data(Res.P21.Departments, overwrite = TRUE)



#===============================================================================
# Resource data from external package 'ICD10gm'
#===============================================================================

Res.ICD10Codes <- ICD10gm::icd_meta_codes %>%
                      select(year,
                             icd_code,
                             label) %>%
                      rename(c(ICD10Version = "year",
                               ICD10Code = "icd_code",
                               Diagnosis = "label")) %>%
                      mutate(ICD10Version = as.character(ICD10Version),
                             ICD10Code = str_remove_all(ICD10Code, "\\.-"))

use_data(Res.ICD10Codes, overwrite = TRUE)



#===============================================================================
# Privacy Settings
#===============================================================================

Set.Privacy <- list(Profile = "loose",     # Optional: 'strict', 'loose'
                    NThreshold = 5)

# Save data in .rda-file and make it part of package
use_data(Set.Privacy, overwrite = TRUE)


