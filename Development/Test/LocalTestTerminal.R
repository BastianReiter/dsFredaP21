

library(dsFreda)
library(dsFredaClient)
library(dplyr)


#===============================================================================
# Load P21 data as Source data set
#===============================================================================

P21.SourceDataSet <- readRDS("../Data/P21/SourceDataSet.rds")
#SourceDataSetProc <- readRDS(file = "./Development/Data/RealData/SourceDataSet_PreProcessed.rds")


SDSPreparation <- dsFreda::PrepareSourceDataDS(SourceDataSetName.S = "P21.SourceDataSet",
                                               FREDAModulePointer.S = "dsFredaP21::FREDAModule.P21",
                                               FeatureNames.Dictionary.S = list(Department = c(FAB = "Fachabteilung")),
                                               FeatureNames.FuzzyStringMatching.Run.S = TRUE,
                                               RecodeFeatureNames.S = TRUE,
                                               Conversion.IntoDate.S = .encode_tidy_eval("list('.All' = c('%Y%m%d', '%Y-%m-%d'))", .get_encode_dictionary()),
                                               Conversion.IntoPOSIXct.S = .encode_tidy_eval("list('.All' = c('%Y%m%d%H%M'))", .get_encode_dictionary()))
                                               #Conversion.DateIntoPOSIXct.S = list(".All" = "c('%Y%m%d%H%M', '%Y%m%d', '%Y-%m-%d')") %>% map(\(x) .encode_tidy_eval(x, .get_encode_dictionary())))

P21.SourceDataSet <- SDSPreparation$SourceDataSet


#===============================================================================
# Check Tables for existence and completeness
#===============================================================================

SDSTableCheck <- dsFreda::GetDataSetCheckDS(DataSetName.S = "P21.SourceDataSet",
                                            FREDAModulePointer.S = "dsFredaP21::FREDAModule.P21",
                                            Stage.S = "Source")


#===============================================================================
# OPTIONAL: Draw sample from Source Data Set
#===============================================================================

# P21.SourceDataSet <- P21.DrawSampleDS(SourceDataSetName.S = "P21.SourceDataSet",
#                                       SampleSize.S = 5000)


#===============================================================================
# Refine data
#===============================================================================

RefinementOutput <- dsFreda::RefineDataDS(SourceDataSetName.S = "P21.SourceDataSet",
                                          FREDAModulePointer.S = "dsFredaP21::FREDAModule.P21")

P21.RefinedDataSet <- RefinementOutput$DataSet

RDSTableCheck <- GetDataSetCheckDS(DataSetName.S = "P21.RefinedDataSet",
                                   FREDAModulePointer.S = "dsFredaP21::FREDAModule.P21",
                                   Stage.S = "Refined")


#===============================================================================
# Enrich data
#===============================================================================

# Only Comorbidity assessment
#-------------------------------------------------------------------------------

Comorb <- P21.AssessComorbidityDS(DiagnosisData.S = "P21.RefinedDataSet$DiagnosisICD",
                                  DiagnosticCodeFeature.S = "ICD10Code",
                                  IDFeature.S = "CaseID",
                                  IgnoredCategories.S = c("canc", "metacanc"))


# Further Enrichment
#-------------------------------------------------------------------------------

EnrichmentOutput <- P21.EnrichDataDS(RefinedDataSetName.S = "P21.RefinedDataSet")

EDS <- EnrichmentOutput$EnrichedDataSet

EDSTableCheck <- GetDataSetCheckDS(DataSetName.S = "EDS",
                                   FREDAModulePointer.S = "dsFredaP21::FREDAModule.P21",
                                   Stage.S = "Enriched")

# saveRDS(EDS, file = "P21_TestEDS.rds")
#
# encryptr::genkeys()
#
# encryptr::encrypt_file(.path = "P21_TestEDS.rds",
#                        crypt_file_name = "P21_TestEDS.rds.encryptr.bin",
#                        public_key_path = "id_rsa.pub")
#
# encryptr::decrypt_file(.path = "P21_TestEDS.rds.encryptr.bin",
#                        file_name = "P21_TestEDS.rds",
#                        private_key_path = "id_rsa")












