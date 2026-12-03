

#==============================================================================#
#------------------------------------------------------------------------------#
#   INPUT DATA Frankfurt: LOADING and HARMONIZATION                            #
#------------------------------------------------------------------------------#
#==============================================================================#


library(dplyr)
library(readr)
library(stringr)


# Source:
# ~~~~~~~
#     Datenintegrationszentrum Universitätsklinikum Frankfurt

# Export Method:
# ~~~~~~~~~~~~~~
#     SQL-Query --> CSV-Export


SDS.Case <- read.csv(file = "./Development/Data/RealData/Data_Fall.csv",
                     colClasses = "character",
                     check.names = FALSE) %>%
                mutate(Aufnahmedatum = as.Date(as.POSIXct(Aufnahmedatum, format = "%Y%m%d%H%M")),
                       Entlassungsdatum = as.Date(as.POSIXct(Entlassungsdatum, format = "%Y%m%d%H%M")),
                       Entlassungsgrund = str_sub(Entlassungsgrund, start = 1, end = 2))

SDS.Department <- read.csv(file = "./Development/Data/RealData/FAB.csv",
                           colClasses = "character",
                           check.names = FALSE) %>%
                      mutate(ID = 1:n(), .before = 1) %>%
                      mutate("FAB-Aufnahmedatum" = as.Date(as.POSIXct(.data[["FAB-Aufnahmedatum"]], format = "%Y%m%d%H%M")),
                             "FAB-Entlassungsdatum" = as.Date(as.POSIXct(.data[["FAB-Entlassungsdatum"]], format = "%Y%m%d%H%M")))

# Test <- SDS.Department %>%
#             mutate("FAB-Aufnahmedatum" = lubridate::parse_date_time(.data[["FAB-Aufnahmedatum"]], orders = c('YmdHM')))


SDS.DiagnosisICD <- read.csv(file = "./Development/Data/RealData/Data_ICD.csv",
                             colClasses = "character",
                             check.names = FALSE) %>%
                        mutate(ID = 1:n(), .before = 1)

SDS.Procedure <-  read.csv(file = "./Development/Data/RealData/Data_OPS.csv",
                           colClasses = "character",
                           check.names = FALSE) %>%
                      mutate(ID = 1:n(), .before = 1) %>%
                      mutate("OPS-Datum" = as.Date(as.POSIXct(.data[["OPS-Datum"]], format = "%Y%m%d%H%M")))


SourceDataSet <- list(Case = SDS.Case,
                   Department = SDS.Department,
                   DiagnosisICD = SDS.DiagnosisICD,
                   Procedure = SDS.Procedure)

#saveRDS(SourceDataSet, file = "./Development/Data/RealData/SourceDataSet.rds")
saveRDS(SourceDataSet, file = "./Development/Data/RealData/SourceDataSet.rds")


