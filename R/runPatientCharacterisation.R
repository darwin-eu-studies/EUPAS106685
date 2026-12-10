# Copyright 2026 European Medicines Agency
#
# This software is developed by the DARWIN EU Coordination Centre
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.
#
# This study code contains unmodified open-source dependencies.


#' Get the patient characteristics.
#'
#' @param cdm cdm connector reference created with `CDMConnector::cdm_from_con()`
#' @param logger logger object
#' @param minCellCount minimum cell count to report in results
#'
#' @return a list of the updated cdm object and the patient characteristics
#'
#' @export
runPatientCharacterisation <- function(cdm, 
                                       logger = log4r::logger(), 
                                       minCellCount = 0) {
  
  checkmate::assert_class(cdm, "cdm_reference")
  checkmate::assert_class(logger, "logger")
  checkmate::assert_integerish(minCellCount, lower = 0, any.missing = FALSE)
  
  targetTableName <- "mdd_large_char"
  
  log4r::info(logger, "Creating the MDD cohort for large scale characterization cohorts")
  mddCohortSet <- CDMConnector::readCohortSet(system.file("cohorts", "first_mdd_dx", package = "P2C1008DUSMDD", mustWork = TRUE))
  stopifnot(nrow(mddCohortSet) == 1)
  
  cdm <- CDMConnector::generateCohortSet(cdm = cdm,
                                         cohortSet = mddCohortSet,
                                         name = targetTableName,
                                         overwrite = TRUE)
  
  log4r::info(logger, "Getting patient characteristics")

  cdm[[targetTableName]] <- cdm[[targetTableName]] %>%
    PatientProfiles::addAge(
      ageGroup = list(c(12, 17),
                      c(18, 44),
                      c(45, 64),
                      c(65, 150)),
      ageDefaultMonth = 1,
      ageDefaultDay = 1,
      ageImposeMonth = TRUE,
      ageImposeDay = TRUE) %>%
    PatientProfiles::addSex() %>%
    dplyr::filter(age >= 12) %>% 
    CDMConnector::computeQuery()

  log4r::info(logger, "Running drug characterisation")
  suppressWarnings({
    drugResult <- cdm[[targetTableName]] %>%
      PatientProfiles::summariseLargeScaleCharacteristics(cdm = cdm,
                                                          strata = list("sex", "age_group"),
                                                          window = list(c(-Inf,-1),c(-365, -31), c(-31, -1)),
                                                          eventInWindow = "drug_exposure",
                                                          minCellCount = minCellCount)
  })
  
  log4r::info(logger, "Running condition characterisation")
  suppressWarnings({
    conditionResult <- cdm[[targetTableName]] %>%
      PatientProfiles::summariseLargeScaleCharacteristics(cdm = cdm,
                                                          strata = list("sex", "age_group"),
                                                          window = list(c(-Inf,-1),c(-365, -31), c(-31, -1)),
                                                          eventInWindow = "condition_occurrence",
                                                          minCellCount = minCellCount)
  })
  
  result <- dplyr::bind_rows(drugResult, conditionResult) %>% 
    dplyr::mutate(cdm_name = CDMConnector::cdmName(cdm)) %>% 
    dplyr::select("cdm_name", dplyr::everything())
  
  return(result)
}
