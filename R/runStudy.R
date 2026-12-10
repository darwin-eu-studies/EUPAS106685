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


#' Main method to run the study
#'
#' @param cdm A cdm reference created with `CDMConnector::cdm_from_con()`
#' @param outputDir The directory where the results will be saved
#' @param runPatientCharacterisation Should the large scale characterization analysis be executed? TRUE or FALSE 
#' @param runDuration Should the antidepressant duration analysis be executed? TRUE or FALSE 
#' @param runTreatmentInitiation Should the antidepressant initiation after MDD analysis be executed? TRUE or FALSE 
#' @param runTreatmentSwitch Should the treatment switch after first treatement analysis be executed? TRUE or FALSE 
#' @param runPsycholeptics Should the psycholeptics after first treatement analysis be executed? TRUE or FALSE 
#' @param minCellCount minimum cell count to be reported in results
#'
#' @return No return value. This function writes results files to disk
#' @export
runStudy <- function(cdm,
                     outputDir,
                     runPatientCharacterisation = FALSE,
                     runTreatmentInitiation = FALSE,
                     runTreatmentSwitch = FALSE,
                     runDuration = FALSE,
                     runPsycholeptics = FALSE,
                     minCellCount = 5) {
  
  tryCatch({
    
    checkmate::assertClass(cdm, "cdm_reference")
    dbName <- snakecase::to_snake_case(CDMConnector::cdmName(cdm))
    
    fs::dir_create(outputDir)
    checkmate::assertDirectoryExists(outputDir)
    log_file <- file.path(outputDir, glue::glue("log_{dbName}.txt"))
    logger <- log4r::logger(threshold = "INFO", appenders = list(log4r::console_appender(), log4r::file_appender(log_file)))
    log4r::info(logger, "Start MDD study...")
    log4r::info(logger, .systemInfo())
    
    con <- CDMConnector::cdmCon(cdm)
    checkmate::assertTRUE(DBI::dbIsValid(con))
    
    checkmate::assertCharacter(outputDir, len = 1, any.missing = FALSE)
    checkmate::assertLogical(runPatientCharacterisation, len = 1, any.missing = FALSE)
    checkmate::assertLogical(runTreatmentInitiation, len = 1, any.missing = FALSE)
    checkmate::assertLogical(runTreatmentSwitch, len = 1, any.missing = FALSE)
    checkmate::assertLogical(runDuration, len = 1, any.missing = FALSE)
    checkmate::assertIntegerish(minCellCount, lower = 0, upper = 1e6)

    # Write cdm metadata
    readr::write_csv(x = CDMConnector::snapshot(cdm), file = file.path(outputDir, "dbinfo.csv"))
    
    # Special Handling of drug table for SIDIAP ----
    if (cdmName(cdm) == "SIDIAP") {
      log4r::info(logger,"Filter drug exposure table in SIDIAP keeping only prescriptions")
      cdm$drug_exposure <- cdm$drug_exposure %>%
        dplyr::filter(drug_type_concept_id == 32839)
    }

    # Run Duration ----
    # Duration and quantity of first ssri, nsri, other AD after an MDD diagnosis
    if (runDuration) {
     log4r::info(logger, "Running drug characterisation analysis")

     durationResult <- runTreatmentDuration(
       cdm = cdm,
       logger = logger,
       minCellCount = minCellCount)
     
     
      if (!is.null(durationResult)) {
        log4r::info(logger, "Saving antidepressant duration and quantity results")
        readr::write_csv(durationResult, file.path(outputDir,  "drug_characterisation.csv"))
      } else {
       log4r::info(logger, "No antidepressant duration and quantity results")
      }
    }
    
    # Run Treatment Initiation ----
    # Number and percent of persons starting an ssri, nsri, other_ad within 4,6,8,12,24 
    # weeks of first MDD diagnosis stratified by age and sex.
    if (runTreatmentInitiation) {
      
      log4r::info(logger, "Running drug treatment initiation analysis")
      
      treatmentInitiationResult <- runTreatmentInitiation(
        cdm = cdm,
        logger = logger,
        minCellCount = minCellCount)
      
      if (!is.null(treatmentInitiationResult)) {
        log4r::info(logger, "Saving AD treatment initiation results")
        readr::write_csv(treatmentInitiationResult, file.path(outputDir,  "treatment_initiation.csv"))
        
        formattedTreatmentInitiationResult <- formatTreatmentInitiationResults(treatmentInitiationResult)
        readr::write_csv(formattedTreatmentInitiationResult, file.path(outputDir,  "treatment_initiation_wide_format.csv"))
      } else {
        log4r::info(logger, "No AD treatment initiation results to save")
      }
    }
    
    # Run Large Scale Characterization ----
    if (runTreatmentSwitch) {
      log4r::info(logger, "Running treatment switch and psycholeptics analysis")
      treatmentSwitchResult <- runTreatmentSwitch(cdm = cdm,
                                                  logger = logger,
                                                  minCellCount = minCellCount)
      
      if (!is.null(treatmentSwitchResult)) {
        log4r::info(logger, "Saving treatment switch results")
        readr::write_csv(treatmentSwitchResult, file.path(outputDir,  "treatment_switch.csv"))
        
        adSwitchResultWide <- formatTreatmentSwitchResults(treatmentSwitchResult, psycholeptics = FALSE)
        readr::write_csv(adSwitchResultWide, file.path(outputDir,  "ad_switch_wide_format.csv"))
        
        pscholepticSwitchResultWide <- formatTreatmentSwitchResults(treatmentSwitchResult, psycholeptics = TRUE)
        readr::write_csv(pscholepticSwitchResultWide, file.path(outputDir,  "psycholeptic_switch_wide_format.csv"))
        
      } else {
        log4r::info(logger, "No large treatment switch results to save")
      }
    }
    
    # Run Large Scale Characterization ----
    if (runPatientCharacterisation) {
      
      log4r::info(logger, "Running patient characterisation analysis")
      patientCharacterisationResult <- runPatientCharacterisation(cdm = cdm,
                                                                  logger = logger,
                                                                  minCellCount = minCellCount)
      
      if (!is.null(patientCharacterisationResult)) {
        log4r::info(logger, "Saving patient characterisation results")
        readr::write_csv(patientCharacterisationResult, file.path(outputDir,  "patient_characterisation.csv"))
      } else {
        log4r::info(logger, "No large scale patient characterisation results to save")
      }
    }
      
    # create a zip file of results
    log4r::info(logger, "Create zip file")
    
    withr::with_dir(outputDir, {
      zip::zip(zipfile = glue::glue("Results_{dbName}_P2C1008DUSMDD_{format(Sys.Date(), format='%Y%m%d')}.zip"), files = list.files())
    })
   
    log4r::info(logger, "Study complete")
   
  }, error = function(e) {
    log4r::error(logger, e)
  }, finally = {
    DBI::dbDisconnect(conn, shutdown = TRUE)
  })
}
