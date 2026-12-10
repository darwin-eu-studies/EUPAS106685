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


#' Run the analysis of initial treatment duration 
#' 
#' This analysis looks at duration and quantity of antidepressants after the first
#' MDD diagnosis. The main cohorts are created using Capr code in the extras folder
#' of this R package. Index dates are on initiation of an antidepressant with a 
#' the requirement of a prior MDD diagnosis.
#'
#' @param cdm cdm connector object
#' @param logger logger object
#' @param minCellCount minimum cell count
#' 
#' @export
#' 
#' @return the duration and quantity of the first antidepressant as a dataframe 
#' in the Darwin results format
runTreatmentDuration <- function(cdm, 
                                 logger = log4r::logger(), 
                                 minCellCount = 0) {

  checkmate::assert_class(cdm, "cdm_reference")
  checkmate::assert_class(logger, "logger")
  checkmate::assert_integerish(minCellCount, lower = 0, upper = 1000)

  log4r::info(logger, "Calculate drug characterisation")
  
  cohortSet <- CDMConnector::readCohortSet(system.file("cohorts", "init_of_ad_after_mdd_dx", package = "P2C1008DUSMDD")) %>% 
    # bug in cdmconnector 1.3 that strips out 0s in the cohort name. So we need to add them back in.
    dplyr::mutate(cohort_name = stringr::str_replace(cohort_name, "_7", "_07")) %>% 
    dplyr::mutate(cohort_name_snakecase = stringr::str_replace(cohort_name_snakecase, "_7", "_07"))
  
  cohortTableName <- "mdd_ad_duration_cohort"
  
  log4r::info(logger, "Generating cohorts")
  cdm <- CDMConnector::generateCohortSet(cdm = cdm,
                                         cohortSet = cohortSet,
                                         name = cohortTableName,
                                         overwrite = TRUE)
  
  df <- CDMConnector::cohortCount(cdm[[cohortTableName]]) %>% 
    dplyr::left_join(settings(cdm[[cohortTableName]]), by = "cohort_definition_id") %>% 
    dplyr::mutate(msg = glue::glue("duration cohort {cohort_name}: {number_subjects} subjects, {number_records} records"))
  
  purrr::walk(df$msg, ~log4r::info(logger, .))
  
  if (all(df$number_subjects == 0)) {
    log4r::info(logger, "No patients found who initiate antidepressants after MDD dx. Skipping duration analysis.")
    return(NULL)
  } 
  
  log4r::info(logger, "Pulling drug concepts from the database")
  
  # Pull out the drug ingredient concepts that are in a concept set expression json file
  # 
  # @param pathToJson where the json drug concept set is located
  # @return A numeric vector of drug ingredients, 
  #   possibly length 0 if there are no ingredient concepts in the json file
  getIngredients <- function(pathToJson) {
    jsonConcept <- jsonlite::read_json(pathToJson)
    ingredientsList <- c()
    for (i in  seq_along(jsonConcept$items)){
      if (jsonConcept$items[[i]]$concept$CONCEPT_CLASS_ID == "Ingredient") {
        ingredientsList <- append(ingredientsList, jsonConcept$items[[i]]$concept$CONCEPT_ID)
      }
    }
    return(ingredientsList)
  }
  
  ssri_ingredients <- getIngredients(system.file("drug_concepts", "ssri.json", package = "P2C1008DUSMDD", mustWork = TRUE))
  nsri_ingredients <- getIngredients(system.file("drug_concepts", "nsri.json", package = "P2C1008DUSMDD", mustWork = TRUE))
  other_ad_ingredients <- getIngredients(system.file("drug_concepts", "other_ad.json", package = "P2C1008DUSMDD", mustWork = TRUE))
  
  stopifnot(length(ssri_ingredients) > 1, length(ssri_ingredients) > 1, length(other_ad_ingredients) > 1)
  
  # compute quantity of ssri, nsri, other ad during the cohort time
  drugs <- cdm$concept_ancestor %>% 
    dplyr::filter(ancestor_concept_id %in% local(ssri_ingredients)) %>% 
    dplyr::transmute(ad_group = "ssri", drug_concept_id = descendant_concept_id) %>% 
    dplyr::union_all(
      dplyr::filter(cdm$concept_ancestor, ancestor_concept_id %in% local(nsri_ingredients)) %>% 
      dplyr::transmute(ad_group = "nsri", drug_concept_id = descendant_concept_id)
    ) %>% 
    dplyr::union_all(
      dplyr::filter(cdm$concept_ancestor, ancestor_concept_id %in% local(other_ad_ingredients)) %>% 
      dplyr::transmute(ad_group = "other_ad", drug_concept_id = descendant_concept_id)
    ) %>% 
    dplyr::distinct(.data$ad_group, .data$drug_concept_id)
    
  quantity <- cdm[[cohortTableName]] %>% 
    dplyr::inner_join(
      dplyr::select(cdm$drug_exposure, "person_id", "drug_concept_id", "drug_exposure_start_date", "quantity"), 
      by = c("subject_id"  = "person_id")) %>% 
    # keep only drug_exposure records inside cohort window
    dplyr::filter(drug_exposure_start_date >= cohort_start_date, drug_exposure_start_date <= cohort_end_date) %>% 
    # keep only antidepressants and classify them by type
    dplyr::inner_join(drugs, by = "drug_concept_id") %>% 
    # sum the total quantity on these records
    dplyr::group_by(cohort_definition_id, subject_id, cohort_start_date, cohort_end_date) %>%
    dplyr::summarise(
      n_ssri = sum(ifelse(ad_group == "ssri", .data$quantity, 0L), na.rm = TRUE),
      n_nsri = sum(ifelse(ad_group == "nsri", .data$quantity, 0L), na.rm = TRUE),
      n_other_ad = sum(ifelse(ad_group == "other_ad", .data$quantity, 0L), na.rm = TRUE)
    ) %>% 
    dplyr::compute(temporary = FALSE, overwrite = TRUE, name = "mdd_ad_drug_quantity")
    
  suppressWarnings({
    result <- cdm[[cohortTableName]] %>% 
      PatientProfiles::addCohortName() %>% 
      dplyr::left_join(quantity, by = c("cohort_definition_id", "subject_id", "cohort_start_date", "cohort_end_date")) %>% 
      dplyr::mutate(quantity = dplyr::case_when(
        .data$cohort_name %in% c("nsri_mdd_with_era_gap_07", "nsri_mdd_with_era_gap_14", "nsri_mdd_with_era_gap_21") ~ n_nsri,
        .data$cohort_name %in% c("other_ad_mdd_with_era_gap_07", "other_ad_mdd_with_era_gap_14", "other_ad_mdd_with_era_gap_21") ~ n_other_ad,
        .data$cohort_name %in% c("ssri_mdd_with_era_gap_07", "ssri_mdd_with_era_gap_14", "ssri_mdd_with_era_gap_21") ~ n_ssri
      )) %>% 
      dplyr::mutate(quantity = dplyr::coalesce(.data$quantity)) %>% 
      PatientProfiles::addAge(ageGroup = list(
        "12-17" = c(12, 17),
        "18-44" = c(18, 44),
        "45-64" = c(45, 64),
        "65+" = c(65, 150)),
        ageDefaultMonth = 1,
        ageDefaultDay = 1,
        ageImposeDay = TRUE,
        ageImposeMonth = TRUE) %>% 
      PatientProfiles::addSex() %>% 
      dplyr::filter(age >= 12L) %>% 
      dplyr::mutate(duration = (!!datediff("cohort_start_date", "cohort_end_date", interval = "day")) + 1) %>% 
      PatientProfiles::summariseResult(
        group = list("cohort_name"),
        strata = list("age_group", "sex"), 
        variables = list(numericVariables = c("duration", "quantity")),
        functions = list(numericVariables = c("median", "min", "q05", "q25", "q75", "q95", "max")),
        minCellCount = minCellCount) 
  })
 
  # add additional columns with era gap and drug group to results
  result <- result %>% 
    dplyr::mutate(era_gap = as.integer(stringr::str_extract(.data$group_level, "\\d+$"))) %>% 
    dplyr::mutate(drug_group = stringr::str_extract(.data$group_level, "nsri|ssri|other_ad"))
  
  return(result)
}


