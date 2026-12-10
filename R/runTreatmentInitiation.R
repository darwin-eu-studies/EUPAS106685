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


#' Run treatment initiation analysis
#' 
#' This function creates a Darwin summarized result object containing the number
#' percentage of persons who have an initial MDD diagnosis who then go on to start 
#' an anti depressant within a specified time window. First it generates an MDD cohort
#' that is indexed on first MDD diagnosis in the person's history along with the inclusion 
# criteria in the protocol (age > 12, study date range, etc).
#' For each person and each time window we determine if the person started an ssri, nsri, or other antidepressant 
#' within the time window. It is important to note that a person can start multiple drug groups 
#' within a time window. If a person starts an ssri and an nsri with 12 weeks of index they will be
#' included in both the ssri within 12 weeks count and the nsri within we weeks count.
#' The time windows used are 4, 6, 8, 12, 24. Results are reported overall and 
#' stratified by age group and sex.
#'
#' @importFrom rlang := !! .data
#'
#' @param cdm A cdm_reference object
#' @param minCellCount The minimum number of persons to include in one row of the results
#' @param logger A logger object from log4r
#'
#' @return A Darwin summarized result with initial treatment
#' @export
runTreatmentInitiation <- function(cdm,
                                   minCellCount = 0,
                                   logger = log4r::logger()) {

  cohortSet <- readCohortSet(system.file("cohorts", "first_mdd_dx", package = "P2C1008DUSMDD", mustWork = TRUE)) %>% 
    dplyr::mutate(cohort_definition_id = 196L)
  
  if (nrow(cohortSet) != 1) {
    cli::cli_abort(c("There should exactly one cohort for treatment initiation step.", 
                   "! Report this error to the study developer."))
  }
  
  log4r::info(logger, "Generating MDD cohort for treatment initiation")
  cdm <- generateCohortSet(cdm, cohortSet, name = "mdd_cohort", overwrite = TRUE)
  
  if (all(cohortCount(cdm$mdd_cohort)$number_subjects) == 0) {
    log4r::info(logger, "No persons were found with an MMD diagnosis. Skipping the initial treatment analysis.")
    return(NULL)
  }
  
  log4r::info(logger, "Pulling full list of antidepressant concept IDs")
  nsri_concepts <- CodelistGenerator::codesFromConceptSet(system.file("drug_concepts", "nsri.json", package = "P2C1008DUSMDD", mustWork = TRUE), cdm, withConceptDetails = FALSE)
  ssri_concepts <- CodelistGenerator::codesFromConceptSet(system.file("drug_concepts", "ssri.json", package = "P2C1008DUSMDD", mustWork = TRUE), cdm, withConceptDetails = FALSE)
  othr_concepts <- CodelistGenerator::codesFromConceptSet(system.file("drug_concepts", "other_ad.json", package = "P2C1008DUSMDD", mustWork = TRUE), cdm, withConceptDetails = FALSE)  
  
  stopifnot(length(ssri_concepts$ssri) > 0,
            length(nsri_concepts$nsri) > 0,
            length(othr_concepts$other_ad) > 0)
  
  drug_concept_sets <- list("ssri" = ssri_concepts$ssri, 
                            "nsri" = nsri_concepts$nsri,
                            "othr" = othr_concepts$other_ad)
  
  timeWindows <- sprintf("%02d", c(4,6,8,12,24))
  
  drugStartFlags <- c(
    glue::glue("start_ssri_within_{timeWindows}_weeks"),
    glue::glue("start_nsri_within_{timeWindows}_weeks"),
    glue::glue("start_othr_within_{timeWindows}_weeks")
  )
  log4r::info(logger, "Creating analytic table for treatment initiation")
  
  suppressWarnings({
    analytic_dataset <- cdm$mdd_cohort %>% 
      PatientProfiles::addFutureObservation(indexDate = "cohort_start_date", futureObservationName = "future_observation") %>%
      PatientProfiles::addConceptIntersect(
        conceptSet = drug_concept_sets,
        window = list(c(0, Inf)),
        targetStartDate = "cohort_start_date",
        order = "first",
        flag = FALSE, 
        count = FALSE,
        days = FALSE,
        date = TRUE,
        nameStyle = "{value}_{concept_name}_{window_name}"
      ) %>% 
      dplyr::mutate(
        date_nsri_0_to_inf = !!CDMConnector::asDate(date_nsri_0_to_inf),
        date_ssri_0_to_inf = !!CDMConnector::asDate(date_ssri_0_to_inf),
        date_othr_0_to_inf = !!CDMConnector::asDate(date_othr_0_to_inf)) %>% 
      dplyr::mutate(
        days_to_first_ssri = !!CDMConnector::datediff("cohort_start_date", "date_ssri_0_to_inf"),
        days_to_first_nsri = !!CDMConnector::datediff("cohort_start_date", "date_nsri_0_to_inf"),
        days_to_first_othr = !!CDMConnector::datediff("cohort_start_date", "date_othr_0_to_inf"),
      ) %>% 
      # within the first 4 week after index do you start on an ssri, nsri, or other_ad
      # a person can start on multiple within the time frame and they are counted in each group.
      # If a person does not start on any antidepressant within the first 4 weeks then
      # they can either be lost to followup (if their observation time is less than 4 weeks) or
      # no AD treatment (if their observation time is greater than four weeks)
      dplyr::mutate(
        start_ssri_within_04_weeks = ifelse(days_to_first_ssri <= (7L*4L), 1L, 0L),
        start_nsri_within_04_weeks = ifelse(days_to_first_nsri <= (7L*4L), 1L, 0L),
        start_othr_within_04_weeks = ifelse(days_to_first_othr <= (7L*4L), 1L, 0L),
        
        start_ssri_within_06_weeks = ifelse(days_to_first_ssri <= (7L*6L), 1L, 0L),
        start_nsri_within_06_weeks = ifelse(days_to_first_nsri <= (7L*6L), 1L, 0L),
        start_othr_within_06_weeks = ifelse(days_to_first_othr <= (7L*6L), 1L, 0L),
        
        start_ssri_within_08_weeks = ifelse(days_to_first_ssri <= (7L*8L), 1L, 0L),
        start_nsri_within_08_weeks = ifelse(days_to_first_nsri <= (7L*8L), 1L, 0L),
        start_othr_within_08_weeks = ifelse(days_to_first_othr <= (7L*8L), 1L, 0L),
        
        start_ssri_within_12_weeks = ifelse(days_to_first_ssri <= (7L*12L), 1L, 0L),
        start_nsri_within_12_weeks = ifelse(days_to_first_nsri <= (7L*12L), 1L, 0L),
        start_othr_within_12_weeks = ifelse(days_to_first_othr <= (7L*12L), 1L, 0L),
        
        start_ssri_within_24_weeks = ifelse(days_to_first_ssri <= (7L*24L), 1L, 0L),
        start_nsri_within_24_weeks = ifelse(days_to_first_nsri <= (7L*24L), 1L, 0L),
        start_othr_within_24_weeks = ifelse(days_to_first_othr <= (7L*24L), 1L, 0L)
      ) %>% 
      # If a person does not have a drug record within the timeframe, days to first... and start... will be NULL
      # In the case that the flags are NULL we set them to 0 => no drug start within timeframe
      dplyr::mutate(dplyr::across(dplyr::all_of(drugStartFlags), ~dplyr::coalesce(., 0L))) %>% 
      dplyr::mutate(
        any_ad_within_04_weeks = ifelse(start_ssri_within_04_weeks == 1L | start_nsri_within_04_weeks == 1L | start_othr_within_04_weeks == 1L, 1L, 0L),
        any_ad_within_06_weeks = ifelse(start_ssri_within_06_weeks == 1L | start_nsri_within_06_weeks == 1L | start_othr_within_06_weeks == 1L, 1L, 0L),
        any_ad_within_08_weeks = ifelse(start_ssri_within_08_weeks == 1L | start_nsri_within_08_weeks == 1L | start_othr_within_08_weeks == 1L, 1L, 0L),
        any_ad_within_12_weeks = ifelse(start_ssri_within_12_weeks == 1L | start_nsri_within_12_weeks == 1L | start_othr_within_12_weeks == 1L, 1L, 0L),
        any_ad_within_24_weeks = ifelse(start_ssri_within_24_weeks == 1L | start_nsri_within_24_weeks == 1L | start_othr_within_24_weeks == 1L, 1L, 0L)
      ) %>% 
      # if patients had no ad treatment within the timeframe and their observation was not longer than the window then they are lost to followup
      dplyr::mutate(
        lost_to_followup_at_04_weeks = ifelse(any_ad_within_04_weeks == 0L & future_observation <= (7L*4L ), 1L, 0L),
        lost_to_followup_at_06_weeks = ifelse(any_ad_within_06_weeks == 0L & future_observation <= (7L*6L ), 1L, 0L),
        lost_to_followup_at_08_weeks = ifelse(any_ad_within_08_weeks == 0L & future_observation <= (7L*8L ), 1L, 0L),
        lost_to_followup_at_12_weeks = ifelse(any_ad_within_12_weeks == 0L & future_observation <= (7L*12L), 1L, 0L),
        lost_to_followup_at_24_weeks = ifelse(any_ad_within_24_weeks == 0L & future_observation <= (7L*24L), 1L, 0L)
      ) %>% 
      # if patients got no ad treatment within the timeframe and they were not lost to followup then they fall into the no treatment group
      dplyr::mutate(
        no_ad_treatment_within_04_weeks = ifelse(any_ad_within_04_weeks == 0L & lost_to_followup_at_04_weeks == 0L, 1L, 0L),
        no_ad_treatment_within_06_weeks = ifelse(any_ad_within_06_weeks == 0L & lost_to_followup_at_06_weeks == 0L, 1L, 0L),
        no_ad_treatment_within_08_weeks = ifelse(any_ad_within_08_weeks == 0L & lost_to_followup_at_08_weeks == 0L, 1L, 0L),
        no_ad_treatment_within_12_weeks = ifelse(any_ad_within_12_weeks == 0L & lost_to_followup_at_12_weeks == 0L, 1L, 0L),
        no_ad_treatment_within_24_weeks = ifelse(any_ad_within_24_weeks == 0L & lost_to_followup_at_24_weeks == 0L, 1L, 0L)
      ) %>% 
      dplyr::mutate(cohort_name = "First MDD diagnosis cohort") %>% 
      dplyr::compute(name = "mdd_first_occurence", overwrite = TRUE, temporary = FALSE)
  })
  
  variablesToSummarize <- c(
    glue::glue("start_ssri_within_{timeWindows}_weeks"),
    glue::glue("start_nsri_within_{timeWindows}_weeks"),
    glue::glue("start_othr_within_{timeWindows}_weeks"),
    glue::glue("lost_to_followup_at_{timeWindows}_weeks"),
    glue::glue("no_ad_treatment_within_{timeWindows}_weeks")
  )
  
  suppressWarnings({
    # we get this warning from patient profiles. nothing I can do about it in the study code though.
    # so warnings are suppressed to make sure R check passes.
 
    result <- analytic_dataset %>% 
      PatientProfiles::addAge(ageGroup = list(
        "12-17" = c(12, 17),
        "18-44" = c(18, 44),
        "45-64" = c(45, 64),
        "65+" = c(65, 150)),
        ageDefaultMonth = 1,
        ageDefaultDay = 1,
        ageImposeDay = TRUE,
        ageImposeMonth = TRUE) %>% 
      dplyr::filter(age >= 12L) %>% 
      PatientProfiles::addSex() %>% 
      # note: there is only one cohort, the MDD cohort
      PatientProfiles::summariseResult(
        group = list("cohort_name"),
        strata = list("age_group", "sex"),
        variables = list(numericVariables = variablesToSummarize),
        functions = list(numericVariables = c("sum", "mean")),
        minCellCount = minCellCount
      ) %>% 
      # using 1 and 0 to get count and percentage instead of T and F
      # This requires PatientProfiles 0.5 
      dplyr::mutate(
        estimate_type = dplyr::case_when(
          estimate_type == "sum" ~ "count",
          estimate_type == "mean" ~ "percentage",
          TRUE ~ estimate_type),
        timeframe = stringr::str_extract(.data$variable, "[1-9]+_weeks"),
        drug_group = stringr::str_extract(.data$variable, "ssri|nsri|othr"),
        cdm_name = cdmName(cdm)
      ) %>% 
      dplyr::mutate(drug_group = ifelse(drug_group == "othr", "other_ad", drug_group))
  })
  
  return(result)
}

#' Format the inital treatement result into a more readable table for the report
#'
#' @param result The output of runTreatmentInitiation
#'
#' @return A wide table with results in a more readable format for the EMA report
#' @export
formatTreatmentInitiationResults <- function(result) {
  
  if (packageVersion("PatientProfiles") != "0.5.1") {
    # columns change based on PatientProfiles version
    cli::cli_abort("You must have PatientProfiles version 0.5.1 to run this study. Otherwise the code breaks. Your version is {packageVersion('PatientProfiles')}")
  }
  
  if (is.null(result)) return(NULL) # if the MDD cohort is empty we return NULL
  
  # we should only have a single cohort for this analysis, the mdd cohort
  stopifnot(length(unique(result$group_level)) == 1)
  
  df <- result %>% 
    dplyr::filter(!(variable %in% c("number records", "number subjects"))) %>% 
    dplyr::mutate(
      strata = paste0(strata_name, ": ", strata_level),
      timeframe = stringr::str_extract(variable, "[1-9]+_weeks"),
      drug_group = stringr::str_extract(variable, "start_ssri|start_nsri|start_othr|lost_to_followup|no_ad_treatment")) %>% 
    dplyr::select("cdm_name", "strata", 
                  "timeframe", "drug_group",
                  "estimate_type", "estimate") %>% 
    # dplyr::mutate(estimate_numeric = as.numeric(estimate)) %>% 
    # dplyr::mutate(estimate = ifelse(estimate_type == "percentage", round(100*estimate_numeric, digits = 1), estimate)) %>% 
    # dplyr::select(-"estimate_numeric") %>% 
    tidyr::pivot_wider(names_from = c("estimate_type", "timeframe"), values_from = "estimate")
  
  return(df)
}


#' Format the treatment switch results into a more readable table for the report
#'
#' @param result The output of runTreatmentSwitch
#' @param psycholeptics Should this function output the pscholeptics table (TRUE or FALSE). If FALSE it will output the AD treatment switch table.
#'
#' @return A wide table with results in a more readable format for the EMA report
#' @export
formatTreatmentSwitchResults <- function(result, psycholeptics = FALSE) {
  
  if (packageVersion("PatientProfiles") != "0.5.1") {
    # columns change based on PatientProfiles version
    cli::cli_abort("You must have PatientProfiles version 0.5.1 to run this study. Otherwise the code breaks. Your version is {packageVersion('PatientProfiles')}")
  }
  
  checkmate::assertLogical(psycholeptics, any.missing = F, len = 1)
  
  if (is.null(result)) return(NULL) # if the MDD cohort is empty we return NULL
  
  df <- result %>% 
    dplyr::filter(!(variable %in% c("number records", "number subjects"))) %>% 
    dplyr::filter(stringr::str_detect(.data$variable, "next_state", negate = psycholeptics)) %>% 
    dplyr::mutate(
      strata = paste0(strata_name, ": ", strata_level),
      timeframe = stringr::str_extract(variable, "[1-9]+_weeks")) %>% 
    
    dplyr::select("cdm_name", "strata",
                  "timeframe", "drug_group", "era_gap",
                  "variable_level",
                  "estimate_type", "estimate") %>%
    tidyr::pivot_wider(names_from = c("estimate_type", "timeframe"), values_from = "estimate", values_fill = "0")
  
  return(df)
}




