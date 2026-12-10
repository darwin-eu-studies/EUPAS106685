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

#' Run the Treatment Switch analysis
#' 
#' In this analysis we look at the number and percentage of persons that switch from 
#' an initial antidepressant to another type of antidepressant or a combination of 
#' types of antidepressants. There are three groups: ssri, nsri, other ADs.
#' We also count persons who stop taking the drug they started on and we also
#' persons who are lost to followup. The logic here is similar to the treatment
#' initiation analysis but one key difference is that persons can only be in one outcome 
#' event. So a person in the initial ssri cohort can only go on to one of the following 
#' outcomes: Continued on ssri, Stopped ssri, Switched to a combination 
#' AD therapy >= 2 different AD drug groups for at least 7 days, Switched to nsri,
#' Switched to other AD, or Lost to followup. However persons who start on both 
#' an SSRI and an NSRI within the specified timeframe will be in both cohorts and 
#' contribute to both analyses. The timeframes are 4, 6, 8, 12, and 24 weeks.
#' We use three different era gaps - 7 14, 21 days and stratify results by 
#' age group and sex.
#'
#' @param cdm A cdm_reference object
#' @param minCellCount The minimum number of persons to include in one row of the results
#' @param logger A logger object from log4r
#'
#' @return A Darwin summarized result with treatment switch
#' @export
runTreatmentSwitch <- function(cdm,
                               logger = log4r::logger(),
                               minCellCount = 0) {
    
    checkmate::assert_class(cdm, "cdm_reference")
    checkmate::assert_class(logger, "logger")
    checkmate::assert_integerish(minCellCount, lower = 0, upper = 1000)
    
    log4r::info(logger, "Running Treatment Switch analysis...")
    
    # generate the cohorts ----
    cohortSet <- CDMConnector::readCohortSet(system.file("cohorts", "init_of_ad_after_mdd_dx_with_surv", package = "P2C1008DUSMDD")) %>% 
      # bug in cdmconnector 1.3 that strips out 0s in the cohort name. So we need to add them back in.
      dplyr::mutate(cohort_name = stringr::str_replace(cohort_name, "_7", "_07")) %>% 
      dplyr::mutate(cohort_name_snakecase = stringr::str_replace(cohort_name_snakecase, "_7", "_07"))
    
    
    cdm <- CDMConnector::generateCohortSet(cdm = cdm,
                                           cohortSet = cohortSet,
                                           name = "mdd_treatment_switch",
                                           overwrite = TRUE)
    
    df <- cohortCount(cdm$mdd_treatment_switch) %>% 
      dplyr::left_join(settings(cdm$mdd_treatment_switch), by = "cohort_definition_id") %>% 
      dplyr::mutate(msg = glue::glue("duration cohort {cohort_name}: {number_subjects} subjects, {number_records} records"))
    
    for (i in seq_len(nrow(df))) {
      log4r::info(logger, df$msg[i])
    }
    
    if (all(df$number_subjects == 0)) {
      log4r::info(logger, "No patients found who initiate antidepressants after MDD dx. Skipping duration analysis.")
      return(NULL)
    } 
    
    # Add variables to the cohort table ----
    log4r::info(logger, "Pulling full list of antidepressant concept IDs")
    nsri_concepts <- CodelistGenerator::codesFromConceptSet(system.file("drug_concepts", "nsri.json", package = "P2C1008DUSMDD", mustWork = TRUE), cdm, withConceptDetails = FALSE)
    ssri_concepts <- CodelistGenerator::codesFromConceptSet(system.file("drug_concepts", "ssri.json", package = "P2C1008DUSMDD", mustWork = TRUE), cdm, withConceptDetails = FALSE)
    othr_concepts <- CodelistGenerator::codesFromConceptSet(system.file("drug_concepts", "other_ad.json", package = "P2C1008DUSMDD", mustWork = TRUE), cdm, withConceptDetails = FALSE)  
    psyc_concepts <- CodelistGenerator::codesFromConceptSet(system.file("drug_concepts", "psycholeptics.json", package = "P2C1008DUSMDD", mustWork = TRUE), cdm, withConceptDetails = FALSE)  
    
    drug_concept_sets <- list("ssri" = ssri_concepts$ssri, 
                              "nsri" = nsri_concepts$nsri,
                              "othr" = othr_concepts$other_ad,
                              "psyc" = psyc_concepts$psycholeptics)
    
    log4r::info(logger, "Creating analytic table for treatment initiation")

    expected_cohort_names <- sort(c(
      "nsri_mdd_with_era_gap_ext_07", "nsri_mdd_with_era_gap_ext_14", 
      "nsri_mdd_with_era_gap_ext_21", "other_ad_mdd_with_era_gap_ext_07", 
      "other_ad_mdd_with_era_gap_ext_14", "other_ad_mdd_with_era_gap_ext_21", 
      "ssri_mdd_with_era_gap_ext_07", "ssri_mdd_with_era_gap_ext_14", 
      "ssri_mdd_with_era_gap_ext_21"))
    
    actual_cohort_names <- sort(settings(cdm$mdd_treatment_switch)$cohort_name)
    
    if (!all(expected_cohort_names == actual_cohort_names)) {
      cli::cli_abort("The cohort names do not match what is exepected. Have the file names in the inst/cohorts/initiation_of_ad_after_mdd_dx_with_surveillance_window folder been changed?")
    }
    
    cohort_names_07 <- stringr::str_subset(actual_cohort_names, "07")
    cohort_names_14 <- stringr::str_subset(actual_cohort_names, "14")
    cohort_names_21 <- stringr::str_subset(actual_cohort_names, "21")
    cohort_names_ssri <- stringr::str_subset(actual_cohort_names, "ssri")
    cohort_names_nsri <- stringr::str_subset(actual_cohort_names, "nsri")
    cohort_names_othr <- stringr::str_subset(actual_cohort_names, "other_ad")

    suppressWarnings({
      analytic_dataset <- cdm$mdd_treatment_switch %>% 
        PatientProfiles::addFutureObservation(indexDate = "cohort_start_date", futureObservationName = "days_of_observation") %>%
        PatientProfiles::addCohortName() %>% 
        PatientProfiles::addConceptIntersect(
          conceptSet = drug_concept_sets,
          window = list(c(1, Inf)),
          targetStartDate = "cohort_start_date",
          order = "first",
          flag = FALSE, 
          count = FALSE,
          days = FALSE,
          date = TRUE,
          nameStyle = "{value}_{concept_name}_{window_name}"
        ) %>% 
        # dplyr::mutate(future_date = !!asDate("2050-01-01")) %>% 
        # make sure all date columns are actually date type
        dplyr::mutate(dplyr::across(dplyr::starts_with("date"), ~as.Date(.))) %>% 
        # dplyr::mutate(dplyr::across(dplyr::starts_with("date"), ~dplyr::coalesce(., future_date))) %>% 
        PatientProfiles::addDemographics(sex = TRUE, ageGroup = list(c(12, 17), c(18, 44), c(45, 64), c(65, 150))) %>%  
        # if the date_of_first___ is missing we set days_to_first_____ to 1 million. This simplifies calculations below.
        dplyr::mutate(
          days_to_first_ssri = dplyr::coalesce(!!CDMConnector::datediff("cohort_start_date", "date_ssri_1_to_inf"), 1e6L),
          days_to_first_nsri = dplyr::coalesce(!!CDMConnector::datediff("cohort_start_date", "date_nsri_1_to_inf"), 1e6L),
          days_to_first_othr = dplyr::coalesce(!!CDMConnector::datediff("cohort_start_date", "date_othr_1_to_inf"), 1e6L),
          days_to_first_psyc = dplyr::coalesce(!!CDMConnector::datediff("cohort_start_date", "date_psyc_1_to_inf"), 1e6L),
          days_on_first_drug = dplyr::coalesce(!!CDMConnector::datediff("cohort_start_date", "cohort_end_date"), 1e6L)
        ) %>% 
        dplyr::select(-dplyr::starts_with("date"), -starts_with("id_")) %>% 
        dplyr::mutate(
          initial_drug = case_when(
            cohort_name %in% local(cohort_names_ssri) ~ "ssri",
            cohort_name %in% local(cohort_names_othr) ~ "othr",
            cohort_name %in% local(cohort_names_nsri) ~ "nsri",
            TRUE ~ "ERROR!"),
          era_gap = case_when(
            cohort_name %in% local(cohort_names_07) ~ 7,
            cohort_name %in% local(cohort_names_14) ~ 14,
            cohort_name %in% local(cohort_names_21) ~ 21,
            TRUE ~ -999999 # this is a catchall case that should not happen. If we see -999999 in the results it means there is an error.
        )) %>%
        dplyr::mutate(days_to_secnd_drug = case_when(
          initial_drug == "ssri" & days_to_first_nsri <  days_to_first_othr ~ days_to_first_nsri,
          initial_drug == "ssri" & days_to_first_nsri >= days_to_first_othr ~ days_to_first_othr,
          initial_drug == "nsri" & days_to_first_ssri <  days_to_first_othr ~ days_to_first_ssri,
          initial_drug == "nsri" & days_to_first_ssri >= days_to_first_othr ~ days_to_first_othr,
          initial_drug == "othr" & days_to_first_nsri <  days_to_first_ssri ~ days_to_first_nsri,
          initial_drug == "othr" & days_to_first_nsri >= days_to_first_ssri ~ days_to_first_ssri)) %>% 
        # compute (run the sql) so that the sql does not get too long.
        dplyr::compute(name = "mdd_switch_analytic_dataset0", temporary = FALSE) %>% 
        {purrr::reduce(list(., 4, 6, 8, 12, 24), function(cohort_table, w) { 
          dplyr::mutate(cohort_table,
            "next_state_at_{{w}}_weeks" := dplyr::case_when(
            # continued on initial drug
            days_on_first_drug >= 7*w & days_to_secnd_drug > 7*w ~ "continued on first drug",
            # lost to followup the reason you stop your initial drug within the time window is a loss of observation time
            # keep in mind that the initial drug cohort includes a persistence window of 7, 14, 21 days (days added on to end of drug stop)
            days_on_first_drug < 7*w & days_of_observation == days_on_first_drug ~ "lost to followup",
            # add on of second drug (require at least 7 days of overlap. If the dates are the same it is considered 1 day of overlap.)
            # we subtract era gap from days on first drug because we are not using the surveillance widow for this calculation.
            (days_to_secnd_drug <= 7*w) & ((days_on_first_drug - era_gap) - days_to_secnd_drug) >= 6 ~ "switched to combination",
            
            # Stopped initial drug and did not start another within the "gap" days of the end of the first (gap days is already added on to the end of the cohort)
            # Persons might not have full observation time but they are still considered "stoppers"
            days_on_first_drug < 7*w & days_to_secnd_drug > days_on_first_drug ~ "stopped initial drug",
            
            # Switched to a different drug. 
            # we can assume these cases are not moving to a combination because otherwise they would have been caught by the previous case.
            # first drug is stopped, another drug is started withing period
            # if two other drugs occur on the same day we don't really care which one and just pick one to record as this case would not happen often
            initial_drug %in% c("othr", "nsri") & (days_to_secnd_drug <= 7*w) & days_to_first_ssri == days_to_secnd_drug ~ "switched to ssri",
            initial_drug %in% c("othr", "ssri") & (days_to_secnd_drug <= 7*w) & days_to_first_nsri == days_to_secnd_drug ~ "switched to nsri",
            initial_drug %in% c("nsri", "ssri") & (days_to_secnd_drug <= 7*w) & days_to_first_othr == days_to_secnd_drug ~ "switched to othr",

            TRUE ~ "CATCH ALL: no patients should fall into this group"),
            
            "psycoleptics_state_at_{{w}}_weeks" := dplyr::case_when(
              # continued on initial drug
              days_on_first_drug >= 7*w & days_to_first_psyc > 7*w ~ "continued on first drug",
              # lost to followup the reason you stop your initial drug within the time window is a loss of observation time
              # keep in mind that the initial drug cohort includes a persistence window of 7, 14, 21 days (days added on to end of drug stop)
              days_on_first_drug < 7*w & days_of_observation == days_on_first_drug ~ "lost to followup",
              # add on of second drug (require at least 7 days of overlap. If the dates are the same it is considered 1 day of overlap.)
              (days_to_first_psyc <= 7*w ) & (((days_on_first_drug - era_gap) - days_to_first_psyc) >= 6) ~ "combination: added psycholeptic to inital drug",
              
              # Stopped initial drug and did not start another within the "gap" days of the end of the first (gap days is already added on to the end of the cohort)
              # Persons might not have full observation time but they are still considered "stoppers"
              days_on_first_drug < 7*w & days_to_first_psyc > days_on_first_drug ~ "stopped initial drug",
              
              # Switched to psycholeptic. 
              days_to_first_psyc <= 7*w  ~ "switched to psycholeptic",
              TRUE ~ "CATCH ALL: no patients should fall into this group"
          ))
        })} %>% 
        dplyr::compute(name = "mdd_switch_analytic_dataset", temporary = FALSE) 
      
      result <- analytic_dataset %>% 
        PatientProfiles::summariseResult(
          group = list("cohort_name"),
          strata = list("age_group", "sex"),
          variables = list(categoricalVariables = c(glue::glue("next_state_at_{c(4,6,8,12,24)}_weeks"),
                                                    glue::glue("psycoleptics_state_at_{c(4,6,8,12,24)}_weeks"))),
          functions = list(categoricalVariables = c("count", "percentage")),
          minCellCount = minCellCount
        ) %>% 
        dplyr::mutate(
          cdm_name = CDMConnector::cdmName(cdm),
          era_gap = stringr::str_extract(group_level, "\\d+"),
          drug_group = stringr::str_extract(group_level, "ssri|nsri|other_ad")
        )
    })
    
  }