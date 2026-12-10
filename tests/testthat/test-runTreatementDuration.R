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


library(CDMConnector)

test_that("runTreatmentDuration duration-test", {
  skip_on_ci()
  cdm <- cdmWithTestData("duration-test")
  # Here is what the test data looks like
  # cdm$person
  # person_id gender_concept_id year_of_birth month_of_birth day_of_birth birth_datetime race_concept_id
  # 4              8507          1985             NA           NA NA                           0
  # 5              8532          1980             NA           NA NA                           0
  # 
  # cdm$condition_occurrence
  # condition_occurrence_id person_id condition_concept_id condition_start_date  condition_end_date
  # 4                       4              4282316          2013-11-05           NA               
  # 5                       5              4282316          2013-11-05           NA               
  
  # cdm$drug_exposure %>% 
  # select(person_id, drug_concept_id, drug_exposure_start_date, drug_exposure_end_date, quantity)
    
  # 797617 - citalopram - ssri
  # 750982 - bupropion - "other_ad"
  
  # person_id drug_concept_id drug_exposure_start_date drug_exposure_end_date quantity
  # 4               797617   2013-12-01               2013-12-31                   60
  # 5               797617   2013-12-01               2013-12-15                   30
  # 5               750982   2013-12-16               2014-01-31                   40
  
  
  # Expected results:
  
  # We expect person 4 to have a single matched ssri drug record with a duration of 31 days and quantity of 60.
  
  # Person 5 will be in the ssri cohort for 15 days with a quantity of 30 and 
  # person 5 will also be included in the "other_ad" cohort with a duration of 47 days and quantity of 40
  
  result <- runTreatmentDuration(
    cdm, 
    logger = log4r::logger(appenders = log4r::file_appender(tempfile())), 
    minCellCount = 0) 
  
  expect_true(nrow(result) >= 3)
  expect_true(all(c("group_name", "group_level") %in% names(result)))
  
  # snapshot testing allow us to check that the result has not changed since it was manually reviewed.
  # The study team manually reviewed the output for this test and then we add a snapshot expectation to 
  # alert us if it changes.
  filename <- tempfile()
  readr::write_csv(result, filename)
  expect_snapshot(cat(readr::read_file(filename)))
  
  CDMConnector::cdm_disconnect(cdm)
})


# from the test plan document:

# 2.1.1	Test Duration Calculation 
# Scenario 1: Gaps----
# Patient who enters the cohort of interest and has a single drug of interest 
# multiple times with different gaps 5,6,10,22. Check the sum of the duration 
# is correct for gap definition 7,14,21.

test_that("runTreatmentDuration duration-test era gaps", {
  skip_on_ci()
  cdm <- cdmWithTestData("duration-test-gaps")
  
  # Here is what the test data looks like
  # cdm$person
  # person_id gender_concept_id year_of_birth month_of_birth day_of_birth birth_datetime race_concept_id
  # 4              8507          1985             NA           NA NA                           0
  # 
  # cdm$condition_occurrence
  # condition_occurrence_id person_id condition_concept_id condition_start_date  condition_end_date
  # 4                       4              4282316          2013-11-05           NA               
  
  # cdm$drug_exposure %>% 
  # select(person_id, drug_concept_id, drug_exposure_start_date, drug_exposure_end_date, quantity)
  
  # 797617 - citalopram - ssri
  
  # person_id drug_concept_id drug_exposure_start_date drug_exposure_end_date quantity
  # 4          797617 2013-12-01               2013-12-31                   60     
  # 4          797617 2014-01-05               2014-01-10                    5    -- gap is 5 days
  # 4          797617 2014-01-16               2014-01-20                   60    -- gap is 6 days
  # 4          797617 2014-01-30               2014-02-01                   60    -- gap is 10 days
  # 4          797617 2014-02-22               2014-03-01                   60    -- gap is 22 days
  
  
  # Expected results:
  
  # Here we only have 1 person with multiple ssri records. we are looking to see that 
  # the gap era parameter is working as expected.
  
  # for gap era 5 we include the first three records. quantity will be 125 and duration will be 51 days.
  # for gap era 14 we will include the first 4 records. quantity will by 185 and duration will be 63 (2013-12-01 to 2014-02-01)
  # for gap era 21 we will include all 5 records. duration is three months (91 days) and quantity is 245
  
  result <- runTreatmentDuration(
    cdm, 
    logger = log4r::logger(appenders = log4r::file_appender(tempfile())), 
    minCellCount = 0) 
  
  expect_true(nrow(result) >= 3)
  expect_true(all(c("group_name", "group_level") %in% names(result)))
  
  # snapshot testing allow us to check that the result has not changed since it was manually reviewed.
  # The study team manually reviewed the output for this test and then we add a snapshot expectation to 
  # alert us if it changes.
  filename <- tempfile()
  readr::write_csv(result, filename)
  expect_snapshot(cat(readr::read_file(filename)))
  
  CDMConnector::cdm_disconnect(cdm)
})


# Scenario 2: Gaps Drug Group ----
# Patient who enters the cohort of interest and has multiple drugs of interest 
# in the same group multiple times with different gaps 5,6,10,22. Check the sum 
# of the duration is correct for gap definition 7,14,21 for the group.

# this will be the same as the previous test except that the drugs will be different ssris and not the same one.

test_that("runTreatmentDuration duration-test era gaps", {
  skip_on_ci()
  cdm <- cdmWithTestData("duration-test-gaps-group")
  
  # Expected results: (same as previous)
  # The only difference is that we have different drug concept ids but all of them are ssris
  
  # Here we only have 1 person with multiple ssri records. we are looking to see that 
  # the gap era parameter is working as expected.
  
  # for gap era 5 we include the first three records. quantity will be 125 and duration will be 51 days.
  # for gap era 14 we will include the first 4 records. quantity will by 185 and duration will be 63 (2013-12-01 to 2014-02-01)
  # for gap era 21 we will include all 5 records. duration is three months (91 days) and quantity is 245
  
  result <- runTreatmentDuration(
    cdm, 
    logger = log4r::logger(appenders = log4r::file_appender(tempfile())), 
    minCellCount = 0) 
  
  expect_true(nrow(result) >= 3)
  expect_true(all(c("group_name", "group_level") %in% names(result)))
  
  # snapshot testing allow us to check that the result has not changed since it was manually reviewed.
  # The study team manually reviewed the output for this test and then we add a snapshot expectation to 
  # alert us if it changes.
  filename <- tempfile()
  readr::write_csv(result, filename)
  expect_snapshot(cat(readr::read_file(filename)))
  
  CDMConnector::cdm_disconnect(cdm)
})

# Scenario 3: Ongoing Drug Use ----
# Patient who enters the cohort of interest and has drug of interest before MDD
# that is still active and then initiates a new drug with a gap of 6 days and 
# duration of 20 days. Check the duration that is calculated is 20 days.



test_that("runTreatmentDuration duration-test era gaps", {
  skip_on_ci()
  cdm <- cdmWithTestData("duration-test-ongoing-drug-use")
  
  # Here is what the test data looks like
  # cdm$person
  # person_id gender_concept_id year_of_birth month_of_birth day_of_birth birth_datetime race_concept_id
  # 4              8507          1965             NA           NA NA                           0
  # 
  # cdm$condition_occurrence
  # condition_occurrence_id person_id condition_concept_id condition_start_date  condition_end_date
  # 4                       4              4282316          2013-11-05           NA               
  
  # cdm$drug_exposure %>% 
  # select(person_id, drug_concept_id, drug_exposure_start_date, drug_exposure_end_date, quantity)
  
  # 797617 - ssri
  # 716968 - nsri
  
  # person_id drug_concept_id drug_exposure_start_date drug_exposure_end_date quantity
  # 4          797617 2013-11-01               2013-11-28                   60
  # 4          716968 2013-12-01               2013-12-20                    5
  
  # Expected results: 
  # only the nsri should be captured. duration 20 days, quantity 5.
  
  result <- runTreatmentDuration(
    cdm, 
    logger = log4r::logger(appenders = log4r::file_appender(tempfile())), 
    minCellCount = 0) 
  
  expect_true(nrow(result) >= 3)
  expect_true(all(c("group_name", "group_level") %in% names(result)))
  
  quantity <- result %>% 
    dplyr::filter(variable == "quantity") %>% 
    dplyr::pull(estimate) %>% 
    as.numeric()
  
  expect_true(all(quantity == 5))
  
  duration <- result %>% 
    dplyr::filter(variable == "duration") %>% 
    dplyr::pull(estimate) %>% 
    as.numeric()
  
  expect_true(all(duration == 20))
  
  # snapshot testing allow us to check that the result has not changed since it was manually reviewed.
  # The study team manually reviewed the output for this test and then we add a snapshot expectation to 
  # alert us if it changes.
  filename <- tempfile()
  readr::write_csv(result, filename)
  expect_snapshot(cat(readr::read_file(filename)))
  
  CDMConnector::cdm_disconnect(cdm)
})


# Scenario 4: Overlapping Drugs ----
# Patient who enters the cohort of interest and has multiple drugs of interest 
# that overlap. Check that the duration is equal to the end of the second minus 
# the start of the first, i.e. no stockpiling is applied.

test_that("runTreatmentDuration duration-test era gaps", {
  skip_on_ci()
  cdm <- cdmWithTestData("duration-test-overlapping-drugs")
  
  # Here is what the test data looks like
  # cdm$person
  # person_id gender_concept_id year_of_birth month_of_birth day_of_birth birth_datetime race_concept_id
  # 4              8507          1965             NA           NA NA                           0
  # 
  # cdm$condition_occurrence
  # condition_occurrence_id person_id condition_concept_id condition_start_date  condition_end_date
  # 4                       4              4282316          2013-11-05           NA               
  
  # cdm$drug_exposure %>% 
  # select(person_id, drug_concept_id, drug_exposure_start_date, drug_exposure_end_date, quantity)
  
  # both drugs are ssris
  # these drug records overlap so we want to check that they are combined
  
  # person_id drug_concept_id drug_exposure_start_date drug_exposure_end_date quantity
  # 4        19127044 2013-11-11               2013-11-28                   60
  # 4        19127038 2013-11-15               2013-12-11                   30
  
  # Expected results: 
  # druation should be 1 month and quantity should be 90
  
  result <- runTreatmentDuration(
    cdm, 
    logger = log4r::logger(appenders = log4r::file_appender(tempfile())), 
    minCellCount = 0) 
  
  expect_true(nrow(result) >= 3)
  expect_true(all(c("group_name", "group_level") %in% names(result)))
  
  quantity <- result %>% 
    dplyr::filter(variable == "quantity") %>% 
    dplyr::pull(estimate) %>% 
    as.numeric()
  
  expect_true(all(quantity == 90))
  
  duration <- result %>% 
    dplyr::filter(variable == "duration") %>% 
    dplyr::pull(estimate) %>% 
    as.numeric()
  
  expect_true(all(duration == 31))
  
  # snapshot testing allow us to check that the result has not changed since it was manually reviewed.
  # The study team manually reviewed the output for this test and then we add a snapshot expectation to 
  # alert us if it changes.
  filename <- tempfile()
  readr::write_csv(result, filename)
  expect_snapshot(cat(readr::read_file(filename)))
  
  CDMConnector::cdm_disconnect(cdm)
})



# Scenario 5: overlapping drugs starting prior to index
# all the same drug
# patient with MDD at 2020-01-01.
# Exp 1: 2019-12-01 to 2019-12-20.
# Exp 2: 2019-12-15 to 2020-01-20.
# Exp 3: 2020-01-10 to 2020-01-30.

# duration-test-overlapping-drugs-prior-to-index

test_that("runTreatmentDuration duration-test era gaps", {
  skip_on_ci()
  cdm <- cdmWithTestData("duration-test-overlapping-drugs-prior-to-index")
  
  # Here is what the test data looks like
  # cdm$person
  # person_id gender_concept_id year_of_birth month_of_birth day_of_birth birth_datetime race_concept_id
  # 4              8507          1965             NA           NA NA                           0
  # 
  # cdm$condition_occurrence
  # condition_occurrence_id person_id condition_concept_id condition_start_date  condition_end_date
  # 4                       4              4282316          2020-01-01           NA               
  
  # cdm$drug_exposure %>% 
  # select(person_id, drug_concept_id, drug_exposure_start_date, drug_exposure_end_date, quantity)
  
  # all drugs are ssri
  # these drug records overlap so we want to check that they are combined but only after index
  
  # person_id drug_concept_id drug_exposure_start_date drug_exposure_end_date quantity
  # 4        19127044 2019-12-01               2019-12-20                   60
  # 4        19127044 2019-12-15               2020-01-20                   20
  # 4        19127044 2020-01-10               2020-01-30                   10
  
  # Expected results: 
  # duration should be 1 month and quantity should be 10
  # only the last record should be used
  
  result <- runTreatmentDuration(
    cdm, 
    logger = log4r::logger(appenders = log4r::file_appender(tempfile())), 
    minCellCount = 0) 
  
  expect_true(nrow(result) >= 3)
  expect_true(all(c("group_name", "group_level") %in% names(result)))
  
  quantity <- result %>% 
    dplyr::filter(variable == "quantity") %>% 
    dplyr::pull(estimate) %>% 
    as.numeric()
  
  expect_true(all(quantity == 10))
  
  duration <- result %>% 
    dplyr::filter(variable == "duration") %>% 
    dplyr::pull(estimate) %>% 
    as.numeric()
  
  expect_true(all(duration == 21))
  
  # snapshot testing allow us to check that the result has not changed since it was manually reviewed.
  # The study team manually reviewed the output for this test and then we add a snapshot expectation to 
  # alert us if it changes.
  filename <- tempfile()
  readr::write_csv(result, filename)
  expect_snapshot(cat(readr::read_file(filename)))
  
  CDMConnector::cdm_disconnect(cdm)
})





