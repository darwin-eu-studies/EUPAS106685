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


.systemInfo <- function() {
  si <- utils::sessionInfo()
  lines <- c()
  lines <- c(lines, "R version:")
  lines <- c(lines, si$R.version$version.string)
  lines <- c(lines, "")
  lines <- c(lines, "Platform:")
  lines <- c(lines, si$R.version$platform)
  lines <- c(lines, "")
  lines <- c(lines, "Locale:")
  lines <- c(lines, si$locale)
  lines <- c(lines, "")
  lines <- c(lines, "Attached base packages:")
  lines <- c(lines, paste("-", si$basePkgs))
  lines <- c(lines, "")
  lines <- c(lines, "Other attached packages:")
  for (pkg in si$otherPkgs) lines <- c(lines,
                                       paste("- ", pkg$Package, " (", pkg$Version, ")", sep = ""))
  return(paste(lines, collapse = "\n"))
}

#' Empty cdm in duckdb with test cdm data
#' 
#' Test cases are created using json files in the inst/test_cases folder of the study package.
#' 
#' @param testName A string with the name of the test to use. Call avaliable_tests() to see which names are available. 
#'
#' @return An empty cdm reference object with the requested test data loaded into it.
#' @export
#'
#' @examples
#' \dontrun{
#' availableTestCases()
#' #> "duration-test-gaps-group"         "duration-test-gaps"                            
#' #> "duration-test-ongoing-drug-use"   "duration-test-overlapping-drugs-prior-to-index"
#' #> "duration-test-overlapping-drugs"  "duration-test"                                 
#' #> "one-disc-perCohort"               "switch-test-person_1"                          
#' #> "switch-test-person_4"             "switch-test-person_5" 
#' 
#' cdm <- cdmWithTestData("duration-test-gaps")
#' }
cdmWithTestData <- function(testName) {
  testNames <- list.files(system.file("test_cases", "yaml", package = "P2C1008DUSMDD", mustWork = TRUE), pattern = ".yaml") |>
    fs::path_ext_remove()
  
  if (missing(testName)) {
    cli::cli_abort("test_name must be one of {paste(testNames, collapse = ', ')}")
  }

  checkmate::assertChoice(testName, choices = testNames)
  
  testFile <- system.file("test_cases", "yaml", paste0(testName, ".yaml"), package = "P2C1008DUSMDD", mustWork = TRUE)
  checkmate::assertFileExists(testFile)
  testData <- yaml::read_yaml(testFile)

  # Helper Functions ------------
  init <- function() {
    tableList <- list("PERSON", "DRUG_EXPOSURE", "OBSERVATION_PERIOD", "CONDITION_OCCURRENCE")
    templateSql <- "TRUNCATE TABLE @cdm_database_schema.@table_name;"
    sql <- ""
    for (i in 1:length(tableList)) {
      if (i == 1) {
        sql <- SqlRender::render(sql=templateSql, table_name = tableList[i])
      } else {
        sql <- paste(sql, SqlRender::render(sql=templateSql, table_name = tableList[i]), sep="\n")
      }
    }
    return(paste0(sql, "\n\n"))
  }

  nullify <- function(val) {
    returnVal <- ifelse(is.null(val), 'NULL', val)
    if (is.character(val)) {
      returnVal = paste0('\'', val, '\'')
    }
    return(returnVal)
  }

  create_person <- function(person) {
    templateSql <- "INSERT INTO @cdm_database_schema.PERSON (person_id, gender_concept_id, year_of_birth, race_concept_id, ethnicity_concept_id, person_source_value)
                  SELECT @person_id, @gender_concept_id, @year_of_birth, @race_concept_id, @ethnicity_concept_id, @person_source_value;"

    sql <- SqlRender::render(sql=templateSql,
                             person_id = person$person_id,
                             gender_concept_id = person$gender_concept_id,
                             year_of_birth = person$year_of_birth,
                             race_concept_id = person$race_concept_id,
                             ethnicity_concept_id = person$ethnicity_concept_id,
                             person_source_value = nullify(person$person_source_value))
    return(sql)
  }

  create_observation_period <- function(op) {
    templateSql <- "INSERT INTO @cdm_database_schema.OBSERVATION_PERIOD (observation_period_id, person_id, observation_period_start_date, observation_period_end_date, period_type_concept_id)
                  SELECT @observation_period_id, @person_id, '@observation_period_start_date', '@observation_period_end_date', @period_type_concept_id;"

    sql <- SqlRender::render(sql=templateSql,
                             observation_period_id = op$observation_period_id,
                             person_id = op$person_id,
                             observation_period_start_date = op$observation_period_start_date,
                             observation_period_end_date = op$observation_period_end_date,
                             period_type_concept_id = op$period_type_concept_id)
    return(sql)
  }

  create_drug_exposure <- function(de) {
    templateSql <- "INSERT INTO @cdm_database_schema.DRUG_EXPOSURE (drug_exposure_id, person_id, drug_concept_id, drug_exposure_start_date, drug_exposure_end_date, quantity, drug_type_concept_id)
                  SELECT @drug_exposure_id, @person_id, @drug_concept_id, '@drug_exposure_start_date', '@drug_exposure_end_date', @quantity, @drug_type_concept_id;"

    sql <- SqlRender::render(sql=templateSql,
                             drug_exposure_id = de$drug_exposure_id,
                             person_id = de$person_id,
                             drug_concept_id = de$drug_concept_id,
                             drug_exposure_start_date = de$drug_exposure_start_date,
                             drug_exposure_end_date = de$drug_exposure_end_date,
                             quantity = de$quantity,
                             drug_type_concept_id = de$drug_type_concept_id)
    return(sql)
  }

  create_condition_occurrence <- function (co) {
    templateSql <- "INSERT INTO @cdm_database_schema.CONDITION_OCCURRENCE (condition_occurrence_id, person_id, condition_concept_id, condition_start_date, condition_type_concept_id)
                  SELECT @condition_occurrence_id, @person_id, @condition_concept_id, '@condition_start_date', @condition_type_concept_id;"

    sql <- SqlRender::render(sql=templateSql,
                             condition_occurrence_id = co$condition_occurrence_id,
                             person_id = co$person_id,
                             condition_concept_id = co$condition_concept_id,
                             condition_start_date = co$condition_start_date,
                             condition_type_concept_id = co$condition_type_concept_id)
    return(sql)
  }

  sql <- init()
  
  # Person records
  if (!is.null(testData$cdm.person)) {
    for (p in seq_along(testData$cdm.person)) {
      sql <- paste(sql, create_person(testData$cdm.person[[p]]), sep="\n")
    }
  }
  # Observation period records
  if (!is.null(testData$cdm.observation_period)) {
    for (p in seq_along(testData$cdm.observation_period)) {
      sql <- paste(sql, create_observation_period(testData$cdm.observation_period[[p]]), sep="\n")
    }
  }
  # Drug exposure records
  if (!is.null(testData$cdm.drug_exposure)) {
    for (p in seq_along(testData$cdm.drug_exposure)) {
      sql <- paste(sql, create_drug_exposure(testData$cdm.drug_exposure[[p]]), sep="\n")
    }
  }
  # Condition occurrence records
  if (!is.null(testData$cdm.condition_occurrence)) {
    for (p in seq_along(testData$cdm.condition_occurrence)) {
      sql <- paste(sql, create_condition_occurrence(testData$cdm.condition_occurrence[[p]]), sep="\n")
    }
  }

  # create cdm and fill with test case data
  con <- DBI::dbConnect(duckdb::duckdb(CDMConnector::eunomia_dir("empty_cdm")))
  cdm <- CDMConnector::cdm_from_con(con, "main", "main", cdm_name = "test_cdm")

  SqlRender::render(sql, cdm_database_schema = "main") |>
    SqlRender::translate(targetDialect = "duckdb") |>
    SqlRender::splitSql() |>
    purrr::walk(~DBI::dbExecute(con, .))

  return(cdm)
}

#' List available test case names
#'
#' @return A character vector of available test cases that can be used with `cdmWithTestData()`
#' @export
#'
#' @examples
#' \dontrun{
#' availableTestCases()
#' #> "duration-test-gaps-group"         "duration-test-gaps"                            
#' #> "duration-test-ongoing-drug-use"   "duration-test-overlapping-drugs-prior-to-index"
#' #> "duration-test-overlapping-drugs"  "duration-test"                                 
#' #> "one-disc-perCohort"               "switch-test-person_1"                          
#' #> "switch-test-person_4"             "switch-test-person_5" 
#' }
availableTestCases <- function() {
  list.files(system.file("test_cases", "yaml", package = "P2C1008DUSMDD", mustWork = TRUE), pattern = ".yaml") |>
    fs::path_ext_remove()
}

