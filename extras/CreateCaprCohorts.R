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


# Build the cohorts for objective 2:

# To estimate the duration of antidepressant use in patients with newly diagnosed 
# major depressive disorder who initiate treatment with antidepressants 
# (NSRIs, SSRIs, or other antidepressants),
# stratified by age group, sex, and country/database during the study period (2013 - 2022).

library(Capr)
con <- DBI::dbConnect(duckdb::duckdb(), CDMConnector::eunomia_dir("empty_cdm"))
cdm <- CDMConnector::cdm_from_con(con, "main", "main")

getIngredients <- function(pathToJson){
  jsonConcept <- jsonlite::read_json(pathToJson)
  ingredientsList <- c()
  for (i in  seq_along(jsonConcept$items)) {
    if (jsonConcept$items[[i]]$concept$CONCEPT_CLASS_ID == "Ingredient") {
      ingredientsList <- append(ingredientsList, jsonConcept$items[[i]]$concept$CONCEPT_ID)
    }
  }
  return(ingredientsList)
}

ssri_ingredients <- getIngredients(system.file("drug_concepts/ssri.json", package = "P2C1008DUSMDD", mustWork = TRUE))
nsri_ingredients <- getIngredients(system.file("drug_concepts/nsri.json", package = "P2C1008DUSMDD", mustWork = TRUE))
other_ad_ingredients <- getIngredients(system.file("drug_concepts/otherAds.json", package = "P2C1008DUSMDD", mustWork = TRUE))

ssri <- cs(descendants(ssri_ingredients),
           name = "ssri") |> getConceptSetDetails(con, "main")

nsri <- cs(descendants(nsri_ingredients),
          name = "nsri") |> getConceptSetDetails(con, "main")

other_ad <- cs(descendants(other_ad_ingredients),
              name = "other_ad") |> getConceptSetDetails(con, "main")

mdd <- cs(descendants(4154391,4176002,4282096,4282316, 4307111,4336957,36714389,36715000,37111697,42872722),
          exclude(4025677, 35615154, 4263748, 4269493),
          name = "MDD_diagnosis") |> getConceptSetDetails(con, "main")

DBI::dbDisconnect(con, shutdown = T)

drug_cohort <- function(drugConceptSet, eraGap) {
  ch <- cohort(
    entry = entry(
      drugExposure(drugConceptSet, age(gte(12L)), startDate(bt(as.Date("2013-01-01"), as.Date("2022-12-31")))),
      observationWindow = continuousObservation(priorDays = 365),
      primaryCriteriaLimit = "All",
      qualifiedLimit = "All"
    ),
    attrition = Capr::attrition(
      'prior_mdd' = withAll(atLeast(1, 
                                    query = conditionOccurrence(mdd),
                                    aperture = duringInterval(
                                      startWindow = eventStarts(a = -Inf, b = 0, index = "startDate")
                                    ))),
      expressionLimit = "First" 
    ),
    exit = exit(
      endStrategy = Capr::drugExit(drugConceptSet, persistenceWindow = eraGap)
    )
  )
}

fs::dir_create(here::here("inst", "cohorts", "initiation_of_ad_after_mdd_dx"))

for (drugConceptSet in list(ssri, nsri, other_ad)) {
  for (eraGap in c(7, 14, 21)) {
    ch <- drug_cohort(ssri, 7)
    ch <- drug_cohort(drugConceptSet, eraGap)
    Capr::writeCohort(ch, here::here("inst", "cohorts", "initiation_of_ad_after_mdd_dx", 
                                     glue::glue("{drugConceptSet@Name}_mdd_with_era_gap_{sprintf('%02d',eraGap)}.json")))
  }
}

# These cohorts are the same as the prior ones except that they have a surveillance window
# This refers to time added on to the end of the drug end date

drug_cohort_extended <- function(drugConceptSet, eraGap) {
  ch <- cohort(
    entry = entry(
      drugExposure(drugConceptSet, age(gte(12L)), startDate(bt(as.Date("2013-01-01"), as.Date("2022-12-31")))),
      observationWindow = continuousObservation(priorDays = 365),
      primaryCriteriaLimit = "All",
      qualifiedLimit = "All"
    ),
    attrition = Capr::attrition(
      'prior_mdd' = withAll(atLeast(1, 
                                    query = conditionOccurrence(mdd),
                                    aperture = duringInterval(
                                      startWindow = eventStarts(a = -Inf, b = 0, index = "startDate")
                                    ))),
      expressionLimit = "First" 
    ),
    exit = exit(
      endStrategy = Capr::drugExit(drugConceptSet, persistenceWindow = eraGap, surveillanceWindow = eraGap)
    )
  )
}

fs::dir_create(here::here("inst", "cohorts", "initiation_of_ad_after_mdd_dx_with_surveillance_window"))

for (drugConceptSet in list(ssri, nsri, other_ad)) {
  for (eraGap in c(7, 14, 21)) {
    ch <- drug_cohort_extended(drugConceptSet, eraGap)
    Capr::writeCohort(ch, here::here("inst", "cohorts", "initiation_of_ad_after_mdd_dx_with_surveillance_window", 
                                     glue::glue("{drugConceptSet@Name}_mdd_with_era_gap_and_extension_{sprintf('%02d',eraGap)}.json")))
  }
}
