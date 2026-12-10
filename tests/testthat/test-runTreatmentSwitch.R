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



# AD switch ----
for (i in 1:5) {
  skip_on_ci()
  test_that(glue::glue("switch-test-person-{i}"), {
    cdm <- cdmWithTestData(glue::glue("switch-test-person-{i}"))
    result <- runTreatmentSwitch(cdm, 
                                 logger = log4r::logger(appenders = log4r::file_appender(tempfile())),
                                 minCellCount = 0)
    expect_true(nrow(result) > 5)
    filename <- tempfile()
    readr::write_csv(result, filename)
    expect_snapshot(cat(readr::read_file(filename)))
    
    wideResult <- formatTreatmentSwitchResults(result, psycholeptics = F)
    expect_true(nrow(wideResult) > 5)
    
    filename <- tempfile()
    readr::write_csv(wideResult, filename)
    expect_snapshot(cat(readr::read_file(filename)))
    
    cdmDisconnect(cdm)
  })
}

# psycholeptic switch ----

for (i in 1:4) {
  test_that(glue::glue("psych-test-person-{i}"), {
    skip_on_ci()
    cdm <- cdmWithTestData(glue::glue("psych-test-person-{i}"))
    
    result <- runTreatmentSwitch(cdm, 
                                 logger = log4r::logger(appenders = log4r::file_appender(tempfile())),
                                 minCellCount = 0)
    expect_true(nrow(result) > 5)
    filename <- tempfile()
    readr::write_csv(result, filename)
    expect_snapshot(cat(readr::read_file(filename)))
    
    cdm$drug_exposure
    
    wideResult <- formatTreatmentSwitchResults(result, psycholeptics = T)
    expect_true(nrow(wideResult) > 5)
    
    filename <- tempfile()
    readr::write_csv(wideResult, filename)
    expect_snapshot(cat(readr::read_file(filename)))
    
    cdmDisconnect(cdm)
  })
}
