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


test_that("cdmWithTestData works", {
  skip_on_ci()
  test_cases <- availableTestCases()
  
  expect_true(is.character(test_cases))
  expect_true(length(test_cases) > 2)
  
  test_name = "duration-test-gaps"
  cdm <- cdmWithTestData("duration-test-gaps")
  expect_s3_class(cdm, "cdm_reference")
  
  expect_true(nrow(dplyr::collect(cdm$person)) == 1)
  expect_true(nrow(dplyr::collect(cdm$observation_period)) == 1)
  expect_true(nrow(dplyr::collect(cdm$drug_exposure)) == 5)
  expect_true(nrow(dplyr::collect(cdm$condition_occurrence)) == 1)
  
  CDMConnector::cdm_disconnect(cdm)
})
