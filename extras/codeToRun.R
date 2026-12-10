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


# *******************************************************
# -----------------INSTRUCTIONS -------------------------
# *******************************************************
#
# This CodeToRun.R is the code to open, edit and run.
#
# Below you will find 2 sections: the 1st is for installing the study package and its dependencies,
# the 2nd for running the package.
#
# In section 2 below, you will also need to update the code to use your site specific values. Please scroll
# down for specific instructions.
#
#
# *******************************************************
# SECTION 1: Installing
# *******************************************************
#
# 1. See the instructions at https://ohdsi.github.io/Hades/rSetup.html for configuring your R environment, including Java and RStudio.
#
# 2. In RStudio, create a new project by cloning this repository.
#
# 3. Install renv package
# install.packages("renv")
#
# 4. Build the local library. This may take a while:
# renv::restore()
#
# 5. Build the R package in the Build menu  -> Install

# *******************************************************
# SECTION 2: Running the package -------------------------------------------------------------------------------
# *******************************************************
#
# Edit the variables below to the correct values for your environment:

# database metadata and connection details -----
# The name/ acronym for the database
# Use the database name agreed for the study.
cdmName <- "database_name"

# Database connection details -----
# In this study we also use the DBI package to connect to the database
# set up the dbConnect details below (see https://dbi.r-dbi.org/articles/dbi for
# more details)
# you may need to install another package for this
# Example for PostgreSQL. Replace all values with local environment-specific
# values before running the study.
connectionDetails <- list(
  dbname = Sys.getenv("CDM_DBNAME"),
  port = as.integer(Sys.getenv("CDM_PORT")),
  host = Sys.getenv("CDM_HOST"),
  user = Sys.getenv("DBMS_USERNAME")
)
connectionDetails[["password"]] <- Sys.getenv("DBMS_PASSWORD")
conn <- do.call(
  DBI::dbConnect,
  c(list(drv = RPostgres::Postgres()), connectionDetails)
)

# The name of the schema that contains the OMOP CDM with patient-level data
# cdmSchema = c(catalog = "some_catalog", schema = "cdm") # another option if you have a catalog like in sql server or snowflake
cdmSchema <- "cdm"

# The name of the schema where results tables will be created
# add a prefix so that all tables created during the study will have a prefix.
# for some datatbase systems you may need to specify a catalog as well.
# writeSchema <- c(catalog = "cdm", schema = "runstudy", prefix = "mdd_tmp_")
writeSchema <- c(schema = "runstudy", prefix = "mdd_tmp_")


# Ouput Directory: where should results be saved?
outputDir <- here::here(glue::glue("results_{cdmName}"))

# minimum counts that can be displayed according to data governance
minCellCount <- 5

# create the cdm object
cdm <- CDMConnector::cdmFromCon(
  conn, 
  cdmSchema = cdmSchema,
  writeSchema = writeSchema,
  cdmVersion = "5.3",
  cdmName = cdmName)


# check that the cdm object can be used to query the data
# dplyr::count(cdm$person)

# debugonce(P2C1008DUSMDD::runStudy)

P2C1008DUSMDD::runStudy(
  cdm,
  outputDir = outputDir,
  runPatientCharacterisation = TRUE,
  runTreatmentInitiation = T,
  runTreatmentSwitch = T,
  runDuration = T,
  minCellCount = minCellCount)


# Some code to clean up temp tables used in the study. If you used a prefix this will only be tables in starting with the prefix
# tables_to_drop <- CDMConnector::listTables(conn, schema = writeSchema)
# CDMConnector::dropTable(cdm, tables_to_drop)
# DBI::dbDisconnect(conn)
