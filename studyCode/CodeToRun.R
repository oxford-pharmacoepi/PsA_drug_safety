#renv::activate()
#renv::restore()

library(DBI)
library(dplyr)
library(here)
library(omopgenerics)
library(CDMConnector)
library(OmopSketch)
library(CodelistGenerator)
library(CohortConstructor)
library(PatientProfiles)
library(CohortCharacteristics)
library(DrugUtilisation)
library(IncidencePrevalence)
library(RPostgres)
library(stringr)
library(clock)
library(purrr)
library(tidyr)
library(glmnet)
library(MatchIt)
library(broom)
library(stats)
library(ggplot2)

user<-Sys.getenv("DB_USER")
password<- Sys.getenv("DB_PASSWORD")
port<- Sys.getenv("DB_PORT")
host<- Sys.getenv("DB_HOST")

dbName <- "cprd"

db <- dbConnect(RPostgres::Postgres(),
                  dbname = "cdm_aurum_p22_001773",
                  port = port,
                  host = host,
                  user = user,
                  password = password)


# create cdm reference ----
cdm <- CDMConnector::cdmFromCon(con = db,
                                  cdmName = dbName,
                                  cdmSchema = "public",
                                  writeSchema = "results",
                                  writePrefix = "av_",
                                  achillesSchema = "results"
  )

min_cell_count <- 5
# Run the study
source(here("RunStudy.R"))

