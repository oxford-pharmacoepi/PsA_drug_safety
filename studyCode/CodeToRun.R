# renv::activate()
# renv::restore()

library(DBI)
library(dplyr)
library(here)
library(CDMConnector)
library(omopgenerics)
library(OmopSketch)
library(CodelistGenerator)
library(CohortConstructor)
library(PatientProfiles)
library(CohortCharacteristics)
library(DrugUtilisation)
library(PhenotypeR)
library(odbc)
library(RPostgres)
library(clock)

library(tidyr)
library(purrr)
library(broom)
library(stringr)

library(cli)

library(DBI)
library(CDMConnector)
library(RPostgres)

user<-Sys.getenv("DB_USER")
password<- Sys.getenv("DB_PASSWORD")
port<- Sys.getenv("DB_PORT")
host<- Sys.getenv("DB_HOST")

dbName <- "cprd_100k"

db <- dbConnect(RPostgres::Postgres(),
                dbname = "cdm_gold_202507",
                port = port,
                host = host,
                user = user,
                password = password)


# create cdm reference ----
cdm <- CDMConnector::cdmFromCon(con = db,
                                cdmName = dbName,
                                cdmSchema = "public_100k",
                                writeSchema = "results",
                                writePrefix = "av_", 
                                achillesSchema = "results"
)

minCellCount <- 5
# Run the study
source(here("RunStudy.R"))
