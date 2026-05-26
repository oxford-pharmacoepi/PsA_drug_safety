renv::activate()
renv::restore()

library(omopgenerics)
library(CDMConnector)
library(CodelistGenerator)
library(CohortConstructor)
library(PhenotypeR)
library(DBI)
library(dplyr)
library(odbc)
library(RPostgres)
library(stringr)
library(here)

user<-Sys.getenv("DB_USER")
password<- Sys.getenv("DB_PASSWORD")
port<- Sys.getenv("DB_PORT")
host<- Sys.getenv("DB_HOST")

dbName <- "cprd"

db <- dbConnect(RPostgres::Postgres(),
                dbname = "cdm_gold_202507",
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

minCellCount <- 5
# Run the study
source(here("RunStudy.R"))
