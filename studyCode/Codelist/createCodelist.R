# Connect to CDM

# Load packages ------

renv::restore()

# load r packages
library(CodelistGenerator)
library(IncidencePrevalence)
library(here)
library(DBI)
library(dbplyr)
library(dplyr)
library(readr)
library(log4r)
library(stringr)
library(CDMConnector)
library(CohortConstructor)
library(CohortCharacteristics)
library(OmopSketch)
library(EpiStandard)
library(PatientProfiles)
library(omopgenerics)
library(CohortSurvival)

# database metadata and connection details -----
# The name/ acronym for the database
db_name<-"cdm_gold_202507"; server_dbi<-"cdm_gold_202507"
#db_name<-"THIN_be"; server_dbi<-Sys.getenv("DBI_THIN_be")
#db_name<-"THIN_es"; server_dbi <-Sys.getenv("DBI_THIN_es")
#db_name<-"THIN_it"; server_dbi <-Sys.getenv("DBI_THIN_it")
#db_name<-"THIN_ro"; server_dbi <-Sys.getenv("DBI_THIN_ro")
#db_name<-"THIN_uk"; server_dbi <-Sys.getenv("DBI_THIN_uk")
# Set output folder location -----
# the path to a folder where the results from this analysis will be saved
# to set the location within the project with folder called "ouput, we can use: here("output")
# but this file path could be set to somewhere else


# Specify databaseConnector connection details -----
# database connection details
# connect to database
user<-Sys.getenv("DB_USER")
password<- Sys.getenv("DB_PASSWORD")
port<- Sys.getenv("DB_PORT")
host<- Sys.getenv("DB_HOST")
#server_dbi<-"cdm_gold_202507"
#server_dbi<-Sys.getenv("DBI_THIN_be")
#server_dbi <-Sys.getenv("DBI_THIN_es")
#server_dbi <-Sys.getenv("DBI_THIN_it")
#server_dbi <-Sys.getenv("DBI_THIN_ro")
#server_dbi <-Sys.getenv("DBI_THIN_uk")


# Specify cdm_reference via DBI connection details -----
# In this study we also use the DBI package to connect to the database
# set up the dbConnect details below (see https://dbi.r-dbi.org/articles/dbi for more details)
# you may need to install another package for this (although RPostgres is included with renv in case you are using postgres)
db <- dbConnect(RPostgres::Postgres(),
                dbname = server_dbi,
                port = port,
                host = host,
                user = user,
                password = password)
# eg for postgres
# db <- dbConnect(RPostgres::Postgres(), dbname = server_dbi, port = port, host = host, user = user,
#                 password = password)


# Set database details -----
# The name of the schema that contains the OMOP CDM with patient-level data
cdm_database_schema<-"public_100k"

# The name of the schema where results tables will be created
results_database_schema<-"results"

# create cdm reference ----
cdm <- CDMConnector::cdmFromCon(con = db,
                                cdmName = db_name,
                                cdmSchema = cdm_database_schema,
                                writeSchema = results_database_schema,
                                writePrefix = "av")



#Get descendant codes of drug ingredients
#METHOTREXATE
x <- getDrugIngredientCodes(
  cdm,
  name = "methotrexate", 
  nameStyle = "{concept_code}_{concept_name}",
  doseForm = NULL,
  doseUnit = NULL,
  routeCategory = NULL,
  ingredientRange = c(1, Inf),
  type = "codelist"
)
y <- asCodelistWithDetails(x, cdm)
write.csv(y,row.names =FALSE,file=here("Codelist", "methotrexate.csv"))



#SULFASALAZINE
x <- getDrugIngredientCodes(
  cdm,
  name = "sulfasalazine", 
  nameStyle = "{concept_code}_{concept_name}",
  doseForm = NULL,
  doseUnit = NULL,
  routeCategory = NULL,
  ingredientRange = c(1, Inf),
  type = "codelist"
)
y <- asCodelistWithDetails(x, cdm)
write.csv(y,row.names =FALSE,file=here("Codelist", "sulfasalazine.csv"))


#Leflunomide
x <- getDrugIngredientCodes(
  cdm,
  name = "leflunomide", 
  nameStyle = "{concept_code}_{concept_name}",
  doseForm = NULL,
  doseUnit = NULL,
  routeCategory = NULL,
  ingredientRange = c(1, Inf),
  type = "codelist"
)
y <- asCodelistWithDetails(x, cdm)
write.csv(y,row.names =FALSE,file=here("Codelist", "leflunomide.csv"))


#Hydroxychloroquine
x <- getDrugIngredientCodes(
  cdm,
  name = "hydroxychloroquine", 
  nameStyle = "{concept_code}_{concept_name}",
  doseForm = NULL,
  doseUnit = NULL,
  routeCategory = NULL,
  ingredientRange = c(1, Inf),
  type = "codelist"
)
y <- asCodelistWithDetails(x, cdm)
write.csv(y,row.names =FALSE,file=here("Codelist", "hydroxychloroquine.csv"))
