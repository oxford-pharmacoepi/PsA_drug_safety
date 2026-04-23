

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
write.csv(y[[1]],row.names =FALSE,file=here("Codelist", "methotrexate.csv"))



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
write.csv(y[[1]],row.names =FALSE,file=here("Codelist", "sulfasalazine.csv"))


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
write.csv(y[[1]],row.names =FALSE, file=here("Codelist", "leflunomide.csv"))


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
write.csv(y[[1]],row.names =FALSE,file=here("Codelist", "hydroxychloroquine.csv"))
