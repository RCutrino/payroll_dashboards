library(dplyr)
library(stringr)
source(file.path("R", "etl", "parser_zucchetti.R"))
source(file.path("R", "etl", "canonical.R"))

righe <- list(
  list(testo_norm = "frimborsida730", numeri = "123,45")
)

stopifnot(identical(trova_valore_riga_somma(righe, "Rimborsi da 730"), 123.45))

df <- applica_schema_canonico(data.frame(file = "test.pdf"))
stopifnot(is.numeric(df$rimborso_730), is.na(df$rimborso_730))
