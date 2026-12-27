library(dplyr)
library(stringr)
source(file.path("R", "etl", "parser_zucchetti.R"))
source(file.path("R", "etl", "canonical.R"))

righe <- list(
  list(testo_norm = "firpefnettacong", numeri = "12,34"),
  list(testo_norm = "firpefnettacong", numeri = "5,00")
)

stopifnot(identical(trova_valore_riga_somma(righe, "IRPEF netta cong"), 17.34))

df <- applica_schema_canonico(data.frame(file = "test.pdf"))
stopifnot(is.numeric(df$irpef_conguaglio), is.na(df$irpef_conguaglio))
