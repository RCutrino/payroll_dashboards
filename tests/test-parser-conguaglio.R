library(dplyr)
library(stringr)
source(file.path("R", "etl", "parser_zucchetti.R"))
source(file.path("R", "etl", "canonical.R"))

pagina <- data.frame(
  x = rep(1:4, 2),
  y = rep(c(10, 20), each = 4),
  text = c("IRPEF", "netta", "cong", "12,34",
           "IRPEF", "netta", "cong", "-5,00")
)
righe <- costruisci_righe(pagina)

conguaglio <- trova_valore_riga_somma(righe, "IRPEF netta cong")
stopifnot(isTRUE(all.equal(conguaglio, 7.34)))
stopifnot(identical(parse_importo("(5,00)"), -5), identical(parse_importo("-5,00"), -5))

df <- applica_schema_canonico(data.frame(file = "test.pdf"))
stopifnot(is.numeric(df$irpef_conguaglio), is.na(df$irpef_conguaglio))
