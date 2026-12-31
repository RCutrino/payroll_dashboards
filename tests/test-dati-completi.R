source(file.path("R", "app", "transform.R"))

d <- data.frame(
  file = c("complete.pdf", "missing-netto.pdf", "missing-lordo.pdf",
           "missing-trattenute.pdf", "missing-contributi.pdf",
           "infinite.pdf", "irpef-missing.pdf"),
  netto = c(100, NA, 100, 100, 100, Inf, 100),
  lordo = c(150, 150, NA, 150, 150, 150, 150),
  trattenute = c(50, 50, 50, NA, 50, 50, 50),
  contributi = c(20, 20, 20, 20, NA, 20, 20),
  errore = c(NA, "Valori mancanti: netto", "Valori mancanti: lordo",
             "Valori mancanti: trattenute", "Valori mancanti: contributi",
             NA, "Valori mancanti: irpef"),
  stringsAsFactors = FALSE
)

complete <- filtra_buste_complete(d)
stopifnot(identical(complete$file, c("complete.pdf", "irpef-missing.pdf")))
stopifnot(nrow(filtra_buste_complete(d[FALSE, ])) == 0)
stopifnot(is.null(filtra_buste_complete(NULL)))

trattenute <- data.frame(
  file = c("valide.pdf", "contributi-zero.pdf", "fondo-negativo.pdf",
           "altre-zero.pdf", "irpef-negativo.pdf"),
  trattenute = c(100, 100, 100, 100, 100),
  contributi = c(20, 0, 20, 20, 20),
  irpef = c(30, 30, 30, 30, -30),
  fondo_base_dipendente = c(10, 10, -5, 40, 10),
  fondo_volontario = c(5, 5, 0, 10, 5),
  errore = rep(NA_character_, 5),
  stringsAsFactors = FALSE
)

diagnosi <- aggiungi_avvisi_trattenute(trattenute)
stopifnot(is.na(diagnosi$errore[1]))
stopifnot(grepl("Contributo IVS", diagnosi$errore[2]))
stopifnot(is.na(diagnosi$errore[3]))
stopifnot(grepl("Altre trattenute", diagnosi$errore[4]))
stopifnot(is.na(diagnosi$errore[5]))
