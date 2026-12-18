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
