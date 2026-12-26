run_test <- function() {
  source(file.path("R", "storage", "import.R"))

  cartella <- tempfile("upload-pdf-")
  dir.create(cartella)
  on.exit(unlink(cartella, recursive = TRUE))

  pdf_singolo <- file.path(cartella, "source-one.pdf")
  pdf_multiplo <- file.path(cartella, "source-two.PDF")
  writeLines("pdf", pdf_singolo)
  writeLines("pdf", pdf_multiplo)

  upload <- data.frame(
    name = c("busta.pdf", "seconda.PDF"),
    datapath = c(pdf_singolo, pdf_multiplo),
    stringsAsFactors = FALSE
  )
  risultati <- salva_upload_pdf(upload, cartella)
  stopifnot(all(risultati$ok), file.exists(file.path(cartella, "busta.pdf")),
            file.exists(file.path(cartella, "seconda.PDF")))

  duplicato <- salva_upload_pdf(upload[1, , drop = FALSE], cartella)
  stopifnot(!duplicato$ok, grepl("non sovrascritto", duplicato$messaggio))

  non_pdf <- salva_upload_pdf(
    data.frame(name = "note.txt", datapath = pdf_singolo, stringsAsFactors = FALSE),
    cartella
  )
  stopifnot(!non_pdf$ok, !file.exists(file.path(cartella, "note.txt")))
}

run_test()
