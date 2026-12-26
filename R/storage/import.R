# IMPORT: individua i PDF e coordina il caricamento dalla cache/parser.

lista_pdf <- function() {
  if (!dir.exists(CARTELLA_PDF)) dir.create(CARTELLA_PDF, recursive = TRUE)
  list.files(CARTELLA_PDF, 
             pattern = "\\.pdf$", 
             full.names = TRUE, 
             ignore.case = TRUE)
}

carica_tutti <- function() {
  files <- lista_pdf()
  if (length(files) == 0) return(NULL)
  sincronizza_store(files)
}

salva_upload_pdf <- function(upload, cartella = CARTELLA_PDF) {
  dir.create(cartella, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(cartella)) stop("Impossibile creare la cartella: ", cartella)

  risultati <- lapply(seq_len(nrow(upload)), function(i) {
    nome <- basename(upload$name[i])
    destinazione <- file.path(cartella, nome)
    if (!grepl("\\.pdf$", nome, ignore.case = TRUE)) {
      return(data.frame(file = nome, messaggio = "Formato non valido: carica solo PDF.",
                        ok = FALSE, stringsAsFactors = FALSE))
    }
    if (file.exists(destinazione)) {
      return(data.frame(file = nome, messaggio = "File già presente: non sovrascritto.",
                        ok = FALSE, stringsAsFactors = FALSE))
    }
    if (!file.exists(upload$datapath[i]) ||
        !file.copy(upload$datapath[i], destinazione, overwrite = FALSE)) {
      return(data.frame(file = nome, messaggio = "Impossibile copiare il file.",
                        ok = FALSE, stringsAsFactors = FALSE))
    }
    data.frame(file = nome, messaggio = "Caricato.", ok = TRUE,
               stringsAsFactors = FALSE)
  })

  do.call(rbind, risultati)
}
