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
