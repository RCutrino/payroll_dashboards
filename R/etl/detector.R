# 02_detector.R
# Rileva il software che ha generato la busta paga.
# Restituisce una stringa-chiave usata da sincronizza_store() per scegliere il parser.
#
# Per aggiungere un nuovo software:
#   1. aggiungi una riga in PATTERN_SOFTWARE con chiave e regex
#   2. aggiungi il parser corrispondente in PARSER_MAP (05_store.R)

# Pattern ordinati per priorità: il primo match vince.
# La detection avviene sul testo grezzo della prima pagina (pdf_text()).
PATTERN_SOFTWARE <- list(
  zucchetti   = "Zucchetti\\s+spa",
  teamsystem  = "TeamSystem",          # ponytail: non verificato su PDF reale
  inaz        = "INAZ\\b",             # ponytail: non verificato su PDF reale
  passepartout = "Passepartout"        # ponytail: non verificato su PDF reale
)

# Rileva il software dal PDF. Ritorna la chiave (es. "zucchetti") o "sconosciuto".
rileva_software <- function(path) {
  testo <- tryCatch(
    paste(pdftools::pdf_text(path), collapse = "\n"),
    error = function(e) ""
  )
  for (software in names(PATTERN_SOFTWARE)) {
    if (grepl(PATTERN_SOFTWARE[[software]], testo, ignore.case = FALSE, perl = TRUE))
      return(software)
  }
  "sconosciuto"
}
