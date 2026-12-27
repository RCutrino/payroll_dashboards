# Contratto unico tra tutti i parser e lo store.

SCHEMA_CANONICO <- list(
  file                   = NA_character_,
  tipo_busta             = NA_character_,
  datore_lavoro          = NA_character_,
  data                   = as.Date(NA),
  anno                   = NA_integer_,
  mese_num               = NA_integer_,
  mese_label             = NA_character_,
  netto                  = NA_real_,
  lordo                  = NA_real_,
  trattenute             = NA_real_,
  contributi             = NA_real_,
  irpef                  = NA_real_,
  irpef_conguaglio       = NA_real_,
  trasferta              = NA_real_,
  rimborso_note_spese    = NA_real_,
  rimborso_730           = NA_real_,
  tfr_fondo_apertura     = NA_real_,
  tfr_rivalutazione      = NA_real_,
  tfr_imp_rival          = NA_real_,
  tfr_quota_anno         = NA_real_,
  tfr_quota_mese_azienda = NA_real_,
  fondo_tfr_mese         = NA_real_,
  fondo_base_dipendente  = NA_real_,
  fondo_base_azienda     = NA_real_,
  fondo_volontario       = NA_real_,
  ferie_maturate         = NA_real_,
  ferie_godute           = NA_real_,
  permessi_maturati      = NA_real_,
  permessi_goduti        = NA_real_,
  exfest_maturate        = NA_real_,
  exfest_godute          = NA_real_,
  errore                 = NA_character_
)

CAMPI_CANONICI <- names(SCHEMA_CANONICO)
CAMPI_NUMERICI <- c(
  "netto", "lordo", "trattenute", "contributi", "irpef", "irpef_conguaglio",
  "trasferta",
  "rimborso_note_spese",
  "rimborso_730",
  "tfr_fondo_apertura", "tfr_rivalutazione", "tfr_imp_rival",
  "tfr_quota_anno", "tfr_quota_mese_azienda",
  "fondo_tfr_mese", "fondo_base_dipendente",
  "fondo_base_azienda", "fondo_volontario",
  "ferie_maturate", "ferie_godute",
  "permessi_maturati", "permessi_goduti",
  "exfest_maturate", "exfest_godute"
)
# Porta qualsiasi output di parser allo schema canonico:
#   - aggiunge colonne mancanti come NA del tipo corretto
#   - rimuove colonne extra (es. ferie_rimanenti, periodo, ordine_periodo)
#   - coerce i tipi
#   - warning non bloccante per righe con errore != NA
applica_schema_canonico <- function(df) {
  for (campo in CAMPI_CANONICI) {
    if (!campo %in% names(df))
      df[[campo]] <- SCHEMA_CANONICO[[campo]]
  }
  df <- df[, CAMPI_CANONICI, drop = FALSE]
  df$anno      <- as.integer(df$anno)
  df$mese_num  <- as.integer(df$mese_num)
  df$data      <- as.Date(df$data)
  for (col in c("file", "tipo_busta", "datore_lavoro", "mese_label", "errore"))
    df[[col]] <- as.character(df[[col]])
  for (col in CAMPI_NUMERICI)
    df[[col]] <- as.numeric(df[[col]])
  n_err <- sum(!is.na(df$errore))
  if (n_err > 0)
    warning(n_err, " righe con errore di parsing — controlla la colonna `errore`")
  df
}