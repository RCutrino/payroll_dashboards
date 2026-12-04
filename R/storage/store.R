# Store parquet unico: sostituisce la cache .rds per file.
#
# Logica:
#   - ogni riga nel parquet porta una colonna interna `_chiave` (basename + mtime + size)
#   - al caricamento si confrontano le chiavi dei PDF su disco con quelle già nel parquet
#   - si (ri)parsano solo i file nuovi o modificati
#   - i file rimossi dalla cartella vengono automaticamente esclusi
#
# Dipendenze: arrow, 03_parser_*.R, 04_canonical.R

STORE_FILE <- file.path(CARTELLA_DATI, "store.parquet")

# ── Registro dei parser ────────────────────────────────────────────────────────
# Chiave = valore restituito da rileva_software().
# Ogni parser è una funzione f(path) che restituisce un data.frame con colonne
# dello schema canonico; quelle mancanti vengono aggiunte come NA da
# applica_schema_canonico().
#
# Per aggiungere un nuovo software di paghe:
#   1. aggiungi chiave e regex in PATTERN_SOFTWARE (detector)
#   2. scrivi parse_<software>(path) nella cartella dei parser
#   3. aggiungi qui sotto la riga  <software> = parse_<software>
PARSER_MAP <- list(
  zucchetti   = parse_busta_paga,
  sconosciuto = function(path) {
    data.frame(
      file          = basename(path),
      tipo_busta    = "Sconosciuta",
      datore_lavoro = "Sconosciuto",
      errore        = "Software non riconosciuto o non supportato",
      stringsAsFactors = FALSE
    )
  }
)

# Sceglie il parser per un PDF; se il software non ha un parser, ripiega su "sconosciuto".
.parser_per <- function(path) {
  parser <- PARSER_MAP[[rileva_software(path)]]
  if (is.null(parser)) PARSER_MAP[["sconosciuto"]] else parser
}


# ── helpers interni ────────────────────────────────────────────────────────────

.chiave <- function(path) {
  info <- file.info(path)
  paste0(basename(path), "_", as.integer(info$mtime), "_", info$size)
}

.leggi_store <- function() {
  if (!file.exists(STORE_FILE)) return(NULL)
  store <- tryCatch(as.data.frame(read_parquet(STORE_FILE)), error = function(e) NULL)
  # schema cambiato (colonne mancanti): store obsoleto, forza riparsing
  if (!is.null(store) && !all(CAMPI_CANONICI %in% names(store))) return(NULL)
  store
}

.scrivi_store <- function(df) {
  dir.create(dirname(STORE_FILE), recursive = TRUE, showWarnings = FALSE)
  write_parquet(df, STORE_FILE)
}

# ── API pubblica ───────────────────────────────────────────────────────────────

# Sostituisce carica_tutti().
# Restituisce un data.frame con solo le colonne canoniche (chiave interna esclusa).
sincronizza_store <- function(paths, parser_fn = NULL) {
  # parer_fn = NULL: rileva il software e usa il parser corrispondente
  chiavi <- setNames(vapply(paths, .chiave, character(1)), paths)
  store        <- .leggi_store()
  chiavi_store <- if (!is.null(store)) unique(store[["_chiave"]]) else character(0)
  # righe ancora valide (file su disco, non modificati)
  store_ok <- if (!is.null(store))
    store[store[["_chiave"]] %in% chiavi, , drop = FALSE]
  else
    NULL
  # file da (ri)parsare
  da_parsare <- paths[!chiavi %in% chiavi_store]
  nuovi <- if (length(da_parsare) > 0) {
    righe <- lapply(da_parsare, function(p) {
      parser <- if (is.null(parser_fn)) .parser_per(p) else parser_fn
      r <- parser(p)
      r <- applica_schema_canonico(r)
      r[["_chiave"]] <- chiavi[[p]]
      r
    })
    do.call(rbind, righe)
  } else NULL
  aggiornato <- do.call(rbind, Filter(Negate(is.null), list(store_ok, nuovi)))
  if (!is.null(nuovi)) .scrivi_store(aggiornato)
  # restituisce solo le colonne canoniche, senza la chiave interna
  cols_presenti <- intersect(CAMPI_CANONICI, names(aggiornato))
  cols_mancanti <- setdiff(CAMPI_CANONICI, names(aggiornato))
  out <- aggiornato[, cols_presenti, drop = FALSE]
  for (col in cols_mancanti) out[[col]] <- NA
  out[, CAMPI_CANONICI, drop = FALSE]
}

# Reset manuale dello store (utile da UI o console).
resetta_store <- function() {
  if (file.exists(STORE_FILE)) file.remove(STORE_FILE)
  invisible(NULL)
}