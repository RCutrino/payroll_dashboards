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

PARSER_MAP <- list(
  zucchetti    = parse_busta_paga,   # 03_parser.R
  sconosciuto  = function(path) {
    warning("Parser non disponibile per: ", basename(path))
    applica_schema_canonico(data.frame(
      file   = basename(path),
      errore = "Software non riconosciuto"
    ))
  }
  # teamsystem  = parse_teamsystem,  # aggiungere quando disponibile
  # inaz        = parse_inaz,        # aggiungere quando disponibile
)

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
sincronizza_store <- function(paths, parser_fn = parse_busta_paga) {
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
      r <- parser_fn(p)
      r <- applica_schema_canonico(r)   # 04_canonical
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