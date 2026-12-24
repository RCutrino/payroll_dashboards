# Store parquet unico: sostituisce la cache .rds per file.
#
# Logica:
#   - ogni riga porta `_chiave` (PDF + parser), `_software` e `_parser_fingerprint`
#   - al caricamento si confrontano le chiavi dei PDF su disco con quelle già nel parquet
#   - si (ri)parsano solo i file nuovi/modificati o gestiti da un parser cambiato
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

# Risolve il parser effettivo, incluso il fallback per software non supportati.
.software_per <- function(path) {
  software <- rileva_software(path)
  if (is.null(PARSER_MAP[[software]])) "sconosciuto" else software
}


# ── helpers interni ────────────────────────────────────────────────────────────

.fingerprint_files <- function(files) {
  files <- sort(files[file.exists(files)])
  if (length(files) == 0) return("")
  hashes <- tools::md5sum(files)
  paste(paste(basename(names(hashes)), unname(hashes), sep = ":"), collapse = "|")
}

.fingerprint_parser <- function(software, parser_file = file.path(
  "R", "etl", paste0("parser_", software, ".R")
)) {
  if (!file.exists(parser_file)) parser_file <- file.path("R", "storage", "store.R")
  .fingerprint_files(c(parser_file, file.path("R", "etl", "canonical.R")))
}

.chiave_file <- function(path) {
  info <- file.info(path)
  paste0(basename(path), "_", as.integer(info$mtime), "_", info$size)
}

.chiave <- function(path, software, fingerprint) {
  paste0(.chiave_file(path), "_", software, "_", fingerprint)
}

.fingerprint_detector <- function() {
  .fingerprint_files(file.path("R", "etl", "detector.R"))
}

.riga_store_file <- function(store, path) {
  if (is.null(store) || !"_chiave" %in% names(store)) return(integer(0))
  prefix <- paste0(.chiave_file(path), "_")
  righe <- which(startsWith(store[["_chiave"]], prefix))
  if (length(righe) == 0) integer(0) else tail(righe, 1)
}

.leggi_store <- function() {
  if (!file.exists(STORE_FILE)) return(NULL)
  store <- tryCatch(
    as.data.frame(read_parquet(STORE_FILE, mmap = FALSE)),
    error = function(e) NULL
  )
  # schema cambiato (colonne mancanti): store obsoleto, forza riparsing
  if (!is.null(store) &&
      !all(c(CAMPI_CANONICI, "_software", "_parser_fingerprint") %in% names(store)))
    return(NULL)
  store
}

.scrivi_store <- function(df) {
  dir.create(dirname(STORE_FILE), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(STORE_FILE, ".tmp")
  write_parquet(df, tmp)
  if (!file.rename(tmp, STORE_FILE)) stop("Impossibile aggiornare ", STORE_FILE)
}

# ── API pubblica ───────────────────────────────────────────────────────────────

# Sostituisce carica_tutti().
# Restituisce un data.frame con solo le colonne canoniche (chiave interna esclusa).
sincronizza_store <- function(paths, parser_fn = NULL) {
  store <- cronometra("lettura_store", .leggi_store())
  detector_fingerprint <- .fingerprint_detector()
  store_dirty <- FALSE
  if (!is.null(store)) {
    for (col in c("_software", "_parser_fingerprint", "_detector_fingerprint")) {
      if (!col %in% names(store)) {
        store[[col]] <- NA_character_
        store_dirty <- TRUE
      }
    }
  }
  if (!is.null(store) && nrow(store) > 0) {
    detector_da_verificare <- is.na(store[["_detector_fingerprint"]]) |
      store[["_detector_fingerprint"]] != detector_fingerprint
  } else {
    detector_da_verificare <- logical(0)
  }
  if (any(detector_da_verificare)) store_dirty <- TRUE
  software <- cronometra("detection", setNames(vapply(paths, function(path) {
    riga <- .riga_store_file(store, path)
    if (length(riga) == 1 &&
        !detector_da_verificare[riga] &&
        !is.na(store[["_software"]][riga])) {
      return(as.character(store[["_software"]][riga]))
    }
    .software_per(path)
  }, character(1)), paths))
  software_unici <- unique(unname(software))
  fingerprints <- setNames(
    vapply(software_unici, .fingerprint_parser, character(1)),
    software_unici
  )
  chiavi <- setNames(vapply(paths, function(path) {
    sw <- software[[path]]
    .chiave(path, sw, fingerprints[[sw]])
  }, character(1)), paths)
  chiavi_store <- if (!is.null(store)) unique(store[["_chiave"]]) else character(0)
  # righe ancora valide (file su disco, non modificati)
  store_ok <- if (!is.null(store))
    store[store[["_chiave"]] %in% chiavi, , drop = FALSE]
  else
    NULL
  if (!is.null(store_ok) && nrow(store_ok) > 0) {
    store_ok[["_detector_fingerprint"]] <- detector_fingerprint
  }
  if (!is.null(store) && nrow(store_ok) < nrow(store)) store_dirty <- TRUE
  # file da (ri)parsare
  da_parsare <- paths[!chiavi %in% chiavi_store]
  nuovi <- cronometra("parsing", if (length(da_parsare) > 0) {
    righe <- lapply(da_parsare, function(p) {
      parser <- if (is.null(parser_fn)) PARSER_MAP[[software[[p]]]] else parser_fn
      # sostituisce: r <- parser(p)
      r <- tryCatch(parser(p), error = function(e) data.frame(
        file = basename(p), tipo_busta = "Sconosciuta",
        datore_lavoro = "Sconosciuto",
        errore = paste("Impossibile leggere il PDF:", conditionMessage(e))))
      
      r <- applica_schema_canonico(r)
      # sostituisce: r[["_chiave"]] <- chiavi[[p]]
      r[["_chiave"]] <- ifelse(
        startsWith(coalesce(r$errore, ""), "Impossibile leggere"),
        NA_character_, chiavi[[p]])
      
      r[["_software"]] <- software[[p]]
      r[["_parser_fingerprint"]] <- fingerprints[[software[[p]]]]
      r[["_detector_fingerprint"]] <- detector_fingerprint
      r
    })
    do.call(rbind, righe)
  } else NULL, length(da_parsare))
  aggiornato <- do.call(rbind, Filter(Negate(is.null), list(store_ok, nuovi)))
  if (!is.null(nuovi) || store_dirty) 
    cronometra("scrittura_store", .scrivi_store(aggiornato),nrow(aggiornato))
  # restituisce solo le colonne canoniche, senza la chiave interna
  cols_presenti <- intersect(CAMPI_CANONICI, names(aggiornato))
  cols_mancanti <- setdiff(CAMPI_CANONICI, names(aggiornato))
  out <- aggiornato[, cols_presenti, drop = FALSE]
  for (col in cols_mancanti) out[[col]] <- NA
  out[, CAMPI_CANONICI, drop = FALSE]
}

# Reset manuale dello store (utile da UI o console).
resetta_store <- function() {
  if (file.exists(STORE_FILE) && !file.remove(STORE_FILE)) {
    stop("Impossibile rimuovere lo store: ", STORE_FILE)
  }
  invisible(NULL)
}
