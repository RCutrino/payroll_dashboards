# ══════════════════════════════════════════════════════════════════════════════
#  PARSER ZUCCHETTI
# ══════════════════════════════════════════════════════════════════════════════

# Converte importo italiano "1.234,56" o "1.234,56€" → 1234.56
parse_importo <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x) || x == "") return(NA_real_)
  x <- str_trim(x)
  negativo <- grepl("^-|^\\(", x)
  x <- gsub("[^0-9,.]", "", x)
  x <- str_replace_all(x, "\\.", "")
  x <- str_replace(x, ",", ".")
  valore <- suppressWarnings(as.numeric(x))
  if (is.na(valore)) return(NA_real_)
  if (negativo) valore <- -abs(valore)
  valore
}

# Normalizza un testo per il confronto: minuscolo, solo lettere/numeri
pulisci_token <- function(x) {
  str_replace_all(tolower(x), "[^a-zà-ÿ0-9./']", "")
}

# Zucchetti a volte scrive lo spazio come lettera "s" nei titoli in maiuscolo
varianti_etichetta <- function(pattern) {
  p <- tolower(pattern)
  unique(c(pulisci_token(p), pulisci_token(str_replace_all(p, " ", "s"))))
}

REGEX_NUMERO <- "^(-|\\()?[\\d\\.]+,\\d{2}\\)?$"

# Le "ore" (ferie, permessi) usano 5 decimali (es. "37,33333"), non 2 come
# gli importi in euro: serve un regex separato per riconoscerle.
REGEX_ORE <- "^[0-9]+,[0-9]{5}$"

# Wrapper su pdf_data() che forza la colonna testo a UTF-8
leggi_pagine_pdf <- function(path) {
  pagine_raw <- tryCatch(pdf_data(path), error = function(e) NULL)
  if (is.null(pagine_raw)) return(NULL)
  lapply(pagine_raw, function(pg) {
    if (nrow(pg) > 0 && "text" %in% names(pg)) {
      pg$text <- enc2utf8(as.character(pg$text))
    }
    pg
  })
}

# Raggruppa le parole di una pagina in "righe" (stessa altezza y, tolleranza
# di qualche punto), ricostruendo la struttura visiva a tabella del documento.
costruisci_righe <- function(pagina, tol_y = 3) {
  if (nrow(pagina) == 0) return(list())
  pagina <- pagina[order(pagina$y, pagina$x), ]
  gruppo <- cumsum(c(TRUE, diff(pagina$y) > tol_y))
  gruppi <- split(pagina, gruppo)
  lapply(gruppi, function(r) {
    r <- r[order(r$x), ]
    testo_pulito <- gsub("[^0-9,.()-]", "", r$text, perl = TRUE)
    is_numero <- grepl(REGEX_NUMERO, testo_pulito, perl = TRUE)
    numeri <- testo_pulito[is_numero]
    numeri_x <- r$x[is_numero]
    is_ora <- grepl(REGEX_ORE, testo_pulito, perl = TRUE)
    ore   <- testo_pulito[is_ora]
    ore_x <- r$x[is_ora]
    list(
      y          = r$y[1],
      testo_norm = pulisci_token(paste(r$text, collapse = "")),
      numeri     = numeri,
      numeri_x   = numeri_x,
      ore        = ore,
      ore_x      = ore_x,
      x          = r$x,      # posizione orizzontale di ogni parola (per estrarre testo per colonna)
      parole     = r$text    # parole originali della riga, nello stesso ordine di `x`
    )
  })
}

# Cerca un'etichetta a due colonne il cui VALORE (testo, non numero) è sulla
# riga subito sotto, nella stessa posizione orizzontale o più a destra —
# esattamente come il blocco T.F.R., ma qui il valore è testo (es. il nome
# del datore di lavoro sotto "Ragione Sociale") invece che un importo.
trova_testo_colonna_sotto <- function(righe, pattern, tolleranza_x = 15) {
  varianti <- varianti_etichetta(pattern)
  n <- length(righe)
  for (i in seq_len(n)) {
    rg <- righe[[i]]
    if (!any(str_detect(rg$testo_norm, fixed(varianti)))) next
    # individua la posizione x dell'etichetta cercata tra le parole della riga
    parole_norm <- pulisci_token(rg$parole)
    idx_lbl <- which(sapply(parole_norm, function(p) any(str_detect(p, fixed(varianti)))))
    if (length(idx_lbl) == 0 || i >= n) next
    x_soglia <- min(rg$x[idx_lbl]) - tolleranza_x
    r2 <- righe[[i + 1]]
    valore_parole <- r2$parole[r2$x >= x_soglia]
    if (length(valore_parole) == 0) next
    valore <- str_trim(paste(valore_parole, collapse = " "))
    if (nchar(valore) > 0) return(valore)
  }
  NA_character_
}

# Cerca un'etichetta il cui VALORE sta sulla stessa riga (o, se la riga
# etichetta non contiene numeri, sulla riga subito sotto). 
# Prende il numero in posizione `num_index` tra quelli trovati sulla riga.
# `richiede`/`escludi`: testo che la riga deve contenere/non contenere, per
# distinguere due varianti dello stesso codice voce.
trova_valore_riga <- function(righe, pattern, num_index = -1, guarda_sotto = TRUE,
                              richiede = NULL, escludi = NULL, righe_sotto = 1) {
  varianti <- varianti_etichetta(pattern)
  n <- length(righe)
  for (i in seq_len(n)) {
    if (!any(str_detect(righe[[i]]$testo_norm, fixed(varianti)))) next
    if (!is.null(richiede) && !str_detect(righe[[i]]$testo_norm, fixed(pulisci_token(richiede)))) next
    if (!is.null(escludi) && str_detect(righe[[i]]$testo_norm, fixed(pulisci_token(escludi)))) next
    numeri <- righe[[i]]$numeri
    if (length(numeri) == 0 && guarda_sotto) {
      # `righe_sotto` > 1: salta righe intermedie senza importi (es. riga "Permessi")
      for (k in seq_len(min(righe_sotto, n - i))) {
        numeri <- righe[[i + k]]$numeri
        if (length(numeri) > 0) break
      }
    }
    if (length(numeri) == 0) next
    idx <- if (num_index < 0) length(numeri) + num_index + 1 else num_index
    idx <- max(1, min(idx, length(numeri)))
    val <- parse_importo(numeri[idx])
    if (str_starts(numeri[idx], "\\(")) val <- -abs(val)
    return(val)
  }
  NA_real_
}

# Variante che SOMMA tutte le righe che corrispondono, invece di fermarsi
# alla prima. Serve per le voci dove un conguaglio può generare due
# righe con lo stesso codice/descrizione nello stesso cedolino. 
# NON va usata per voci che devono restare un valore singolo.
trova_valore_riga_somma <- function(righe, pattern, num_index = -1, guarda_sotto = TRUE,
                                    richiede = NULL, escludi = NULL) {
  varianti <- varianti_etichetta(pattern)
  n <- length(righe)
  totale <- NA_real_
  for (i in seq_len(n)) {
    if (!any(str_detect(righe[[i]]$testo_norm, fixed(varianti)))) next
    if (!is.null(richiede) && !str_detect(righe[[i]]$testo_norm, fixed(pulisci_token(richiede)))) next
    if (!is.null(escludi) && str_detect(righe[[i]]$testo_norm, fixed(pulisci_token(escludi)))) next
    numeri <- righe[[i]]$numeri
    if (length(numeri) == 0 && guarda_sotto && i < n) numeri <- righe[[i + 1]]$numeri
    if (length(numeri) == 0) next
    idx <- if (num_index < 0) length(numeri) + num_index + 1 else num_index
    idx <- max(1, min(idx, length(numeri)))
    val <- parse_importo(numeri[idx])
    if (str_starts(numeri[idx], "\\(")) val <- -abs(val)
    if (!is.na(val)) totale <- coalesce(totale, 0) + val
  }
  totale
}

# Per le tabelle con PIÙ colonne sulla stessa riga di intestazione (es. il
# recap "T.F.R." a fine busta: F.do 31/12 | Rivalutaz. | Quota anno | TFR a
# fondi | Anticipi, tutti in un'unica riga): la riga giusta è quella che
# contiene sia la prima colonna nota sia quella cercata; il valore si prende
# per POSIZIONE di colonna sulla riga sotto.
trova_valore_colonna <- function(righe, colonne, nome_colonna,
                                 guarda_sotto = TRUE, tolleranza_x = 40) {
  
  idx_col <- match(nome_colonna, colonne)
  if (is.na(idx_col)) return(NA_real_)
  var_prima  <- varianti_etichetta(colonne[1])
  var_target <- varianti_etichetta(nome_colonna)
  n <- length(righe)
  for (i in seq_len(n)) {
    rg <- righe[[i]]
    testo <- rg$testo_norm
    # Deve essere la riga dell'intestazione TFR
    if (!any(str_detect(testo, fixed(var_prima)))) next
    if (!any(str_detect(testo, fixed(var_target)))) next
    # Trova la posizione X approssimativa dell'intestazione target.
    parole_norm <- pulisci_token(rg$parole)
    idx_target <- which(sapply(parole_norm, function(p) {
      any(str_detect(p, fixed(var_target)))
    })
    )
    # Se l'etichetta è composta da più parole (es. F.do 31/12),
    # cerchiamo la sua posizione nel testo concatenato.
    x_target <- NA_real_
    if (length(idx_target) > 0) {
      x_target <- mean(rg$x[idx_target])
    } else {
      # Ricerca tramite testo concatenato.
      testo_parole <- paste0(rg$parole, collapse = "")
      testo_parole_norm <- pulisci_token(testo_parole)
      pos <- str_locate(testo_parole_norm,
                        fixed(var_target[1])
      )
      if (!is.na(pos[1, 1])) {
        # Costruiamo gli intervalli di caratteri occupati dalle parole
        # per associare il testo alla relativa coordinata X.
        lunghezze <- nchar(pulisci_token(rg$parole))
        fine <- cumsum(lunghezze)
        inizio <- c(1, head(fine, -1) + 1)
        coinvolte <- which(fine >= pos[1, 1] & inizio <= pos[1, 2])
        if (length(coinvolte) > 0) {
          x_target <- mean(rg$x[coinvolte])
        }
      }
    }
    if (is.na(x_target)) next
    # Riga dei valori
    if (!guarda_sotto || i >= n) next
    r2 <- righe[[i + 1]]
    if (length(r2$numeri) == 0) next
    # Trova il numero orizzontalmente più vicino all'intestazione
    distanze <- abs(r2$numeri_x - x_target)
    idx <- which.min(distanze)
    # Evita associazioni assurde tra colonne molto lontane
    if (distanze[idx] > tolleranza_x) next
    return(parse_importo(r2$numeri[idx]))
  }
  NA_real_
}

COLONNE_TFR <- c("F.do 31/12", "Rivalutaz.", "Imp.rival.", "Quota anno", "TFR a fondi", "Anticipi")

# Ferie/permessi: intestazione ("Residuo AP | Maturato | Goduto | Saldo") su
# una riga, poi ogni voce (es. "Ferie", "Perm.Ex-Fs") su una riga SEPARATA
# sotto — diversamente dal blocco T.F.R., qui non è la riga immediatamente
# successiva all'intestazione, quindi cerchiamo la posizione x della colonna
# nell'intestazione e POI, separatamente, cerchiamo la riga della voce
# (es. "Ferie") e prendiamo il suo valore più vicino a quella x.
COLONNE_ORE <- c("Residuo AP", "Maturato", "Goduto", "Saldo")

trova_ore_colonna <- function(righe, riga_pattern, nome_colonna, escludi = NULL, tolleranza_x = 40) {
  var_prima  <- varianti_etichetta(COLONNE_ORE[1])
  var_target <- varianti_etichetta(nome_colonna)
  x_target <- NA_real_
  for (rg in righe) {
    if (any(str_detect(rg$testo_norm, fixed(var_prima))) &&
        any(str_detect(rg$testo_norm, fixed(var_target)))) {
      parole_norm <- pulisci_token(rg$parole)
      idx_p <- which(sapply(parole_norm, function(p) any(str_detect(p, fixed(var_target)))))
      if (length(idx_p) > 0) { x_target <- mean(rg$x[idx_p]); break }
    }
  }
  if (is.na(x_target)) return(NA_real_)
  
  var_riga <- varianti_etichetta(riga_pattern)
  for (rg in righe) {
    if (!any(str_detect(rg$testo_norm, fixed(var_riga)))) next
    if (!is.null(escludi) && str_detect(rg$testo_norm, fixed(pulisci_token(escludi)))) next
    if (length(rg$ore) == 0) next
    distanze <- abs(rg$ore_x - x_target)
    idx <- which.min(distanze)
    if (distanze[idx] > tolleranza_x) next
    return(parse_importo(rg$ore[idx]))
  }
  NA_real_
}

MESI_IT <- c(gennaio=1, febbraio=2, marzo=3, aprile=4, maggio=5, giugno=6,
             luglio=7, agosto=8, settembre=9, ottobre=10, novembre=11, dicembre=12)

# ── Data della busta: 1) dal contenuto del PDF, 2) fallback dal nome file ──────
trova_data_busta <- function(righe_per_pagina, nome_file) {
  tutte_le_righe <- do.call(c, righe_per_pagina)
  for (rg in tutte_le_righe) {
    m <- str_match(rg$testo_norm,
                   paste0("(", paste(names(MESI_IT), collapse = "|"), ")(20\\d{2})"))
    if (!is.na(m[1, 1])) return(make_date(as.integer(m[1, 3]), MESI_IT[m[1, 2]], 1))
  }
  # Fallback: nomi tipo "26-5.pdf" -> maggio 2026, "25-11.pdf" -> novembre 2025
  mf <- str_match(basename(nome_file), "^(\\d{2})-(\\d{1,2})")
  if (!is.na(mf[1, 1])) {
    anno <- 2000 + as.integer(mf[1, 2]); mese <- as.integer(mf[1, 3])
    if (mese == 13L && str_detect(tolower(basename(nome_file)), "^\\d{2}-13\\s*ma")) {
      return(make_date(anno, 12, 1))
    }
    if (mese >= 1 && mese <= 12) return(make_date(anno, mese, 1))
  }
  as.Date(NA)
}

# ── Tipo di busta: ordinaria, tredicesima o quattordicesima ────────────────────
determina_tipo_busta <- function(nome_file, righe_per_pagina) {
  nome <- tolower(basename(nome_file))
  testo_norm <- paste(sapply(do.call(c, righe_per_pagina), function(r) r$testo_norm), collapse = " ")
  if (str_detect(nome, "13\\s*ma") || str_detect(testo_norm, "13esimamensilita|tredicesima")) 
    return("13\u00aa")
  if (str_detect(nome, "14\\s*ma") || str_detect(testo_norm, "14esimamensilita|quattordicesima")) 
    return("Ordinaria + 14\u00aa")
  "Ordinaria"
}

parse_busta_paga <- function(path) {
  nome_file <- basename(path)
  pagine_raw <- leggi_pagine_pdf(path)
  if (is.null(pagine_raw) || length(pagine_raw) == 0) {
    return(tibble(file = nome_file, tipo_busta = "Sconosciuta", datore_lavoro = "Sconosciuto", data = as.Date(NA),
                  anno = NA_integer_, mese_num = NA_integer_, mese_label = NA_character_,
                  netto = NA_real_, lordo = NA_real_, trattenute = NA_real_,
                  contributi = NA_real_, irpef = NA_real_, irpef_conguaglio = NA_real_,
                  trasferta = NA_real_,
                  rimborso_note_spese = NA_real_,
                  rimborso_730 = NA_real_,
                  tfr_fondo_apertura = NA_real_, tfr_rivalutazione = NA_real_,
                  tfr_imp_rival = NA_real_, tfr_quota_anno = NA_real_, tfr_quota_mese_azienda = NA_real_,
                  fondo_tfr_mese = NA_real_, fondo_base_dipendente = NA_real_,
                  fondo_base_azienda = NA_real_, fondo_volontario = NA_real_,
                  ferie_maturate = NA_real_, ferie_godute = NA_real_, ferie_rimanenti = NA_real_,
                  permessi_maturati = NA_real_, permessi_goduti = NA_real_, permessi_rimanenti = NA_real_,
                  errore = "Impossibile leggere il PDF"))
  }
  righe_per_pagina <- lapply(pagine_raw, costruisci_righe)
  
  data_bp    <- trova_data_busta(righe_per_pagina, path)
  tipo_busta <- determina_tipo_busta(path, righe_per_pagina)
  datore_lavoro <- trova_testo_colonna_sotto(righe_per_pagina[[1]], "Ragione Sociale")
  
  cerca_riga <- function(pattern, ...) {
    for (righe in righe_per_pagina) {
      v <- trova_valore_riga(righe, pattern, ...)
      if (!is.na(v)) return(v)
    }
    NA_real_
  }
  
  cerca_riga_somma <- function(pattern, ...) {
    totale <- NA_real_
    for (righe in righe_per_pagina) {
      v <- trova_valore_riga_somma(righe, pattern, ...)
      if (!is.na(v)) totale <- coalesce(totale, 0) + v
    }
    totale
  }
  
  netto              <- cerca_riga("NETTO DEL MESE", righe_sotto = 3)
  totale_competenze  <- cerca_riga("TOTALE COMPETENZE")
  totale_trattenute  <- cerca_riga("TOTALE TRATTENUTE")
  contributi         <- cerca_riga("Contributo IVS")
  irpef_conguaglio <- cerca_riga_somma("IRPEF netta cong")
  irpef_ordinaria <- cerca_riga_somma("Ritenute IRPEF")
  irpef <- if (is.na(irpef_ordinaria) && is.na(irpef_conguaglio)) NA_real_ else
    coalesce(irpef_ordinaria, 0) + coalesce(irpef_conguaglio, 0)
  trasferta          <- cerca_riga("Trasferta Italia MP")
  rimborso_note_spese <- cerca_riga("Rimborso Note Spese")
  rimborso_730       <- cerca_riga_somma("Rimborsi da 730")
  
  # ── Ferie e permessi (ore) —──—──—──—──—──—──—──—──—──—──—──—──—──—──—──—──—──
  cerca_ore <- function(riga_pattern, nome_colonna, ...) {
    for (righe in righe_per_pagina) {
      v <- trova_ore_colonna(righe, riga_pattern, nome_colonna, ...)
      if (!is.na(v)) return(v)
    }
    NA_real_
  }
  
  ferie_maturate    <- cerca_ore("Ferie", "Maturato")
  ferie_godute      <- cerca_ore("Ferie", "Goduto")
  exfest_maturate   <- cerca_ore("Perm.Ex-Fs", "Maturato")
  exfest_godute     <- cerca_ore("Perm.Ex-Fs", "Goduto")
  permessi_maturati <- cerca_ore("Permessi", "Maturato")
  permessi_goduti   <- cerca_ore("Permessi", "Goduto")
  
  # ── TFR: recap fine busta (blocco "T.F.R.", intestazione + valori sotto) ────
  cerca_colonna_tfr <- function(nome_colonna) {
    for (righe in righe_per_pagina) {
      v <- trova_valore_colonna(righe, COLONNE_TFR, nome_colonna)
      if (!is.na(v)) return(v)
    }
    NA_real_
  }
  tfr_fondo_apertura <- cerca_colonna_tfr("F.do 31/12")   # saldo TFR in azienda a inizio anno (fisso per l'anno)
  tfr_rivalutazione  <- cerca_colonna_tfr("Rivalutaz.")   # rivalutazione cumulata dell'anno (da busta)
  tfr_imp_rival      <- cerca_colonna_tfr("Imp.rival.")   # imposta sostitutiva sulla rivalutazione (da sottrarre)
  tfr_quota_anno     <- cerca_colonna_tfr("Quota anno")   # TFR maturato cumulato nell'anno (solo per riferimento/diagnosi)
  
  # ── FONDO: versamenti del mese dalle "voci variabili" (righe singole) ────────
  fondo_tfr_mese        <- cerca_riga_somma("T.F.R. trasferito")
  fondo_base_dipendente <- cerca_riga_somma("Contr. base", escludi = "C/Ditta")
  fondo_base_azienda    <- cerca_riga_somma("Contr. base", richiede = "C/Ditta")
  fondo_volontario      <- cerca_riga_somma("Contr. vol.")
  
  # ── Quota T.F.R. del mese che resta IN AZIENDA ───────────────────────────────
  quota_tfr_mese <- cerca_riga("Quota T.F.R.")
  tfr_quota_mese_azienda <- if (!is.na(fondo_tfr_mese)) 0 else quota_tfr_mese
  
  valori <- c(netto = netto, lordo = totale_competenze, trattenute = totale_trattenute,
              contributi = contributi, irpef = irpef)
  errore <- NA_character_
  if (all(is.na(valori))) {
    errore <- "Nessun valore economico riconosciuto."
  } else {
    mancanti <- names(valori)[is.na(valori)]
    if (length(mancanti) > 0) errore <- paste("Valori mancanti:", paste(mancanti, collapse = ", "))
  }
  
  tibble(
    file          = nome_file,
    tipo_busta    = tipo_busta,
    datore_lavoro = ifelse(is.na(datore_lavoro), "Sconosciuto", datore_lavoro),
    data          = data_bp,
    anno          = if (is.na(data_bp)) NA_integer_ else year(data_bp),
    mese_num      = if (is.na(data_bp)) NA_integer_ else month(data_bp),
    mese_label    = if (is.na(data_bp)) NA_character_ else format(data_bp, "%b %Y"),
    netto         = netto,
    lordo         = totale_competenze,
    trattenute    = totale_trattenute,
    contributi    = contributi,
    trasferta     = ifelse(is.na(trasferta), 0, trasferta),
    rimborso_note_spese = ifelse(is.na(rimborso_note_spese), 0, rimborso_note_spese),
    rimborso_730 = rimborso_730,
    irpef         = ifelse(is.na(irpef), 0, irpef),
    irpef_conguaglio = irpef_conguaglio,
    tfr_fondo_apertura     = tfr_fondo_apertura,
    tfr_rivalutazione      = tfr_rivalutazione,
    tfr_imp_rival          = tfr_imp_rival,
    tfr_quota_anno         = tfr_quota_anno,
    tfr_quota_mese_azienda = tfr_quota_mese_azienda,
    fondo_tfr_mese         = fondo_tfr_mese,
    fondo_base_dipendente  = fondo_base_dipendente,
    fondo_base_azienda     = fondo_base_azienda,
    fondo_volontario       = fondo_volontario,
    ferie_maturate         = ferie_maturate,
    ferie_godute           = ferie_godute,
    permessi_maturati      = permessi_maturati,
    permessi_goduti        = permessi_goduti,
    exfest_maturate        = exfest_maturate,
    exfest_godute          = exfest_godute,
    errore                 = errore
  )
}