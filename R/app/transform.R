# TRASFORMAZIONE DEI DATI PARSATI
#
# Qui avvengono solo calcoli e aggregazioni. Nessun PDF viene letto.

filtra_buste_complete <- function(d) {
  if (is.null(d) || nrow(d) == 0) return(d)
  complete <- is.finite(d$netto) & is.finite(d$lordo) &
    is.finite(d$trattenute) & is.finite(d$contributi)
  d[complete, , drop = FALSE]
}

aggiungi_avvisi_trattenute <- function(d) {
  if (is.null(d) || nrow(d) == 0) return(d)
  if (!"errore" %in% names(d)) d$errore <- rep(NA_character_, nrow(d))

  fondo_base <- if ("fondo_base_dipendente" %in% names(d)) d$fondo_base_dipendente else rep(NA_real_, nrow(d))
  fondo_volontario <- if ("fondo_volontario" %in% names(d)) d$fondo_volontario else rep(NA_real_, nrow(d))
  fondo_base <- ifelse(is.na(fondo_base), 0, fondo_base)
  fondo_volontario <- ifelse(is.na(fondo_volontario), 0, fondo_volontario)
  fondo <- fondo_base + fondo_volontario
  trattenute <- if ("trattenute" %in% names(d)) d$trattenute else rep(NA_real_, nrow(d))
  contributi <- if ("contributi" %in% names(d)) d$contributi else rep(NA_real_, nrow(d))
  irpef <- if ("irpef" %in% names(d)) d$irpef else rep(NA_real_, nrow(d))
  contributi_nulle <- ifelse(is.na(contributi), 0, contributi)
  irpef_nulle <- ifelse(is.na(irpef), 0, irpef)
  altre <- trattenute - contributi_nulle - irpef_nulle - fondo

  for (i in seq_len(nrow(d))) {
    avvisi <- character()
    if (is.finite(contributi[i]) && contributi[i] <= 0)
      avvisi <- c(avvisi, "Contributo IVS deve essere strettamente maggiore di 0")
    if (is.finite(altre[i]) && altre[i] <= 0)
      avvisi <- c(avvisi, "Altre trattenute devono essere strettamente maggiori di 0")

    if (length(avvisi) > 0) {
      esistente <- d$errore[i]
      d$errore[i] <- if (is.na(esistente) || !nzchar(esistente))
        paste(avvisi, collapse = "; ")
      else
        paste(esistente, paste(avvisi, collapse = "; "), sep = "; ")
    }
  }
  d
}

trasforma_dati <- function(d) {
  if (is.null(d) || nrow(d) == 0) return(d)
  d <- aggiungi_avvisi_trattenute(d)
  d <- d %>%
    mutate(
      ordine_periodo = case_when(tipo_busta == "13ª" ~ 13L,
                                 !is.na(mese_num) ~ mese_num,
                                 TRUE ~ 99L
                                 )
      ) %>%
    arrange(anno, ordine_periodo, data, file)
  d <- d %>%
    mutate(
      fondo_tfr_cum = cumsum(coalesce(fondo_tfr_mese, 0)),
      fondo_dip_cum = cumsum(coalesce(fondo_base_dipendente, 0) +
                               coalesce(fondo_volontario, 0)),
      fondo_azienda_cum = cumsum(coalesce(fondo_base_azienda, 0)),
      fondo_totale_cum = fondo_tfr_cum + fondo_dip_cum + fondo_azienda_cum
    )
  d <- d %>%
    group_by(anno, datore_lavoro) %>%
    mutate(
      tfr_quota_azienda_cum = cumsum(coalesce(tfr_quota_mese_azienda, 0))
      ) %>%
    ungroup() %>%
    mutate(
      tfr_azienda = if_else(is.na(tfr_fondo_apertura) & 
                              is.na(tfr_rivalutazione) & 
                              is.na(tfr_quota_anno),
                            NA_real_,
                            coalesce(tfr_fondo_apertura, 0) +
                              coalesce(tfr_rivalutazione, 0) -
                              coalesce(tfr_imp_rival, 0) +
                              tfr_quota_azienda_cum
                            )
      )
  
  d
}

prepara_tfr_azienda <- function(d) {
  if (is.null(d) || nrow(d) == 0) return(d)
  ultimo_ordinario <- d %>%
    filter(!is.na(mese_num), mese_num <= 12, tipo_busta != "13ª", !is.na(anno)) %>%
    arrange(anno, datore_lavoro, mese_num, data, file) %>%
    group_by(anno, datore_lavoro) %>%
    slice_tail(n = 1) %>%
    ungroup() %>%
    select(
      anno,
      datore_lavoro,
      ultimo_tfr_fondo_apertura = tfr_fondo_apertura,
      ultimo_tfr_rivalutazione = tfr_rivalutazione,
      ultimo_tfr_imp_rival = tfr_imp_rival
    )
  d %>%
    left_join(ultimo_ordinario, by = c("anno", "datore_lavoro")) %>%
    mutate(
      visual_tfr_quota_mese = tfr_quota_mese_azienda,
      visual_tfr_quota_cum = tfr_quota_azienda_cum,
      visual_fondo = if_else(tipo_busta == "13ª",
                             ultimo_tfr_fondo_apertura, tfr_fondo_apertura),
      visual_rivalutazione = if_else(tipo_busta == "13ª",
                                     ultimo_tfr_rivalutazione, tfr_rivalutazione),
      visual_imp_rival = if_else(tipo_busta == "13ª",
                                 ultimo_tfr_imp_rival, tfr_imp_rival),
      visual_tfr_azienda = coalesce(tfr_quota_azienda_cum, 0) +
        coalesce(visual_fondo, 0) + coalesce(visual_rivalutazione, 0) -
        coalesce(visual_imp_rival, 0)
    )
}
