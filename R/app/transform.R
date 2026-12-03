# TRASFORMAZIONE DEI DATI PARSATI
#
# Qui avvengono solo calcoli e aggregazioni. Nessun PDF viene letto.

trasforma_dati <- function(d) {
  if (is.null(d) || nrow(d) == 0) return(d)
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
