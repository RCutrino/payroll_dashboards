library(dplyr)
source(file.path("R", "app", "transform.R"))

d <- data.frame(
  file = c("b-dicembre.pdf", "a-novembre.pdf", "b-novembre.pdf",
           "a-tredicesima.pdf", "b-tredicesima.pdf"),
  anno = rep(2025L, 5),
  data = as.Date(c("2025-12-01", "2025-11-01", "2025-11-01",
                   "2025-12-01", "2025-12-01")),
  datore_lavoro = c("Azienda B", "Azienda A", "Azienda B",
                    "Azienda A", "Azienda B"),
  mese_num = c(12L, 11L, 11L, 12L, 12L),
  tipo_busta = c("Ordinaria", "Ordinaria", "Ordinaria", "13ª", "13ª"),
  tfr_fondo_apertura = c(2000, 100, 1000, NA, NA),
  tfr_rivalutazione = c(200, 10, 100, NA, NA),
  tfr_imp_rival = c(20, 1, 10, NA, NA),
  tfr_quota_mese_azienda = rep(0, 5),
  tfr_quota_azienda_cum = rep(0, 5),
  stringsAsFactors = FALSE
)

result <- prepara_tfr_azienda(d)
stopifnot(nrow(result) == nrow(d))
stopifnot(result$visual_fondo[result$datore_lavoro == "Azienda A" &
                                result$tipo_busta == "13ª"] == 100)
stopifnot(result$visual_fondo[result$datore_lavoro == "Azienda B" &
                                result$tipo_busta == "13ª"] == 2000)
stopifnot(result$visual_rivalutazione[result$datore_lavoro == "Azienda A" &
                                        result$tipo_busta == "13ª"] == 10)
stopifnot(result$visual_rivalutazione[result$datore_lavoro == "Azienda B" &
                                        result$tipo_busta == "13ª"] == 200)
stopifnot(result$visual_imp_rival[result$datore_lavoro == "Azienda A" &
                                    result$tipo_busta == "13ª"] == 1)
stopifnot(result$visual_imp_rival[result$datore_lavoro == "Azienda B" &
                                    result$tipo_busta == "13ª"] == 20)
