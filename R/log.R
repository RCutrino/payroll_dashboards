ID_AVVIO <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

log_tempo <- function(fase, secondi, n = NA) {
  f <- file.path(CARTELLA_DATI, "log_tempi.csv")
  dir.create(CARTELLA_DATI, recursive = TRUE, showWarnings = FALSE)
  nuovo <- !file.exists(f)
  try(write.table(
    data.frame(avvio = ID_AVVIO, fase, secondi = round(secondi, 3), n),
    f, append = !nuovo, col.names = nuovo, row.names = FALSE,
    sep = ";", dec = "."), silent = TRUE)
}

cronometra <- function(fase, expr, n = NA) {
  t0 <- proc.time()[["elapsed"]]
  risultato <- expr   # valutato qui
  log_tempo(fase, proc.time()[["elapsed"]] - t0, n)
  risultato
}