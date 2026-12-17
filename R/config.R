# CONFIGURAZIONE E PACCHETTI

pacchetti <- c("shiny", "bslib", "pdftools", "dplyr", "ggplot2",
               "plotly", "lubridate", "stringr", "scales", "DT", "tidyr", "arrow")

nuovi <- pacchetti[!sapply(pacchetti, requireNamespace, quietly = TRUE)]
if (length(nuovi) > 0) install.packages(nuovi)

suppressWarnings(suppressPackageStartupMessages({
  library(shiny);    library(bslib);     library(pdftools)
  library(dplyr);    library(ggplot2);   library(plotly)
  library(lubridate);library(stringr);   library(scales)
  library(DT);       library(tidyr);     library(arrow)
}))
CARTELLA_DATI <- "dati"
CARTELLA_PDF <- file.path(CARTELLA_DATI, "buste_paga")


COLORI <- list(
  netto      = "#2196F3",
  lordo      = "#90CAF9",
  contributi = "#EF5350",
  irpef      = "#AB47BC",
  altro      = "#B0BEC5",
  trasferta  = "#FFB74D",
  rimborso   = "#66BB6A"
)

EURO <- intToUtf8(8364)
# Tabelle DT a altezza naturale: non si adattano all'altezza della card
datatable <- function(...) DT::datatable(..., fillContainer = FALSE)
DTOutput  <- function(outputId, ...) DT::DTOutput(outputId, ..., fill = FALSE)

# Ore di una giornata lavorativa, usate per convertire ferie e permessi in giorni
ORE_GIORNO <- 8