# AVVIO DASHBOARD

source("R/config.R")
source("R/log.R")
source("R/etl/detector.R")
source("R/etl/parser_zucchetti.R")
source("R/etl/canonical.R")
source("R/storage/store.R")
source("R/storage/import.R")
source("R/app/transform.R")
source("R/app/ui.R")
source("R/app/server.R")

shinyApp(ui, server)
