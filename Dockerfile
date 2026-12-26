
FROM rocker/shiny:4.4.3

WORKDIR /app

# Dipendenze di sistema per la lettura dei PDF e i pacchetti R
RUN apt-get update && apt-get install -y --no-install-recommends \
    libpoppler-cpp-dev \
    libcurl4-openssl-dev \
    libssl-dev \
    libxml2-dev \
    && rm -rf /var/lib/apt/lists/*

# Installazione dei pacchetti utilizzati dalla dashboard
RUN R -e "install.packages(c( \
    'shiny', 'bslib', 'pdftools', 'dplyr', \
    'ggplot2', 'plotly', 'lubridate', 'stringr', \
    'scales', 'DT', 'tidyr', 'arrow' \
), repos='https://cloud.r-project.org')"

# Copia il codice, non i dati personali
COPY . /app

EXPOSE 3838

CMD ["R", "-e", "shiny::runApp('/app', host='0.0.0.0', port=3838, launch.browser=FALSE)"]
