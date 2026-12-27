# Dashboard Buste Paga

Dashboard locale in R/Shiny che legge le buste paga in PDF e le trasforma in
tabelle e grafici: andamento di netto e lordo, trattenute, ferie e permessi,
TFR, confronto tra mesi e anni.

**Tutto resta sul tuo computer.** L'app non invia dati a nessun servizio
esterno: legge i PDF da una cartella locale e salva i risultati in un file
locale.

## Cosa mostra

| Scheda | Contenuto |
|---|---|
| **Dashboard** | Netto medio e totale, totale competenze, numero di buste, TFR in azienda e investimento nel fondo, saldo di ferie, permessi ed ex festività, grafico del netto mensile, grafico della composizione media dello stipendio |
| **Anno per anno** | Riepilogo annuale e confronto tra anni (netto e trattenute) |
| **Mese per mese** | Dettaglio di ogni busta, grafico di confronto del mese tra anni (netto e trattenute)|
| **TFR** | Grafici di investimento in Fondo e Azienda, dettagli su investimenti nel fondo (mensile e trimestrale), dettagli TFR in azienda |
| **Diagnosi** | Conteggio dei PDF, dati estratti, eventuali errori di lettura, testo grezzo del PDF, pulsanti per svuotare lo store e ricaricare la dashboard |

### Nota sulla mensilità di dicembre e il TFR in azienda

Se la busta della 13ª è disponibile ma manca quella di dicembre, la tabella e
il grafico TFR in azienda usano i valori dell'ultima busta ordinaria disponibile
(per esempio novembre). Quando viene importata la busta di dicembre, la 13ª usa
i valori di dicembre. Se sono presenti più datori nello stesso anno, i valori
sono abbinati separatamente per ciascun datore.

## Formati supportati

Al momento è supportato un solo formato: le buste paga **Zucchetti**
(il parser legge le righe del PDF per etichetta e posizione, non le coordinate
fisse). Buste di altri software paghe non vengono lette correttamente.

Il parser è in `R/etl/parser_zucchetti.R`. Se la tua busta ha un layout
diverso, la scheda **Diagnosi** mostra quali valori mancano.

Il riepilogo **Anno per anno** mostra separatamente il conguaglio IRPEF e i
rimborsi da 730. Sono dettagli già inclusi rispettivamente nei totali IRPEF e
competenze; non vanno sommati una seconda volta.

## Requisiti

- R installato ([cran.r-project.org](https://cran.r-project.org/))
- Pacchetti R: `shiny`, `bslib`, `pdftools`, `dplyr`, `ggplot2`, `plotly`,
  `lubridate`, `stringr`, `scales`, `DT`, `tidyr`, `arrow`

I pacchetti mancanti vengono installati al primo avvio (serve una connessione
a internet solo in quel momento).

## Avvio

1. Scarica o clona il progetto:
   ```
   git clone <url-del-repo>
   ```
2. Metti i tuoi PDF in `dati/buste_paga/`.
3. Avvia l'app:
   - **Windows**: doppio click su `Avvia Dashboard.bat`. Cerca R da solo e
     apre la dashboard nel browser. Non chiudere la finestra nera finché usi
     l'app.
   - **Mac / Linux**: dalla cartella del progetto
     ```
     Rscript -e "shiny::runApp('app.R', launch.browser = TRUE)"
     ```

Il primo avvio, o il primo dopo l'aggiornamento dello store, può richiedere
un controllo iniziale. Negli avvii successivi i PDF invariati vengono presi
dalla cache senza riaprire i file. Un PDF nuovo o modificato viene riconosciuto
e importato; se cambia un parser, vengono rielaborati solo i PDF gestiti da quel
parser. Se cambiano le regole di rilevamento, il riconoscimento viene ripetuto
una volta per tutti i PDF.

Per aggiungere nuove buste, usa **Seleziona uno o più PDF** nella scheda
**Diagnosi**; i dati vengono aggiornati dopo il caricamento. In alternativa,
copia i file in `dati/buste_paga/` e ricarica la dashboard. I file con un nome
già presente non vengono sovrascritti.

### Avvio con Docker

È disponibile anche un container Docker, utile per avviare la dashboard senza
installare R direttamente sul computer.

1. Installa Docker Desktop e avvialo.
2. Dalla cartella del progetto esegui:
   ```
   docker compose up --build
   ```
3. Apri `http://127.0.0.1:3838`.

Il container usa la cartella locale `dati/` come volume: PDF, store Parquet e
log rimangono sul computer e non vengono inclusi nell'immagine. Per arrestare
l'app:

```
docker compose down
```

Docker espone la dashboard solo sulla porta locale `127.0.0.1:3838`, non sulla
rete esterna.

## Struttura del progetto

```
app.R                 punto di ingresso
Avvia Dashboard.bat   avvio con doppio click (Windows)
Dockerfile            immagine Docker con R e le dipendenze
compose.yaml          avvio Docker con porta locale e volume dati
R/
  config.R            pacchetti, colori, percorsi
  log.R               tempi di avvio e delle principali fasi di elaborazione
  etl/                lettura dei PDF e normalizzazione dei dati
  storage/            import e archivio locale (store.parquet)
  app/                interfaccia e logica Shiny
dati/                 PDF e archivio locale (esclusi da git)
```

I dati estratti vengono salvati in `dati/store.parquet`. Se cambia lo schema
dei dati, tutti i PDF vengono rielaborati al successivo avvio. Se cambia il
codice di un parser, vengono rielaborati solo i PDF riconosciuti da quel parser.
Al primo avvio dopo l'aggiornamento, il vecchio store viene ricostruito una
volta per registrare il parser associato a ogni PDF.
Se i valori sembrano vecchi o incoerenti, usa **Svuota store** e poi
**Ricarica dashboard** nella scheda Diagnosi. La ricarica apre una nuova
sessione e ricrea lo store leggendo i PDF.

I tempi delle operazioni vengono registrati in `dati/log_tempi.csv`, con
avvio, lettura dello store, rilevamento del software, parsing e scrittura.
Il log è locale e può essere utile per verificare prestazioni o rallentamenti.

## Privacy

Le buste paga contengono dati personali e sensibili (nome, codice fiscale,
IBAN, importi).

- La cartella `dati/` è nel `.gitignore`: **non committare mai** PDF, file
  `.parquet` o output di debug.
- Se segnali un problema, non allegare buste vere. Descrivi il layout
  (etichette e ordine delle righe) con valori inventati.
- Se un file con dati reali è già finito in un commit, rimuoverlo con un
  commit successivo non basta: resta nella cronologia di git.

## Aggiungere un nuovo formato di busta

L'app sceglie il parser in automatico, in base al software che ha generato il PDF:

1. **Riconoscimento**: in `PATTERN_SOFTWARE` (file del detector) aggiungi una
   chiave e una regex che compaia in ogni pagina della busta (es. il piè di pagina).
2. **Parser**: scrivi `parse_<software>(path)` in
   `R/etl/parser_<software>.R`. Deve restituire un `data.frame` con le colonne
   dello schema canonico (`SCHEMA_CANONICO` in `canonical.R`). Le colonne che il
   formato non fornisce possono mancare: vengono riempite con `NA`.
3. **Registro**: in `PARSER_MAP` (`R/storage/store.R`) aggiungi
   `<software> = parse_<software>`.

I PDF di un software non riconosciuto non bloccano l'app: compaiono nella scheda
Diagnosi con l'errore "Software non riconosciuto o non supportato".

## Problemi noti

- Il parser supporta solo il layout Zucchetti.
- I PDF non riconosciuti sono esclusi da KPI, grafici e tabelle e compaiono solo
  nella scheda Diagnosi.
- Il KPI "Crescita del netto" appare solo se i due anni più recenti sono consecutivi,
  hanno tutti i 12 mesi e lo stesso numero di buste.
- Ferie e permessi sono convertiti in giorni con `ORE_GIORNO` (default 8) in
  `R/config.R`: modificalo se il tuo contratto usa una giornata diversa.
- Se un valore non viene trovato nel PDF, la riga è segnalata nella scheda
  Diagnosi. Le buste senza netto, competenze, trattenute o contributi leggibili
  restano nella Diagnosi ma sono escluse dai riepiloghi. Per l'IRPEF, un valore
  assente viene registrato come 0.
- Se un PDF è danneggiato, protetto o il parser genera un errore, viene
  registrata una riga diagnostica "Impossibile leggere il PDF" invece di
  bloccare l'intera importazione.

## Licenza

Non ancora definita. Finché non viene aggiunto un file `LICENSE`, il codice è
visibile ma non è concesso il riuso.
