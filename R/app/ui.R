# ══════════════════════════════════════════════════════════════════════════════
#  FORMATTAZIONE VETTORIZZATA
# ══════════════════════════════════════════════════════════════════════════════
fmt_eur <- function(x) {
  if (length(x) == 0) return(character(0))
  x <- as.numeric(x)
  out <- rep("—", length(x))
  ok <- !is.na(x) & is.finite(x)
  if (any(ok)) {
    out[ok] <- paste0(EURO, "\u00A0", format(round(x[ok], 2), big.mark = ".", decimal.mark = ",", nsmall = 2))
  }
  out
}

# Stesso principio di fmt_eur ma per le ore (ferie/permessi): un decimale è
# sufficiente per la lettura, la precisione a 5 decimali della busta serve
# solo internamente per i calcoli.
fmt_ore <- function(x) {
  if (length(x) == 0) return(character(0))
  x <- as.numeric(x)
  out <- rep("—", length(x))
  ok <- !is.na(x) & is.finite(x)
  if (any(ok)) {
    out[ok] <- paste0(format(round(x[ok], 1), big.mark = ".", decimal.mark = ",", nsmall = 1), "\u00A0ore")
  }
  out
}
#nei kpi è meglio averle in giorni
fmt_giorni <- function(x, ore_giorno = ORE_GIORNO) {
  if (length(x) == 0) return(character(0))
  x <- as.numeric(x)
  out <- rep("—", length(x))
  ok <- !is.na(x) & is.finite(x)
  if (any(ok)) {
    x_ok <- round(x[ok], 2)
    neg <- x_ok < 0
    x_abs <- abs(x_ok)
    giorni <- floor(x_abs / ore_giorno)
    ore    <- x_abs %% ore_giorno
    out[ok] <- mapply(function(g, o, n) {
      segno <- if (n) "-" else ""
      parti <- character(0)
      if (g > 0)
        parti <- c(parti, paste0(segno, g, "\u00A0", ifelse(g == 1, "giorno", "giorni")))
      if (o > 0)
        parti <- c(parti, paste0(segno, fmt_ore(o)))
      if (length(parti) == 0) fmt_ore(0) else paste(parti, collapse = "<br>")
    }, giorni, ore, neg)
  }
  out
}

# ── Helpers UI ─────────────────────────────────────────────────────────────────
kpi_card <- function(id, titolo, valore, icona, colore) {
  div(
    class = "kpi-card",
    style = paste0("--kpi-color:", colore, ";"),
    div(
      class = "kpi-icon",
      style = paste0(
        "color:", colore, ";",
        "background:", colore, "12;"
      ),
      icona
    ),
    div(
      class = "kpi-content",
      div(class = "kpi-label", titolo),
      div(class = "kpi-value", id = id, HTML(valore))
    )
  )
}

media_sicura <- function(x) {
  x <- x[!is.na(x) & is.finite(x)]
  if (length(x) == 0) return(0)
  mean(x)
}

#funzione helper per calcolo corretto ferie-permessi
valore_fine_anno <- function(x, mese_num, tipo_busta) {
  idx <- which(mese_num == 12 & (is.na(tipo_busta) | tipo_busta != "13ª")
  )
  if (length(idx) > 0) {
    x[idx[1]]
  } else {
    last(x)
  }
}
# ══════════════════════════════════════════════════════════════════════════════
#  UI
# ══════════════════════════════════════════════════════════════════════════════
ui <- page_navbar(
  title = tags$span("💼 Buste Paga", style = "font-weight:700"),
  theme = bs_theme(
    bootswatch  = "flatly",
    primary     = "#2196F3",
    base_font   = font_google("Inter"),
    heading_font = font_google("Inter")
  ),
  sidebar = sidebar(
    title = "Gestione dati",
    width = 280,
    open = "desktop",
    fileInput(
      "aggiungi_pdf", "Aggiungi uno o più PDF",
      multiple = TRUE, accept = ".pdf",
      buttonLabel = "Scegli file",
      placeholder = "Nessun file selezionato"
    ),
    uiOutput("stato_upload_pdf"),
    tags$hr(),
    actionButton("reset_store", "🗑️ Svuota store", class = "btn-danger"),
    uiOutput("reset_store_ui"),
    actionButton(
      "reload_app", "🔄 Ricarica dashboard",
      class = "btn-primary",
      onclick = "window.location.reload()"
    )
  ),
  fillable = FALSE,
  
  header = tags$head(tags$style(HTML("
    /* =========================================================
       DASHBOARD - STILE GENERALE
       ========================================================= */

    body {
      background: #F4F7FB;
      color: #1F2937;
    }

    .navbar {
      box-shadow: 0 1px 8px rgba(31, 41, 55, .08);
    }

    .dashboard-container {
      max-width: 1300px;
      margin: 0 auto;
      padding: 24px 20px 40px;
    }


    /* =========================================================
       FILTRI
       ========================================================= */

    .filters-panel {
    background: #ffffff;
    border: 1px solid #e5eaf0;
    border-radius: 7px;
    padding: 9px 9px;
    margin-bottom: 5px;
    box-shadow: 0 2px 8px rgba(30, 50, 70, 0.05);
    }


    .filter-group {
      display: flex;
      align-items: center;
      gap: 8px;
      min-width: 0;
      flex-wrap: wrap;
    }
    
    .filter-group-column {
    display: flex;
    flex-direction: column;
    align-items: flex-start;
    gap: 8px;
    }

    .filter-label {
    font-size: 12px;
    font-weight: 700;
    color: #59636f;
    text-transform: uppercase;
    letter-spacing: .06em;
    }
    
    /* Separatore tra i due filtri */
    .filter-divider-horizontal {
    width: 100%;
    height: 1px;
    background: #edf0f3;
    margin: 16px 0;
    }
    
    /* Radio button */
    .filters-panel .shiny-options-group {
    margin: 0;
    }
    
    .filters-panel .radio-inline{
      margin-right: 16px;
      font-size: 13px;
      color: #3f4852;
    }

    .filters-panel .radio-inline:last-child {
      margin-right: 0;
    }
    
    /* PILLOLE (filtro mese) */
    .pill-radio .shiny-options-group { display: flex; flex-wrap: wrap; gap: 6px; }
    .pill-radio .form-check, .pill-radio .radio-inline { margin: 0 !important; padding: 0 !important; }
    .pill-radio input[type=radio] { position: absolute; opacity: 0; pointer-events: none; }
    .pill-radio .form-check-label, .pill-radio label.radio-inline > span {
      display: inline-block; padding: 6px 14px; border-radius: 999px;
      border: 1px solid #E5EAF0; background: #F8FAFC; color: #475467;
      font-size: .8rem; font-weight: 600; cursor: pointer;
      transition: background .15s ease, color .15s ease, border-color .15s ease;
    }
    .pill-radio .form-check-label:hover, .pill-radio label.radio-inline:hover > span { background: #EAF4FF; }
    .pill-radio input:checked + label, .pill-radio input:checked + span {
      background: #2196F3; border-color: #2196F3; color: #fff;
    }

    /* =========================================================
       AVVISI
       ========================================================= */

    .avviso {
      background: #FFF8E7;
      border: 1px solid #F5D98A;
      border-left: 4px solid #F59E0B;
      padding: 12px 16px;
      border-radius: 10px;
      margin-bottom: 20px;
      font-size: .88rem;
      color: #664D03;
    }


    /* =========================================================
       SEZIONI DASHBOARD
       ========================================================= */

    .dashboard-section {
      margin: 0 0 30px;
    }

    .section-header {
      display: flex;
      align-items: center;
      justify-content: space-between;
      margin: 0 0 14px;
    }

    .section-header-main {
      display: flex;
      align-items: center;
      gap: 11px;
    }

    .section-icon {
      width: 36px;
      height: 36px;
      flex: 0 0 36px;
      border-radius: 11px;
      display: flex;
      align-items: center;
      justify-content: center;
      background: #EAF4FF;
      color: #2196F3;
      font-size: 17px;
      font-weight: 800;
    }

    .section-title {
      font-size: 1rem;
      line-height: 1.15;
      font-weight: 750;
      color: #253142;
      margin: 0;
    }

    .section-subtitle {
      margin-top: 4px;
      font-size: .75rem;
      color: #98A2B3;
      line-height: 1.2;
    }

    /* Titolo di sezione usato nella scheda TFR */
    .sezione-titolo {
      font-size: 1rem;
      font-weight: 750;
      color: #253142;
      margin: 8px 0 14px;
    }


    /* =========================================================
       KPI
       ========================================================= */

    .kpi-card {
      min-height: 112px;
      height: 100%;
      box-sizing: border-box;
      background: #FFFFFF;
      border: 1px solid #E5EAF0;
      border-left: 4px solid var(--kpi-color, #2196F3);
      border-radius: 14px;
      padding: 18px 18px;
      display: flex;
      align-items: center;
      gap: 13px;
      box-shadow: 0 3px 12px rgba(31, 41, 55, .055);
      transition: transform .15s ease, box-shadow .15s ease;
    }

    .kpi-card:hover {
      transform: translateY(-2px);
      box-shadow: 0 7px 20px rgba(31, 41, 55, .09);
    }

    .kpi-icon {
      width: 44px;
      height: 44px;
      min-width: 44px;
      border-radius: 12px;
      display: flex;
      align-items: center;
      justify-content: center;
      font-size: 1.45rem;
      line-height: 1;
    }

    .kpi-content {
      min-width: 0;
      overflow: hidden;
    }

    .kpi-label {
      font-size: .69rem;
      line-height: 1.2;
      font-weight: 700;
      color: #8A94A3;
      text-transform: uppercase;
      letter-spacing: .075em;
      margin-bottom: 5px;
    }

    .kpi-value {
      font-size: clamp(1.28rem, 1.55vw, 1.62rem);
      line-height: 1.08;
      font-weight: 750;
      color: #172033;
      white-space: nowrap;
      overflow: hidden;
      text-overflow: ellipsis;
    }


    /* =========================================================
       CARD E GRAFICI
       ========================================================= */

    .dashboard-card {
      border: 1px solid #E5EAF0 !important;
      border-radius: 14px !important;
      box-shadow: 0 3px 12px rgba(31, 41, 55, .055) !important;
      overflow: hidden;
      background: #FFFFFF;
    }

    .dashboard-card .card-header {
      background: #FFFFFF;
      border-bottom: 1px solid #EDF0F4;
      padding: 14px 18px;
      font-size: .86rem;
      font-weight: 700;
      color: #344054;
    }

    .dashboard-card .card-body {
      padding: 10px 12px 14px;
    }

    .card {
      border: 1px solid #E5EAF0;
      border-radius: 14px;
      box-shadow: 0 3px 12px rgba(31, 41, 55, .055);
    }

    .card-header {
      background: #FFFFFF;
      border-bottom: 1px solid #EDF0F4;
      font-weight: 700;
      font-size: .86rem;
      color: #344054;
    }


    /* =========================================================
       TABELLE
       ========================================================= */

    table.dataTable {
      font-size: .86rem;
    }

    table.dataTable thead th {
      background: #F8FAFC;
      color: #475467;
      font-weight: 700;
      border-bottom: 1px solid #E5E7EB !important;
    }
    

    /* =========================================================
       RESPONSIVE
       ========================================================= */

    @media (max-width: 900px) {
      .dashboard-container {
        padding: 18px 14px 30px;
      }

      .filters-panel {
        align-items: flex-start;
        flex-direction: column;
        gap: 12px;
      }

      .filter-divider {
        width: 100%;
        height: 1px;
      }
    }

    @media (max-width: 575px) {
      .kpi-card {
        min-height: 96px;
        padding: 15px;
      }

      .kpi-icon {
        width: 40px;
        height: 40px;
        min-width: 40px;
      }

      .kpi-value {
        font-size: 1.28rem;
      }

      .section-subtitle {
        display: none;
      }
    }


    /* =========================================================
       BARRA SUPERIORE E PAGINAZIONE
       ========================================================= */

    /* Barra superiore: blu dell'app, scheda attiva ben leggibile */
    .navbar { background-color: #1976D2 !important; }
    .navbar .navbar-brand,
    .navbar .nav-link { color: rgba(255, 255, 255, .80) !important; }
    .navbar .nav-link:hover { color: #fff !important; }
    .navbar .nav-link.active {
      color: #fff !important;
      font-weight: 700;
      border-bottom: 2px solid #fff;
    }

    /* Paginazione tabelle: blu invece del verde */
    .dataTables_wrapper .paginate_button.current,
    .dataTables_wrapper .paginate_button.current:hover,
    .page-item.active .page-link {
      background: #2196F3 !important;
      border-color: #2196F3 !important;
      color: #fff !important;
    }
    .dataTables_wrapper .paginate_button:not(.current),
    .page-link {
      color: #1976D2 !important;
    }
  "))),
  
  # ── TAB 1: DASHBOARD ──────────────────────────────────────────────────────
  nav_panel("📊 Dashboard",
            div(
              class = "dashboard-container",
              uiOutput("avviso_ui"),
              div(
                class = "filters-panel",
                div(
                  class = "filter-group filter-group-column",
                  div(
                    class = "filter-label", "Anno"),
                  uiOutput("filtro_anno_ui")
                ),
                div(
                  class = "filter-divider-horizontal"
                ),
                div(
                  class = "filter-group filter-group-column",
                  div(
                    class = "filter-label", "Datore di lavoro"),
                  uiOutput("filtro_datore_ui")
                )
              ),
              div(
                class = "dashboard-section",
                div(
                  class = "section-header",
                  div(
                    class = "section-header-main",
                    div(class = "section-icon", "€"),
                    div(
                      div(class = "section-title", "Stipendio"),
                      div(class = "section-subtitle",
                          "Riepilogo del periodo selezionato")
                    )
                  )
                ),
                layout_columns(
                  col_widths = c(3, 3, 3, 3),
                  gap = "16px",
                  uiOutput("kpi_netto_medio"),
                  uiOutput("kpi_netto_tot"),
                  uiOutput("kpi_lordo_tot"),
                  uiOutput("kpi_n_bp")
                )
              ),
              div(
                class = "dashboard-section",
                div(
                  class = "section-header",
                  div(
                    class = "section-header-main",
                    div(class = "section-icon", "↗"),
                    div(
                      div(class = "section-title", "Andamento"),
                      div(class = "section-subtitle", "Evoluzione dello stipendio")
                    )
                  )
                ),
                # KPI crescita netto rispetto all'anno precedente (se entrambi completi)
                uiOutput("kpi_crescita_netto"),
                layout_columns(
                  col_widths = c(8, 4),
                  gap = "16px",
                  card(
                    class = "dashboard-card",
                    card_header("Netto mensile"),
                    plotlyOutput("grafico_netto", height = "300px")
                  ),
                  card(
                    class = "dashboard-card",
                    card_header("Composizione stipendio"),
                    plotlyOutput("grafico_composizione", height = "300px")
                  )
                )
              ),
              div(
                class = "dashboard-section",
                div(
                  class = "section-header",
                  div(
                    class = "section-header-main",
                    div(class = "section-icon", "€"),
                    div(
                      div(class = "section-title", "TFR")
                    )
                  )
                ),
                layout_columns(
                  col_widths = c(6, 6),
                  gap = "16px",
                  uiOutput("kpi_dash_tfr_azienda"),
                  uiOutput("kpi_dash_tfr_fondo")
                )
              ),
              div(
                class = "dashboard-section",
                div(
                  class = "section-header",
                  div(
                    class = "section-header-main",
                    div(class = "section-icon", "🏖️"),
                    div(
                      div(class = "section-title" , "Ferie, permessi ed ex festività"),
                      div(class = "section-subtitle", "Totale dalla prima all'ultima busta")
                      )
                    )
                  ),
                layout_columns(
                  col_widths = c(4, 4, 4),
                  gap = "16px",
                  uiOutput("kpi_dash_ferie_maturate"),
                  uiOutput("kpi_dash_ferie_godute"),
                  uiOutput("kpi_dash_ferie_rimanenti"),
                  uiOutput("kpi_dash_exfest_maturate"),
                  uiOutput("kpi_dash_exfest_godute"),
                  uiOutput("kpi_dash_exfest_rimanenti"),
                  uiOutput("kpi_dash_permessi_maturati"),
                  uiOutput("kpi_dash_permessi_goduti"),
                  uiOutput("kpi_dash_permessi_rimanenti")
                )
              )
            )
  ),
  
  # ── TAB 2: ANNO PER ANNO ──────────────────────────────────────────────────
  nav_panel("📅 Anno per anno",
            div(style = "max-width:1300px; margin:0 auto; padding:20px",
                layout_columns(
                  col_widths = c(6, 6),
                  card(card_header("Composizione del netto annuale"), plotlyOutput("grafico_annuale_netto", height = "300px")),
                  card(card_header("Confronto trattenute"), plotlyOutput("grafico_annuale_composizione", height = "300px"))
                ),
                div(style = "height:16px"),
                card(card_header("Riepilogo per anno (ore = ferie + permessi + ex festività)"), DTOutput("tabella_anni"))
            )
  ),
  
  # ── TAB 3: MESE PER MESE ──────────────────────────────────────────────────
  nav_panel("📋 Mese per mese",
            div(style = "max-width:1300px; margin:0 auto; padding:20px",
                div(class = "filters-panel",
                    div(class = "filter-group filter-group-column",
                        div(class = "filter-label", "Mese a confronto"),
                        div(class = "pill-radio",
                            radioButtons("filtro_mese_confronto", NULL, inline = TRUE,
                                         choices = setNames(1:12, c("Gen","Feb","Mar","Apr","Mag","Giu",
                                                                    "Lug","Ago","Set","Ott","Nov","Dic")),
                                         selected = as.integer(format(Sys.Date(), "%m")))
                        )
                    )
                ),
                layout_columns(
                  col_widths = c(6, 6),
                  card(card_header("Composizione del netto del mese, per anno"), plotlyOutput("grafico_mese_netto", height = "300px")),
                  card(card_header("Composizione trattenute, per anno"), plotlyOutput("grafico_mese_trattenute", height = "300px"))
                ),
                div(style = "height:16px"),
                div(class = "avviso",
                    "Le colonne 'Contributo IVS', 'IRPEF', 'Contrib. Fondo', 'Altre trattenute' ",
                    "mostrano l'importo effettivamente trattenuto in busta. ",
                    "Un valore negativo indica che l'importo è stato restituito in busta"
                ),
                div(style = "height:16px"),
                card(card_header("Tutte le buste paga"), DTOutput("tabella_mesi"))
            )
  ),
  
  # ── TAB 4: TFR ─────────────────────────────────────────────────────────────
  nav_panel("🏦 TFR",
            div(style = "max-width:1300px; margin:0 auto; padding:20px",
                div(class = "sezione-titolo", "📈 Andamento investimenti nel fondo"),
                card(plotlyOutput("grafico_tfr_cumulato", height = "320px")),
                div(style = "height:16px"),
                div(class = "sezione-titolo", "📈 Andamento TFR in azienda"),
                card(plotlyOutput("grafico_tfr_azienda", height = "280px")),
                div(style = "height:16px"),
                div(class = "sezione-titolo", "🗓️ Versamenti trimestrali"),
                div(class = "avviso",
                    "La tua azienda versa al fondo ", tags$b("trimestralmente"),
                    ", accumulando gli importi maturati nei 3 mesi precedenti. Questa tabella ",
                    "raggruppa per trimestre solare (T1 = gen-mar, T2 = apr-giu, T3 = lug-set, ",
                    "T4 = ott-dic) quanto risulta maturato/dedotto in busta in quel periodo — ",
                    "non è la data effettiva del bonifico al fondo, che non è indicata nel cedolino."
                ),
                card(
                  div(style = "max-height:420px; overflow-y:auto;", DTOutput("tabella_trimestrale"))
                ),
                div(style = "height:16px"),
                div(class = "sezione-titolo", "📋 Dettaglio mensile — Fondo"),
                card(DTOutput("tabella_tfr_fondo")),
                div(style = "height:16px"),
                div(class = "sezione-titolo", "📋 Dettaglio mensile — TFR in azienda"),
                card(DTOutput("tabella_tfr_azienda"))
            )
  ),
  
  # ── TAB 5: DIAGNOSI ───────────────────────────────────────────────────────
  nav_panel("🔧 Diagnosi",
            div(style = "max-width:1300px; margin:0 auto; padding:20px",
                div(class = "avviso",
                    "Questa sezione mostra esattamente ciò che il parser ha estratto da ogni PDF. ",
                    "Il Contributo IVS viene preso come ultimo importo della riga (il valore ",
                    "effettivamente trattenuto, non l'imponibile o la percentuale)."
                ),
                uiOutput("riepilogo_diagnosi_ui"),
                div(style = "height:16px"),
                card(card_header("Dati estratti per file"), DTOutput("tabella_debug")),
                div(style = "height:16px"),
                card(
                  card_header("Testo grezzo del PDF selezionato (pdf_text, solo per lettura umana)"),
                  div(style = "margin-bottom:8px", uiOutput("selettore_pdf_ui")),
                  verbatimTextOutput("testo_grezzo", placeholder = TRUE)
                )
            )
  )
)