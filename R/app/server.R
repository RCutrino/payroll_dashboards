# ══════════════════════════════════════════════════════════════════════════════
#  SERVER
# ══════════════════════════════════════════════════════════════════════════════
server <- function(input, output, session) {
  t0 <- proc.time()[["elapsed"]]
  session$onFlushed(function()
    log_tempo("avvio_dashboard", proc.time()[["elapsed"]] - t0), once = TRUE)
  stato_reset_store <- reactiveVal(NULL)
  stato_upload_pdf <- reactiveVal(NULL)

  observeEvent(input$aggiungi_pdf, {
    upload <- input$aggiungi_pdf
    if (is.null(upload) || nrow(upload) == 0) return()

    risultati <- tryCatch(
      salva_upload_pdf(upload),
      error = function(e) data.frame(
        file = "", messaggio = paste("Errore durante l'importazione:", conditionMessage(e)),
        ok = FALSE, stringsAsFactors = FALSE
      )
    )
    stato_upload_pdf(risultati)
    if (any(risultati$ok)) {
      showNotification(
        paste(sum(risultati$ok), "PDF caricati; dashboard in aggiornamento."),
        type = "message"
      )
    }
  })

  observeEvent(input$reset_store, {
    stato_reset_store(NULL)
    showModal(modalDialog(
      title = "Svuotare lo store?",
      "Verrà eliminata la cache dei dati estratti. I PDF non verranno modificati; lo store sarà ricreato ricaricando la dashboard.",
      footer = tagList(
        modalButton("Annulla"),
        actionButton("confirm_reset_store", "Svuota store", class = "btn-danger")
      ),
      easyClose = TRUE
    ))
  })

  observeEvent(input$confirm_reset_store, {
    removeModal()
    stato_reset_store(tryCatch({
      resetta_store()
      list(
        ok = TRUE,
        messaggio = "Store svuotato. Ricarica la dashboard per rielaborare i PDF."
      )
    }, error = function(e) {
      list(ok = FALSE, messaggio = paste("Impossibile svuotare lo store:", conditionMessage(e)))
    }))
  })

  # Tutte le buste lette, comprese quelle non riconosciute (servono alla Diagnosi)
  dati_importati <- reactive({
    input$aggiungi_pdf
    carica_tutti()
  })
  dati_tutti <- reactive({ trasforma_dati(dati_importati()) })
  
  # Solo le buste riconosciute con tutti i valori economici essenziali
  dati_raw <- reactive({
    d <- dati_importati()
    if (is.null(d)) return(d)
    d <- d[is.na(d$tipo_busta) | d$tipo_busta != "Sconosciuta", , drop = FALSE]
    trasforma_dati(filtra_buste_complete(d))
  })

  # Mese a confronto: parte dall'ultima busta disponibile (una volta sola)
  observeEvent(dati_raw(), {
    d <- dati_raw()
    req(!is.null(d), nrow(d) > 0)
    ultimo <- d %>% filter(!is.na(data)) %>% arrange(data) %>% slice_tail(n = 1)
    req(nrow(ultimo) > 0)
    updateRadioButtons(session, "filtro_mese_confronto", selected = ultimo$mese_num)
  }, once = TRUE)

  dati <- reactive({
    d <- dati_raw()
    req(!is.null(d), nrow(d) > 0)
    if (!is.null(input$filtro_anno) && input$filtro_anno != "Tutti") {
      d <- d %>% filter(anno == as.integer(input$filtro_anno))
    }
    if (!is.null(input$filtro_datore) && input$filtro_datore != "Tutti") {
      d <- d %>% filter(datore_lavoro == input$filtro_datore)
    }
    d
  })
  
  output$avviso_ui <- renderUI({
    n_tutti <- if (is.null(dati_tutti())) 0 else nrow(dati_tutti())
    n_ok <- if (is.null(dati_raw())) 0 else nrow(dati_raw())
    if (n_tutti == 0){
      div(class = "avviso", 
          "📂 Nessun PDF trovato nella cartella '", CARTELLA_PDF, "'. ",
          "Copia qui le buste paga e ricarica la dashboard."
          )
    } else if (n_ok == 0){
      div(class = "avviso", 
          "⚠️ Nessun PDF utilizzabile per i riepiloghi. ",
          "Controlla i dettagli nella scheda 'Diagnosi'."
          )
    } else if(n_ok < n_tutti){
      div(class = "avviso", 
          "⚠️" , n_tutti - n_ok,
          " PDF non riconosciuti o con valori economici essenziali mancanti, esclusi dai riepiloghi. ",
          "Dettagli nella scheda 'Diagnosi'."
          )
    }
  })

  output$riepilogo_diagnosi_ui <- renderUI({
    tutti <- dati_tutti()
    if (is.null(tutti) || nrow(tutti) == 0) {
      return(div(class = "avviso", "Nessun PDF trovato nella cartella delle buste paga."))
    }

    utilizzabili <- dati_raw()
    n_utilizzabili <- if (is.null(utilizzabili)) 0 else nrow(utilizzabili)
    n_totali <- nrow(tutti)
    div(
      class = "avviso",
      "PDF nel dettaglio diagnostico: ", n_totali,
      " · utilizzabili nei riepiloghi: ", n_utilizzabili,
      " · da verificare: ", n_totali - n_utilizzabili
    )
  })
  
  output$filtro_anno_ui <- renderUI({
    d <- dati_raw()
    req(!is.null(d), nrow(d) > 0)
    anni <- sort(unique(d$anno[!is.na(d$anno)]), decreasing = TRUE)
    anni <- c("Tutti", as.character(anni))
    radioButtons("filtro_anno", NULL, choices = anni, selected = "Tutti", inline = TRUE)
  })
  
  output$filtro_datore_ui <- renderUI({
    d <- dati_raw()
    req(!is.null(d), nrow(d) > 0)
    datori <- sort(unique(d$datore_lavoro[!is.na(d$datore_lavoro)]))
    if (length(datori) < 1) return(NULL)
    datori <- c("Tutti", datori)
    radioButtons("filtro_datore", NULL, choices = datori, selected = "Tutti", inline = TRUE)
  })
  
  # ── KPI ─────────────────────────────────────────────────────────────────────
  output$kpi_netto_tot <- renderUI({
    d <- dati(); req(!is.null(d), nrow(d) > 0)
    kpi_card("", "Netto totale percepito", fmt_eur(sum(d$netto, na.rm = TRUE)), "💰", COLORI$netto)
  })
  output$kpi_netto_medio <- renderUI({
    d <- dati(); req(!is.null(d), nrow(d) > 0)
    kpi_card("", "Netto medio", fmt_eur(media_sicura(d$netto)), "📊", "#42A5F5")
  })
  output$kpi_lordo_tot <- renderUI({
    d <- dati(); req(!is.null(d), nrow(d) > 0)
    kpi_card("", "Totale competenze", fmt_eur(sum(d$lordo, na.rm = TRUE)), "📄", COLORI$lordo)
  })
  output$kpi_n_bp <- renderUI({
    d <- dati(); req(!is.null(d), nrow(d) > 0)
    kpi_card("", "Buste paga", nrow(d), "📑", "#78909C")
  })
  
  output$kpi_crescita_netto <- renderUI({
    d <- dati_raw(); req(!is.null(d), nrow(d) > 0)
    tab <- d %>%
      filter(!is.na(anno)) %>%
      group_by(anno) %>%
      summarise(
        n_bp = n(),
        n_mesi = n_distinct(mese_num, na.rm = TRUE),
        netto_tot = sum(netto, na.rm = TRUE),
        .groups = "drop") %>%
      filter(n_mesi == 12) %>%
      arrange(desc(anno))
    # confronto valido solo tra due anni consecutivi, completi (12 mesi)
    # e con lo stesso numero di buste (stesse mensilità aggiuntive)
    req(nrow(tab) >= 2,
        tab$anno[1] == tab$anno[2] + 1,
        tab$n_bp[1] == tab$n_bp[2])
    
    anno_corrente    <- tab$anno[1]
    anno_precedente  <- tab$anno[2]
    netto_corrente   <- tab$netto_tot[1]
    netto_precedente <- tab$netto_tot[2]
    crescita         <- (netto_corrente - netto_precedente) / netto_precedente * 100
    
    valore  <- paste0(ifelse(crescita >= 0, "+", ""),
                      round(crescita, 1),
                      "%")
    colore  <- if (crescita >= 0) "#28a745" else "#dc3545"
    simbolo <- if (crescita >= 0) "▲" else "▼"
    kpi_card("", "Crescita del netto rispetto anno precedente", valore, simbolo, colore)
  })
  
  output$kpi_dash_tfr_azienda <- renderUI({
    d <- dati_raw(); req(!is.null(d), nrow(d) > 0)
    ultimo <- d %>% 
      arrange(data) %>% 
      filter(!is.na(tfr_azienda)) %>% 
      slice_tail(n = 1)
    valore <- if (nrow(ultimo) > 0) ultimo$tfr_azienda else NA_real_
    kpi_card("", "TFR maturato in azienda", fmt_eur(valore), "🏢", "#FF9800")
  })
  output$kpi_dash_tfr_fondo <- renderUI({
    d <- dati_raw(); req(!is.null(d), nrow(d) > 0)
    ultimo <- d %>% 
      arrange(data) %>% 
      slice_tail(n = 1)
    kpi_card("", "Investimento totale nel fondo", fmt_eur(ultimo$fondo_totale_cum), "🏦", "#4CAF50")
  })
  
  riepilogo_ferie_permessi <- reactive({
    d <- dati_raw()
    req(!is.null(d), nrow(d) > 0)
    per_anno <- d %>%
      filter(!is.na(anno)) %>%
      group_by(anno) %>%
      summarise(
        mat_ferie = if (any(mese_num == 12 & tipo_busta != "13ª", na.rm = TRUE)) {
          ferie_maturate[which(mese_num == 12 & tipo_busta != "13ª")[1]]
        } else {
          last(ferie_maturate)
        },
        
        god_ferie = if (any(mese_num == 12 & tipo_busta != "13ª", na.rm = TRUE)) {
          ferie_godute[which(mese_num == 12 & tipo_busta != "13ª")[1]]
        } else {
          last(ferie_godute)
        },
        
        mat_perm = if (any(mese_num == 12 & tipo_busta != "13ª", na.rm = TRUE)) {
          permessi_maturati[which(mese_num == 12 & tipo_busta != "13ª")[1]]
        } else {
          last(permessi_maturati)
        },
        
        god_perm = if (any(mese_num == 12 & tipo_busta != "13ª", na.rm = TRUE)) {
          permessi_goduti[which(mese_num == 12 & tipo_busta != "13ª")[1]]
        } else {
          last(permessi_goduti)
        },
        
        mat_exf = if (any(mese_num == 12 & tipo_busta != "13ª", na.rm = TRUE)) {
          exfest_maturate[which(mese_num == 12 & tipo_busta != "13ª")[1]]
        } else {
          last(exfest_maturate)
        },
        
        god_exf = if (any(mese_num == 12 & tipo_busta != "13ª", na.rm = TRUE)) {
          exfest_godute[which(mese_num == 12 & tipo_busta != "13ª")[1]]
        } else {
          last(exfest_godute)
        },
        
        .groups = "drop"
      )
    
    list(
      ferie_mat = sum(coalesce(per_anno$mat_ferie, 0)),
      ferie_god = sum(coalesce(per_anno$god_ferie, 0)),
      perm_mat  = sum(coalesce(per_anno$mat_perm, 0)),
      perm_god  = sum(coalesce(per_anno$god_perm, 0)),
      exf_mat   = sum(coalesce(per_anno$mat_exf, 0)),
      exf_god   = sum(coalesce(per_anno$god_exf, 0))
    )
  })
  
  output$kpi_dash_ferie_maturate <- renderUI({
    r <- riepilogo_ferie_permessi()
    kpi_card("", "Ferie maturate (totale)", fmt_giorni(r$ferie_mat), "🏖️", "#2196F3")
  })
  output$kpi_dash_ferie_godute <- renderUI({
    r <- riepilogo_ferie_permessi()
    kpi_card("", "Ferie godute (totale)", fmt_giorni(r$ferie_god), "✅", "#4CAF50")
  })
  output$kpi_dash_ferie_rimanenti <- renderUI({
    r <- riepilogo_ferie_permessi()
    kpi_card("", "Ferie rimanenti", fmt_giorni(r$ferie_mat - r$ferie_god), "⏳", "#FF9800")
  })
  output$kpi_dash_permessi_maturati <- renderUI({
    r <- riepilogo_ferie_permessi()
    kpi_card("", "Permessi maturati (totale)", fmt_giorni(r$perm_mat), "🏖️", "#2196F3")
  })
  output$kpi_dash_permessi_goduti <- renderUI({
    r <- riepilogo_ferie_permessi()
    kpi_card("", "Permessi goduti (totale)", fmt_giorni(r$perm_god), "✅", "#4CAF50")
  })
  output$kpi_dash_permessi_rimanenti <- renderUI({
    r <- riepilogo_ferie_permessi()
    kpi_card("", "Permessi rimanenti", fmt_giorni(r$perm_mat - r$perm_god), "⏳", "#AB47BC")
  })
  output$kpi_dash_exfest_maturate <- renderUI({
    r <- riepilogo_ferie_permessi()
    kpi_card("", "Ex fest. maturate (totale)", fmt_giorni(r$exf_mat), "🏖️", "#2196F3")
  })
  output$kpi_dash_exfest_godute <- renderUI({
    r <- riepilogo_ferie_permessi()
    kpi_card("", "Ex fest. godute (totale)", fmt_giorni(r$exf_god), "✅", "#4CAF50")
  })
  output$kpi_dash_exfest_rimanenti <- renderUI({
    r <- riepilogo_ferie_permessi()
    kpi_card("", "Ex fest. rimanenti", fmt_giorni(r$exf_mat - r$exf_god), "⏳", "#AB47BC")
  })
  
  # ── Grafico fondo: crescita cumulata + fasce trimestrali ──────────────────────
  # Area impilata (TFR trasferito, versato da te, versato azienda). 
  # Fascia trimestrale con totale versato al fondo, etichetta T1/T2/T3/T4 anno.
  output$grafico_tfr_cumulato <- renderPlotly({
    d <- dati_raw(); req(!is.null(d), nrow(d) > 0)
    d <- d %>% 
      filter(!is.na(data)) %>% 
      arrange(data, file) %>%
      mutate(
        liv1_tfr     = fondo_tfr_cum,                    # TFR trasferito al fondo
        liv2_te      = liv1_tfr + fondo_dip_cum,          # + contributo tuo (base + volontario)
        liv3_totale  = liv2_te + fondo_azienda_cum        # + contributo azienda
      )
    if (nrow(d) == 0) return(plotly_empty())
    # Parte il primo mese dell'anno del primo versamento
    inizio <- year(min(d$data[d$liv3_totale > 0]))
    d <- d %>% filter(data >= as.Date(paste0(inizio, "-01-01")))
    # Fasce trimestrali: stessi criteri della tabella "Versamenti trimestrali".
    trim <- d %>%
      mutate(trim_num = ceiling(mese_num / 3)) %>%
      group_by(anno, trim_num) %>%
      summarise(
        ultimo_dato = max(data),
        tfr_trasf   = sum(coalesce(fondo_tfr_mese, 0)),
        versato     = sum(coalesce(fondo_tfr_mese, 0) + coalesce(fondo_base_dipendente, 0) +
                            coalesce(fondo_volontario, 0) + coalesce(fondo_base_azienda, 0)),
        .groups = "drop"
      ) %>%
      filter(tfr_trasf > 0) %>%
      mutate(
        x0 = pmax(as.Date(sprintf("%d-%02d-01", as.integer(anno), as.integer((trim_num - 1) * 3 + 1))),
                  min(d$data)),
        x1 = pmin(as.Date(sprintf("%d-%02d-01", as.integer(anno), as.integer((trim_num - 1) * 3 + 3))),
                  ultimo_dato),
        centro = x0 + floor(as.numeric(x1 - x0) / 2),
        testo  = paste0("T", trim_num, " ", anno, "<br><b>+ ", EURO, "\u00A0",
                        format(round(versato), big.mark = ".", decimal.mark = ","), "</b>")
      )
    fasce <- lapply(seq_len(nrow(trim)), function(i) list(
      type = "rect", xref = "x", yref = "paper",
      x0 = format(trim$x0[i]), x1 = format(trim$x1[i]), y0 = 0, y1 = 1,
      fillcolor = "rgba(11,11,11,0.05)", line = list(width = 0), layer = "below"
    ))
    etichette <- lapply(seq_len(nrow(trim)), function(i) list(
      x = format(trim$centro[i]), y = 1, xref = "x", yref = "paper", yanchor = "bottom",
      text = trim$testo[i], showarrow = FALSE, font = list(size = 12, color = "#344054")
    ))
    plot_ly(d, x = ~data) %>%
      add_trace(
        y = ~liv1_tfr, name = "TFR trasferito", type = "scatter", mode = "lines",
        fill = "tozeroy", fillcolor = "rgba(255,152,0,0.45)",
        line = list(color = "#FF9800", width = 2),
        text = ~paste0(mese_label, "<br>TFR trasferito (cum.): ", fmt_eur(liv1_tfr)),
        hoverinfo = "text"
      ) %>%
      add_trace(
        y = ~liv2_te, name = "+ Versato da te", type = "scatter", mode = "lines",
        fill = "tonexty", fillcolor = "rgba(33,150,243,0.45)",
        line = list(color = "#2196F3", width = 2),
        text = ~paste0(mese_label, "<br>+ Versato da te (cum.): ", fmt_eur(liv2_te)),
        hoverinfo = "text"
      ) %>%
      add_trace(
        y = ~liv3_totale, name = "+ Versato azienda", type = "scatter", mode = "lines",
        fill = "tonexty", fillcolor = "rgba(76,175,80,0.45)",
        line = list(color = "#4CAF50", width = 2),
        text = ~paste0(mese_label, "<br>Totale fondo (cum.): ", fmt_eur(liv3_totale)),
        hoverinfo = "text"
      ) %>%
      layout(
        shapes = fasce,
        annotations = etichette,
        yaxis = list(title = "", rangemode = "tozero"),
        xaxis = list(title = ""),
        legend = list(orientation = "h", y = -0.15),
        margin = list(t = 50)
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # ── Grafico andamento TFR in azienda nel tempo ───────────────────────────────
  output$grafico_tfr_azienda <- renderPlotly({
    d <- dati(); req(!is.null(d), nrow(d) > 0)
    d <- prepara_tfr_azienda(d)
    d <- d %>% 
      filter(!is.na(data), !is.na(visual_tfr_azienda)) %>%
      arrange(data, ordine_periodo, file)
    if (nrow(d) == 0) return(plotly_empty())
    d_31_12 <- dati_raw()
    if (!is.null(input$filtro_datore) && input$filtro_datore != "Tutti") {
      d_31_12 <- d_31_12 %>% filter(datore_lavoro == input$filtro_datore)
    }
    d_31_12 <- prepara_tfr_azienda(d_31_12)
    anni <- d_31_12 %>%
      filter(!is.na(anno), tipo_busta != "13ª", !is.na(visual_tfr_azienda)) %>%
      pull(anno)
    anno_inizio <- if (length(anni) > 0) min(anni) else NA_integer_
    anno_corrente <- if (length(anni) > 0) max(anni) else NA_integer_
    saldo_da_ultima_busta <- d_31_12 %>%
      filter(!is.na(data), !is.na(anno), tipo_busta != "13ª",
             !is.na(visual_tfr_azienda)) %>%
      arrange(desc(ordine_periodo), desc(data), file) %>%
      group_by(anno) %>%
      slice_head(n = 1) %>%
      ungroup() %>%
      transmute(anno, fondo_31_12_ultima = visual_tfr_azienda)
    saldo_da_13 <- d_31_12 %>%
      filter(!is.na(anno), tipo_busta == "13ª", !is.na(visual_tfr_azienda)) %>%
      arrange(desc(data), file) %>%
      group_by(anno) %>%
      slice_head(n = 1) %>%
      ungroup() %>%
      transmute(anno, fondo_31_12_13 = visual_tfr_azienda)
    saldi_31_12 <- full_join(saldo_da_ultima_busta, saldo_da_13, by = "anno") %>%
      mutate(
        fondo_31_12 = if_else(
          anno == anno_corrente & is.na(fondo_31_12_13),
          NA_real_,
          coalesce(fondo_31_12_13, fondo_31_12_ultima)
        )
      ) %>%
      select(anno, fondo_31_12) %>%
      arrange(anno) %>%
      mutate(
        fondo_31_12_precedente = if_else(
          lag(anno) == anno - 1L, lag(fondo_31_12), NA_real_
        )
      ) %>%
      select(anno, fondo_31_12, fondo_31_12_precedente)
    annuo <- d %>%
      filter(!is.na(anno)) %>%
      arrange(desc(ordine_periodo), desc(data), file) %>%
      group_by(anno) %>%
      slice_head(n = 1) %>%
      ungroup() %>%
      transmute(anno, ultimo_dato = data, saldo_ultimo_mese = visual_tfr_azienda) %>%
      left_join(saldi_31_12, by = "anno") %>%
      mutate(
        variazione = case_when(
          !is.na(fondo_31_12) & !is.na(fondo_31_12_precedente) ~
            fondo_31_12 - fondo_31_12_precedente,
          !is.na(fondo_31_12) & anno == anno_inizio ~ fondo_31_12,
          is.na(fondo_31_12) & anno == anno_corrente &
            !is.na(fondo_31_12_precedente) ~
            saldo_ultimo_mese - fondo_31_12_precedente,
          is.na(fondo_31_12) & anno == anno_corrente &
            anno == anno_inizio ~ saldo_ultimo_mese,
          TRUE ~ NA_real_
        ),
        x0 = pmax(as.Date(sprintf("%d-01-01", as.integer(anno))), min(d$data)),
        x1 = pmin(as.Date(sprintf("%d-12-31", as.integer(anno))), ultimo_dato),
        centro = x0 + floor(as.numeric(x1 - x0) / 2),
        testo = paste0(
          anno, "<br><b>",
          if_else(anno == anno_corrente & is.na(fondo_31_12),
                  "Var. ultimo mese: ", "Var.: "),
          if_else(!is.na(variazione) & variazione > 0, "+ ", ""),
          if_else(is.na(variazione), "n.d.", fmt_eur(variazione)),
          "<br>F.do 31/12: ", fmt_eur(fondo_31_12), "</b>"
        )
      )
    fasce <- lapply(seq_len(nrow(annuo)), function(i) list(
      type = "rect", xref = "x", yref = "paper",
      x0 = format(annuo$x0[i]), x1 = format(annuo$x1[i]), y0 = 0, y1 = 1,
      fillcolor = "rgba(11,11,11,0.05)", line = list(width = 0), layer = "below"
    ))
    etichette <- lapply(seq_len(nrow(annuo)), function(i) list(
      x = format(annuo$centro[i]), y = 1, xref = "x", yref = "paper", yanchor = "bottom",
      text = annuo$testo[i], showarrow = FALSE, font = list(size = 12, color = "#344054")
    ))
    plot_ly(d, x = ~data, y = ~visual_tfr_azienda, type = "scatter", mode = "lines+markers",
            fill = "tozeroy", fillcolor = "rgba(255,152,0,0.35)",
            line = list(color = "#FF9800", width = 2),
            marker = list(color = "#FF9800", size = 6),
            text = ~paste0(mese_label, "<br>TFR in azienda: ", fmt_eur(visual_tfr_azienda)),
            hoverinfo = "text"
    ) %>%
      layout(
        shapes = fasce,
        annotations = etichette,
        yaxis = list(title = "", rangemode = "tozero"),
        xaxis = list(title = ""),
        margin = list(t = 50)
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # ── Tabella dettaglio mensile TFR ────────────────────────────────────────────
  output$tabella_tfr_fondo <- renderDT({
    d <- dati_raw(); req(!is.null(d), nrow(d) > 0)
    tab <- d %>% 
      filter(fondo_totale_cum >0) %>%
      arrange(desc(data), file) %>%
      transmute(
        Mese                    = mese_label,
        `TFR trasf. (mese)`     = fmt_eur(fondo_tfr_mese),
        `Contrib. base (tuo)`   = fmt_eur(fondo_base_dipendente),
        `Contrib. volontario`   = fmt_eur(fondo_volontario),
        `Contrib. azienda`      = fmt_eur(fondo_base_azienda),
        `Fondo totale (cum.)`   = fmt_eur(fondo_totale_cum)
      )
    datatable(tab, rownames = FALSE, options = list(pageLength = 25, dom = "ftp", scrollX = TRUE),
              class = "compact stripe")
  })
  
  output$tabella_tfr_azienda <- renderDT({
    d <- dati(); req(!is.null(d), nrow(d) > 0)
    tab <- prepara_tfr_azienda(d) %>%
      arrange(desc(anno), desc(ordine_periodo), desc(data), file) %>%
      transmute( Mese = mese_label, Tipo = tipo_busta, Azienda = datore_lavoro,
                 `Quota mensile T.F.R.` = fmt_eur(visual_tfr_quota_mese),
                 `Quota in azienda` = fmt_eur(visual_tfr_quota_cum),
                 `F.do 31/12` = fmt_eur(visual_fondo),
                 `Rivalutazione` = fmt_eur(visual_rivalutazione),
                 `Imposta rival.` = fmt_eur(visual_imp_rival),
                 `TFR azienda (cum.)` = fmt_eur(visual_tfr_azienda)
      )
    datatable(tab, rownames = FALSE, options = list(pageLength = 25, dom = "ftp", scrollX = TRUE),
              class = "compact stripe")
  })
  
  # ── Tabella versamenti trimestrali (raggruppamento per trimestre solare) ────
  output$tabella_trimestrale <- renderDT({
    d <- dati_raw(); req(!is.null(d), nrow(d) > 0)
    d <- d %>% filter(!is.na(data))
    if (nrow(d) == 0) {
      return(datatable(data.frame(Messaggio = "Nessuna data riconosciuta nei PDF caricati"), rownames = FALSE))
    }
    tab <- d %>%
      mutate(trimestre_num = ceiling(mese_num / 3),
             Trimestre = paste0(anno, " · T", trimestre_num)) %>%
      arrange(anno, trimestre_num) %>%
      group_by(Trimestre, anno, trimestre_num) %>%
      summarise(
        `Mesi inclusi`         = paste(mese_label, collapse = ", "),
        `TFR trasferito`       = sum(coalesce(fondo_tfr_mese, 0)),
        `Contributo personale` = sum(
          coalesce(fondo_base_dipendente, 0) + coalesce(fondo_volontario, 0)
        ),
        `Contrib. azienda`     = sum(coalesce(fondo_base_azienda, 0)),
        .groups = "drop"
      ) %>%
      mutate(`Totale versato al fondo` =
               `TFR trasferito` + `Contributo personale` + `Contrib. azienda`) %>%
      arrange(desc(anno), desc(trimestre_num)) %>%
      filter(`TFR trasferito` > 0) %>%
      transmute(
        Trimestre,
        `Mesi inclusi`,
        `TFR trasferito`      = fmt_eur(`TFR trasferito`),
        `Contributo personale` = fmt_eur(`Contributo personale`),
        `Contrib. azienda`    = fmt_eur(`Contrib. azienda`),
        `Totale versato al fondo` = fmt_eur(`Totale versato al fondo`)
      )
    datatable(tab, rownames = FALSE, options = list(pageLength = 12, dom = "ftp", scrollX = TRUE),
              class = "compact stripe")
  })
  
  # ── Grafico netto mensile ────────────────────────────────────────────────────
  output$grafico_netto <- renderPlotly({
    d <- dati(); req(!is.null(d), nrow(d) > 0)
    d <- d %>% 
      filter(!is.na(data), is.finite(netto)) %>% 
      arrange(data, file)
    if (nrow(d) == 0) {
      return(plot_ly(type = "scatter", mode = "markers", x = numeric(0), y = numeric(0)) %>%
               layout(title = "Nessun dato netto disponibile") %>%
               config(displayModeBar = FALSE))
    }
    d <- d %>% 
      mutate(
        mese_label = if_else(!is.na(mese_label), mese_label, format(data, "%b %Y")),
        tooltip = paste0(mese_label, " — ", tipo_busta, "<br>", fmt_eur(netto))
      )
    p <- ggplot(d, aes(x = data, y = netto, text = tooltip)) +
      geom_col(fill = COLORI$netto, alpha = .85, width = 20) +
      scale_y_continuous(labels = label_dollar(prefix = EURO, big.mark = ".", decimal.mark = ",")) +
      scale_x_date(date_labels = "%b\n%Y") +
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 11) +
      theme(panel.grid.minor = element_blank())
    # LOESS solo con abbastanza punti distinti, altrimenti geom_smooth erroa
    if (nrow(d) >= 4 && length(unique(d$data)) >= 4) {
      p <- p + geom_smooth(method = "loess", formula = y ~ x, se = FALSE,
                           color = "#0D47A1", linewidth = .8, linetype = "dashed")
    }
    ggplotly(p, tooltip = "text") %>% 
      config(displayModeBar = FALSE)
  })
  
  # ── Grafico composizione stipendio (donut) ───────────────────────────────────
  output$grafico_composizione <- renderPlotly({
    d <- dati(); req(!is.null(d), nrow(d) > 0)
    fondo_bp <- coalesce(d$fondo_base_dipendente, 0) + coalesce(d$fondo_volontario, 0)
    netto_m <- media_sicura(d$netto)
    contr_m <- media_sicura(d$contributi)
    irpef_m <- media_sicura(d$irpef)
    fondo_m <- media_sicura(fondo_bp)
    altro_m <- max(media_sicura(d$lordo - d$netto - coalesce(d$contributi, 0) -
                                  coalesce(d$irpef, 0) - fondo_bp), 0)
    
    voci <- c("Netto", "Contributi INPS", "IRPEF", "Contributo fondo", "Altre trattenute")
    vals <- pmax(c(netto_m, contr_m, irpef_m, fondo_m, altro_m), 0)
    # etichette % solo sulle fette sopra il 4%, le altre restano nella legenda e nel tooltip
    quota <- if (sum(vals) > 0) vals / sum(vals) else rep(0, length(vals))
    etichette <- ifelse(quota >= 0.04, paste0(round(quota * 100, 1), "%"), "")
    
    plot_ly(labels = voci, values = vals, type = "pie", hole = .5,
            marker = list(colors = c(COLORI$netto, COLORI$contributi, COLORI$irpef, "#4CAF50", COLORI$altro),
                          line = list(color = "#fff", width = 2)),
            text = etichette, 
            textinfo = "text", 
            textposition = "inside", 
            hoverinfo = "label+value",
            hovertemplate = paste0("<b>%{label}</b><br>", EURO, " %{value:,.2f}<extra></extra>")) %>%
      layout(showlegend = TRUE, 
            legend = list(orientation = "v", 
                          x = 1, xanchor = "left", 
                          y = 0.5, yanchor = "middle",
                          font = list(size = 11)),
            margin = list(t = 10, b = 10, l = 10, r = 10)) %>%
      config(displayModeBar = FALSE)
  })
  
  # ── Grafico netto per anno ───────────────────────────────────────────────────
  output$grafico_annuale_netto <- renderPlotly({
    d <- dati_raw(); req(!is.null(d), nrow(d) > 0)
    da <- d %>% 
      filter(!is.na(anno), is.finite(netto)) %>%
      group_by(anno) %>%
      summarise(netto_tot = sum(netto),
                trasferta_tot = sum(coalesce(trasferta, 0)),
                rimborso_tot = sum(coalesce(rimborso_note_spese, 0)),
                n_bp = n(), .groups = "drop") %>%
      transmute(anno, netto_tot, n_bp,
                `Netto senza trasferte/rimborsi` = netto_tot - trasferta_tot - rimborso_tot,
                Trasferta = trasferta_tot,
                `Rimborso note spese` = rimborso_tot) %>%
      pivot_longer(-c(anno, netto_tot, n_bp), names_to = "voce", values_to = "importo") %>%
      mutate(voce = factor(voce, levels = c("Netto senza trasferte/rimborsi",
                                            "Trasferta", "Rimborso note spese")),
             tooltip = paste0(anno, " — ", as.character(voce), "<br>",
                              fmt_eur(importo), "<br>Netto totale: ",
                              fmt_eur(netto_tot), "<br>", n_bp,
                              ifelse(n_bp == 1, " busta", " buste")))
    if (nrow(da) == 0) return(plotly_empty())
    p <- ggplot(da, aes(x = factor(anno), y = importo, fill = voce, text = tooltip)) +
      geom_col(position = position_stack(reverse = TRUE), alpha = .85) +
      scale_fill_manual(values = c("Netto senza trasferte/rimborsi" = COLORI$netto,
                                   "Trasferta" = COLORI$trasferta,
                                   "Rimborso note spese" = COLORI$rimborso)) +
      scale_y_continuous(labels = label_dollar(prefix = EURO, big.mark = ".", decimal.mark = ",")) +
      labs(x = NULL, y = NULL, fill = NULL) +
      theme_minimal(base_size = 11) +
      theme(legend.position = "bottom", panel.grid.minor = element_blank())
    ggplotly(p, tooltip = "text") %>%
      config(displayModeBar = FALSE)
  })
  
  # ── Grafico trattenute per anno ─────────────────────────────────
  output$grafico_annuale_composizione <- renderPlotly({
    d <- dati_raw(); req(!is.null(d), nrow(d) > 0)
    da <- d %>% 
      filter(!is.na(anno)) %>% 
      group_by(anno) %>%
      summarise(contr = sum(contributi, na.rm = TRUE),
                irp   = sum(irpef, na.rm = TRUE),
                fondo = sum(coalesce(fondo_base_dipendente, 0) + coalesce(fondo_volontario, 0)),
                tot   = sum(trattenute, na.rm = TRUE), .groups = "drop") %>%
      mutate(altro = pmax(tot - contr - irp - fondo, 0)) %>%
      select(anno, `Contributi INPS` = contr, IRPEF = irp,
             `Contributo fondo` = fondo, `Altre trattenute` = altro) %>%
      pivot_longer(-anno, names_to = "voce", values_to = "importo") %>%
      mutate(voce = factor(voce, levels = c("Altre trattenute", "Contributo fondo", "IRPEF", "Contributi INPS")))
    if (nrow(da) == 0) return(plotly_empty())
    p <- ggplot(da, aes(x = factor(anno), y = importo, fill = voce,
                        text = paste0(anno, " — ", voce, "<br>", fmt_eur(importo)))) +
      geom_col(alpha = .85) +
      scale_fill_manual(values = c("Contributi INPS" = COLORI$contributi,
                                   "IRPEF" = COLORI$irpef,
                                   "Contributo fondo" = "#4CAF50",
                                   "Altre trattenute" = COLORI$altro)) +
      scale_y_continuous(labels = label_dollar(prefix = EURO, big.mark = ".", decimal.mark = ",")) +
      labs(x = NULL, y = NULL, fill = NULL) +
      theme_minimal(base_size = 11) +
      theme(legend.position = "bottom", panel.grid.minor = element_blank())
    ggplotly(p, tooltip = "text") %>%
      config(displayModeBar = FALSE)
  })
  
  # ── Scheda Mese: confronto stesso mese tra anni ──────────────────────────────
  dati_mese <- reactive({
    d <- dati_raw(); req(!is.null(d), nrow(d) > 0, input$filtro_mese_confronto)
    d %>% filter(!is.na(anno), mese_num == as.integer(input$filtro_mese_confronto))
  })
  
  output$grafico_mese_netto <- renderPlotly({
    da <- dati_mese() %>%
      filter(is.finite(netto)) %>%
      group_by(anno) %>%
      summarise(netto_tot = sum(netto),
                trasferta_tot = sum(coalesce(trasferta, 0)),
                rimborso_tot = sum(coalesce(rimborso_note_spese, 0)),
                n_bp = n(), .groups = "drop") %>%
      transmute(anno, netto_tot, n_bp,
                `Netto senza trasferte/rimborsi` = netto_tot - trasferta_tot - rimborso_tot,
                Trasferta = trasferta_tot,
                `Rimborso note spese` = rimborso_tot) %>%
      pivot_longer(-c(anno, netto_tot, n_bp), names_to = "voce", values_to = "importo") %>%
      mutate(voce = factor(voce, levels = c("Netto senza trasferte/rimborsi",
                                            "Trasferta", "Rimborso note spese")),
             tooltip = paste0(anno, " — ", as.character(voce), "<br>",
                              fmt_eur(importo), "<br>Netto totale: ",
                              fmt_eur(netto_tot), "<br>", n_bp,
                              ifelse(n_bp == 1, " busta", " buste")))
    if (nrow(da) == 0) return(plotly_empty())
    p <- ggplot(da, aes(x = factor(anno), y = importo, fill = voce, text = tooltip)) +
      geom_col(position = position_stack(reverse = TRUE), alpha = .85) +
      scale_fill_manual(values = c("Netto senza trasferte/rimborsi" = COLORI$netto,
                                   "Trasferta" = COLORI$trasferta,
                                   "Rimborso note spese" = COLORI$rimborso)) +
      scale_y_continuous(labels = label_dollar(prefix = EURO, big.mark = ".", decimal.mark = ",")) +
      labs(x = NULL, y = NULL, fill = NULL) +
      theme_minimal(base_size = 11) +
      theme(legend.position = "bottom", panel.grid.minor = element_blank())
    ggplotly(p, tooltip = "text") %>%
      config(displayModeBar = FALSE)
  })
  
  output$grafico_mese_trattenute <- renderPlotly({
    da <- dati_mese() %>% group_by(anno) %>%
      summarise(contr = sum(contributi, na.rm = TRUE),
                irp   = sum(irpef, na.rm = TRUE),
                fondo = sum(coalesce(fondo_base_dipendente, 0) + coalesce(fondo_volontario, 0)),
                tot   = sum(trattenute, na.rm = TRUE), .groups = "drop") %>%
      mutate(altro = pmax(tot - contr - irp - fondo, 0)) %>%
      select(anno, 
             `Contributi INPS` = contr, 
             IRPEF = irp, 
             `Contributi fondo` = fondo,
             `Altre trattenute` = altro) %>%
      pivot_longer(-anno, names_to = "voce", values_to = "importo") %>%
      mutate(voce = factor(voce, levels = c("Altre trattenute", "Contributi fondo", "IRPEF", "Contributi INPS")))
    if (nrow(da) == 0) return(plotly_empty())
    p <- ggplot(da, aes(x = factor(anno), y = importo, fill = voce,
                        text = paste0(anno, " — ", voce, "<br>", fmt_eur(importo)))) +
      geom_col(alpha = .85) +
      scale_fill_manual(values = c("Contributi INPS" = COLORI$contributi,
                                   "IRPEF" = COLORI$irpef,
                                   "Contributi fondo" = "#4CAF50",
                                   "Altre trattenute" = COLORI$altro)) +
      scale_y_continuous(labels = label_dollar(prefix = EURO, big.mark = ".", decimal.mark = ",")) +
      labs(x = NULL, y = NULL, fill = NULL) +
      theme_minimal(base_size = 11) +
      theme(legend.position = "bottom", panel.grid.minor = element_blank())
    ggplotly(p, tooltip = "text") %>%
      config(displayModeBar = FALSE)
  })
  
  # ── Tabelle ──────────────────────────────────────────────────────────────────
  output$tabella_anni <- renderDT({
    d <- dati_raw()
    req(!is.null(d), nrow(d) > 0)
    tab <- d %>% 
      filter(!is.na(anno)) %>% 
      mutate(.fondo = coalesce(fondo_base_dipendente, 0) + coalesce(fondo_volontario, 0),
             .altre = trattenute - coalesce(contributi, 0) - coalesce(irpef, 0) - .fondo) %>%
      group_by(Anno = anno) %>%
      summarise(
        `N. BP` = n(),
        `Netto tot.` = fmt_eur(sum(netto, na.rm = TRUE)),
        `Netto medio` = fmt_eur(media_sicura(netto)),
        `Trasferta (nel netto)` = fmt_eur(sum(trasferta, na.rm = TRUE)),
        `Rimborso note spese (nel netto)` = fmt_eur(sum(rimborso_note_spese, na.rm = TRUE)),
        `Totale competenze` = fmt_eur(sum(lordo, na.rm = TRUE)),
        `Totale trattenute` = fmt_eur(sum(trattenute, na.rm = TRUE)),
        `Contributi IVS` = fmt_eur(sum(contributi, na.rm = TRUE)),
        `IRPEF` = fmt_eur(sum(irpef, na.rm = TRUE)),
        `Conguaglio IRPEF (già incluso in IRPEF)` =
          if (all(is.na(irpef_conguaglio))) "—" else
            fmt_eur(abs(sum(irpef_conguaglio, na.rm = TRUE))),
        `Rimborso 730 (già incluso nelle competenze)` =
          if (all(is.na(rimborso_730))) "—" else
            fmt_eur(sum(rimborso_730, na.rm = TRUE)),
        `Contributo fondo` = fmt_eur(sum(.fondo, na.rm = TRUE)),
        `Altre trattenute` = fmt_eur(pmax(sum(.altre, na.rm = TRUE), 0)),
        `Ore maturate` =fmt_ore(
          coalesce(valore_fine_anno(ferie_maturate, mese_num, tipo_busta),0) +
            coalesce(valore_fine_anno(permessi_maturati, mese_num, tipo_busta),0) +
            coalesce(valore_fine_anno(exfest_maturate, mese_num, tipo_busta),0)),
        `Ore godute` =fmt_ore(
          coalesce(valore_fine_anno(ferie_godute, mese_num, tipo_busta),0) +
            coalesce(valore_fine_anno(permessi_goduti, mese_num, tipo_busta),0) +
            coalesce(valore_fine_anno(exfest_godute, mese_num, tipo_busta),0)),
        `Ore restanti` =fmt_ore(
          coalesce(valore_fine_anno(ferie_maturate, mese_num, tipo_busta),0) +
            coalesce(valore_fine_anno(permessi_maturati, mese_num, tipo_busta),0) +
            coalesce(valore_fine_anno(exfest_maturate, mese_num, tipo_busta),0) -
            coalesce(valore_fine_anno(ferie_godute, mese_num, tipo_busta),0) -
            coalesce(valore_fine_anno(permessi_goduti, mese_num, tipo_busta),0) -
            coalesce(valore_fine_anno(exfest_godute, mese_num, tipo_busta),0)),
        
        .groups = "drop"
      ) %>% arrange(desc(Anno))
    datatable(tab, rownames = FALSE, options = list(dom = "t", pageLength = 20, scrollX = TRUE),
              class = "compact stripe")
  })
  
  output$tabella_mesi <- renderDT({
    d <- dati(); req(!is.null(d), nrow(d) > 0)
    tab <- d %>% 
      arrange(desc(data), file) %>%
      mutate(.fondo = coalesce(fondo_base_dipendente, 0) + coalesce(fondo_volontario, 0),
             .altre = pmax(trattenute - coalesce(contributi, 0) - coalesce(irpef, 0) - .fondo, 0)) %>%
      transmute(
        Mese               = mese_label,
        Datore             = datore_lavoro,
        Tipo               = tipo_busta,
        Netto              = fmt_eur(netto),
        `Trasferta (nel netto)` = fmt_eur(trasferta),
        `Rimborso note spese (nel netto)` = fmt_eur(rimborso_note_spese),
        `Tot. competenze`  = fmt_eur(lordo),
        `Tot. trattenute`  = fmt_eur(trattenute),
        `Contrib. IVS`     = fmt_eur(contributi),
        IRPEF              = fmt_eur(irpef),
        `Contrib. fondo`   = fmt_eur(.fondo),
        `Altre trattenute` = fmt_eur(.altre)
      )
    datatable(tab, rownames = FALSE, options = list(pageLength = 25, dom = "ftp", scrollX = TRUE),
              class = "compact stripe")
  })
  
  output$tabella_debug <- renderDT({
    d <- dati_tutti(); req(!is.null(d), nrow(d) > 0)
    tab <- d %>%
      mutate(.fondo = coalesce(fondo_base_dipendente, 0) + coalesce(fondo_volontario, 0),
             .altre = pmax(trattenute - coalesce(contributi, 0) - coalesce(irpef, 0) - .fondo, 0)) %>%
      transmute(
        File                = file,
        Datore              = datore_lavoro,
        Tipo                = tipo_busta,
        Netto               = fmt_eur(netto),
        `Totale competenze` = fmt_eur(lordo),
        `Totale trattenute` = fmt_eur(trattenute),
        `Contrib. IVS`      = fmt_eur(contributi),
        `Ritenute IRPEF`    = fmt_eur(irpef),
        `Contrib. fondo`    = fmt_eur(.fondo),
        `Altre trattenute`  = fmt_eur(.altre),
        Errore              = ifelse(is.na(errore), "", errore)
      )
    datatable(tab, rownames = FALSE, options = list(pageLength = 50, dom = "ftp", scrollX = TRUE),
              class = "compact stripe") %>%
      formatStyle("Errore", color = styleInterval(c(""), c("red", "black")))
  })
  
  output$selettore_pdf_ui <- renderUI({
    d <- dati_tutti(); req(!is.null(d), nrow(d) > 0)
    files <- list.files(CARTELLA_PDF, pattern = "\\.pdf$", full.names = TRUE, ignore.case = TRUE)
    if (length(files) == 0) return(div("Nessun PDF disponibile."))
    selectInput("pdf_debug", "Scegli un PDF:", choices = setNames(files, basename(files)))
  })
  
  output$testo_grezzo <- renderText({
    req(input$pdf_debug)
    testo <- tryCatch(pdf_text(input$pdf_debug), error = function(e) paste("Errore nella lettura:", conditionMessage(e)))
    if (length(testo) == 1) return(testo)
    paste(testo, collapse = "\n\n--- PAGINA ---\n\n")
  })
  
  output$reset_store_ui <- renderUI({
    stato <- stato_reset_store()
    req(!is.null(stato))
    div(
      class = if (stato$ok) "avviso" else "alert alert-danger",
      stato$messaggio
    )
  })

  output$stato_upload_pdf <- renderUI({
    risultati <- stato_upload_pdf()
    req(!is.null(risultati))
    tagList(lapply(seq_len(nrow(risultati)), function(i) {
      div(
        class = if (risultati$ok[i]) "text-success" else "text-danger",
        paste(risultati$file[i], risultati$messaggio[i])
      )
    }))
  })
}

# ══════════════════════════════════════════════════════════════════════════════