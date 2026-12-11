# =============================================================================
# B. Vienkāršotais modelis — saskarne un serveris (harvesters)
# Ievades lauku ID sākas ar "b_", lai nesajauktos ar detalizēto modeli.
# Rādītās mašīnas nosaka RADIT_B (R/ui_palig.R); aprēķins notiek arī forvarderim.
# =============================================================================

ievades_b_tabula <- function(sadala, masinas = RADIT_B) {
  rows <- PARAM_B[PARAM_B$sadala == sadala, ]
  tags$table(
    class = "table table-sm ievade",
    tags$thead(tags$tr(
      tags$th("Parametrs"), tags$th("Mērvienība"),
      unname(lapply(masinas, function(x) tags$th(x, style = "width:9rem")))
    )),
    tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
      r <- rows[i, ]
      tags$tr(
        tags$td(r$nosaukums),
        tags$td(class = "mv", r$mervieniba),
        unname(lapply(names(masinas), function(m) {
          tags$td(numericInput(paste0("b_", r$id, "__", m), label = NULL, value = r[[m]],
                               step = r$solis, width = "100%"))
        }))
      )
    }))
  )
}

ievades_b_globalie <- function() {
  rows <- PARAM_B_GLOBALI
  tags$table(
    class = "table table-sm ievade",
    tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
      r <- rows[i, ]
      tags$tr(
        tags$td(r$nosaukums),
        tags$td(class = "mv", r$mervieniba),
        tags$td(style = "width:9rem",
                numericInput(paste0("b_", r$id), label = NULL, value = r$vertiba,
                             min = r$min, max = r$max, step = r$solis, width = "100%"))
      )
    }))
  )
}

# Ievieto B parametru sarakstu b (kā noklusetie_parametri_b()) rādītajos ievades laukos
iestatit_b <- function(session, b, cipari = 4, masinas = RADIT_B) {
  for (i in seq_len(nrow(PARAM_B))) {
    for (m in names(masinas)) {
      updateNumericInput(session, paste0("b_", PARAM_B$id[i], "__", m),
                         value = round(b[[PARAM_B$id[i]]][[m]], cipari))
    }
  }
  for (i in seq_len(nrow(PARAM_B_GLOBALI))) {
    updateNumericInput(session, paste0("b_", PARAM_B_GLOBALI$id[i]),
                       value = round(b[[PARAM_B_GLOBALI$id[i]]], cipari))
  }
}

ui_vienkarsotais <- function() {
  layout_columns(
    col_widths = c(5, 7),

    # --- Ievade ---------------------------------------------------------------
    card(
      card_header("Ievades dati — harvesters"),
      p(class = "piezime",
        "Noklusējuma vērtības ir piemērs no Pesonen et al. 2026 (Somija, C pielikums, bez PVN). ",
        "Aizstājiet tās ar saviem datiem vai pārņemiet no A modeļa. Ražīgumu ievada tieši — audzes dati nav vajadzīgi."),
      div(
        class = "d-flex flex-wrap gap-2 mb-2",
        actionButton("b_atjaunot", "Atjaunot noklusējuma vērtības", class = "btn-outline-secondary btn-sm"),
        actionButton("b_no_a", "Pārņemt vērtības no A modeļa", class = "btn-outline-secondary btn-sm"),
        downloadButton("b_lejupielade", "Lejupielādēt rezultātus (CSV)", class = "btn-outline-primary btn-sm")
      ),
      accordion(
        open = c("Kopējie parametri", "Darba laiks un ražīgums"),
        accordion_panel("Kopējie parametri", ievades_b_globalie()),
        accordion_panel("Investīcijas", ievades_b_tabula("invest")),
        accordion_panel("Darba laiks un ražīgums", ievades_b_tabula("laiks")),
        accordion_panel("Personāls", ievades_b_tabula("pers")),
        accordion_panel("Mainīgās izmaksas", ievades_b_tabula("mainig")),
        accordion_panel("Fiksētās izmaksas", ievades_b_tabula("fiks"))
      )
    ),

    # --- Rezultāti -------------------------------------------------------------
    div(
      uiOutput("b_bridinajumi"),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        value_box(title = "€ / m³",                          value = textOutput("b_vb_m3")),
        value_box(title = "€ / produktīvā stunda (G15)",     value = textOutput("b_vb_g15")),
        value_box(title = "Efektīvais ražīgums, m³ / G15 h", value = textOutput("b_vb_razig")),
        value_box(title = "Gada apjoms, m³",                 value = textOutput("b_vb_apjoms"))
      ),
      card(card_header("Izmaksas pa pozīcijām"), tableOutput("b_t_pozicijas")),
      card(card_header("Izmaksu struktūra, € / m³"), plotOutput("b_p_struktura", height = "300px")),
      card(
        card_header("Salīdzinājums ar A modeli"),
        p(class = "piezime",
          "A modeļa izmaksas pēc pašreizējiem A sadaļas ievaddatiem (€ uz m³ ar mizu). ",
          "Starpība raksturo metodi tikai tad, ja B ievaddati pārņemti no A (poga „Pārņemt vērtības no A modeļa”); ",
          "tad vienīgā atšķirība ir kapitāla izmaksu aprēķins."),
        tableOutput("b_t_salidz")
      ),
      accordion(
        open = FALSE,
        accordion_panel("Galvenie rādītāji", tableOutput("b_t_raditaji")),
        accordion_panel(
          "Tukšgaitas samazināšanas scenāriji",
          p(class = "piezime",
            "Scenāriji kā Pesonen et al. 2026 (2. tabula): 2.–3. — tukšgaitu samazina, G15 stundas nemainās; ",
            "4.–5. — samazināto tukšgaitas laiku pārvērš produktīvajā darbā (G15 pieaug, apmaksātās stundas nemainās). ",
            "Ieguvums = izmaksu ietaupījums + papildu apjoms, novērtēts ar 1. scenārija €/m³."),
          tableOutput("b_t_scenariji")
        ),
        accordion_panel(
          "Metodika un avots",
          div(
            class = "metodika",
            p("Mašīnas stundas izmaksu metode (machine rate). Gada apjoms = G15 stundas × efektīvais ražīgums; ",
              "efektīvais ražīgums ir ar apjoma daļām svērts harmoniskais vidējais no ražīguma kailcirtē un krājas kopšanas cirtē. ",
              "Atlikusī vērtība = cena × (1 − ikgadējais vērtības kritums)^gadi; nolietojums — lineārs līdz atlikušajai vērtībai; ",
              "procenti — no vidējā kapitāla. Darbaspēks — par apmaksātajām stundām (G15 / izmantošanas pakāpe). ",
              "Degviela darbā un tukšgaitā rēķināta atsevišķi; CO₂ = degviela × 2,44 kg CO₂/L."),
            p("Avots: Pesonen J., Rantala T., Prinz R., Ovaskainen H., Poikela A., Kauranen P., Kärhä K. 2026. ",
              "Reducing the idle times of forest machines: A scenario analysis with machine big data in Finland. ",
              "Journal of Cleaner Production 577: 149500. ",
              tags$a(href = "https://doi.org/10.1016/j.jclepro.2026.149500", target = "_blank",
                     "https://doi.org/10.1016/j.jclepro.2026.149500")),
            p(tags$b("Salīdzinājums ar publikāciju. "),
              "Ar noklusējuma vērtībām gada apjoms (37 986 m³) sakrīt ar publikāciju. ",
              "Harvestera nolietojumu (32,94 €/G15 h) no publicētajiem ievaddatiem (15 %/gadā, 5 gadi) atkārtot nevar — sanāk 26,02 €/G15 h. ",
              "Kopējās izmaksas sanāk ap 114 €/G15 h pret publikācijas 131,3 €/G15 h; ",
              "starpība galvenokārt ir pārbraucieni un pārvietošana, kuru attālumi publikācijā nav doti."),
            p(tags$b("Ierobežojumi. "),
              "Modelī nav audzes apraksta un ražīguma modeļa — ražīgums jāievada pašam (piem., no A modeļa vai pētījumiem). ",
              "Remonts un apkope ir viena summa uz G15 h.")
          )
        )
      )
    )
  )
}

server_vienkarsotais <- function(input, output, session) {

  M <- "harv"

  # Ievaddati -> parametru saraksts; nerādītie lauki (forvarders) paliek ar noklusējumu
  pb_raw <- reactive({
    p <- noklusetie_parametri_b()
    tuksi <- character(0)
    for (i in seq_len(nrow(PARAM_B))) {
      for (m in names(MASINAS_B)) {
        v <- input[[paste0("b_", PARAM_B$id[i], "__", m)]]
        if (is.null(v)) next
        if (is.na(v)) {
          tuksi <- c(tuksi, sprintf("%s (%s)", PARAM_B$nosaukums[i], MASINAS_B[[m]]))
          next
        }
        p[[PARAM_B$id[i]]][[m]] <- v
      }
    }
    for (i in seq_len(nrow(PARAM_B_GLOBALI))) {
      v <- input[[paste0("b_", PARAM_B_GLOBALI$id[i])]]
      if (is.null(v)) next
      if (is.na(v)) {
        tuksi <- c(tuksi, PARAM_B_GLOBALI$nosaukums[i])
        next
      }
      p[[PARAM_B_GLOBALI$id[i]]] <- v
    }
    attr(p, "tuksi") <- tuksi
    p
  })
  pb <- debounce(pb_raw, 400)

  parbaudit_pb <- function(p) {
    tuksi <- attr(p, "tuksi")
    validate(need(length(tuksi) == 0,
                  paste0("Aizpildiet tukšos ievades laukus: ", paste(tuksi, collapse = "; "))))
  }

  rb <- reactive({
    p <- pb()
    parbaudit_pb(p)
    r <- tryCatch(aprekins_b(p), error = function(e) e)
    validate(need(!inherits(r, "error"),
                  paste("Aprēķina kļūda:", if (inherits(r, "error")) conditionMessage(r) else "")))
    r
  })

  output$b_bridinajumi <- renderUI({
    b <- rb()$bridinajumi
    if (length(b) == 0) return(NULL)
    div(class = "alert alert-warning", tags$strong("Uzmanību: "), b)
  })

  output$b_vb_m3     <- renderText(fmt(rb()$eur_m3[[M]], 2))
  output$b_vb_g15    <- renderText(paste(fmt(rb()$eur_g15[[M]], 1), "€"))
  output$b_vb_razig  <- renderText(fmt(rb()$razig_ef[[M]], 2))
  output$b_vb_apjoms <- renderText(fmt(rb()$apjoms[[M]], 0))

  output$b_t_pozicijas <- renderTable({
    d <- t_komponentes_b(rb(), M)
    d[[2]] <- fmt(d[[2]], 0)
    for (j in 3:4) d[[j]] <- fmt(d[[j]], 2)
    d
  }, align = "lrrr", striped = TRUE, hover = TRUE, spacing = "xs")

  output$b_p_struktura <- renderPlot({
    r <- rb()
    validate(need(r$ok, "Izmaksas nav aprēķināmas (sk. brīdinājumu)."))
    v <- vapply(r$komponentes, function(x) x[[M]], numeric(1)) / r$apjoms[[M]]
    zimet_komponentes(v, "€ / m³")
  }, res = 96)

  output$b_t_raditaji <- renderTable({
    d <- rb()$t_raditaji
    fmt_tabula(d[, c(1, match(RADIT_B, names(d))), drop = FALSE])
  }, align = "lr", striped = TRUE, spacing = "xs")

  scen <- reactive({
    p <- pb()
    parbaudit_pb(p)
    scenariji_b(p, masinas = names(RADIT_B))
  })

  output$b_t_scenariji <- renderTable({
    d <- scen()
    for (j in 2:ncol(d)) {
      d[[j]] <- if (grepl("G15 h$|€/gadā", names(d)[j]) && !grepl("€/G15", names(d)[j])) fmt(d[[j]], 0)
                else fmt(d[[j]], 2)
    }
    d
  }, align = "lrrrrr", striped = TRUE, hover = TRUE, spacing = "xs")

  observeEvent(input$b_atjaunot, {
    iestatit_b(session, noklusetie_parametri_b())
    showNotification("Atjaunotas noklusējuma vērtības (Pesonen et al. 2026).", type = "message")
  })

  observeEvent(input$b_no_a, {
    pa <- p_no_input_a(input)
    if (length(attr(pa, "tuksi")) > 0) {
      showNotification("A sadaļā ir tukši ievades lauki — vispirms tos aizpildiet.", type = "error", duration = 8)
      return()
    }
    b <- tryCatch(kartet_a_uz_b(pa), error = function(e) e)
    if (inherits(b, "error")) {
      showNotification(paste("Neizdevās pārņemt vērtības:", conditionMessage(b)), type = "error", duration = 8)
      return()
    }
    if (!isTRUE(attr(b, "ok"))) {
      showNotification(paste(attr(b, "piezimes"), collapse = " "), type = "error", duration = 8)
      return()
    }
    iestatit_b(session, b)
    showNotification(paste(c("B modelī ievietotas A modeļa vērtības.", attr(b, "piezimes")), collapse = " "),
                     type = "message", duration = 8)
  })

  ra_d <- debounce(reactive({
    pa <- p_no_input_a(input)
    validate(need(length(attr(pa, "tuksi")) == 0, "A sadaļā ir tukši ievades lauki."))
    r <- tryCatch(aprekins(pa), error = function(e) e)
    validate(need(!inherits(r, "error"), "A modeļa aprēķina kļūda."))
    validate(need(isTRUE(r$ok), "A modelī izmaksas nav aprēķināmas (sk. A brīdinājumus)."))
    r
  }), 500)

  output$b_t_salidz <- renderTable({
    d <- salidzinat_a_b(ra_d(), rb(), masinas = names(RADIT_B))
    for (j in 2:4) d[[j]] <- fmt(d[[j]], 2)
    d[[5]] <- fmt(d[[5]], 1)
    d
  }, align = "lrrrr", striped = TRUE, spacing = "xs")

  output$b_lejupielade <- downloadHandler(
    filename = function() paste0("vienkarsotais_modelis_harvesters_", format(Sys.time(), "%Y%m%d_%H%M"), ".csv"),
    content = function(file) {
      r <- rb()
      poz <- cbind(`Sadaļa` = "Izmaksas pa pozīcijām", t_komponentes_b(r, M))
      rad <- r$t_raditaji[, c(1, match(RADIT_B, names(r$t_raditaji))), drop = FALSE]
      names(rad)[1] <- "Pozīcija"
      rad <- cbind(`Sadaļa` = "Galvenie rādītāji", rad)
      raksti_csv(poz, file)
      cat("\n", file = file, append = TRUE)
      suppressWarnings(write.table(rad, file, sep = ";", dec = ",", row.names = FALSE, append = TRUE,
                                   qmethod = "double", fileEncoding = "UTF-8"))
    }
  )
}
