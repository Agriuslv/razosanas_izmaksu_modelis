# =============================================================================
# B. Vienkāršotais modelis — saskarne un serveris
# Ievades lauku ID sākas ar "b_", lai nesajauktos ar detalizēto modeli.
# =============================================================================

B_KRASAS <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17")

ievades_b_tabula <- function(sadala) {
  rows <- PARAM_B[PARAM_B$sadala == sadala, ]
  tags$table(
    class = "table table-sm ievade",
    tags$thead(tags$tr(
      tags$th("Parametrs", style = "width:48%"), tags$th("Mērvienība"),
      unname(lapply(MASINAS_B, function(x) tags$th(x, style = "width:18%")))
    )),
    tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
      r <- rows[i, ]
      tags$tr(
        tags$td(r$nosaukums),
        tags$td(class = "mv", r$mervieniba),
        unname(lapply(names(MASINAS_B), function(m) {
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
        tags$td(r$nosaukums, style = "width:58%"),
        tags$td(class = "mv", r$mervieniba),
        tags$td(numericInput(paste0("b_", r$id), label = NULL, value = r$vertiba,
                             min = r$min, max = r$max, step = r$solis, width = "100%"))
      )
    }))
  )
}

# Ievieto B parametru sarakstu b (kā noklusetie_parametri_b()) ievades laukos
iestatit_b <- function(session, b, cipari = 4) {
  for (i in seq_len(nrow(PARAM_B))) {
    for (m in names(MASINAS_B)) {
      updateNumericInput(session, paste0("b_", PARAM_B$id[i], "__", m),
                         value = round(b[[PARAM_B$id[i]]][[m]], cipari))
    }
  }
  for (i in seq_len(nrow(PARAM_B_GLOBALI))) {
    updateNumericInput(session, paste0("b_", PARAM_B_GLOBALI$id[i]),
                       value = round(b[[PARAM_B_GLOBALI$id[i]]], cipari))
  }
}

zimet_struktura_b <- function(r) {
  m <- names(MASINAS_B)
  mat <- rbind(
    "Kapitāls (nolietojums + procenti)" = (r$nolietojums + r$procenti)[m],
    "Darbaspēks"                        = r$darbaspeks[m],
    "Degviela"                          = (r$degv_darba + r$degv_tuksg)[m],
    "Remonts, apkope, materiāli"        = (r$remonts + r$materiali)[m],
    "Fiksētās izmaksas"                 = r$fiksetas[m],
    "Plānotā peļņa"                     = r$pelna[m]
  )
  mat  <- sweep(mat, 2, r$apjoms[m], "/")
  keep <- rowSums(mat) > 0
  krasas <- B_KRASAS[keep]
  mat  <- mat[keep, , drop = FALSE]
  colnames(mat) <- MASINAS_B[m]
  kopa <- colSums(mat)
  ymax <- max(kopa) * 1.35

  op <- par(mar = c(2.5, 4.5, 0.5, 0.5), las = 1, col.axis = TEKSTS_2,
            col.lab = TEKSTS_2, fg = TEKSTS_2, cex.axis = 0.9)
  on.exit(par(op))
  plot.new()
  bp <- barplot(mat, plot = FALSE, space = 0.9)
  plot.window(xlim = c(min(bp) - 0.9, max(bp) + 0.9), ylim = c(0, ymax), xaxs = "i", yaxs = "i")
  abline(h = pretty(c(0, max(kopa))), col = REZGIS, lwd = 1)
  op2 <- par(lwd = 2)
  barplot(mat, col = krasas, border = "white", space = 0.9, axes = FALSE, add = TRUE,
          names.arg = colnames(mat), col.axis = TEKSTS)
  par(op2)
  axis(2, at = pretty(c(0, max(kopa))), col = NA, col.ticks = NA)
  mtext("€ / m³", side = 2, line = 3.2, las = 0, col = TEKSTS_2, cex = 0.9)
  text(bp, kopa, fmt(kopa, 2), pos = 3, col = TEKSTS, font = 2)
  legend("top", legend = rownames(mat), fill = krasas, border = "white", bty = "n",
         ncol = 2, cex = 0.8, text.col = TEKSTS, x.intersp = 0.5)
}

ui_vienkarsotais <- function() {
  layout_columns(
    col_widths = c(5, 7),
    card(
      card_header("Ievades dati"),
      p(class = "piezime",
        "Noklusējuma vērtības ir piemērs no Pesonen et al. 2026 (Somija, C pielikums, bez PVN). ",
        "Aizstājiet tās ar saviem datiem. Ražīgumu ievada tieši — audzes dati nav vajadzīgi."),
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
    div(
      uiOutput("b_bridinajumi"),
      layout_columns(
        col_widths = c(4, 4, 4),
        value_box(title = "Harvesters, € / m³",                 value = textOutput("b_vb_harv")),
        value_box(title = "Forvarders, € / m³",                 value = textOutput("b_vb_forw")),
        value_box(title = "Kopā (ciršana + pievešana), € / m³", value = textOutput("b_vb_kopa"))
      ),
      card(
        card_header("Salīdzinājums ar A modeli"),
        p(class = "piezime",
          "A modeļa izmaksas pēc pašreizējiem A sadaļas ievaddatiem (€ uz m³ ar mizu, bez kokveža). ",
          "Starpība raksturo metodi tikai tad, ja B ievaddati pārņemti no A (poga „Pārņemt vērtības no A modeļa”); ",
          "tad vienīgā atšķirība ir kapitāla izmaksu aprēķins."),
        tableOutput("b_t_salidz")
      ),
      card(card_header("Izmaksas pa pozīcijām"), tableOutput("b_t_pozicijas")),
      card(card_header("Izmaksu struktūra, € / m³"), plotOutput("b_p_struktura", height = "320px")),
      card(card_header("Galvenie rādītāji"), tableOutput("b_t_raditaji")),
      card(
        card_header("Tukšgaitas samazināšanas scenāriji"),
        p(class = "piezime",
          "Scenāriji kā Pesonen et al. 2026 (2. tabula): 2.–3. — tukšgaitu samazina, G15 stundas nemainās; ",
          "4.–5. — samazināto tukšgaitas laiku pārvērš produktīvajā darbā (G15 pieaug, apmaksātās stundas nemainās). ",
          "Ieguvums = izmaksu ietaupījums + papildu apjoms, novērtēts ar 1. scenārija €/m³."),
        tableOutput("b_t_scenariji")
      ),
      card(
        class = "metodika",
        card_header("Metodika un avots"),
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
          "Ar noklusējuma vērtībām gada apjoms (37 986 m³) un forvardera nolietojums (19,06 €/G15 h) sakrīt ar publikāciju. ",
          "Harvestera nolietojumu (32,94 €/G15 h) no publicētajiem ievaddatiem (15 %/gadā, 5 gadi) atkārtot nevar — sanāk 26,02 €/G15 h. ",
          "Kopējās izmaksas sanāk ap 114 un 86 €/G15 h pret publikācijas 131,3 un 96,2 €/G15 h; ",
          "starpība (~10 €/G15 h) galvenokārt ir pārbraucieni un pārvietošana, kuru attālumi publikācijā nav doti."),
        p(tags$b("Ierobežojumi. "),
          "Modelī nav audzes apraksta un ražīguma modeļa — ražīgums jāievada pašam (piem., no detalizētā modeļa vai pētījumiem). ",
          "Nav iekļauts kokvedējs. Remonts un apkope ir viena summa uz G15 h.")
      )
    )
  )
}

server_vienkarsotais <- function(input, output, session) {

  pb_raw <- reactive({
    p <- noklusetie_parametri_b()
    tuksi <- character(0)
    for (i in seq_len(nrow(PARAM_B))) {
      for (m in names(MASINAS_B)) {
        v <- input[[paste0("b_", PARAM_B$id[i], "__", m)]]
        if (is.null(v) || is.na(v)) {
          tuksi <- c(tuksi, sprintf("%s (%s)", PARAM_B$nosaukums[i], MASINAS_B[[m]]))
          next
        }
        p[[PARAM_B$id[i]]][[m]] <- v
      }
    }
    for (i in seq_len(nrow(PARAM_B_GLOBALI))) {
      v <- input[[paste0("b_", PARAM_B_GLOBALI$id[i])]]
      if (is.null(v) || is.na(v)) {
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

  output$b_vb_harv <- renderText(fmt(rb()$eur_m3[["harv"]], 2))
  output$b_vb_forw <- renderText(fmt(rb()$eur_m3[["forw"]], 2))
  output$b_vb_kopa <- renderText(fmt(rb()$kopa_eur_m3, 2))

  output$b_t_pozicijas <- renderTable({
    d <- rb()$t_pozicijas
    for (j in 2:ncol(d)) d[[j]] <- fmt(d[[j]], 2)
    d
  }, align = "lrrrr", striped = TRUE, hover = TRUE, spacing = "xs")

  output$b_p_struktura <- renderPlot({
    r <- rb()
    validate(need(r$ok, "Izmaksas nav aprēķināmas (sk. brīdinājumu)."))
    zimet_struktura_b(r)
  }, res = 96)

  output$b_t_raditaji <- renderTable(fmt_tabula(rb()$t_raditaji),
                                     align = "lrr", striped = TRUE, spacing = "xs")

  scen <- reactive({
    p <- pb()
    parbaudit_pb(p)
    scenariji_b(p)
  })

  output$b_t_scenariji <- renderTable({
    d <- scen()
    for (j in 2:ncol(d)) {
      d[[j]] <- if (grepl("^(Harvesters|Forvarders) G15 h$|€/gadā", names(d)[j])) fmt(d[[j]], 0) else fmt(d[[j]], 2)
    }
    d
  }, align = "lrrrrrrrrr", striped = TRUE, hover = TRUE, spacing = "xs")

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
    showNotification(paste(c("B modelī ievietotas A modeļa vērtības (harvesters un forvarders).",
                             attr(b, "piezimes")), collapse = " "), type = "message", duration = 8)
  })

  ra <- reactive({
    pa <- p_no_input_a(input)
    validate(need(length(attr(pa, "tuksi")) == 0, "A sadaļā ir tukši ievades lauki."))
    r <- tryCatch(aprekins(pa), error = function(e) e)
    validate(need(!inherits(r, "error"), "A modeļa aprēķina kļūda."))
    validate(need(isTRUE(r$ok), "A modelī izmaksas nav aprēķināmas (sk. A brīdinājumus)."))
    r
  })
  ra_d <- debounce(ra, 500)

  output$b_t_salidz <- renderTable({
    d <- salidzinat_a_b(ra_d(), rb())
    for (j in 2:4) d[[j]] <- fmt(d[[j]], 2)
    d[[5]] <- fmt(d[[5]], 1)
    d
  }, align = "lrrrr", striped = TRUE, spacing = "xs")

  output$b_lejupielade <- downloadHandler(
    filename = function() paste0("vienkarsotais_modelis_", format(Sys.time(), "%Y%m%d_%H%M"), ".csv"),
    content = function(file) {
      r <- rb()
      poz <- cbind(`Sadaļa` = "Izmaksas pa pozīcijām", r$t_pozicijas)
      rad <- r$t_raditaji
      names(rad)[1] <- "Pozīcija"
      rad <- cbind(`Sadaļa` = "Galvenie rādītāji", rad)
      raksti_csv(poz, file)
      cat("\n", file = file, append = TRUE)
      suppressWarnings(write.table(rad, file, sep = ";", dec = ",", row.names = FALSE, append = TRUE,
                                   qmethod = "double", fileEncoding = "UTF-8"))
    }
  )
}
