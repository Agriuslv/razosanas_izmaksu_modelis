# =============================================================================
# A. Detalizētais modelis — serveris (harvesters)
# =============================================================================

# A modeļa ievaddati no Shiny input -> parametru saraksts p (izmanto arī B modelis).
# Lauki, kas lietotnē netiek rādīti (forvarders, kokvedējs), paliek ar noklusējuma vērtībām;
# tukšs rādīts lauks tiek atzīmēts attr(p, "tuksi").
p_no_input_a <- function(input) {
  p <- noklusetie_parametri()
  tuksi <- character(0)
  for (i in seq_len(nrow(PARAM_MASINAS))) {
    id <- PARAM_MASINAS$id[i]
    for (m in names(MASINAS)) {
      if (is.na(PARAM_MASINAS[[m]][i])) next
      v <- input[[paste0(id, "__", m)]]
      if (is.null(v)) next
      if (is.na(v)) {
        tuksi <- c(tuksi, sprintf("%s (%s)", PARAM_MASINAS$nosaukums[i], MASINAS[[m]]))
        next
      }
      p[[id]][[m]] <- v
    }
  }
  for (i in seq_len(nrow(PARAM_GLOBALI))) {
    id <- PARAM_GLOBALI$id[i]
    v  <- input[[id]]
    if (is.null(v)) next
    if (is.na(v)) {
      tuksi <- c(tuksi, PARAM_GLOBALI$nosaukums[i])
      next
    }
    p[[id]] <- v
  }
  if (!is.null(input$suga) && input$suga %in% SUGAS) p$suga <- input$suga
  p$excel_rezims <- isTRUE(input$excel_rezims)
  p$harv_man     <- isTRUE(input$harv_man)
  attr(p, "tuksi") <- tuksi
  p
}

server_detalizetais <- function(input, output, session) {

  M <- "harv"                      # rādītā mašīna
  SARAKSTS <- ievades_saraksts()

  p_d <- debounce(reactive(p_no_input_a(input)), 400)

  parbaudit_p <- function(p) {
    tuksi <- attr(p, "tuksi")
    validate(need(length(tuksi) == 0,
                  paste0("Aizpildiet tukšos ievades laukus: ", paste(tuksi, collapse = "; "))))
  }

  rez <- reactive({
    p <- p_d()
    parbaudit_p(p)
    r <- tryCatch(aprekins(p), error = function(e) e)
    validate(need(!inherits(r, "error"),
                  paste("Aprēķina kļūda:", if (inherits(r, "error")) conditionMessage(r) else "")))
    r
  })

  # Tabulas ar kolonnām Pozīcija | Harvesters | Forvarders | Kokvedējs -> tikai rādītās mašīnas
  tikai_raditas <- function(df) df[, c(1, match(RADIT_A, names(df))), drop = FALSE]

  # --- Brīdinājumi un galvenie skaitļi ------------------------------------------
  output$bridinajumi <- renderUI({
    r <- rez()
    b <- r$bridinajumi
    if (isTRUE(input$excel_rezims)) b <- c(b, "Ieslēgts Excel saderības režīms (atkārto 2 Excel kļūdas).")
    if (length(b) == 0) return(NULL)
    div(class = "alert alert-warning", tags$strong("Uzmanību:"), tags$ul(lapply(b, tags$li)))
  })

  output$vb_m3_ap <- renderText(fmt(rez()$eur_m3_ap[[M]], 2))
  output$vb_m3    <- renderText(fmt(rez()$eur_m3[[M]], 2))
  output$vb_e15   <- renderText(paste(fmt(rez()$eur_e15[[M]], 1), "€"))
  output$vb_razig <- renderText(fmt(rez()$razigums[[M]], 2))

  output$t_galvenie <- renderTable({
    r <- rez(); a <- r$audze
    raditaju_tabula(
      c("Izcērtamā krāja ar mizu", "Apaļie kokmateriāli bez mizas", "Izcērtamo koku vidējais caurmērs",
        "Izcērtamā vidējā koka tilpums", "Produktīvās stundas (E15)", "Saražotais apjoms ar mizu",
        "Apaļie kokmateriāli", "Apstrādātā platība", "Gada izmaksas kopā", "Izmaksas uz hektāru"),
      list(a$V_izc, a$apalie_ha, a$D_izc, a$v_izc_videj, r$e15[[M]], r$apjoms[[M]],
           r$apalie[[M]], r$platiba[[M]], r$kopa[[M]], r$eur_ha[[M]]),
      c(1, 1, 1, 3, 0, 0, 0, 1, 0, 0),
      c("m³/ha", "m³/ha", "cm", "m³", "h/gadā", "m³/gadā", "m³/gadā", "ha/gadā", "€/gadā", "€/ha")
    )
  }, align = "lrl", striped = TRUE, spacing = "xs")

  output$t_komponentes <- renderTable({
    d <- t_komponentes(rez(), M)
    d[[2]] <- fmt(d[[2]], 0)
    for (j in 3:5) d[[j]] <- fmt(d[[j]], 2)
    d
  }, align = "lrrrr", striped = TRUE, hover = TRUE, spacing = "xs")

  output$t_pamezs_piezime <- renderText({
    sprintf("Pameža tīrīšana: %s €/ha (ar plānoto peļņu) — tā ir daļa no harvestera izmaksām.",
            fmt(rez()$pamezs_eur_ha, 2))
  })

  output$p_komponentes <- renderPlot({
    r <- rez()
    validate(need(r$ok, "Izmaksas uz m³ nav aprēķināmas (sk. brīdinājumus)."))
    v <- vapply(r$komponentes, function(x) x[[M]], numeric(1)) / r$apalie[[M]]
    zimet_komponentes(v, "€ / m³ apaļo kokmateriālu")
  }, res = 96)

  # --- Detalizētās tabulas -------------------------------------------------------
  output$t_audze <- renderTable({
    a <- rez()$audze
    raditaju_tabula(
      c("Kopējā krāja", "Šķērslaukums", "Vidējā koka tilpums", "Minimālais biezums pēc kopšanas",
        "Izcērtamo koku vidējais caurmērs", "Izcērtamo koku vidējais augstums", "Izcērtamo koku skaits",
        "Izcērtamā krāja ar mizu", "Izcērtamā vidējā koka tilpums", "Mizas īpatsvars",
        "Apaļie kokmateriāli un malka bez mizas", "Izcērtamā daļa no koku skaita",
        "Izcērtamā daļa no šķērslaukuma", "Paliekošais koku skaits", "Paliekošais šķērslaukums",
        "Paliekošā krāja"),
      list(a$kraja, a$G, a$v_videj, a$minimums, a$D_izc, a$H_izc, a$N_izc, a$V_izc, a$v_izc_videj,
           100 * a$miza, a$apalie_ha, 100 * a$dala_N, 100 * a$dala_G, a$N_atl, a$G_atl, a$kraja_atl),
      c(1, 2, 4, 0, 1, 1, 0, 1, 4, 1, 1, 1, 1, 0, 2, 1),
      c("m³/ha", "m²/ha", "m³", a$minimums_mv, "cm", "m", "gab./ha", "m³/ha", "m³", "%", "m³/ha",
        "%", "%", "gab./ha", "m²/ha", "m³/ha")
    )
  }, align = "lrl", striped = TRUE, spacing = "xs")

  output$t_razig <- renderTable({
    r <- rez()
    d <- r$t_razig[grepl("Veibula|Harvestera", r$t_razig$`Pozīcija`), ]
    d$`Vērtība` <- fmt_auto(d$`Vērtība`)
    rbind(d, data.frame(`Pozīcija` = "Izmantotais ražīgums, m³/E15 h",
                        `Vērtība` = fmt(r$razigums[[M]], 3),
                        check.names = FALSE, stringsAsFactors = FALSE))
  }, align = "lr", striped = TRUE, spacing = "xs")

  output$t_klases <- renderTable({
    k <- rez()$harv_modelis$klases
    data.frame(
      `Caurmēra klase, cm` = fmt(k$D_klase, 0),
      `Koku daļa, %`       = fmt(100 * k$dala, 2),
      `Koki, gab./ha`      = fmt(k$koki_ha, 1),
      `Tilpums, m³/ha`     = fmt(k$tilpums_ha, 2),
      `Ražīgums, m³/E15 h` = fmt(k$razigums, 2),
      `Laiks, h/ha`        = fmt(k$laiks_h_ha, 3),
      check.names = FALSE
    )
  }, align = "rrrrrr", striped = TRUE, spacing = "xs")

  output$t_invest <- renderTable(fmt_tabula(tikai_raditas(rez()$t_invest)), align = "lr", striped = TRUE, spacing = "xs")
  output$t_laiks  <- renderTable(fmt_tabula(tikai_raditas(rez()$t_laiks)),  align = "lr", striped = TRUE, spacing = "xs")
  output$t_pers   <- renderTable(fmt_tabula(tikai_raditas(rez()$t_pers)),   align = "lr", striped = TRUE, spacing = "xs")
  output$t_ekspl  <- renderTable(fmt_tabula(tikai_raditas(rez()$t_ekspl)),  align = "lr", striped = TRUE, spacing = "xs")
  output$t_vide   <- renderTable({
    d <- tikai_raditas(rez()$t_vide)
    fmt_tabula(d[!grepl("Nobraukums", d$`Pozīcija`), ])
  }, align = "lr", striped = TRUE, spacing = "xs")

  output$tab_min <- renderTable({
    cbind(`Augstums, m` = rownames(MIN_BIEZUMS), as.data.frame(MIN_BIEZUMS))
  }, align = "r", spacing = "xs", striped = TRUE, digits = 0)

  output$tab_tilp <- renderTable({
    data.frame(Suga = TILPUMA_KOEF$suga,
               `ψ` = formatC(TILPUMA_KOEF$psi, format = "e", digits = 4),
               `α` = formatC(TILPUMA_KOEF$alfa, format = "f", digits = 5),
               `β` = formatC(TILPUMA_KOEF$beta, format = "f", digits = 5),
               `φ` = formatC(TILPUMA_KOEF$phi, format = "f", digits = 5),
               check.names = FALSE)
  }, align = "lrrrr", spacing = "xs", striped = TRUE)

  # --- Saglabāt / ielādēt / atjaunot ievaddatus ------------------------------------
  output$saglabat_ievadi <- downloadHandler(
    filename = function() paste0("ievaddati_harvesters_", format(Sys.time(), "%Y%m%d_%H%M"), ".csv"),
    content = function(file) {
      vert <- vapply(SARAKSTS$id, function(id) {
        v <- input[[id]]
        if (is.null(v) || length(v) == 0 || (is.numeric(v) && is.na(v))) "" else as.character(v)
      }, character(1))
      d <- data.frame(id = SARAKSTS$id, nosaukums = SARAKSTS$nosaukums, vertiba = vert,
                      stringsAsFactors = FALSE)
      raksti_csv(d, file, dec = ".")
    }
  )

  observeEvent(input$ieladet_ievadi, {
    f <- input$ieladet_ievadi$datapath
    d <- tryCatch(
      read.table(f, sep = ";", header = TRUE, colClasses = "character", quote = "\"",
                 fileEncoding = "UTF-8-BOM", comment.char = ""),
      error = function(e) NULL
    )
    if (is.null(d) || !all(c("id", "vertiba") %in% names(d))) {
      showNotification("Neizdevās nolasīt failu. Gaidīts CSV ar kolonnām id;vertiba (atdalītājs ;).",
                       type = "error", duration = 8)
      return()
    }
    n <- iestatit_ievades(session, d)
    showNotification(sprintf("Ielādētas %d vērtības.", n), type = "message")
  })

  observeEvent(input$atjaunot, {
    d <- data.frame(id = SARAKSTS$id, vertiba = SARAKSTS$noklusejums, stringsAsFactors = FALSE)
    iestatit_ievades(session, d)
    showNotification("Atjaunotas noklusējuma vērtības.", type = "message")
  })

  output$lejupielade_rez <- downloadHandler(
    filename = function() paste0("harvesters_izmaksas_", format(Sys.time(), "%Y%m%d_%H%M"), ".csv"),
    content = function(file) {
      r <- rez()
      komp <- t_komponentes(r, M)
      sad <- list("Investīcijas" = r$t_invest, "Darba laiks" = r$t_laiks, "Personāls" = r$t_pers,
                  "Ekspluatācija" = r$t_ekspl, "Degviela un emisijas" = r$t_vide)
      det <- do.call(rbind, lapply(names(sad), function(s) cbind(`Sadaļa` = s, tikai_raditas(sad[[s]]))))
      raksti_csv(cbind(`Sadaļa` = "Izmaksas pa pozīcijām", komp), file)
      cat("\n", file = file, append = TRUE)
      suppressWarnings(write.table(det, file, sep = ";", dec = ",", row.names = FALSE, append = TRUE,
                                   qmethod = "double", fileEncoding = "UTF-8"))
    }
  )

  # --- Jutīguma analīze ----------------------------------------------------------
  jut <- reactive({
    p <- p_d()
    parbaudit_p(p)
    req(input$jut_param, input$jut_diap)
    n <- input$jut_soli
    n <- if (is.null(n) || is.na(n)) 21 else max(3, min(101, round(n)))
    d <- input$jut_diap
    izm <- seq(d[1], d[2], length.out = n)
    if (d[1] <= 0 && d[2] >= 0) izm <- sort(unique(c(izm, 0)))
    tryCatch(jutiba(p, input$jut_param, izm),
             error = function(e) validate(need(FALSE, paste("Aprēķina kļūda:", conditionMessage(e)))))
  })

  output$p_jutiba <- renderPlot({
    df <- jut()
    validate(need(any(is.finite(df[[M]])),
                  "Šajā diapazonā izmaksas nav aprēķināmas (cirte nav iespējama)."))
    def <- JUTIBAS_PARAMETRI[[input$jut_param]]
    zimet_jutibu(df, paste0(input$jut_param, ", ", jutibas_mervieniba(def)), serijas = M)
  }, res = 96)

  output$t_jutiba <- renderTable({
    df <- jut()
    data.frame(
      `Izmaiņa, %`             = fmt(df$izmaina_proc, 0),
      `Parametra vērtība`      = fmt_auto(df$vertiba),
      `€ / m³ apaļo kokm.`     = fmt(df[[M]], 2),
      check.names = FALSE
    )
  }, align = "rrr", striped = TRUE, hover = TRUE, spacing = "xs")
}
