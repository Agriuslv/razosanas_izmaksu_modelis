# =============================================================================
# A. Detalizētais modelis — serveris
# =============================================================================

# A modeļa ievaddati no Shiny input -> parametru saraksts p (izmanto arī B modelis)
p_no_input_a <- function(input) {
  p <- noklusetie_parametri()
  tuksi <- character(0)
  for (i in seq_len(nrow(PARAM_MASINAS))) {
    id <- PARAM_MASINAS$id[i]
    for (m in names(MASINAS)) {
      if (is.na(PARAM_MASINAS[[m]][i])) next
      v <- input[[paste0(id, "__", m)]]
      if (is.null(v) || is.na(v)) {
        tuksi <- c(tuksi, sprintf("%s (%s)", PARAM_MASINAS$nosaukums[i], MASINAS[[m]]))
        next
      }
      p[[id]][[m]] <- v
    }
  }
  for (i in seq_len(nrow(PARAM_GLOBALI))) {
    id <- PARAM_GLOBALI$id[i]
    v  <- input[[id]]
    if (is.null(v) || is.na(v)) {
      tuksi <- c(tuksi, PARAM_GLOBALI$nosaukums[i])
      next
    }
    p[[id]] <- v
  }
  if (!is.null(input$suga) && input$suga %in% SUGAS) p$suga <- input$suga
  p$excel_rezims <- isTRUE(input$excel_rezims)
  p$harv_man     <- isTRUE(input$harv_man)
  p$forw_man     <- isTRUE(input$forw_man)
  attr(p, "tuksi") <- tuksi
  p
}

server_detalizetais <- function(input, output, session) {

  SARAKSTS <- ievades_saraksts()

  # --- Ievaddati -> parametru saraksts p --------------------------------------
  p_raw <- reactive(p_no_input_a(input))
  p_d <- debounce(p_raw, 400)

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

  # --- Ievades cilne -----------------------------------------------------------
  output$ievade_rezultats <- renderUI({
    r <- rez()
    card(
      class = "rez-josla border-primary",
      card_header("Pašreizējais rezultāts"),
      div(class = "liels", fmt(r$kopa_eur_m3_ap, 2)),
      div(class = "piezime mb-2", "€ / m³ apaļo kokmateriālu (harvesters + forvarders + kokvedējs)"),
      tags$table(
        class = "table table-sm mb-0",
        tags$tbody(unname(lapply(names(MASINAS), function(m) {
          tags$tr(tags$td(MASINAS[[m]]), tags$td(class = "text-end", fmt(r$eur_m3_ap[[m]], 2)))
        })))
      ),
      if (isTRUE(input$excel_rezims)) div(class = "piezime mt-2", "Excel saderības režīms ieslēgts.")
    )
  })

  output$tab_min <- renderTable({
    cbind(`Augstums, m` = rownames(MIN_BIEZUMS), as.data.frame(MIN_BIEZUMS))
  }, align = "r", spacing = "xs", striped = TRUE, digits = 0)

  output$tab_tilp <- renderTable({
    data.frame(Suga = TILPUMA_KOEF$suga,
               `ψ` = formatC(TILPUMA_KOEF$psi, format = "e", digits = 4),
               `α` = formatC(TILPUMA_KOEF$alfa, format = "f", digits = 5),
               `β` = formatC(TILPUMA_KOEF$beta, format = "f", digits = 5),
               `φ` = formatC(TILPUMA_KOEF$phi, format = "f", digits = 5),
               Grupa = unname(SUGU_GRUPA[TILPUMA_KOEF$suga]),
               check.names = FALSE)
  }, align = "lrrrrl", spacing = "xs", striped = TRUE)

  # --- Saglabāt / ielādēt / atjaunot ievaddatus --------------------------------
  output$saglabat_ievadi <- downloadHandler(
    filename = function() paste0("ievaddati_", format(Sys.time(), "%Y%m%d_%H%M"), ".csv"),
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

  # --- Aprēķina cilne ----------------------------------------------------------
  output$bridinajumi <- renderUI({
    r <- rez()
    b <- r$bridinajumi
    if (length(b) == 0) return(NULL)
    div(class = "alert alert-warning", tags$strong("Uzmanību:"), tags$ul(lapply(b, tags$li)))
  })

  output$vb_m3_ap     <- renderText(fmt(rez()$kopa_eur_m3_ap, 2))
  output$vb_m3        <- renderText(fmt(rez()$kopa_eur_m3, 2))
  output$vb_ha        <- renderText(fmt(rez()$kopa_eur_ha, 0))
  output$vb_apalie_ha <- renderText(fmt(rez()$audze$apalie_ha, 1))

  output$t_kopsavilkums <- renderTable(fmt_tabula(rez()$t_kopsavilkums),
                                       align = "lrrr", striped = TRUE, hover = TRUE, spacing = "xs")
  output$t_pamezs_piezime <- renderText({
    r <- rez()
    sprintf("Harvestera izmaksās ietilpst pameža tīrīšana: %s €/ha (ar plānoto peļņu).",
            fmt(r$pamezs_eur_ha, 2))
  })

  output$p_struktura <- renderPlot({
    r <- rez()
    validate(need(r$ok, "Izmaksas uz m³ nav aprēķināmas (sk. brīdinājumus)."))
    zimet_struktura(r)
  }, res = 96)

  output$t_audze <- renderTable({
    a <- rez()$audze
    data.frame(
      `Rādītājs` = c("Kopējā krāja", "Šķērslaukums", "Vidējā koka tilpums",
                     "Minimālais biezums pēc kopšanas", "Izcērtamo koku vidējais caurmērs",
                     "Izcērtamo koku vidējais augstums", "Izcērtamo koku skaits",
                     "Izcērtamā krāja ar mizu", "Izcērtamā vidējā koka tilpums",
                     "Mizas īpatsvars", "Apaļie kokmateriāli un malka bez mizas",
                     "Izcērtamā daļa no koku skaita", "Izcērtamā daļa no šķērslaukuma",
                     "Paliekošais koku skaits", "Paliekošais šķērslaukums", "Paliekošā krāja",
                     "Ierobežojošais faktors", "Paliekošais biezums ≥ minimums"),
      `Vērtība` = c(fmt(a$kraja, 1), fmt(a$G, 2), fmt(a$v_videj, 4),
                    fmt(a$minimums, 0), fmt(a$D_izc, 1),
                    fmt(a$H_izc, 1), fmt(a$N_izc, 0),
                    fmt(a$V_izc, 1), fmt(a$v_izc_videj, 4),
                    fmt(100 * a$miza, 1), fmt(a$apalie_ha, 1),
                    fmt(100 * a$dala_N, 1), fmt(100 * a$dala_G, 1),
                    fmt(a$N_atl, 0), fmt(a$G_atl, 2), fmt(a$kraja_atl, 1),
                    a$ierobezo, a$parbaude),
      `Mērv.` = c("m³/ha", "m²/ha", "m³", a$minimums_mv, "cm", "m", "gab./ha", "m³/ha", "m³",
                  "%", "m³/ha", "%", "%", "gab./ha", "m²/ha", "m³/ha", "", ""),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  }, align = "lrl", striped = TRUE, spacing = "xs")

  output$t_razig <- renderTable({
    r <- rez()
    d <- r$t_razig
    d$`Vērtība` <- fmt_auto(d$`Vērtība`)
    d <- rbind(d, data.frame(
      `Pozīcija` = paste0("Izmantotais ražīgums: ", MASINAS, ", m³/E15 h"),
      `Vērtība` = fmt(r$razigums[names(MASINAS)], 3),
      check.names = FALSE, stringsAsFactors = FALSE))
    d
  }, align = "lr", striped = TRUE, spacing = "xs")

  output$t_invest <- renderTable(fmt_tabula(rez()$t_invest), align = "lrrr", striped = TRUE, spacing = "xs")
  output$t_laiks  <- renderTable(fmt_tabula(rez()$t_laiks),  align = "lrrr", striped = TRUE, spacing = "xs")
  output$t_pers   <- renderTable(fmt_tabula(rez()$t_pers),   align = "lrrr", striped = TRUE, spacing = "xs")
  output$t_ekspl  <- renderTable(fmt_tabula(rez()$t_ekspl),  align = "lrrr", striped = TRUE, spacing = "xs")
  output$t_vide   <- renderTable(fmt_tabula(rez()$t_vide),   align = "lrrr", striped = TRUE, spacing = "xs")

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

  output$lejupielade_rez <- downloadHandler(
    filename = function() paste0("razosanas_izmaksas_", format(Sys.time(), "%Y%m%d_%H%M"), ".csv"),
    content = function(file) {
      r <- rez()
      sad <- list("Kopsavilkums" = r$t_kopsavilkums, "Investīcijas" = r$t_invest,
                  "Darba laiks" = r$t_laiks, "Personāls" = r$t_pers,
                  "Ekspluatācija" = r$t_ekspl, "Degviela un emisijas" = r$t_vide)
      df <- do.call(rbind, lapply(names(sad), function(s) cbind(`Sadaļa` = s, sad[[s]])))
      raksti_csv(df, file)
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

  jut_x_nosaukums <- reactive({
    def <- JUTIBAS_PARAMETRI[[input$jut_param]]
    paste0(input$jut_param, ", ", jutibas_mervieniba(def))
  })

  output$jut_virsraksts <- renderText(
    paste0("Izmaksas atkarībā no parametra: ", tolower(input$jut_param)))

  output$p_jutiba <- renderPlot({
    df <- jut()
    validate(need(any(is.finite(as.matrix(df[, c("harv", "forw", "truck", "kopa")]))),
                  "Šajā diapazonā izmaksas nav aprēķināmas (cirte nav iespējama)."))
    zimet_jutibu(df, jut_x_nosaukums())
  }, res = 96)

  output$t_jutiba <- renderTable({
    df <- jut()
    data.frame(
      `Izmaiņa, %`     = fmt(df$izmaina_proc, 0),
      `Parametra vērtība` = fmt_auto(df$vertiba),
      `Harvesters`     = fmt(df$harv, 2),
      `Forvarders`     = fmt(df$forw, 2),
      `Kokvedējs`      = fmt(df$truck, 2),
      `Kopā`           = fmt(df$kopa, 2),
      check.names = FALSE
    )
  }, align = "rrrrrr", striped = TRUE, hover = TRUE, spacing = "xs")
}
