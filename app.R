# =============================================================================
# Ražošanas izmaksu kalkulators (harvesters + forvarders + kokvedējs)
# Shiny lietotne, pārnesta no "Prime-cost_calculator_EN_3.xlsx"
#
# Palaišana: atver šo failu RStudio un spied "Run App"
#            vai konsolē: shiny::runApp("ceļš/uz/razosanas_izmaksas")
# Mapes R/ faili (parametri.R, aprekins.R, ui_palig.R) tiek ielādēti automātiski.
# =============================================================================

library(shiny)
library(bslib)

# Rezerves variants, ja R/ mape netika ielādēta automātiski
if (!exists("aprekins", mode = "function")) {
  for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, encoding = "UTF-8")
}

CSS <- "
.ievade td { vertical-align: middle; padding-top: .15rem; padding-bottom: .15rem; }
.ievade .form-group, .ievade .shiny-input-container { margin-bottom: 0 !important; }
.ievade input.form-control { min-width: 6.5rem; text-align: right; padding: .2rem .45rem; }
.ievade td.mv { color: #666; white-space: nowrap; font-size: .9em; }
.table td, .table th { font-variant-numeric: tabular-nums; }
.rez-josla .liels { font-size: 2.2rem; font-weight: 600; line-height: 1.1; }
.piezime { color: #666; font-size: .9em; }
.metodika h5 { margin-top: 1.2rem; }
.metodika li { margin-bottom: .35rem; }
"

# -----------------------------------------------------------------------------
# Saskarne
# -----------------------------------------------------------------------------
ui <- page_navbar(
  title = "Ražošanas izmaksu kalkulators",
  theme = bs_theme(version = 5, primary = "#257de0"),
  fillable = FALSE,
  header = tags$head(tags$style(HTML(CSS))),

  # ===== 1. IEVADES DATI ======================================================
  nav_panel(
    "1. Ievades dati",
    layout_columns(
      col_widths = c(8, 4),
      card(
        card_header("Scenārijs"),
        div(
          class = "d-flex flex-wrap gap-2 align-items-start",
          actionButton("atjaunot", "Atjaunot noklusējuma vērtības",
                       class = "btn-outline-secondary btn-sm"),
          downloadButton("saglabat_ievadi", "Saglabāt ievaddatus (CSV)",
                         class = "btn-outline-primary btn-sm"),
          fileInput("ieladet_ievadi", label = NULL, buttonLabel = "Ielādēt ievaddatus…",
                    placeholder = "CSV fails", accept = ".csv", width = "330px")
        ),
        checkboxInput("excel_rezims",
                      "Excel saderības režīms — atkārtot divas oriģinālā Excel faila kļūdas, lai rezultāti sakristu ar Excel (sk. cilni Metodika)",
                      value = FALSE)
      ),
      uiOutput("ievade_rezultats")
    ),
    navset_card_tab(
      nav_panel(
        "Audze un kopējie parametri",
        layout_columns(
          col_widths = c(6, 6),
          div(
            h5("Audzes raksturlielumi pirms cirtes"),
            selectInput("suga", "Valdošā koku suga", choices = SUGAS, selected = "Bērzs"),
            globalie_ievades("audze")
          ),
          div(
            h5("Kopējie finanšu parametri"),
            globalie_ievades("kopejie")
          )
        )
      ),
      nav_panel(
        "Investīcijas",
        p(class = "piezime",
          "Aprīkojumam izmanto tās pašas mašīnas procentu likmi un atlikušās vērtības %. ",
          "Ja aprīkojuma cena ir 0, pozīcija aprēķinā netiek iekļauta. ",
          "Amortizācijas periods gados = amortizācijas stundas / E15 stundas gadā."),
        masinu_ievades("invest")
      ),
      nav_panel(
        "Personāls un darba laiks",
        p(class = "piezime",
          "Nostrādātās dienas = darba dienas × tehniskā pieejamība. ",
          "E15 stundas gadā = (darba stundas + virsstundas) × E15/E0 − dīkstāve pārvietošanās laikā. ",
          "Harvestera E15/E0 vienlaikus ir koeficients s ražīguma funkcijā."),
        masinu_ievades("pers")
      ),
      nav_panel(
        "Ekspluatācija",
        p(class = "piezime",
          "Degvielas cenu ievada ar PVN; PVN likmi atskaita automātiski (cilne Audze un kopējie parametri). ",
          "Kokvedēja degvielas patēriņu uz E15 h aprēķina: vidējais ātrums × L/100 km / 100."),
        masinu_ievades("ekspl")
      ),
      nav_panel(
        "Ražīgums",
        layout_columns(
          col_widths = c(4, 4, 4),
          div(
            h5("Harvesters"),
            checkboxInput("harv_man", "Ievadīt ražīgumu manuāli", value = FALSE),
            p(class = "piezime",
              "Citādi ražīgumu aprēķina pēc izcērtamo koku caurmēra sadalījuma (Veibula) ",
              "un ražīguma funkcijas; koeficienti — cilnē Modeļa koeficienti."),
            globalie_ievades("razig_harv")
          ),
          div(
            h5("Forvarders"),
            checkboxInput("forw_man", "Ievadīt ražīgumu manuāli", value = FALSE),
            p(class = "piezime", "Citādi ražīgums = vidējā krava / cikla laiks."),
            globalie_ievades("razig_forw")
          ),
          div(
            h5("Kokvedējs"),
            p(class = "piezime",
              "Krava = kravas telpa × (a·D_sort + b); koeficienti a, b pēc sugu grupas ",
              "(cilne Modeļa koeficienti)."),
            globalie_ievades("razig_truck")
          )
        )
      ),
      nav_panel(
        "Modeļa koeficienti",
        layout_columns(
          col_widths = c(6, 6),
          div(h5("Harvestera ražīguma modelis"), globalie_ievades("koef_harv")),
          div(h5("Citi koeficienti"), globalie_ievades("koef_citi"))
        )
      ),
      nav_panel(
        "Normatīvās tabulas",
        layout_columns(
          col_widths = c(7, 5),
          div(
            h5("Minimālais biezums pēc kopšanas"),
            p(class = "piezime",
              "Augstums 1–11 m: koku skaits, gab./ha; no 12 m: šķērslaukums, m²/ha. ",
              "Rindu izvēlas pēc noapaļota audzes vidējā augstuma."),
            tableOutput("tab_min")
          ),
          div(
            h5("Stumbra tilpuma vienādojuma koeficienti"),
            p(class = "piezime", "V = ψ · H^α · D^(β·lg H + φ)"),
            tableOutput("tab_tilp"),
            p(class = "piezime",
              "Excel saderības režīmā priedei izmanto melnalkšņa koeficientus (kā oriģinālajā failā).")
          )
        )
      )
    )
  ),

  # ===== 2. APRĒĶINS =========================================================
  nav_panel(
    "2. Aprēķins",
    uiOutput("bridinajumi"),
    layout_columns(
      col_widths = c(3, 3, 3, 3),
      value_box(title = "Kopā, € / m³ apaļo kokmateriālu", value = textOutput("vb_m3_ap")),
      value_box(title = "Kopā, € / m³ ar mizu",             value = textOutput("vb_m3")),
      value_box(title = "Kopā, € / ha",                     value = textOutput("vb_ha")),
      value_box(title = "Apaļie kokmateriāli, m³ / ha",     value = textOutput("vb_apalie_ha"))
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Izmaksu kopsavilkums pa mašīnām"),
           tableOutput("t_kopsavilkums"),
           p(class = "piezime", textOutput("t_pamezs_piezime", inline = TRUE))),
      card(card_header("Izmaksu struktūra, € / m³ apaļo kokmateriālu"),
           plotOutput("p_struktura", height = "340px"))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Audze un cirte"), tableOutput("t_audze")),
      card(card_header("Ražīgums"), tableOutput("t_razig"))
    ),
    accordion(
      open = FALSE,
      accordion_panel("Investīcijas", tableOutput("t_invest")),
      accordion_panel("Darba laika fonds", tableOutput("t_laiks")),
      accordion_panel("Personāla izmaksas", tableOutput("t_pers")),
      accordion_panel("Ekspluatācijas izmaksas", tableOutput("t_ekspl")),
      accordion_panel("Harvestera ražīgums pa caurmēra klasēm", tableOutput("t_klases")),
      accordion_panel("Degvielas patēriņš un emisijas", tableOutput("t_vide"))
    ),
    div(class = "my-3",
        downloadButton("lejupielade_rez", "Lejupielādēt rezultātus (CSV)", class = "btn-primary"))
  ),

  # ===== 3. JUTĪGUMA ANALĪZE =================================================
  nav_panel(
    "3. Jutīguma analīze",
    layout_sidebar(
      sidebar = sidebar(
        width = 330,
        selectInput("jut_param", "Mainīgais parametrs", choices = names(JUTIBAS_PARAMETRI)),
        sliderInput("jut_diap", "Izmaiņu diapazons, % no pašreizējās vērtības",
                    min = -90, max = 300, value = c(-50, 50), step = 5),
        numericInput("jut_soli", "Punktu skaits", value = 21, min = 3, max = 101),
        p(class = "piezime",
          "Visi pārējie ievaddati paliek tādi, kā ievadīti cilnē Ievades dati. ",
          "Katram punktam tiek pārrēķināts viss modelis.")
      ),
      card(card_header(textOutput("jut_virsraksts", inline = TRUE)),
           plotOutput("p_jutiba", height = "430px")),
      card(card_header("Vērtības, € / m³ apaļo kokmateriālu"), tableOutput("t_jutiba"))
    )
  ),

  # ===== METODIKA ============================================================
  nav_panel(
    "Metodika",
    card(
      class = "metodika",
      card_header("Aprēķina gaita un atšķirības no Excel faila"),
      h5("Aprēķina ķēde"),
      tags$ol(
        tags$li("Audze: kopējā krāja (Liepas stumbra tilpuma vienādojums), šķērslaukums, minimālais biezums pēc kopšanas; izcērtamo koku skaits = (biezums − minimums) × izcērtamā daļa; izcērtamo koku caurmērs = audzes caurmērs × attiecība; mizas īpatsvars = a·ln(D_izc) + b."),
        tags$li("Harvestera ražīgums: izcērtamo koku sadalījums pa 2 cm caurmēra klasēm (Veibula sadalījums, α un β no D_izc), katrā klasē tilpums V = a·D^b un ražīgums P = a·D^b·s; ražīgums = ΣV / Σ(V/P). Forvarderim un kokvedējam — krava / cikla laiks."),
        tags$li("Darba laika fonds: nostrādātās dienas, darba stundas, virsstundas un produktīvās stundas E15."),
        tags$li("Gada izmaksas: investīcijas (annuitāte no cenas mīnus atlikusī vērtība, periods gados = amortizācijas stundas / E15 gadā), personāls, ekspluatācija; + plānotā peļņa."),
        tags$li("Vienības izmaksas: € / E15 h; € / m³ ar mizu = gada izmaksas / (E15 × ražīgums); € / m³ apaļo kokm. = gada izmaksas / (apjoms × (1 − mizas īpatsvars)); € / ha = € / m³ apaļo × apaļie m³/ha. Kopējās izmaksas ir trīs mašīnu summa.")
      ),
      h5("Labotas Excel kļūdas (Excel saderības režīmā tās atkārto)"),
      tags$ol(
        tags$li(HTML("<b>Aprīkojuma annuitāte</b> (Prime_cost!B21:B22 un analogās rindas): procentu likme tika dalīta ar 100 otrreiz (5 % → 0,05 %), un no cenas tika atņemti atlikušās vērtības procenti (0,15), nevis eiro (7 500 €). Ar noklusējuma datiem harvestera investīcijas 47 527 → 47 095 €/gadā, kopējās izmaksas 58,66 → 58,62 € / m³ apaļo kokm.")),
        tags$li(HTML("<b>Priedes tilpuma koeficienti</b> (lapa 0, rinda 49 \"Pine\"): tajā bija melnalkšņa koeficienti; priedes koeficienti (ψ = 1,6541·10⁻⁴; α = 0,56582; β = 0,25924; φ = 1,59689) atradās rindā 52 bez nosaukuma. Ieteicams pārbaudīt pret avotu."))
      ),
      h5("Citas atšķirības"),
      tags$ul(
        tags$li("Outcome!F22 kopsummā (€/ha) pameža tīrīšana (350 €/ha) bija ieskaitīta divreiz — tā jau ir harvestera ekspluatācijas izmaksās. Lietotnē tā ieskaitīta vienreiz (Excel 4 757 €/ha, lietotnē 4 407 €/ha)."),
        tags$li("Degvielas patēriņš uz m³: Excel harvesterim dalīja ar apaļajiem kokmateriāliem, forvarderim un kokvedējam — ar m³ ar mizu. Lietotnē abi rādītāji parādīti visām mašīnām."),
        tags$li("\"Other equipment\" amortizācijas gadi Excel (B26) tika dalīti ar apdrošināšanas summu (B78), nevis E15 stundām; noklusējumā šī pozīcija bija tukša. Lietotnē lietota E15 formula."),
        tags$li("Forvardera smērvielu, hidrauliskās eļļas, apkopes un citu izmaksu noklusējumi Excel bija formulas (piem., 30 / E15/E0). Lietotnē tos ievada kā skaitli uz E15 h (noapaļots līdz 4 zīmēm), tāpēc, mainot E15/E0, tie automātiski nepārrēķinās."),
        tags$li("Treilera degviela forvarderim Excel bija 0 (tukša šūna); lietotnē izmanto to pašu L/100 km kā harvesterim. Šis rādītājs ir tikai informatīvs un izmaksās netiek ieskaitīts (pārvietošanas izmaksas sedz tarifs €/km)."),
        tags$li("Ja audzes biezums nepārsniedz minimālo, Excel rādīja dalīšanu ar nulli; lietotnē parādās brīdinājums un izmaksas uz m³ netiek rādītas.")
      ),
      h5("Nav mainīts, bet ieteicams pārbaudīt"),
      tags$ul(
        tags$li("Izcērtamo koku augstums aprēķināts kā 1,3935 · D · 0,8524 (Input_data!B14). Divi reizinātāji pēc kārtas liek domāt, ka iecerēta pakāpes funkcija 1,3935 · D^0,8524. Atstāts kā Excel; koeficienti maināmi cilnē Modeļa koeficienti."),
        tags$li("Kokvedēja degvielas patēriņš E15 stundā = vidējais ātrums × L/100 km, t.i., pieņemts, ka visās E15 stundās (arī iekraušanā) mašīna brauc.")
      ),
      h5("Nav pārnests no Excel"),
      tags$ul(
        tags$li("Lapas Assortments un Economic_effect (sortimenti un ieņēmumi) — tās neietekmē ražošanas izmaksas."),
        tags$li("3_Calibration datu kopu kalibrēšana (Veibula koeficientu regresija no reāliem caurmēra sadalījumiem). Lietotnē izmanto noklusējuma koeficientus, kurus var mainīt manuāli."),
        tags$li("Outcome lapas fiksētās jutīguma tabulas — tās aizstāj cilne Jutīguma analīze, kur katrā punktā pārrēķina visu modeli.")
      )
    )
  )
)

# -----------------------------------------------------------------------------
# Serveris
# -----------------------------------------------------------------------------
server <- function(input, output, session) {

  SARAKSTS <- ievades_saraksts()

  # --- Ievaddati -> parametru saraksts p --------------------------------------
  p_raw <- reactive({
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
  })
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

shinyApp(ui, server)
