# =============================================================================
# A. Detalizētais modelis — saskarne (pārnests no Prime-cost_calculator_EN_3.xlsx)
# =============================================================================

ui_detalizetais <- function() {
  navset_tab(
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
}
