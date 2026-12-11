# =============================================================================
# A. Detalizētais modelis — saskarne (harvesters)
# Ievade kreisajā pusē, galvenie rezultāti labajā; detaļas sakļautas zem rezultātiem.
# Aprēķins: R/aprekins.R (pārnests no Prime-cost_calculator_EN_3.xlsx).
# =============================================================================

ui_detalizetais <- function() {
  layout_columns(
    col_widths = c(5, 7),

    # --- Ievade ---------------------------------------------------------------
    card(
      card_header("Ievades dati — harvesters"),
      p(class = "piezime",
        "Ražīgumu aprēķina no audzes datiem (vai ievada manuāli). ",
        "Noklusējuma vērtības ir no Excel faila Prime-cost_calculator_EN_3 (bērza krājas kopšana)."),
      div(
        class = "d-flex flex-wrap gap-2 mb-2",
        actionButton("atjaunot", "Atjaunot noklusējuma vērtības", class = "btn-outline-secondary btn-sm"),
        downloadButton("saglabat_ievadi", "Saglabāt ievaddatus", class = "btn-outline-primary btn-sm")
      ),
      fileInput("ieladet_ievadi", label = NULL, buttonLabel = "Ielādēt ievaddatus…",
                placeholder = "CSV fails", accept = ".csv", width = "100%"),
      accordion(
        open = c("Audze", "Ražīgums"),
        accordion_panel(
          "Audze",
          selectInput("suga", "Valdošā koku suga", choices = SUGAS, selected = "Bērzs"),
          globalie_ievades("audze")
        ),
        accordion_panel(
          "Ražīgums",
          checkboxInput("harv_man", "Ievadīt ražīgumu manuāli", value = FALSE),
          p(class = "piezime",
            "Citādi ražīgumu aprēķina pēc izcērtamo koku caurmēra sadalījuma un ražīguma funkcijas ",
            "(koeficienti — sadaļā Modeļa koeficienti)."),
          globalie_ievades("razig_harv")
        ),
        accordion_panel(
          "Investīcijas",
          p(class = "piezime", "Ja aprīkojuma cena ir 0, pozīcija netiek iekļauta."),
          masinu_ievades("invest")
        ),
        accordion_panel(
          "Personāls un darba laiks",
          p(class = "piezime",
            "E15 stundas gadā = (darba stundas + virsstundas) × E15/E0 − dīkstāve pārvietošanas laikā. ",
            "E15/E0 ir arī koeficients s ražīguma funkcijā."),
          masinu_ievades("pers")
        ),
        accordion_panel(
          "Ekspluatācijas izmaksas",
          p(class = "piezime", "Degvielas cenu ievada ar PVN; PVN atskaita automātiski."),
          masinu_ievades("ekspl")
        ),
        accordion_panel("Kopējie finanšu parametri", globalie_ievades("kopejie")),
        accordion_panel(
          "Modeļa koeficienti",
          h6("Harvestera ražīguma modelis"), globalie_ievades("koef_harv"),
          h6("Citi koeficienti"), globalie_ievades("koef_citi")
        )
      ),
      checkboxInput("excel_rezims",
                    "Excel saderības režīms (atkārto 2 Excel faila kļūdas, lai rezultāti sakristu ar Excel)",
                    value = FALSE)
    ),

    # --- Rezultāti -------------------------------------------------------------
    div(
      uiOutput("bridinajumi"),
      layout_columns(
        col_widths = c(3, 3, 3, 3),
        value_box(title = "€ / m³ apaļo kokmateriālu", value = textOutput("vb_m3_ap")),
        value_box(title = "€ / m³ ar mizu",            value = textOutput("vb_m3")),
        value_box(title = "€ / produktīvā stunda",     value = textOutput("vb_e15")),
        value_box(title = "Ražīgums, m³ / E15 h",      value = textOutput("vb_razig"))
      ),
      card(card_header("Galvenie rādītāji"), tableOutput("t_galvenie")),
      card(
        card_header("Izmaksas pa pozīcijām"),
        tableOutput("t_komponentes"),
        p(class = "piezime", textOutput("t_pamezs_piezime", inline = TRUE))
      ),
      card(card_header("Izmaksu struktūra, € / m³ apaļo kokmateriālu"),
           plotOutput("p_komponentes", height = "320px")),
      accordion(
        open = FALSE,
        accordion_panel("Audze un cirte", tableOutput("t_audze")),
        accordion_panel("Ražīgums pa caurmēra klasēm", tableOutput("t_razig"), tableOutput("t_klases")),
        accordion_panel("Investīcijas — detalizēti", tableOutput("t_invest")),
        accordion_panel("Darba laika fonds", tableOutput("t_laiks")),
        accordion_panel("Personāla izmaksas — detalizēti", tableOutput("t_pers")),
        accordion_panel("Ekspluatācijas izmaksas — detalizēti", tableOutput("t_ekspl")),
        accordion_panel("Degvielas patēriņš un emisijas", tableOutput("t_vide")),
        accordion_panel(
          "Jutīguma analīze",
          layout_columns(
            col_widths = c(5, 4, 3),
            selectInput("jut_param", "Mainīgais parametrs", choices = names(JUTIBAS_PARAMETRI)),
            sliderInput("jut_diap", "Izmaiņas, % no pašreizējās vērtības",
                        min = -90, max = 300, value = c(-50, 50), step = 5),
            numericInput("jut_soli", "Punktu skaits", value = 21, min = 3, max = 101)
          ),
          p(class = "piezime", "Pārējie ievaddati nemainās; katrā punktā pārrēķina visu modeli."),
          plotOutput("p_jutiba", height = "380px"),
          tableOutput("t_jutiba")
        ),
        accordion_panel(
          "Normatīvās tabulas",
          h6("Minimālais biezums pēc kopšanas"),
          p(class = "piezime",
            "Augstums 1–11 m: koku skaits, gab./ha; no 12 m: šķērslaukums, m²/ha. ",
            "Rindu izvēlas pēc noapaļota audzes vidējā augstuma."),
          tableOutput("tab_min"),
          h6("Stumbra tilpuma vienādojuma koeficienti: V = ψ · H^α · D^(β·lg H + φ)"),
          tableOutput("tab_tilp"),
          p(class = "piezime",
            "Excel saderības režīmā priedei izmanto melnalkšņa koeficientus (kā oriģinālajā failā).")
        ),
        accordion_panel("Metodika un atšķirības no Excel", metodika_a())
      ),
      div(class = "my-3",
          downloadButton("lejupielade_rez", "Lejupielādēt rezultātus (CSV)", class = "btn-primary"))
    )
  )
}

metodika_a <- function() {
  div(
    class = "metodika",
    h6("Aprēķina ķēde"),
    tags$ol(
      tags$li("Audze: kopējā krāja (Liepas stumbra tilpuma vienādojums), šķērslaukums, minimālais biezums pēc kopšanas; izcērtamo koku skaits = (biezums − minimums) × izcērtamā daļa; izcērtamo koku caurmērs = audzes caurmērs × attiecība; mizas īpatsvars = a·ln(D_izc) + b."),
      tags$li("Harvestera ražīgums: izcērtamo koku sadalījums pa 2 cm caurmēra klasēm (Veibula sadalījums, α un β no D_izc), katrā klasē tilpums V = a·D^b un ražīgums P = a·D^b·s; ražīgums = ΣV / Σ(V/P)."),
      tags$li("Darba laika fonds: nostrādātās dienas, darba stundas, virsstundas un produktīvās stundas E15."),
      tags$li("Gada izmaksas: investīcijas (annuitāte no cenas mīnus atlikusī vērtība, periods gados = amortizācijas stundas / E15 gadā), personāls, ekspluatācija; + plānotā peļņa."),
      tags$li("Vienības izmaksas: € / E15 h; € / m³ ar mizu = gada izmaksas / (E15 × ražīgums); € / m³ apaļo kokm. = gada izmaksas / (apjoms × (1 − mizas īpatsvars)); € / ha = € / m³ apaļo × apaļie m³/ha.")
    ),
    h6("Labotas Excel kļūdas (Excel saderības režīmā tās atkārto)"),
    tags$ol(
      tags$li(HTML("<b>Aprīkojuma annuitāte</b> (Prime_cost!B21:B22): procentu likme tika dalīta ar 100 otrreiz (5 % → 0,05 %), un no cenas tika atņemti atlikušās vērtības procenti (0,15), nevis eiro (7 500 €). Ar noklusējuma datiem harvestera investīcijas 47 527 → 47 095 €/gadā.")),
      tags$li(HTML("<b>Priedes tilpuma koeficienti</b> (lapa 0, rinda 49 \"Pine\"): tajā bija melnalkšņa koeficienti; priedes koeficienti (ψ = 1,6541·10⁻⁴; α = 0,56582; β = 0,25924; φ = 1,59689) atradās rindā 52 bez nosaukuma. Ieteicams pārbaudīt pret avotu."))
    ),
    h6("Citas atšķirības"),
    tags$ul(
      tags$li("Excel €/ha kopsummā (Outcome!F22) pameža tīrīšana bija ieskaitīta divreiz — tā jau ir harvestera ekspluatācijas izmaksās. Lietotnē tā ieskaitīta vienreiz."),
      tags$li("\"Other equipment\" amortizācijas gadi Excel (B26) tika dalīti ar apdrošināšanas summu (B78), nevis E15 stundām. Lietotnē lietota E15 formula."),
      tags$li("Ja audzes biezums nepārsniedz minimālo, Excel rādīja dalīšanu ar nulli; lietotnē parādās brīdinājums un izmaksas uz m³ netiek rādītas.")
    ),
    h6("Nav mainīts, bet ieteicams pārbaudīt"),
    tags$ul(
      tags$li("Izcērtamo koku augstums aprēķināts kā 1,3935 · D · 0,8524 (Input_data!B14). Divi reizinātāji pēc kārtas liek domāt, ka iecerēta pakāpes funkcija 1,3935 · D^0,8524. Atstāts kā Excel; koeficienti maināmi sadaļā Modeļa koeficienti.")
    ),
    h6("Forvarders un kokvedējs"),
    p("Aprēķina kodolā (R/aprekins.R) tie joprojām ir, bet lietotnē netiek rādīti. Lai tos atkal rādītu, R/ui_palig.R jāpaplašina RADIT_A.")
  )
}
