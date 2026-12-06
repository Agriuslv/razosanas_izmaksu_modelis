# =============================================================================
# Ražošanas izmaksu kalkulators — Shiny lietotne ar trim sadaļām
#   A. Detalizētais modelis   — pārnests no "Prime-cost_calculator_EN_3.xlsx"
#                               (harvesters + forvarders + kokvedējs, audzes dati)
#   B. Vienkāršotais modelis  — mašīnas stundas izmaksas pēc Pesonen et al. 2026
#                               (harvesters + forvarders, ražīgumu ievada tieši)
#   C. Trešais modelis        — izstrādes stadijā
#
# Palaišana: atver šo failu RStudio vai Positron un spied "Run App"
#            vai konsolē: shiny::runApp()   (no projekta mapes)
# Mapes R/ faili tiek ielādēti automātiski.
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
.nav-tabs { margin-bottom: 1rem; }
"

ui <- page_navbar(
  title = "Ražošanas izmaksu kalkulators",
  theme = bs_theme(version = 5, primary = "#257de0"),
  fillable = FALSE,
  header = tags$head(tags$style(HTML(CSS))),

  nav_panel("A. Detalizētais modelis", ui_detalizetais()),

  nav_panel("B. Vienkāršotais modelis", ui_vienkarsotais()),

  nav_panel(
    "C. Trešais modelis",
    card(
      card_header("C. Trešais modelis"),
      div(class = "py-5 text-center",
          h3("Izstrādes stadijā"),
          p(class = "piezime", "Šī sadaļa ir rezervēta nākamajam izmaksu modelim."))
    )
  )
)

server <- function(input, output, session) {
  server_detalizetais(input, output, session)
  server_vienkarsotais(input, output, session)
}

shinyApp(ui, server)
