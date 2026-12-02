# Ražošanas izmaksu kalkulators (R Shiny)

Harvestera, forvardera un kokvedēja ražošanas izmaksu aprēķins krājas kopšanas cirtē.
Pārnests no Excel faila `Prime-cost_calculator_EN_3.xlsx`.

## Palaišana

1. Nepieciešamās pakotnes (vienreiz):
   ```r
   install.packages(c("shiny", "bslib"))   # bslib >= 0.5.0
   ```
2. Atver projektu `razosanas_izmaksu_modelis.Rproj` (RStudio) vai mapi (Positron), tad `app.R` un spied **Run App**, vai konsolē:
   ```r
   shiny::runApp()   # no projekta mapes
   ```
3. Pārbaude pret Excel: `source("tests/parbaude_pret_excel.R", encoding = "UTF-8")`

## Struktūra

| Fails | Saturs |
|---|---|
| `app.R` | Lietotnes saskarne un serveris |
| `R/parametri.R` | **Visas noklusējuma vērtības**, parametru nosaukumi, normatīvās tabulas (minimālais biezums, tilpuma koeficienti) |
| `R/aprekins.R` | Aprēķina kodols bez Shiny: `aprekins(p)`, `jutiba()`. Komentāros norādītas atbilstošās Excel šūnas |
| `R/ui_palig.R` | Ievades tabulu ģeneratori, formatēšana, grafiki |
| `tests/parbaude_pret_excel.R` | Pārbaude, ka Excel saderības režīmā rezultāti sakrīt ar Excel |

Lietotnes cilnes:

1. **Ievades dati** — audze, investīcijas, personāls, ekspluatācija, ražīgums, modeļa koeficienti, normatīvās tabulas. Ievaddatus var saglabāt CSV failā un ielādēt atpakaļ (scenāriji).
2. **Aprēķins** — € / m³ (ar mizu un apaļo kokmateriālu), € / ha, € / E15 h, izmaksu struktūra, detalizētas tabulas, degvielas patēriņš un emisijas; lejupielāde CSV.
3. **Jutīguma analīze** — izvēlēta parametra maiņa ±%, katrā punktā tiek pārrēķināts viss modelis.
4. **Metodika** — aprēķina gaita un atšķirības no Excel.

## Aprēķina kodols bez lietotnes

```r
source("R/parametri.R", encoding = "UTF-8")
source("R/aprekins.R",  encoding = "UTF-8")
p <- noklusetie_parametri()
p$D <- 18; p$suga <- "Egle"; p$fw_att <- 450
r <- aprekins(p)
r$t_kopsavilkums
r$kopa_eur_m3_ap
```

## Atšķirības no Excel

Lietotnē labotas divas Excel kļūdas, kas ietekmē rezultātu (aprīkojuma annuitāte un priedes
tilpuma koeficienti). Ieslēdzot **Excel saderības režīmu**, tās tiek atkārtotas un rezultāti
sakrīt ar Excel (kopā 58,66 € / m³ apaļo kokm.; labotajā režīmā 58,62 €). Pilns saraksts — cilnē **Metodika**.
