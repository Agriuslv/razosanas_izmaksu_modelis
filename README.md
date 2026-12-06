# Ražošanas izmaksu kalkulators (R Shiny)

Meža mašīnu ražošanas izmaksu aprēķins. Lietotnē ir trīs sadaļas:

| Sadaļa | Saturs | Ievaddati |
|---|---|---|
| **A. Detalizētais modelis** | Harvesters + forvarders + kokvedējs; ražīgums no audzes datiem (Veibula sadalījums). Pārnests no Excel faila `Prime-cost_calculator_EN_3.xlsx` | ~45 parametri katrai mašīnai + audze un koeficienti |
| **B. Vienkāršotais modelis** | Harvesters + forvarders; mašīnas stundas izmaksu metode pēc Pesonen et al. 2026 (J. Clean. Prod. 577:149500); ražīgumu ievada tieši; tukšgaitas scenāriji | 18 parametri katrai mašīnai + 4 kopējie |
| **C. Trešais modelis** | Izstrādes stadijā | — |

## Palaišana

1. Nepieciešamās pakotnes (vienreiz):
   ```r
   install.packages(c("shiny", "bslib"))   # bslib >= 0.5.0
   ```
2. Atver projektu `razosanas_izmaksu_modelis.Rproj` (RStudio) vai mapi (Positron), tad `app.R` un spied **Run App**, vai konsolē:
   ```r
   shiny::runApp()   # no projekta mapes
   ```
3. Pārbaudes:
   ```r
   source("tests/parbaude_pret_excel.R", encoding = "UTF-8")   # A modelis pret Excel
   source("tests/parbaude_modelis_b.R",  encoding = "UTF-8")   # B modelis
   ```

## Struktūra

| Fails | Saturs |
|---|---|
| `app.R` | Galvenā izvēlne ar sadaļām A, B, C |
| `R/parametri.R`, `R/aprekins.R` | A modeļa noklusējuma vērtības, normatīvās tabulas un aprēķins (`aprekins()`, `jutiba()`) |
| `R/ui_detalizetais.R`, `R/server_detalizetais.R` | A modeļa saskarne un serveris |
| `R/b_parametri.R`, `R/b_aprekins.R` | B modeļa noklusējuma vērtības un aprēķins (`aprekins_b()`, `scenariji_b()`) |
| `R/ui_vienkarsotais.R` | B modeļa saskarne un serveris |
| `R/ui_palig.R` | Kopīgas palīgfunkcijas: ievades tabulas, formatēšana, grafiki |
| `tests/` | Pārbaudes skripti |
| `docs/literatura_izmaksu_kalkulatori.md` | Literatūras pārskats par publicētiem izmaksu kalkulatoriem |

## Aprēķina kodols bez lietotnes

```r
# A modelis
source("R/parametri.R", encoding = "UTF-8"); source("R/aprekins.R", encoding = "UTF-8")
p <- noklusetie_parametri(); p$D <- 18; p$suga <- "Egle"
aprekins(p)$t_kopsavilkums

# B modelis
source("R/b_parametri.R", encoding = "UTF-8"); source("R/b_aprekins.R", encoding = "UTF-8")
pb <- noklusetie_parametri_b(); pb$kk_dala <- 100; pb$razig_kk[["harv"]] <- 8.6
aprekins_b(pb)$t_pozicijas
scenariji_b(pb)
```

## Piezīmes

- **A modelis:** lietotnē labotas divas Excel kļūdas (aprīkojuma annuitāte un priedes tilpuma koeficienti). Ieslēdzot Excel saderības režīmu, rezultāti sakrīt ar Excel (58,66 € / m³ apaļo kokm.; labotajā režīmā 58,62 €). Pilns saraksts — A sadaļas cilnē Metodika.
- **B modelis:** noklusējuma vērtības ir Somijas piemērs no publikācijas C pielikuma — tās jāaizstāj ar saviem datiem. Gada apjoms un forvardera nolietojums sakrīt ar publikāciju; kopējās stundas izmaksas sanāk ap 114 / 86 €/G15 h pret publikācijas 131,3 / 96,2, jo publikācijā nav doti pārbraucienu un pārvietošanas attālumi un harvestera nolietojumu no publicētajiem datiem atkārtot nevar.
