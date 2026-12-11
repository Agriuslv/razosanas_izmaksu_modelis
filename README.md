# Ražošanas izmaksu kalkulators (R Shiny)

Meža mašīnu ražošanas izmaksu aprēķins. Lietotnē ir trīs sadaļas:

| Sadaļa | Saturs | Ievaddati |
|---|---|---|
| **A. Detalizētais modelis** | Harvesters; ražīgums no audzes datiem (Veibula sadalījums). Pārnests no Excel faila `Prime-cost_calculator_EN_3.xlsx` | ~45 parametri + audze un koeficienti |
| **B. Vienkāršotais modelis** | Harvesters; mašīnas stundas izmaksu metode pēc Pesonen et al. 2026 (J. Clean. Prod. 577:149500); ražīgumu ievada tieši; tukšgaitas scenāriji | 18 parametri + 4 kopējie |
| **C. Trešais modelis** | Izstrādes stadijā | — |

Abās sadaļās kreisajā pusē ir ievaddati (sakļaujamās grupās), labajā — galvenie rezultāti: € / m³,
€ / stundā, ražīgums, izmaksas pa pozīcijām un to struktūras grafiks. Detalizētās tabulas, jutīguma
analīze, normatīvās tabulas, scenāriji un metodika ir sakļautas paneļos zem rezultātiem.

**Forvarders un kokvedējs** aprēķina kodolā ir saglabāti, tikai paslēpti saskarnē. Tos var atkal
parādīt failā `R/ui_palig.R`, papildinot `RADIT_A` (A modelim) vai `RADIT_B` (B modelim), piem.:

```r
RADIT_A <- c(harv = "Harvesters", forw = "Forvarders", truck = "Kokvedējs")
RADIT_B <- c(harv = "Harvesters", forw = "Forvarders")
```

(A modelī forvardera un kokvedēja kopējie parametri ir arī sarakstā `GLOBALI_A_SLEPTI` tajā pašā failā —
tie jāizņem no saraksta, lai lauki parādītos.)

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
   source("tests/salidzinajums_a_b.R",   encoding = "UTF-8")   # A un B salīdzinājums
   ```

## Struktūra

| Fails | Saturs |
|---|---|
| `app.R` | Galvenā izvēlne ar sadaļām A, B, C |
| `R/parametri.R`, `R/aprekins.R` | A modeļa noklusējuma vērtības, normatīvās tabulas un aprēķins (`aprekins()`, `jutiba()`) |
| `R/ui_detalizetais.R`, `R/server_detalizetais.R` | A modeļa saskarne un serveris |
| `R/b_parametri.R`, `R/b_aprekins.R` | B modeļa noklusējuma vērtības un aprēķins (`aprekins_b()`, `scenariji_b()`) |
| `R/ui_vienkarsotais.R` | B modeļa saskarne un serveris |
| `R/kartesana_a_b.R` | A modeļa ievaddatu pārnešana uz B (`kartet_a_uz_b()`) un salīdzinājuma tabula |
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

## A un B modeļa salīdzinājums

B sadaļā poga **„Pārņemt vērtības no A modeļa”** ievieto B laukos A modeļa harvestera datus,
un kartīte **„Salīdzinājums ar A modeli”** rāda abu modeļu izmaksas € uz m³ blakus.
Ar A noklusējuma datiem (bērza krājas kopšana) rezultāts, € uz m³ ar mizu (forvardera rindas iegūtas
ar aprēķina kodolu, skripts `tests/salidzinajums_a_b.R`; saskarnē rāda tikai harvesteri):

| | A | B ar A datiem | B ar Somijas piemēru |
|---|---|---|---|
| Harvesters | 25,37 | 25,12 (−1,0 %) | 7,07 |
| Forvarders | 17,26 | 17,31 (+0,3 %) | 5,34 |
| Kopā | 42,63 | 42,43 (−0,5 %) | 12,41 |

Ar vienādiem ievaddatiem atšķiras tikai kapitāla izmaksu aprēķins (A — annuitāte, aprīkojumam savs
kalpošanas laiks; B — lineārs nolietojums un procenti no vidējā kapitāla). Lielā starpība starp noklusējumiem
rodas no ražīguma (harvesters 4,65 pret 16,2 m³/h), nevis no metodes; stundas izmaksas ir līdzīgas
(harvesters 118 pret 114 €/h, forvarders 89 pret 86 €/h).

## Piezīmes

- **A modelis:** lietotnē labotas divas Excel kļūdas (aprīkojuma annuitāte un priedes tilpuma koeficienti). Ieslēdzot Excel saderības režīmu, rezultāti sakrīt ar Excel (58,66 € / m³ apaļo kokm.; labotajā režīmā 58,62 €). Pilns saraksts — A sadaļas cilnē Metodika.
- **B modelis:** noklusējuma vērtības ir Somijas piemērs no publikācijas C pielikuma — tās jāaizstāj ar saviem datiem. Gada apjoms un forvardera nolietojums sakrīt ar publikāciju; kopējās stundas izmaksas sanāk ap 114 / 86 €/G15 h pret publikācijas 131,3 / 96,2, jo publikācijā nav doti pārbraucienu un pārvietošanas attālumi un harvestera nolietojumu no publicētajiem datiem atkārtot nevar.
