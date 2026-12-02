# =============================================================================
# Ražošanas izmaksu kalkulators — ievades parametri un normatīvās tabulas
# -----------------------------------------------------------------------------
# Šajā failā ir VISAS noklusējuma vērtības. Lai mainītu noklusējumu vai
# parametra nosaukumu (piem., tulkotu uz angļu valodu), labo tikai šeit.
# Noklusējuma vērtības ņemtas no faila "Prime-cost_calculator_EN_3.xlsx".
# NA mašīnas kolonnā nozīmē, ka parametrs šai mašīnai netiek lietots
# (lietotnē lauks netiek rādīts, aprēķinā vērtība = 0).
# =============================================================================

MASINAS <- c(harv = "Harvesters", forw = "Forvarders", truck = "Kokvedējs")

# -----------------------------------------------------------------------------
# 1. Mašīnu parametri (atsevišķa vērtība katrai mašīnai)
# -----------------------------------------------------------------------------
.mp <- function(id, sadala, nosaukums, mervieniba,
                harv = NA, forw = NA, truck = NA, solis = NA) {
  data.frame(id = id, sadala = sadala, nosaukums = nosaukums,
             mervieniba = mervieniba, harv = harv, forw = forw, truck = truck,
             solis = solis, stringsAsFactors = FALSE)
}

PARAM_MASINAS <- rbind(
  # --- Investīcijas -----------------------------------------------------------
  .mp("cena",        "invest", "Bāzes mašīnas cena (bez PVN)", "€",          225000, 220000, 171428.57, 1000),
  .mp("amort_h",     "invest", "Amortizācijas periods",        "E15 h",       15000,  15000,  20000,     500),
  .mp("procenti",    "invest", "Procentu likme",               "%",               5,      5,      5,     0.5),
  .mp("atlik",       "invest", "Atlikusī vērtība",             "% no cenas",     15,     15,     15,       1),
  .mp("apr1_cena",   "invest", "Satvērējs un griešanas galva: cena",        "€",     50000,      0,      0, 1000),
  .mp("apr1_h",      "invest", "Satvērējs un griešanas galva: amortizācija", "E15 h", 10000,      0,      0,  500),
  .mp("apr2_cena",   "invest", "Cits aprīkojums: cena",                     "€",         0,      0,      0, 1000),
  .mp("apr2_h",      "invest", "Cits aprīkojums: amortizācija",             "E15 h",     0,      0,      0,  500),
  .mp("apr3_cena",   "invest", "Ķēdes: cena",                               "€",         0,      0,      0,  100),
  .mp("apr3_h",      "invest", "Ķēdes: amortizācija",                       "E15 h",     0,      0,      0,  100),

  # --- Personāls --------------------------------------------------------------
  .mp("alga",          "pers", "Darba samaksas likme",                      "€/h",            25,     25,    25,  0.5),
  .mp("piemaksa",      "pers", "Piemaksa par saražotajiem apaļajiem kokmateriāliem", "€/m³", 0.5,   0.5,     0,  0.1),
  .mp("darba_dienas",  "pers", "Darba dienas gadā",                         "dienas",        220,    220,   220,    1),
  .mp("tehn_pieej",    "pers", "Mašīnas tehniskā pieejamība",               "%",              70,     80,    80,    1),
  .mp("maina_h",       "pers", "Darba stundas maiņā",                       "h",               8,      8,     8,  0.5),
  .mp("virsst_h",      "pers", "Virsstundas maiņā",                         "h",               2,      2,     2,  0.5),
  .mp("virsst_koef",   "pers", "Virsstundu likme pret pamatlikmi",          "reizes",          1,      1,     1,  0.1),
  .mp("mainas",        "pers", "Maiņas dienā",                              "gab.",            2,      2,     1,    1),
  .mp("operatori",     "pers", "Operatoru skaits",                          "pers.",           2,      2,     2,    1),
  .mp("e15_e0",        "pers", "Produktīvā laika īpatsvars E15/E0 (harvesteram arī s ražīguma funkcijā)", "%", 80, 82, 85, 1),
  .mp("parbr_km",      "pers", "Pārbrauciens uz darbu, vidēji maiņā (vienā virzienā)", "km",  30,     30,    NA,    1),
  .mp("parbr_komp",    "pers", "Pārbraucienu kompensācija",                 "€/km",         0.25,   0.25,    NA, 0.01),
  .mp("parv_reizes",   "pers", "Mašīnas pārvietošana ar treileri",          "reizes gadā",    50,     50,    NA,    1),
  .mp("parv_km",       "pers", "Vidējais pārvietošanas attālums",           "km",             50,     50,    NA,    1),
  .mp("parv_atrums",   "pers", "Treilera vidējais ātrums (dīkstāvei pārvietošanas laikā)", "km/h", 40, 40, NA,  1),
  .mp("dienas_nauda",  "pers", "Dienas nauda",                              "€/dienā/pers.",   8,      8,    NA,    1),
  .mp("apmaciba",      "pers", "Apmācība",                                  "€/gadā/pers.",  200,    200,    NA,   10),
  .mp("apdr_pers",     "pers", "Personāla apdrošināšana",                   "€/gadā/pers.",  500,    500,   500,   10),
  .mp("citas_pers",    "pers", "Citas personāla izmaksas",                  "€/gadā",          0,      0,     0,  100),

  # --- Ekspluatācijas izmaksas ------------------------------------------------
  .mp("degv_cena",       "ekspl", "Degvielas cena (ar PVN)",               "€/L",        2.20,    2.20,   2.20, 0.01),
  .mp("smer_cena",       "ekspl", "Smērvielu cena",                        "€/kg",       7.02,    7.02,   7.02, 0.01),
  .mp("kedes_ella_cena", "ekspl", "Ķēžu eļļas (bioloģiski noārdāmas) cena", "€/kg",      3.50,      NA,     NA, 0.01),
  .mp("celmu_cena",      "ekspl", "Celmu apstrādes šķīduma cena",          "€/kg",       0.58,      NA,     NA, 0.01),
  .mp("hidr_cena",       "ekspl", "Hidrauliskās eļļas cena",               "€/L",        4.00,    4.00,   4.00, 0.01),
  .mp("degv_pat",        "ekspl", "Degvielas patēriņš",                    "L/E15 h",     6.5,       8,     NA,  0.1),
  .mp("degv_100km",      "ekspl", "Degvielas patēriņš (kokvedējam)",       "L/100 km",     NA,      NA,     45,    1),
  .mp("smer_pat",        "ekspl", "Smērvielu patēriņš",                    "g/E15 h",      60, 36.5854,     15,    1),
  .mp("kedes_ella_pat",  "ekspl", "Ķēžu eļļas patēriņš",                   "g/E15 h",     170,      NA,     NA,    1),
  .mp("celmu_pat",       "ekspl", "Celmu apstrādes šķīduma patēriņš",      "g/E15 h",    3000,      NA,     NA,   10),
  .mp("hidr_pat",        "ekspl", "Hidrauliskās eļļas patēriņš",           "ml/E15 h",    100, 48.7805,     25,    1),
  .mp("apkope",          "ekspl", "Apkope un remonts",                     "€/E15 h",   3.125,  0.4024,   1.42, 0.01),
  .mp("citas_eksp",      "ekspl", "Citas ekspluatācijas izmaksas",         "€/E15 h",       0,  2.0610,      0, 0.01),
  .mp("parv_tarifs",     "ekspl", "Pārvietošanas izmaksas (turp un atpakaļ)", "€/km",     1.15,    1.15,     NA, 0.01),
  .mp("pamezs",          "ekspl", "Pameža tīrīšana",                       "€/ha",        350,      NA,     NA,   10),
  .mp("nodokli",         "ekspl", "Nodokļi",                               "€/gadā",       45,      45, 949.71,    1),
  .mp("apdr_masina",     "ekspl", "Mašīnas apdrošināšana",                 "% no cenas/gadā", 2,     2,      2,  0.1)
)

# -----------------------------------------------------------------------------
# 2. Kopējie parametri (viena vērtība)
# -----------------------------------------------------------------------------
.gp <- function(id, sadala, nosaukums, mervieniba, vertiba,
                solis = NA, min = NA, max = NA) {
  data.frame(id = id, sadala = sadala, nosaukums = nosaukums,
             mervieniba = mervieniba, vertiba = vertiba, solis = solis,
             min = min, max = max, stringsAsFactors = FALSE)
}

PARAM_GLOBALI <- rbind(
  # --- Audze ------------------------------------------------------------------
  .gp("D",        "audze", "Audzes vidējais caurmērs",  "cm",        16,   0.5,  1,  80),
  .gp("H",        "audze", "Audzes vidējais augstums",  "m",         18,   0.5,  1,  35),
  .gp("N",        "audze", "Augošo koku skaits",        "gab./ha", 1200,    50,  1,  NA),
  .gp("izc_dala", "audze", "Izcērtamā daļa no pārpalikuma virs minimālā biezuma", "%", 90, 5, 0, 100),

  # --- Kopējie finanšu parametri ---------------------------------------------
  .gp("pelna",        "kopejie", "Plānotā peļņa",                         "%",   5,    0.5, 0, NA),
  .gp("soc_nodoklis", "kopejie", "Darba devēja sociālais nodoklis",       "%",  23.59, 0.01, 0, NA),
  .gp("atvalin",      "kopejie", "Atvaļinājuma naudas koeficients",       "%",   8.33, 0.01, 0, NA),
  .gp("pvn",          "kopejie", "PVN likme (atskaita no degvielas cenas)", "%", 21,   1,    0, NA),
  .gp("treil_degv",   "kopejie", "Treilera vilcēja degvielas patēriņš (tikai vides rādītājiem)", "L/100 km", 45, 1, 0, NA),

  # --- Ražīgums: harvesters ---------------------------------------------------
  .gp("harv_razig_man", "razig_harv", "Harvestera ražīgums (ja ievada manuāli)", "m³/E15 h", 4.65, 0.05, 0, NA),

  # --- Ražīgums: forvarders ---------------------------------------------------
  .gp("fw_iekr",      "razig_forw", "Iekraušana",                        "min/kravu",  28, 1,  0, NA),
  .gp("fw_izkr",      "razig_forw", "Izkraušana",                        "min/kravu",   8, 1,  0, NA),
  .gp("fw_atr_pilns", "razig_forw", "Braukšanas ātrums ar kravu",        "m/min",      51, 1,  1, NA),
  .gp("fw_atr_tukss", "razig_forw", "Braukšanas ātrums bez kravas",      "m/min",      51, 1,  1, NA),
  .gp("fw_att",       "razig_forw", "Pievešanas attālums (vienā virzienā)", "m",      300, 10, 0, NA),
  .gp("fw_krava",     "razig_forw", "Vidējā krava (ar mizu)",            "m³",        4.1, 0.1, 0.1, NA),
  .gp("forw_razig_man", "razig_forw", "Forvardera ražīgums (ja ievada manuāli)", "m³/E15 h", 5.15, 0.05, 0, NA),

  # --- Ražīgums: kokvedējs ----------------------------------------------------
  .gp("tr_iekr",  "razig_truck", "Iekraušana",                          "min/kravu",  36, 1, 0, NA),
  .gp("tr_izkr",  "razig_truck", "Izkraušana",                          "min/kravu",  19, 1, 0, NA),
  .gp("tr_atr",   "razig_truck", "Vidējais braukšanas ātrums",          "km/h",       40, 1, 1, NA),
  .gp("tr_att",   "razig_truck", "Izvešanas attālums (vienā virzienā)", "km",         50, 1, 0, NA),
  .gp("tr_telpa", "razig_truck", "Kravas telpas tilpums (ģeometriskais)", "m³",       60, 1, 1, NA),

  # --- Harvestera ražīguma modeļa koeficienti (3_Calibration noklusējums) -----
  .gp("k_prod_a",  "koef_harv", "Ražīguma funkcija P = a·D^b·s: a",            "",   0.07406,  NA),
  .gp("k_prod_b",  "koef_harv", "Ražīguma funkcija P = a·D^b·s: b",            "",   1.59866,  NA),
  .gp("k_vol_a",   "koef_harv", "Stumbra tilpums klasē V = a·D^b: a",          "",   0.00028,  NA),
  .gp("k_vol_b",   "koef_harv", "Stumbra tilpums klasē V = a·D^b: b",          "",   2.30616,  NA),
  .gp("k_alfa0",   "koef_harv", "Veibula α = a0 + a1·β + a2·β²: a0",           "",   3.81598,  NA),
  .gp("k_alfa1",   "koef_harv", "Veibula α: a1",                               "",  -0.0833,   NA),
  .gp("k_alfa2",   "koef_harv", "Veibula α: a2",                               "",   0.00242,  NA),
  .gp("k_beta0",   "koef_harv", "Veibula β = b0 + b1·D_izc: b0",               "",   0.11804,  NA),
  .gp("k_beta1",   "koef_harv", "Veibula β: b1",                               "",   1.11103,  NA),
  .gp("k_dratio",  "koef_harv", "Izcērtamo koku un audzes vidējā caurmēra attiecība", "", 0.85, 0.01),
  .gp("k_klase1",  "koef_harv", "Pirmās caurmēra klases vidus",                "cm",  2,       1),
  .gp("k_klase_w", "koef_harv", "Caurmēra klases platums",                     "cm",  2,       1),
  .gp("k_klases",  "koef_harv", "Caurmēra klašu skaits",                       "gab.", 20,     1),

  # --- Citi koeficienti -------------------------------------------------------
  .gp("k_hd_a",       "koef_citi", "Izcērtamo koku augstums H = a·D·b (kā Excel): a", "",  1.3935, NA),
  .gp("k_hd_b",       "koef_citi", "Izcērtamo koku augstums H = a·D·b (kā Excel): b", "",  0.8524, NA),
  .gp("k_miza_a",     "koef_citi", "Mizas īpatsvars = a·ln(D_izc) + b: a",   "",          0.0762, NA),
  .gp("k_miza_b",     "koef_citi", "Mizas īpatsvars = a·ln(D_izc) + b: b",   "",         -0.1006, NA),
  .gp("k_h_slieksnis","koef_citi", "Augstums, no kura minimālo biezumu izsaka ar šķērslaukumu", "m", 12, 1),
  .gp("k_blv_a_lapu", "koef_citi", "Kokvedēja kravas blīvums = a·D_sort + b, lapu koki: a",  "", 0.0318, NA),
  .gp("k_blv_b_lapu", "koef_citi", "Kokvedēja kravas blīvums, lapu koki: b",                 "", 0.1682, NA),
  .gp("k_blv_a_skuj", "koef_citi", "Kokvedēja kravas blīvums, skujkoki: a",                  "", 0.0584, NA),
  .gp("k_blv_b_skuj", "koef_citi", "Kokvedēja kravas blīvums, skujkoki: b",                  "", 0.0781, NA),
  .gp("k_sort_x",     "koef_citi", "Sortimentu vidējais caurmērs D_sort = (D_izc + x)/2: x", "cm", 8, 1),
  .gp("k_dd_blivums", "koef_citi", "Dīzeļdegvielas blīvums",                 "kg/L",    0.827,  NA),
  .gp("k_dd_c",       "koef_citi", "Oglekļa saturs dīzeļdegvielā",           "kg C/kg", 0.8668, NA)
)

# -----------------------------------------------------------------------------
# 3. Normatīvās tabulas
# -----------------------------------------------------------------------------
SUGAS <- c("Apse", "Baltalksnis", "Bērzs", "Citas sugas", "Egle", "Melnalksnis", "Priede")

SUGU_GRUPA <- c("Apse" = "lapu", "Baltalksnis" = "lapu", "Bērzs" = "lapu",
                "Citas sugas" = "lapu", "Egle" = "skuju", "Melnalksnis" = "lapu",
                "Priede" = "skuju")

# Minimālais koku skaits (gab./ha; augstums < 12 m) vai šķērslaukums
# (m²/ha; augstums >= 12 m) pēc audzes vidējā augstuma (rinda = augstums, m).
MIN_BIEZUMS <- matrix(c(
   2000,  2000,  2000,  2000,  2000,  2000,  3000,  #  1 m
   1800,  1800,  1800,  1800,  1900,  1800,  2700,  #  2 m
   1600,  1600,  1600,  1600,  1900,  1600,  2500,  #  3 m
   1600,  1600,  1600,  1600,  1800,  1600,  2200,  #  4 m
   1600,  1600,  1600,  1600,  1700,  1600,  2000,  #  5 m
   1600,  1600,  1600,  1600,  1600,  1600,  2000,  #  6 m
   1500,  1500,  1600,  1600,  1600,  1500,  1900,  #  7 m
   1400,  1400,  1500,  1500,  1500,  1400,  1800,  #  8 m
   1300,  1300,  1500,  1500,  1500,  1300,  1700,  #  9 m
   1200,  1200,  1500,  1500,  1500,  1200,  1500,  # 10 m
   1100,  1100,  1300,  1300,  1400,  1100,  1400,  # 11 m
     10,    10,     8,     8,    11,    10,    13,  # 12 m
     10,    10,     9,     9,    12,    10,    14,  # 13 m
     11,    11,    10,    10,    12,    11,    14,  # 14 m
     11,    11,    10,    10,    14,    11,    16,  # 15 m
     12,    12,    11,    11,    15,    12,    17,  # 16 m
     12,    12,    11,    11,    16,    12,    18,  # 17 m
     13,    13,    12,    12,    17,    13,    19,  # 18 m
     13,    13,    12,    12,    19,    13,    19,  # 19 m
     14,    14,    13,    13,    20,    14,    20,  # 20 m
     15,    15,    14,    14,    22,    15,    21,  # 21 m
     16,    16,    14,    14,    23,    16,    21,  # 22 m
     16,    16,    16,    16,    24,    16,    21,  # 23 m
     18,    18,    16,    16,    24,    18,    21,  # 24 m
     19,    19,    17,    17,    26,    19,    22,  # 25 m
     19,    19,    17,    17,    26,    19,    22,  # 26 m
     20,    20,    17,    17,    27,    20,    22,  # 27 m
     21,    21,    18,    18,    28,    21,    22,  # 28 m
     22,    22,    18,    18,    28,    22,    22,  # 29 m
     22,    22,    19,    19,    29,    22,    22,  # 30 m
     23,    23,    19,    19,    30,    23,    23,  # 31 m
     23,    23,    20,    20,    30,    23,    23,  # 32 m
     24,    24,    20,    20,    31,    24,    23,  # 33 m
     24,    24,    21,    21,    31,    24,    23,  # 34 m
     24,    24,    21,    21,    32,    24,    23   # 35 m
), ncol = 7, byrow = TRUE, dimnames = list(as.character(1:35), SUGAS))

# Stumbra tilpuma vienādojums (I. Liepa): V = psi * H^alfa * D^(beta*lg(H) + phi)
TILPUMA_KOEF <- data.frame(
  suga = SUGAS,
  psi  = c(5.02e-05,  7.45e-05, 9.09e-05, 7.45e-05, 2.3106e-04, 7.95e-05, 1.6541e-04),
  alfa = c(0.92625,   0.81295,  0.71677,  0.81295,  0.78193,    0.77095,  0.56582),
  beta = c(0.02221,   0.06935,  0.16692,  0.06935,  0.34175,    0.13505,  0.25924),
  phi  = c(1.95538,   1.85346,  1.75701,  1.85346,  1.18811,    1.80715,  1.59689),
  stringsAsFactors = FALSE
)

# Excel failā priedei ("Pine") bija ierakstīti melnalkšņa koeficienti.
# Excel saderības režīmā izmanto tieši tos, lai rezultāti sakristu ar Excel.
TILPUMA_KOEF_EXCEL <- TILPUMA_KOEF
TILPUMA_KOEF_EXCEL[TILPUMA_KOEF_EXCEL$suga == "Priede", c("psi", "alfa", "beta", "phi")] <-
  TILPUMA_KOEF[TILPUMA_KOEF$suga == "Melnalksnis", c("psi", "alfa", "beta", "phi")]

# -----------------------------------------------------------------------------
# 4. Noklusējuma parametru saraksts aprēķina funkcijai
# -----------------------------------------------------------------------------
noklusetie_parametri <- function() {
  p <- list()
  for (i in seq_len(nrow(PARAM_MASINAS))) {
    v <- c(harv  = PARAM_MASINAS$harv[i],
           forw  = PARAM_MASINAS$forw[i],
           truck = PARAM_MASINAS$truck[i])
    v[is.na(v)] <- 0
    p[[PARAM_MASINAS$id[i]]] <- v
  }
  for (i in seq_len(nrow(PARAM_GLOBALI))) {
    p[[PARAM_GLOBALI$id[i]]] <- PARAM_GLOBALI$vertiba[i]
  }
  p$suga         <- "Bērzs"
  p$excel_rezims <- FALSE   # TRUE = atkārto Excel kļūdas (sk. Metodika)
  p$harv_man     <- FALSE   # TRUE = harvestera ražīgumu ievada manuāli
  p$forw_man     <- FALSE   # TRUE = forvardera ražīgumu ievada manuāli
  p$razig_reiz   <- c(harv = 1, forw = 1, truck = 1)  # tikai jutīguma analīzei
  p
}
