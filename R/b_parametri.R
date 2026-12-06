# =============================================================================
# B. Vienkāršotais modelis — ievades parametri
# -----------------------------------------------------------------------------
# Mašīnas stundas izmaksu modelis (harvesters + forvarders) pēc
# Pesonen J. et al. 2026. Reducing the idle times of forest machines: A scenario
# analysis with machine big data in Finland. Journal of Cleaner Production 577,
# 149500. https://doi.org/10.1016/j.jclepro.2026.149500 (C un D pielikums).
#
# Noklusējuma vērtības ir publikācijas C pielikuma vērtības (Somija, bez PVN).
# Tās ir PIEMĒRS, kas jāaizstāj ar saviem (Latvijas) datiem.
# "Citi materiāli" = publikācijas AdBlue, ķēžu eļļas, ķēžu, sliežu un celmu
# apstrādes izmaksu summa uz G15 h (aprēķināta no C pielikuma patēriņa × cena).
# Pārbraucienu un pārvietošanas attālumi publikācijā nav doti, tāpēc 0.
# =============================================================================

MASINAS_B <- c(harv = "Harvesters", forw = "Forvarders")

.bp <- function(id, sadala, nosaukums, mervieniba, harv, forw, solis = NA) {
  data.frame(id = id, sadala = sadala, nosaukums = nosaukums, mervieniba = mervieniba,
             harv = harv, forw = forw, solis = solis, stringsAsFactors = FALSE)
}

PARAM_B <- rbind(
  # --- Investīcijas -----------------------------------------------------------
  .bp("cena",         "invest", "Iegādes cena ar aprīkojumu (bez PVN)", "€",          550000, 420000, 5000),
  .bp("kalp_gadi",    "invest", "Ekspluatācijas ilgums",                 "gadi",          5.0,    5.5,  0.5),
  .bp("vert_kritums", "invest", "Ikgadējais vērtības kritums",           "%",              15,     15,    1),
  .bp("procenti",     "invest", "Procentu likme",                        "%",             3.9,    3.9,  0.1),
  # --- Darba laiks un ražīgums ------------------------------------------------
  .bp("g15_h",        "laiks",  "Produktīvās stundas (G15) gadā",        "h",            2352,   2368,   50),
  .bp("izmant",       "laiks",  "Izmantošanas pakāpe (G15 / apmaksātās stundas)", "%",     82,     85,    1),
  .bp("tuksg_h",      "laiks",  "Tukšgaitas stundas gadā",               "h",             329,    265,   10),
  .bp("razig_kc",     "laiks",  "Ražīgums kailcirtē",                    "m³/G15 h",     22.9,   19.3,  0.1),
  .bp("razig_kk",     "laiks",  "Ražīgums krājas kopšanas cirtē",        "m³/G15 h",     11.2,   12.8,  0.1),
  # --- Personāls --------------------------------------------------------------
  .bp("alga",         "pers",   "Operatora darba samaksa",               "€/h",          18.0,   16.8,  0.5),
  .bp("netiesas",     "pers",   "Netiešās darbaspēka izmaksas (nodokļi, atvaļinājumi u.c.)", "%", 60, 60, 1),
  # --- Mainīgās izmaksas ------------------------------------------------------
  .bp("degv_pat",     "mainig", "Degvielas patēriņš darbā",              "L/G15 h",      16.5,   12.9,  0.1),
  .bp("degv_tuksg",   "mainig", "Degvielas patēriņš tukšgaitā",          "L/h",          4.28,   3.38,  0.01),
  .bp("remonts",      "mainig", "Remonts un apkope (ar smērvielām un hidraulisko eļļu)", "€/G15 h", 14.0, 10.0, 0.5),
  .bp("materiali",    "mainig", "Citi materiāli (AdBlue, ķēdes, sliedes, ķēžu eļļa, celmu apstrāde)", "€/G15 h", 5.81, 0.47, 0.01),
  # --- Fiksētās izmaksas ------------------------------------------------------
  .bp("apdrosin",     "fiks",   "Apdrošināšana",                         "€/gadā",       3600,   2400,  100),
  .bp("admin",        "fiks",   "Administrācija, vadība, telpas, IT",    "€/gadā",      18000,  12000,  500),
  .bp("parvietos",    "fiks",   "Pārbraucieni un mašīnas pārvietošana",  "€/gadā",          0,      0,  500)
)

.bg <- function(id, nosaukums, mervieniba, vertiba, solis = NA, min = NA, max = NA) {
  data.frame(id = id, nosaukums = nosaukums, mervieniba = mervieniba, vertiba = vertiba,
             solis = solis, min = min, max = max, stringsAsFactors = FALSE)
}

PARAM_B_GLOBALI <- rbind(
  .bg("kk_dala",   "Krājas kopšanas ciršu daļa kopējā apjomā", "%",    40,  5,    0, 100),
  .bg("degv_cena", "Degvielas cena (bez PVN)",                 "€/L",  1.02, 0.01, 0, NA),
  .bg("pelna",     "Plānotā peļņa",                            "%",    0,   0.5,  0, NA),
  .bg("co2_koef",  "CO₂ emisijas koeficients dīzeļdegvielai",  "kg CO₂/L", 2.44, 0.01, 0, NA)
)

SCENARIJI_B <- data.frame(
  nosaukums = c("1. Pašreizējais stāvoklis", "2. Tukšgaita −25 %", "3. Tukšgaita −50 %",
                "4. Tukšgaita −25 % → darbā", "5. Tukšgaita −50 % → darbā"),
  samazinajums = c(0, 0.25, 0.50, 0.25, 0.50),
  uz_darbu     = c(FALSE, FALSE, FALSE, TRUE, TRUE),
  stringsAsFactors = FALSE
)

noklusetie_parametri_b <- function() {
  p <- list()
  for (i in seq_len(nrow(PARAM_B))) {
    p[[PARAM_B$id[i]]] <- c(harv = PARAM_B$harv[i], forw = PARAM_B$forw[i])
  }
  for (i in seq_len(nrow(PARAM_B_GLOBALI))) {
    p[[PARAM_B_GLOBALI$id[i]]] <- PARAM_B_GLOBALI$vertiba[i]
  }
  p
}
