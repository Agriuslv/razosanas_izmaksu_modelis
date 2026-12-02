# =============================================================================
# Pārbaude: vai R aprēķins Excel saderības režīmā sakrīt ar Excel failu
# "Prime-cost_calculator_EN_3.xlsx" (noklusējuma ievaddati, bērzs).
# Palaist no projekta mapes (razosanas_izmaksas):
#   source("tests/parbaude_pret_excel.R", encoding = "UTF-8")
# =============================================================================
source("R/parametri.R", encoding = "UTF-8")
source("R/aprekins.R",  encoding = "UTF-8")

salidzinat <- function(nosaukums, r_vert, excel_vert, rel_tol = 1e-4) {
  r_vert <- unname(r_vert)
  dif <- abs(r_vert - excel_vert) / pmax(abs(excel_vert), 1e-9)
  data.frame(Rādītājs = nosaukums,
             Mašīna = if (length(r_vert) == 3) unname(MASINAS) else "",
             R = round(r_vert, 4), Excel = round(excel_vert, 4),
             Sakrīt = dif < rel_tol, check.names = FALSE)
}

# --- 1. Excel saderības režīms: jāsakrīt ar Excel ------------------------------
p <- noklusetie_parametri()
p$excel_rezims <- TRUE
r <- aprekins(p)

rez <- rbind(
  salidzinat("Izcērtamo koku skaits, gab./ha", r$audze$N_izc, 751.352341958274),
  salidzinat("Izcērtamā krāja, m³/ha",         r$audze$V_izc, 83.3168928816986),
  salidzinat("Apaļie kokm., m³/ha",            r$audze$apalie_ha, 75.1278989190215),
  salidzinat("E15 h gadā",            r$e15,       c(2351.5, 2773.9, 1496)),
  salidzinat("Ražīgums, m³/E15 h",    r$razigums,  c(4.64723234873663, 5.15024630541872, 8.9848975609756)),
  salidzinat("Investīcijas, €/gadā",  r$invest,    c(47526.8393625243, 40319.1224955197, 15205.7997303504)),
  salidzinat("Personāls, €/gadā",     r$personals, c(118171.926349497, 135938.450362219, 59909.42068)),
  salidzinat("Ekspluatācija, €/gadā", r$ekspl,     c(98762.2138778568, 58629.5697050998, 55769.7302285714)),
  salidzinat("Kopā ar peļņu, €/gadā", r$kopa,      c(277684.028569372, 246631.49969098, 137429.198170868)),
  salidzinat("€/m³ ar mizu",          r$eur_m3,    c(25.4104017629417, 17.2635355698945, 10.2243165997785)),
  salidzinat("€/m³ apaļo kokm.",      r$eur_m3_ap, c(28.1801534746223, 19.1452731213294, 11.3387743193845)),
  salidzinat("Kopā €/m³ apaļo kokm.", r$kopa_eur_m3_ap, 58.6642009153362)
)
print(rez, row.names = FALSE)
if (all(rez$Sakrīt)) {
  cat("\nOK: visi rādītāji sakrīt ar Excel (relatīvā pielaide 1e-4).\n")
} else {
  cat("\nUZMANĪBU: daži rādītāji nesakrīt ar Excel!\n")
}

# --- 2. Labotais režīms (noklusējums lietotnē) ---------------------------------
p$excel_rezims <- FALSE
r2 <- aprekins(p)
cat(sprintf("\nLabotajā režīmā: harvestera investīcijas %.0f €/gadā, kopā %.2f €/m³ apaļo kokm.\n",
            r2$invest[["harv"]], r2$kopa_eur_m3_ap))
cat("(gaidāms ap 47 095 €/gadā un 58,62 €/m³)\n")
