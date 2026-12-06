# =============================================================================
# Pārbaude: B. vienkāršotais modelis ar noklusējuma vērtībām (Pesonen et al. 2026)
# Palaist no projekta mapes:
#   source("tests/parbaude_modelis_b.R", encoding = "UTF-8")
# Gaidītās vērtības aprēķinātas neatkarīgi (Python) pēc tām pašām formulām.
# Ar publikāciju sakrīt: gada apjoms ~37 986 m³ un forvardera nolietojums 19,06 €/G15 h.
# =============================================================================
source("R/b_parametri.R", encoding = "UTF-8")
source("R/b_aprekins.R",  encoding = "UTF-8")

p <- noklusetie_parametri_b()
r <- aprekins_b(p)

parbaude <- data.frame(
  Rādītājs = c("Apjoms, m³/gadā", "Nolietojums, €/G15 h", "Kopā, €/G15 h", "Kopā, €/m³"),
  Harvesters_R = round(c(r$apjoms[["harv"]], r$nolietojums[["harv"]] / r$g15[["harv"]],
                         r$eur_g15[["harv"]], r$eur_m3[["harv"]]), 2),
  Harvesters_gaidits = c(37987.47, 26.02, 114.16, 7.07),
  Forvarders_R = round(c(r$apjoms[["forw"]], r$nolietojums[["forw"]] / r$g15[["forw"]],
                         r$eur_g15[["forw"]], r$eur_m3[["forw"]]), 2),
  Forvarders_gaidits = c(37986.41, 19.06, 85.65, 5.34),
  check.names = FALSE
)
print(parbaude, row.names = FALSE)
ok <- all(abs(parbaude$Harvesters_R - parbaude$Harvesters_gaidits) < 0.011) &&
      all(abs(parbaude$Forvarders_R - parbaude$Forvarders_gaidits) < 0.011)

s <- scenariji_b(p)
cat("\nScenāriju kopējās izmaksas, €/m³:", round(s$`Kopā €/m³`, 2), "\n")
cat("(gaidāms: 12.41 12.39 12.38 12.12 11.86)\n")
ok <- ok && all(abs(round(s$`Kopā €/m³`, 2) - c(12.41, 12.39, 12.38, 12.12, 11.86)) < 0.011)

cat(if (ok) "\nOK: modelis B dod gaidītās vērtības.\n" else "\nUZMANĪBU: modeļa B vērtības atšķiras!\n")
