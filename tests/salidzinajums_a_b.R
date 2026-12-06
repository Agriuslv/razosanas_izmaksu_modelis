# =============================================================================
# Pārbaude: A un B modeļa salīdzinājums (€ uz m³ ar mizu)
# 1) A ar noklusējuma datiem; 2) B ar A ievaddatiem (kartet_a_uz_b);
# 3) B ar savu noklusējumu (Pesonen et al. 2026, Somija).
# Palaist no projekta mapes:
#   source("tests/salidzinajums_a_b.R", encoding = "UTF-8")
# Gaidītās vērtības aprēķinātas neatkarīgi (Python) pēc tām pašām formulām.
# =============================================================================
for (f in c("parametri.R", "aprekins.R", "b_parametri.R", "b_aprekins.R", "kartesana_a_b.R")) {
  source(file.path("R", f), encoding = "UTF-8")
}

pa <- noklusetie_parametri()            # A: labotais režīms (Excel saderības režīms izslēgts)
ra <- aprekins(pa)
pb_a <- kartet_a_uz_b(pa)
rb_a <- aprekins_b(pb_a)
rb_fi <- aprekins_b(noklusetie_parametri_b())

cat("A pret B ar A ievaddatiem:\n")
d <- salidzinat_a_b(ra, rb_a)
print(format(d, digits = 4), row.names = FALSE)

gaidits <- c(A_harv = 25.37, A_forw = 17.26, BA_harv = 25.12, BA_forw = 17.31,
             BFI_harv = 7.07, BFI_forw = 5.34)
iegut <- round(c(A_harv = ra$eur_m3[["harv"]], A_forw = ra$eur_m3[["forw"]],
                 BA_harv = rb_a$eur_m3[["harv"]], BA_forw = rb_a$eur_m3[["forw"]],
                 BFI_harv = rb_fi$eur_m3[["harv"]], BFI_forw = rb_fi$eur_m3[["forw"]]), 2)
print(rbind(iegūts = iegut, gaidīts = gaidits))

cat("\nStundas izmaksas, €/E15 h: A", round(ra$eur_e15[c("harv", "forw")], 1),
    "| B ar A datiem", round(rb_a$eur_g15, 1), "| B Somija", round(rb_fi$eur_g15, 1), "\n")
cat("Ražīgums, m³/h: A", round(ra$razigums[c("harv", "forw")], 2),
    "| B Somija", round(rb_fi$razig_ef, 2), "\n")

ok <- all(abs(iegut - gaidits) < 0.011)
cat(if (ok) "\nOK: salīdzinājums sakrīt ar gaidīto (B ar A datiem atšķiras no A ≤ 1 %).\n"
    else "\nUZMANĪBU: vērtības atšķiras no gaidītajām!\n")
