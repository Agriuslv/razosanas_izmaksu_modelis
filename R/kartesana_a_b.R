# =============================================================================
# A -> B: detalizētā modeļa ievaddatu pārnešana uz vienkāršoto modeli
# -----------------------------------------------------------------------------
# Lai salīdzinātu metodes, B modelim dod tieši A modeļa datus:
#   cena            = bāzes mašīna + viss aprīkojums
#   ekspl. ilgums   = A amortizācijas stundas / E15 stundas gadā (bāzes mašīnai)
#   vērtības kritums = tāds, lai pēc tiem pašiem gadiem paliek A atlikušās vērtības %
#   G15 h           = A E15 h;  izmantošanas pakāpe = E15 / (darba stundas + virsstundas)
#   ražīgums        = A izmantotais ražīgums (100 % krājas kopšana), tukšgaita = 0
#   netiešās izm.   = (alga + virsstundas + soc. nodoklis + atvaļinājums + piemaksa par m³)
#                     / (alga × apmaksātās stundas) − 1
#   remonts         = apkope + smērvielas + hidrauliskā eļļa uz E15 h
#   materiāli       = ķēžu eļļa + celmu apstrāde + citas ekspl. izmaksas + pameža tīrīšana uz E15 h
#   apdrošināšana   = mašīnas + personāla apdrošināšana
#   administrācija  = nodokļi + apmācība + dienas nauda + citas personāla izmaksas
#   pārvietošana    = mašīnas pārvietošana + pārbraucieni uz darbu
# Kokvedējs B modelī nav, tāpēc netiek pārnests.
# Vienīgā metodiskā atšķirība, kas paliek: kapitāla izmaksas (A — annuitāte, aprīkojumam
# savs kalpošanas laiks; B — lineārs nolietojums + procenti no vidējā kapitāla).
# =============================================================================

kartet_a_uz_b <- function(p) {
  r <- aprekins(p)
  m <- names(MASINAS_B)
  b <- noklusetie_parametri_b()

  e15  <- r$e15[m]
  paid <- (r$darba_h + r$virsst_h)[m]
  n    <- (p$amort_h / r$e15)[m]

  b$cena         <- (p$cena + p$apr1_cena + p$apr2_cena + p$apr3_cena)[m]
  b$kalp_gadi    <- n
  b$vert_kritums <- (1 - (p$atlik[m] / 100)^(1 / n)) * 100
  b$procenti     <- p$procenti[m]
  b$g15_h        <- e15
  b$izmant       <- e15 / paid * 100
  b$tuksg_h      <- setNames(c(0, 0), m)
  b$razig_kc     <- r$razigums[m]
  b$razig_kk     <- r$razigums[m]
  b$alga         <- p$alga[m]
  b$netiesas     <- ((r$algas + r$virsst_eur + r$soc_eur + r$atval_eur)[m] /
                     (p$alga[m] * paid) - 1) * 100
  b$degv_pat     <- r$degv_l_h[m]
  b$degv_tuksg   <- setNames(c(0, 0), m)
  b$remonts      <- (r$e_smer + r$e_hidr + r$e_apkope)[m] / e15
  b$materiali    <- (r$e_kedes + r$e_celmi + r$e_citas + r$e_pamezs)[m] / e15
  b$apdrosin     <- (r$e_apdr + r$apdr_p_eur)[m]
  b$admin        <- (r$e_nodokli + r$apm_eur + r$dn_eur + r$citas_p)[m]
  b$parvietos    <- (r$e_parv + r$parbr_eur)[m]
  b$kk_dala      <- 100
  b$degv_cena    <- unname(r$degv_cena_neto[["harv"]])
  b$pelna        <- p$pelna

  piezimes <- character(0)
  if (!isTRUE(r$ok)) piezimes <- c(piezimes, "A modelī izmaksas nav aprēķināmas (sk. A brīdinājumus).")
  if (abs(r$degv_cena_neto[["harv"]] - r$degv_cena_neto[["forw"]]) > 1e-9) {
    piezimes <- c(piezimes, "A modelī harvesterim un forvarderim ir dažādas degvielas cenas; B izmanto harvestera cenu.")
  }
  attr(b, "ok") <- isTRUE(r$ok)
  attr(b, "piezimes") <- piezimes
  b
}

# Salīdzinājuma tabula: A un B izmaksas, € uz m³ ar mizu (rindas = mašīnas, ja vairākas — arī "Kopā")
salidzinat_a_b <- function(ra, rb, masinas = names(MASINAS_B)) {
  a <- ra$eur_m3[masinas]
  b <- rb$eur_m3[masinas]
  nos <- unname(MASINAS_B[masinas])
  if (length(masinas) > 1) { a <- c(a, sum(a)); b <- c(b, sum(b)); nos <- c(nos, "Kopā") }
  df <- data.frame(Mašīna = nos, `A, €/m³` = unname(a), `B, €/m³` = unname(b),
                   check.names = FALSE, stringsAsFactors = FALSE)
  df$`Starpība B − A, €/m³` <- df$`B, €/m³` - df$`A, €/m³`
  df$`Starpība, %` <- 100 * df$`Starpība B − A, €/m³` / df$`A, €/m³`
  df
}
