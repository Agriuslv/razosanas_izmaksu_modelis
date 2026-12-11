# =============================================================================
# B. Vienkāršotais modelis — aprēķins (bez Shiny)
# -----------------------------------------------------------------------------
# Mašīnas stundas izmaksu metode (machine rate) pēc Pesonen et al. 2026, C pielikums:
#   apjoms        = G15 h × efektīvais ražīgums,
#                   efektīvais ražīgums = 1 / (daļa_kc / ražīgums_kc + daļa_kk / ražīgums_kk)
#   atlikusī vērt. = cena × (1 − vērtības kritums)^gadi
#   nolietojums   = (cena − atlikusī vērtība) / gadi
#   procenti      = likme × (cena + atlikusī vērtība) / 2   (vidējais kapitāls)
#   darbaspēks    = alga × (1 + netiešās izmaksas) × G15 / izmantošanas pakāpe
#   degviela      = (L/G15 h × G15 + L/h tukšgaitā × tukšgaitas h) × cena
#   remonts, materiāli = €/G15 h × G15;  fiksētās = €/gadā
# Rezultāts: €/gadā, €/G15 h, €/m³ katrai mašīnai un sistēmai kopā.
# =============================================================================

aprekins_b <- function(p, tuksg_samaz = 0, uz_darbu = FALSE) {
  m <- names(MASINAS_B)

  # --- Darba laiks un apjoms ----------------------------------------------------
  s_kk <- p$kk_dala / 100
  s_kc <- 1 - s_kk
  stundas_uz_m3 <- (if (s_kc > 0) s_kc / p$razig_kc else 0) +
                   (if (s_kk > 0) s_kk / p$razig_kk else 0)
  razig_ef <- 1 / stundas_uz_m3                                  # m³/G15 h

  apmaks_h <- p$g15_h / (p$izmant / 100)                          # apmaksātās stundas (paliek nemainīgas scenārijos)
  tuksg_h  <- p$tuksg_h * (1 - tuksg_samaz)                       # vienādojums (1)
  g15      <- p$g15_h + if (uz_darbu) p$tuksg_h * tuksg_samaz else 0   # vienādojums (2)
  apjoms   <- g15 * razig_ef

  # --- Kapitāla izmaksas (nemainās scenārijos) --------------------------------
  atlik      <- p$cena * (1 - p$vert_kritums / 100)^p$kalp_gadi
  nolietojums <- (p$cena - atlik) / p$kalp_gadi
  procenti   <- p$procenti / 100 * (p$cena + atlik) / 2

  # --- Personāls ----------------------------------------------------------------
  darbaspeks <- p$alga * (1 + p$netiesas / 100) * apmaks_h

  # --- Mainīgās izmaksas --------------------------------------------------------
  degv_darba  <- p$degv_pat * p$degv_cena * g15
  degv_tuksg  <- p$degv_tuksg * p$degv_cena * tuksg_h
  remonts     <- p$remonts * g15
  materiali   <- p$materiali * g15

  # --- Fiksētās izmaksas --------------------------------------------------------
  fiksetas <- p$apdrosin + p$admin + p$parvietos

  izmaksas <- nolietojums + procenti + darbaspeks + degv_darba + degv_tuksg +
              remonts + materiali + fiksetas
  pelna    <- izmaksas * p$pelna / 100
  kopa     <- izmaksas + pelna

  eur_g15 <- kopa / g15
  eur_m3  <- kopa / apjoms

  # --- Degviela un CO2 ----------------------------------------------------------
  degv_l     <- p$degv_pat * g15 + p$degv_tuksg * tuksg_h
  degv_t_l   <- p$degv_tuksg * tuksg_h
  co2_t      <- degv_l * p$co2_koef / 1000
  co2_tuksg_t <- degv_t_l * p$co2_koef / 1000

  pozicijas <- list(
    "Nolietojums"                      = nolietojums,
    "Procenti"                         = procenti,
    "Darbaspēks"                       = darbaspeks,
    "Degviela darbā"                   = degv_darba,
    "Degviela tukšgaitā"               = degv_tuksg,
    "Remonts un apkope"                = remonts,
    "Citi materiāli"                   = materiali,
    "Apdrošināšana, administrācija, pārvietošana" = fiksetas,
    "Plānotā peļņa"                    = pelna,
    "Kopā"                             = kopa
  )
  t_pozicijas <- data.frame(
    Pozīcija = names(pozicijas),
    do.call(rbind, lapply(pozicijas, function(v) {
      c(v[["harv"]] / g15[["harv"]], v[["harv"]] / apjoms[["harv"]],
        v[["forw"]] / g15[["forw"]], v[["forw"]] / apjoms[["forw"]])
    })),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  names(t_pozicijas) <- c("Pozīcija",
                          paste0(MASINAS_B[["harv"]], ", €/G15 h"), paste0(MASINAS_B[["harv"]], ", €/m³"),
                          paste0(MASINAS_B[["forw"]], ", €/G15 h"), paste0(MASINAS_B[["forw"]], ", €/m³"))
  rownames(t_pozicijas) <- NULL

  t_raditaji <- data.frame(
    Rādītājs = c("Efektīvais ražīgums, m³/G15 h", "Produktīvās stundas G15, h/gadā",
                 "Apmaksātās stundas, h/gadā", "Tukšgaitas stundas, h/gadā",
                 "Saražotais apjoms, m³/gadā", "Atlikusī vērtība perioda beigās, €",
                 "Gada izmaksas kopā, €/gadā", "Degvielas patēriņš, L/gadā",
                 "t.sk. tukšgaitā, L/gadā", "CO₂ emisijas, t/gadā", "t.sk. tukšgaitā, t CO₂/gadā"),
    harv = c(razig_ef[["harv"]], g15[["harv"]], apmaks_h[["harv"]], tuksg_h[["harv"]], apjoms[["harv"]],
             atlik[["harv"]], kopa[["harv"]], degv_l[["harv"]], degv_t_l[["harv"]], co2_t[["harv"]], co2_tuksg_t[["harv"]]),
    forw = c(razig_ef[["forw"]], g15[["forw"]], apmaks_h[["forw"]], tuksg_h[["forw"]], apjoms[["forw"]],
             atlik[["forw"]], kopa[["forw"]], degv_l[["forw"]], degv_t_l[["forw"]], co2_t[["forw"]], co2_tuksg_t[["forw"]]),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  names(t_raditaji) <- c("Rādītājs", MASINAS_B)

  bridin <- character(0)
  if (any(!is.finite(c(eur_m3, eur_g15))) || any(apjoms <= 0)) {
    bridin <- "Izmaksas nav aprēķināmas: pārbaudiet G15 stundas, ražīgumu un izmantošanas pakāpi (jābūt > 0)."
  }

  list(
    ok = length(bridin) == 0, bridinajumi = bridin,
    razig_ef = razig_ef, g15 = g15, apmaks_h = apmaks_h, tuksg_h = tuksg_h, apjoms = apjoms,
    atlik = atlik, nolietojums = nolietojums, procenti = procenti, darbaspeks = darbaspeks,
    degv_darba = degv_darba, degv_tuksg = degv_tuksg, remonts = remonts, materiali = materiali,
    fiksetas = fiksetas, pelna = pelna, kopa = kopa, eur_g15 = eur_g15, eur_m3 = eur_m3,
    kopa_eur_m3 = sum(eur_m3), degv_l = degv_l, degv_t_l = degv_t_l, co2_t = co2_t,
    co2_tuksg_t = co2_tuksg_t, t_pozicijas = t_pozicijas, t_raditaji = t_raditaji,
    komponentes = pozicijas[names(pozicijas) != "Kopā"]
  )
}

# Tukšgaitas samazināšanas scenāriji (Pesonen et al. 2026, 2. tabula un D pielikums)
# masinas: kuras mašīnas iekļaut tabulā (ieguvums un CO2 summēti pa tām)
scenariji_b <- function(p, masinas = names(MASINAS_B)) {
  bau <- aprekins_b(p)
  rindas <- lapply(seq_len(nrow(SCENARIJI_B)), function(i) {
    r <- aprekins_b(p, SCENARIJI_B$samazinajums[i], SCENARIJI_B$uz_darbu[i])
    d <- data.frame(Scenārijs = SCENARIJI_B$nosaukums[i], check.names = FALSE, stringsAsFactors = FALSE)
    for (m in masinas) {
      d[[paste(MASINAS_B[[m]], "G15 h")]]   <- r$g15[[m]]
      d[[paste(MASINAS_B[[m]], "€/G15 h")]] <- r$eur_g15[[m]]
      d[[paste(MASINAS_B[[m]], "€/m³")]]    <- r$eur_m3[[m]]
    }
    if (length(masinas) > 1) d[["Kopā €/m³"]] <- sum(r$eur_m3[masinas])
    # izmaksu ietaupījums + papildu apjoms, novērtēts ar 1. scenārija €/m³
    d[["Ieguvums pret 1., €/gadā"]] <- sum(bau$kopa[masinas]) - sum(r$kopa[masinas]) +
      sum((r$apjoms[masinas] - bau$apjoms[masinas]) * bau$eur_m3[masinas])
    d[["Tukšgaitas CO₂, t/gadā"]] <- sum(r$co2_tuksg_t[masinas])
    d
  })
  do.call(rbind, rindas)
}

# Izmaksu pozīciju tabula vienai mašīnai: €/gadā, €/G15 h, €/m³
t_komponentes_b <- function(r, m = "harv") {
  k <- vapply(r$komponentes, function(v) v[[m]], numeric(1))
  k <- c(k, "Kopā" = sum(k))
  data.frame(
    Pozīcija = names(k),
    `€/gadā` = k,
    `€/G15 h` = k / r$g15[[m]],
    `€/m³` = k / r$apjoms[[m]],
    check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL
  )
}
