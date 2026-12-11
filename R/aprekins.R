# =============================================================================
# Ražošanas izmaksu kalkulators — aprēķina kodols (bez Shiny)
# -----------------------------------------------------------------------------
# Galvenā funkcija: aprekins(p), kur p = noklusetie_parametri() vai lietotnes
# ievaddati. Mašīnu parametri ir nosaukti vektori c(harv, forw, truck), tāpēc
# lielākā daļa formulu tiek rēķinātas visām trim mašīnām vienlaikus.
# Formulu atbilstība Excel šūnām norādīta komentāros (lapa!šūna).
# =============================================================================

# Annuitātes (kapitāla atgūšanas) koeficients: r(1+r)^n / ((1+r)^n - 1)
annuitate <- function(r, n) {
  r <- rep_len(r, length(n))
  out <- ifelse(r == 0, 1 / n, r * (1 + r)^n / ((1 + r)^n - 1))
  out[!is.finite(n) | n <= 0] <- 0
  names(out) <- names(n)
  out
}

# Excel ROUND(x, 0) (puse uz augšu), atšķirībā no R round()
excel_round <- function(x) sign(x) * floor(abs(x) + 0.5)

# -----------------------------------------------------------------------------
# 1. Audze un cirte (Input_data)
# -----------------------------------------------------------------------------
aprekins_audze <- function(p) {
  kt <- if (isTRUE(p$excel_rezims)) TILPUMA_KOEF_EXCEL else TILPUMA_KOEF
  k  <- kt[kt$suga == p$suga, ]
  tilpums <- function(d, h, n) {                    # m³/ha (ar mizu)
    k$psi * h^k$alfa * d^(k$beta * log10(h) + k$phi) * n
  }
  bridin <- character(0)

  D <- p$D; H <- p$H; N <- p$N
  kraja   <- tilpums(D, H, N)                       # Input_data!B8
  G       <- pi * (D / 200)^2 * N                   # B9
  v_videj <- kraja / N                              # B10

  h_idx <- excel_round(H)                           # B11: HLOOKUP(..., ROUND(H)+1)
  if (h_idx < 1 || h_idx > nrow(MIN_BIEZUMS)) {
    bridin <- c(bridin, sprintf(
      "Augstums %.1f m ir ārpus minimālā biezuma tabulas (1–35 m); izmantota tuvākā rinda.", H))
    h_idx <- min(max(h_idx, 1), nrow(MIN_BIEZUMS))
  }
  minimums   <- MIN_BIEZUMS[h_idx, p$suga]          # B11
  slieksnis  <- p$k_h_slieksnis                     # B19
  pec_skaita <- H < slieksnis                       # TRUE: minimums = koku skaits

  D_izc <- D * p$k_dratio                           # B13
  H_izc <- p$k_hd_a * D_izc * p$k_hd_b              # B14 (forma kā Excel)

  biezums   <- if (pec_skaita) N else G             # B20
  parpal    <- max(0, biezums - minimums)           # B21
  atlauts   <- parpal * p$izc_dala / 100            # B22
  g1        <- pi * (D_izc / 200)^2                 # B23
  N_izc     <- if (pec_skaita) atlauts else min(N, atlauts / g1)   # B12
  V_izc     <- if (N_izc > 0) tilpums(D_izc, H_izc, N_izc) else 0  # B15
  miza      <- p$k_miza_a * log(D_izc) + p$k_miza_b                # Prime_cost!B174
  apalie_ha <- V_izc * (1 - miza)                   # B16 / Prime_cost!B177

  ierobezo <- if (parpal == 0) {
    "Audzes biezums nepārsniedz minimālo — cirte nav iespējama"
  } else if (parpal <= atlauts) {
    "Ierobežo minimālais biezums"
  } else {
    "Ierobežo pieļaujamā izcērtamā daļa"
  }
  G_izc   <- N_izc * g1                             # B26
  N_atl   <- N - N_izc                              # B29
  G_atl   <- G - G_izc                              # B30
  parbaude <- if ((if (pec_skaita) N_atl else G_atl) >= minimums - 1e-4) "OK" else "Zem minimuma"

  list(
    kraja = kraja, G = G, v_videj = v_videj, minimums = minimums,
    minimums_mv = if (pec_skaita) "gab./ha" else "m²/ha",
    slieksnis = slieksnis, D_izc = D_izc, H_izc = H_izc, N_izc = N_izc,
    V_izc = V_izc, v_izc_videj = if (N_izc > 0) V_izc / N_izc else 0,
    miza = miza, apalie_ha = apalie_ha, biezums = biezums, parpal = parpal,
    atlauts = atlauts, g1 = g1, ierobezo = ierobezo, G_izc = G_izc,
    dala_N = N_izc / N, dala_G = G_izc / G, N_atl = N_atl, G_atl = G_atl,
    parbaude = parbaude, kraja_atl = kraja - V_izc,
    bridinajumi = bridin
  )
}

# -----------------------------------------------------------------------------
# 2. Harvestera ražīgums pēc caurmēra sadalījuma (3_Calibration!A43:F75)
# -----------------------------------------------------------------------------
aprekins_harv_razigums <- function(p, D_izc, N_izc) {
  s     <- p$e15_e0[["harv"]] / 100                      # 3_Calibration!B10
  beta  <- p$k_beta0 + p$k_beta1 * D_izc                 # B47
  alfa  <- p$k_alfa0 + p$k_alfa1 * beta + p$k_alfa2 * beta^2   # B48
  D     <- p$k_klase1 + (seq_len(p$k_klases) - 1) * p$k_klase_w
  Fkum  <- 1 - exp(-((D + p$k_klase_w / 2) / beta)^alfa)  # Veibula sadalījuma funkcija
  dala  <- diff(c(0, Fkum))                             # B55:B74
  n     <- dala * N_izc                                 # C55:C74
  V     <- p$k_vol_a * D^p$k_vol_b * n                  # D55:D74
  P     <- p$k_prod_a * D^p$k_prod_b * s                # E55:E74
  t     <- ifelse(n > 0, V / P, 0)                      # F55:F74
  razig <- if (sum(t) > 0) sum(V) / sum(t) else NA_real_   # B52

  list(
    razigums = razig, alfa = alfa, beta = beta,
    klases = data.frame(
      D_klase = D, dala = dala, koki_ha = n, tilpums_ha = V,
      razigums = P, laiks_h_ha = t
    )
  )
}

# -----------------------------------------------------------------------------
# 3. Pilns aprēķins (Prime_cost + Outcome)
# -----------------------------------------------------------------------------
aprekins <- function(p) {
  m     <- names(MASINAS)
  excel <- isTRUE(p$excel_rezims)
  reiz  <- if (is.null(p$razig_reiz)) c(harv = 1, forw = 1, truck = 1) else p$razig_reiz
  nul   <- function() setNames(numeric(3), m)

  a  <- aprekins_audze(p)
  hr <- aprekins_harv_razigums(p, a$D_izc, max(a$N_izc, 0))

  # --- Ražīgums (Prime_cost!125:139) -----------------------------------------
  fw_brauk  <- p$fw_att / p$fw_atr_pilns + p$fw_att / p$fw_atr_tukss           # C134
  fw_cikls  <- (p$fw_iekr + p$fw_izkr + fw_brauk) / 60                         # C136, h
  fw_razig  <- p$fw_krava / fw_cikls                                            # C139

  grupa     <- SUGU_GRUPA[[p$suga]]                                             # D165
  blv_a     <- if (grupa == "lapu") p$k_blv_a_lapu else p$k_blv_a_skuj          # D168
  blv_b     <- if (grupa == "lapu") p$k_blv_b_lapu else p$k_blv_b_skuj          # D169
  D_sort    <- (a$D_izc + p$k_sort_x) / 2                                       # D171
  tr_blv    <- blv_a * D_sort + blv_b                                           # D167
  tr_krava  <- p$tr_telpa * tr_blv                                              # D166 = D137
  tr_brauk  <- 2 * p$tr_att / p$tr_atr * 60                                     # D134, min
  tr_cikls  <- (p$tr_iekr + p$tr_izkr + tr_brauk) / 60                          # D136, h
  tr_razig  <- tr_krava / tr_cikls                                              # D139

  razig <- c(
    harv  = if (isTRUE(p$harv_man)) p$harv_razig_man else hr$razigums,
    forw  = if (isTRUE(p$forw_man)) p$forw_razig_man else fw_razig,
    truck = tr_razig
  ) * reiz[m]

  # --- Darba laika fonds (Prime_cost!48:68) -----------------------------------
  dienas   <- p$tehn_pieej / 100 * p$darba_dienas                               # B50
  darba_h  <- dienas * p$maina_h * p$mainas                                     # B67
  virsst_h <- dienas * p$virsst_h * p$mainas                                    # B66
  dikst_h  <- ifelse(p$parv_reizes > 0 & p$parv_atrums > 0,
                     p$parv_km / p$parv_atrums + 1, 0)                          # B61
  e15      <- (darba_h + virsst_h) * p$e15_e0 / 100 - dikst_h * p$parv_reizes   # B68

  # --- Saražotais apjoms (Prime_cost!142:152) ---------------------------------
  apjoms  <- e15 * razig                                    # m³ ar mizu gadā, B149
  apalie  <- apjoms * (1 - a$miza)                          # apaļie kokm. gadā, B150
  platiba <- if (a$V_izc > 0) apjoms / a$V_izc else nul()   # ha gadā, B152

  # --- Investīcijas (Prime_cost!2:42) -----------------------------------------
  r   <- p$procenti / 100
  atl <- p$atlik / 100
  amort_gadi <- p$amort_h / e15                                                  # B6
  inv_bazes  <- annuitate(r, amort_gadi) * (p$cena - p$cena * atl)               # B11
  aprikojums <- function(cena, stundas) {
    gadi <- ifelse(cena > 0 & stundas > 0, stundas / e15, 0)                     # B17
    if (excel) {
      # Excel: procenti dalīti ar 100 otrreiz un atņemts atlikušās vērtības %, nevis €
      annuitate(r / 100, gadi) * (cena - atl)                                    # B21, B22
    } else {
      annuitate(r, gadi) * (cena - cena * atl)
    }
  }
  inv_apr1 <- aprikojums(p$apr1_cena, p$apr1_h)
  inv_apr2 <- aprikojums(p$apr2_cena, p$apr2_h)
  inv_apr3 <- aprikojums(p$apr3_cena, p$apr3_h)
  invest   <- inv_bazes + inv_apr1 + inv_apr2 + inv_apr3                         # B42

  # --- Personāls (Prime_cost!44:80) -------------------------------------------
  soc        <- p$soc_nodoklis / 100
  algas      <- darba_h * p$alga + p$piemaksa * apalie                           # B71
  virsst_eur <- virsst_h * p$alga * p$virsst_koef                                # B72
  parbr_km_g <- p$parbr_km * 2 * p$mainas * dienas                               # B69
  parbr_eur  <- parbr_km_g * p$parbr_komp                                        # B73
  soc_eur    <- soc * (algas + virsst_eur)                                       # B74
  atval_eur  <- (algas + virsst_eur) * p$atvalin / 100 * (1 + soc)               # B75
  dn_eur     <- p$dienas_nauda * p$mainas * dienas                               # B76
  apm_eur    <- p$apmaciba * p$operatori                                         # B77
  apdr_p_eur <- p$apdr_pers * p$operatori                                        # B78
  citas_p    <- p$citas_pers                                                     # B79
  personals  <- algas + virsst_eur + parbr_eur + soc_eur + atval_eur + dn_eur +
                apm_eur + apdr_p_eur + citas_p                                   # B80

  # --- Ekspluatācija (Prime_cost!81:111) --------------------------------------
  degv_cena_neto <- p$degv_cena / (1 + p$pvn / 100)                              # B82
  degv_l_h <- p$degv_pat                                                         # B88
  degv_l_h[["truck"]] <- p$tr_atr * p$degv_100km[["truck"]] / 100                # D88
  e_nodokli <- p$nodokli                                                         # B100
  e_apdr    <- p$cena * p$apdr_masina / 100                                      # B101
  e_degv    <- degv_l_h * degv_cena_neto * e15                                   # B102
  e_smer    <- p$smer_pat * p$smer_cena / 1000 * e15                             # B103
  e_kedes   <- p$kedes_ella_pat * p$kedes_ella_cena / 1000 * e15                 # B104
  e_celmi   <- p$celmu_pat * p$celmu_cena / 1000 * e15                           # B105
  e_hidr    <- p$hidr_pat * p$hidr_cena / 1000 * e15                             # B106
  e_apkope  <- p$apkope * e15                                                    # B107
  e_citas   <- p$citas_eksp * e15                                                # B108
  e_parv    <- p$parv_reizes * p$parv_km * 2 * p$parv_tarifs                     # B109
  e_pamezs  <- p$pamezs * platiba                                                # B110
  ekspl     <- e_nodokli + e_apdr + e_degv + e_smer + e_kedes + e_celmi +
               e_hidr + e_apkope + e_citas + e_parv + e_pamezs                   # B111

  # --- Kopā un vienības izmaksas (Prime_cost!112:122, Outcome!1:22) -----------
  izmaksas  <- invest + personals + ekspl                                        # B113
  pelna     <- izmaksas * p$pelna / 100
  kopa      <- izmaksas + pelna                                                  # B117

  # Izmaksu pozīcijas (summa = kopa) — galvenajam pārskatam
  komponentes <- list(
    "Kapitāls (mašīna un aprīkojums)"           = invest,
    "Darbaspēks (alga, virsstundas, nodokļi)"   = algas + virsst_eur + soc_eur + atval_eur,
    "Citas personāla izmaksas"                  = parbr_eur + dn_eur + apm_eur + apdr_p_eur + citas_p,
    "Degviela"                                  = e_degv,
    "Remonts, apkope, eļļas"                    = e_apkope + e_smer + e_hidr,
    "Ķēžu eļļa, celmu apstrāde, citas"          = e_kedes + e_celmi + e_citas,
    "Pameža tīrīšana"                           = e_pamezs,
    "Apdrošināšana, nodokļi, pārvietošana"      = e_apdr + e_nodokli + e_parv,
    "Plānotā peļņa"                             = pelna
  )
  eur_plan_h <- kopa / (darba_h + virsst_h)                                      # B119
  eur_e15    <- kopa / e15                                                       # B120
  eur_m3     <- kopa / apjoms                                                    # Outcome!B17
  eur_m3_ap  <- kopa / apalie                                                    # Outcome!B18
  eur_ha     <- eur_m3_ap * a$apalie_ha                                          # Outcome!C22

  # --- Vides rādītāji (Prime_cost!154:159) ------------------------------------
  degv_gada   <- degv_l_h * e15                                                  # B155
  treil_degv  <- p$parv_km * 2 / 100 * p$treil_degv * p$parv_reizes              # B156
  treil_degv[["truck"]] <- 0
  km_gada     <- nul(); km_gada[["truck"]] <- p$tr_atr * e15[["truck"]]          # D157
  l_m3        <- degv_gada / apjoms
  l_m3_ap     <- degv_gada / apalie
  c_m3_ap     <- p$k_dd_blivums * l_m3_ap * p$k_dd_c                             # B159
  co2_m3_ap   <- c_m3_ap * 44 / 12

  # --- Pārbaudes ---------------------------------------------------------------
  bridin <- a$bridinajumi
  if (a$N_izc <= 0) bridin <- c(bridin,
    "Pie dotajiem audzes rādītājiem cirte nav iespējama (biezums nepārsniedz minimālo). Izmaksas uz m³ nav aprēķināmas.")
  if (any(!is.finite(razig) | razig <= 0)) bridin <- c(bridin,
    "Kādas mašīnas ražīgums nav pozitīvs skaitlis — pārbaudiet ražīguma ievaddatus.")
  if (any(e15 <= 0)) bridin <- c(bridin,
    "Kādai mašīnai produktīvo stundu (E15) skaits gadā nav pozitīvs — pārbaudiet darba laika ievaddatus.")
  ok <- a$N_izc > 0 && all(is.finite(razig) & razig > 0) && all(e15 > 0)

  if (!ok) {
    eur_m3[] <- NA; eur_m3_ap[] <- NA; eur_ha[] <- NA
  }

  # --- Rezultātu tabulas -------------------------------------------------------
  tab <- function(...) {
    x <- list(...)
    df <- data.frame(Pozicija = names(x), do.call(rbind, lapply(x, function(v) unname(v[m]))),
                     stringsAsFactors = FALSE, check.names = FALSE)
    names(df) <- c("Pozīcija", MASINAS)
    rownames(df) <- NULL
    df
  }

  t_invest <- tab(
    "Amortizācijas periods, gadi"             = amort_gadi,
    "Bāzes mašīnas annuitātes koeficients"    = annuitate(r, amort_gadi),
    "Bāzes mašīna, €/gadā"                    = inv_bazes,
    "Satvērējs un griešanas galva, €/gadā"    = inv_apr1,
    "Cits aprīkojums, €/gadā"                 = inv_apr2,
    "Ķēdes, €/gadā"                           = inv_apr3,
    "Investīcijas kopā, €/gadā"               = invest
  )
  t_laiks <- tab(
    "Nostrādātās dienas gadā"                 = dienas,
    "Darba stundas gadā"                      = darba_h,
    "Virsstundas gadā"                        = virsst_h,
    "Dīkstāve vienā pārvietošanā, h"          = dikst_h,
    "Produktīvās stundas E15 gadā"            = e15
  )
  t_pers <- tab(
    "Darba samaksa (ar piemaksu par m³), €/gadā" = algas,
    "Virsstundu samaksa, €/gadā"              = virsst_eur,
    "Pārbraucieni, €/gadā"                    = parbr_eur,
    "Sociālais nodoklis, €/gadā"              = soc_eur,
    "Atvaļinājuma nauda ar nodokli, €/gadā"   = atval_eur,
    "Dienas nauda, €/gadā"                    = dn_eur,
    "Apmācība, €/gadā"                        = apm_eur,
    "Apdrošināšana, €/gadā"                   = apdr_p_eur,
    "Citas personāla izmaksas, €/gadā"        = citas_p,
    "Personāls kopā, €/gadā"                  = personals
  )
  t_ekspl <- tab(
    "Nodokļi, €/gadā"                         = e_nodokli,
    "Mašīnas apdrošināšana, €/gadā"           = e_apdr,
    "Degviela, €/gadā"                        = e_degv,
    "Smērvielas, €/gadā"                      = e_smer,
    "Ķēžu eļļa, €/gadā"                       = e_kedes,
    "Celmu apstrāde, €/gadā"                  = e_celmi,
    "Hidrauliskā eļļa, €/gadā"                = e_hidr,
    "Apkope un remonts, €/gadā"               = e_apkope,
    "Citas izmaksas, €/gadā"                  = e_citas,
    "Pārvietošana, €/gadā"                    = e_parv,
    "Pameža tīrīšana, €/gadā"                 = e_pamezs,
    "Ekspluatācija kopā, €/gadā"              = ekspl
  )
  t_kopsavilkums <- tab(
    "Investīcijas, €/gadā"                    = invest,
    "Personāls, €/gadā"                       = personals,
    "Ekspluatācija, €/gadā"                   = ekspl,
    "Plānotā peļņa, €/gadā"                   = pelna,
    "Kopā, €/gadā"                            = kopa,
    "€ / plānotā darba stunda"                = eur_plan_h,
    "€ / produktīvā stunda (E15)"             = eur_e15,
    "Ražīgums, m³ ar mizu / E15 h"            = razig,
    "Saražotais apjoms, m³ ar mizu / gadā"    = apjoms,
    "t.sk. apaļie kokmateriāli, m³ / gadā"    = apalie,
    "Apstrādātā platība, ha / gadā"           = platiba,
    "Izmaksas, € / m³ ar mizu"                = eur_m3,
    "Izmaksas, € / m³ apaļo kokmateriālu"     = eur_m3_ap,
    "Izmaksas, € / ha"                        = eur_ha
  )
  t_vide <- tab(
    "Degvielas patēriņš, L/E15 h"             = degv_l_h,
    "Degvielas patēriņš, L/gadā"              = degv_gada,
    "Treilera degviela pārvietošanai, L/gadā" = treil_degv,
    "Nobraukums, km/gadā"                     = km_gada,
    "Degviela, L / m³ ar mizu"                = l_m3,
    "Degviela, L / m³ apaļo kokmateriālu"     = l_m3_ap,
    "Oglekļa emisijas, kg C / m³ apaļo kokm." = c_m3_ap,
    "CO₂ emisijas, kg CO₂ / m³ apaļo kokm."   = co2_m3_ap
  )
  t_razig <- data.frame(
    Pozīcija = c("Forvardera brauciena laiks, min/kravu", "Forvardera cikls, min/kravu",
                 "Forvardera ražīgums pēc cikla, m³/E15 h",
                 "Sortimentu vidējais caurmērs (kokvedējam), cm", "Kravas blīvuma koeficients",
                 "Kokvedēja krava, m³", "Kokvedēja brauciena laiks, min/kravu",
                 "Kokvedēja cikls, min/kravu", "Kokvedēja ražīgums, m³/E15 h",
                 "Veibula α (forma)", "Veibula β (mērogs), cm",
                 "Harvestera ražīgums pēc modeļa, m³/E15 h"),
    Vērtība = c(fw_brauk, fw_cikls * 60, fw_razig, D_sort, tr_blv, tr_krava, tr_brauk,
                tr_cikls * 60, tr_razig, hr$alfa, hr$beta, hr$razigums),
    stringsAsFactors = FALSE, check.names = FALSE
  )

  list(
    ok = ok, bridinajumi = bridin, audze = a, harv_modelis = hr,
    razigums = razig, e15 = e15, apjoms = apjoms, apalie = apalie, platiba = platiba,
    invest = invest, personals = personals, ekspl = ekspl, pelna = pelna, kopa = kopa,
    eur_e15 = eur_e15, eur_m3 = eur_m3, eur_m3_ap = eur_m3_ap, eur_ha = eur_ha,
    kopa_eur_m3 = sum(eur_m3), kopa_eur_m3_ap = sum(eur_m3_ap), kopa_eur_ha = sum(eur_ha),
    pamezs_eur_ha = p$pamezs[["harv"]] * (1 + p$pelna / 100),
    t_kopsavilkums = t_kopsavilkums, t_invest = t_invest, t_laiks = t_laiks,
    t_pers = t_pers, t_ekspl = t_ekspl, t_vide = t_vide, t_razig = t_razig,
    komponentes = komponentes,
    # pozīcijas A -> B pārnešanai (kartet_a_uz_b)
    darba_h = darba_h, virsst_h = virsst_h, algas = algas, virsst_eur = virsst_eur,
    soc_eur = soc_eur, atval_eur = atval_eur, parbr_eur = parbr_eur, dn_eur = dn_eur,
    apm_eur = apm_eur, apdr_p_eur = apdr_p_eur, citas_p = citas_p,
    degv_l_h = degv_l_h, degv_cena_neto = degv_cena_neto, e_nodokli = e_nodokli,
    e_apdr = e_apdr, e_smer = e_smer, e_kedes = e_kedes, e_celmi = e_celmi, e_hidr = e_hidr,
    e_apkope = e_apkope, e_citas = e_citas, e_parv = e_parv, e_pamezs = e_pamezs
  )
}

# -----------------------------------------------------------------------------
# 4. Jutīguma analīze: viena parametra maiņa, viss pārējais nemainīgs
# -----------------------------------------------------------------------------
JUTIBAS_PARAMETRI <- list(
  "Audzes vidējais caurmērs"               = list(id = "D",          m = NA),
  "Augošo koku skaits"                     = list(id = "N",          m = NA),
  "Izcērtamā daļa no pārpalikuma"          = list(id = "izc_dala",   m = NA),
  "Harvestera ražīgums"                    = list(id = "razig_reiz", m = "harv"),
  "Harvestera cena"                        = list(id = "cena",       m = "harv"),
  "Degvielas patēriņš"                     = list(id = "degv_pat",   m = "harv"),
  "Degvielas cena"                         = list(id = "degv_cena",  m = "harv"),
  "Darba samaksas likme"                   = list(id = "alga",       m = "harv"),
  "Tehniskā pieejamība"                    = list(id = "tehn_pieej", m = "harv"),
  "Procentu likme"                         = list(id = "procenti",   m = "harv"),
  "Apkopes un remonta izmaksas"            = list(id = "apkope",     m = "harv"),
  "Pameža tīrīšanas izmaksas"              = list(id = "pamezs",     m = "harv"),
  "Plānotā peļņa"                          = list(id = "pelna",      m = NA)
)

jutiba <- function(p, nosaukums, izmainas_proc) {
  def <- JUTIBAS_PARAMETRI[[nosaukums]]
  rinda <- function(pr) {
    q <- p
    k <- 1 + pr / 100
    if (is.na(def$m)) {
      q[[def$id]] <- q[[def$id]] * k
      x <- q[[def$id]]
    } else if (def$m == "visas") {
      q[[def$id]] <- q[[def$id]] * k
      x <- q[[def$id]][[1]]
    } else {
      q[[def$id]][[def$m]] <- q[[def$id]][[def$m]] * k
      x <- q[[def$id]][[def$m]]
    }
    r <- aprekins(q)
    if (def$id == "razig_reiz") x <- r$razigums[[def$m]]
    data.frame(izmaina_proc = pr, vertiba = x,
               harv = r$eur_m3_ap[["harv"]], forw = r$eur_m3_ap[["forw"]],
               truck = r$eur_m3_ap[["truck"]], kopa = r$kopa_eur_m3_ap)
  }
  do.call(rbind, lapply(izmainas_proc, rinda))
}

# Izmaksu pozīciju tabula vienai mašīnai: €/gadā, €/E15 h, €/m³ ar mizu, €/m³ apaļo kokm.
t_komponentes <- function(r, m = "harv") {
  k <- vapply(r$komponentes, function(v) v[[m]], numeric(1))
  k <- c(k, "Kopā" = sum(k))
  data.frame(
    Pozīcija = names(k),
    `€/gadā` = k,
    `€/E15 h` = k / r$e15[[m]],
    `€/m³ ar mizu` = k / r$apjoms[[m]],
    `€/m³ apaļo kokm.` = k / r$apalie[[m]],
    check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL
  )
}
