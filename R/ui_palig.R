# =============================================================================
# Ražošanas izmaksu kalkulators — palīgfunkcijas lietotnes saskarnei
# =============================================================================

# --- Kuras mašīnas rāda lietotnē --------------------------------------------
# Aprēķins notiek visām mašīnām; nerādītajām izmanto noklusējuma vērtības.
# Lai atkal rādītu forvarderi, pievieno to šeit, piem. c(harv = "Harvesters", forw = "Forvarders").
RADIT_A <- c(harv = "Harvesters")
RADIT_B <- c(harv = "Harvesters")

# A modeļa kopējie parametri, kas attiecas tikai uz forvarderi vai kokvedēju (netiek rādīti)
GLOBALI_A_SLEPTI <- c("fw_iekr", "fw_izkr", "fw_atr_pilns", "fw_atr_tukss", "fw_att", "fw_krava",
                      "forw_razig_man", "tr_iekr", "tr_izkr", "tr_atr", "tr_att", "tr_telpa",
                      "k_blv_a_lapu", "k_blv_b_lapu", "k_blv_a_skuj", "k_blv_b_skuj", "k_sort_x")

# --- Krāsas -------------------------------------------------------------------
KRASAS   <- c(harv = "#257de0", forw = "#f47230", truck = "#00b894", kopa = "#191919")
TEKSTS   <- "#191919"
TEKSTS_2 <- "#666666"
REZGIS   <- "#e5e5e5"

# --- Skaitļu formatēšana (latviski: komats, tūkstošu atdalītājs — atstarpe) ------
fmt <- function(x, d = 2) {
  x    <- as.numeric(x)
  s    <- formatC(abs(x), format = "f", digits = d)
  dala <- strsplit(s, ".", fixed = TRUE)
  int  <- vapply(dala, function(z) z[1], "")
  int  <- gsub("(\\d)(?=(\\d{3})+$)", "\\1\u00a0", int, perl = TRUE)
  out  <- if (d > 0) {
    paste0(int, ",", vapply(dala, function(z) if (length(z) > 1) z[2] else "", ""))
  } else {
    int
  }
  out <- paste0(ifelse(!is.na(x) & x < 0, "-", ""), out)
  out[!is.finite(x)] <- "—"
  out
}

# Decimālzīmju skaits pēc lieluma
fmt_auto <- function(x) {
  x <- as.numeric(x)
  out <- ifelse(abs(x) >= 1000, fmt(x, 0),
         ifelse(abs(x) >= 1 | x == 0, fmt(x, 2), fmt(x, 4)))
  out[!is.finite(x)] <- "—"
  out
}

fmt_tabula <- function(df) {
  for (j in seq_along(df)[-1]) df[[j]] <- fmt_auto(df[[j]])
  df
}

# -----------------------------------------------------------------------------
# A modeļa ievades lauki
# -----------------------------------------------------------------------------
# Tabula: parametrs | mērvienība | vērtība katrai rādītajai mašīnai
masinu_ievades <- function(sadala, masinas = RADIT_A) {
  rows <- PARAM_MASINAS[PARAM_MASINAS$sadala == sadala, ]
  rows <- rows[rowSums(!is.na(rows[, names(masinas), drop = FALSE])) > 0, ]
  tags$table(
    class = "table table-sm ievade",
    tags$thead(tags$tr(
      tags$th("Parametrs"), tags$th("Mērvienība"),
      unname(lapply(masinas, function(x) tags$th(x, style = "width:9rem")))
    )),
    tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
      r <- rows[i, ]
      tags$tr(
        tags$td(r$nosaukums),
        tags$td(class = "mv", r$mervieniba),
        unname(lapply(names(masinas), function(m) {
          v <- r[[m]]
          if (is.na(v)) {
            tags$td(class = "text-muted text-center", "—")
          } else {
            tags$td(numericInput(paste0(r$id, "__", m), label = NULL, value = v,
                                 step = if (is.na(r$solis)) NA else r$solis, width = "100%"))
          }
        }))
      )
    }))
  )
}

# Tabula: parametrs | mērvienība | vērtība (bez forvardera un kokvedēja parametriem)
globalie_ievades <- function(sadala) {
  rows <- PARAM_GLOBALI[PARAM_GLOBALI$sadala == sadala & !PARAM_GLOBALI$id %in% GLOBALI_A_SLEPTI, ]
  tags$table(
    class = "table table-sm ievade",
    tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
      r <- rows[i, ]
      tags$tr(
        tags$td(r$nosaukums),
        tags$td(class = "mv", r$mervieniba),
        tags$td(style = "width:9rem",
                numericInput(r$id, label = NULL, value = r$vertiba,
                             min = r$min, max = r$max, step = r$solis, width = "100%"))
      )
    }))
  )
}

# Rādīto A ievades lauku saraksts (saglabāšanai, ielādei un noklusējuma atjaunošanai)
ievades_saraksts <- function(masinas = RADIT_A) {
  rm <- do.call(rbind, lapply(seq_len(nrow(PARAM_MASINAS)), function(i) {
    v  <- unlist(PARAM_MASINAS[i, names(masinas)])
    ms <- names(masinas)[!is.na(v)]
    if (length(ms) == 0) return(NULL)
    data.frame(id = paste0(PARAM_MASINAS$id[i], "__", ms),
               nosaukums = paste0(PARAM_MASINAS$nosaukums[i], ", ",
                                  PARAM_MASINAS$mervieniba[i], " — ", masinas[ms]),
               noklusejums = as.character(v[!is.na(v)]), tips = "num",
               stringsAsFactors = FALSE)
  }))
  g  <- PARAM_GLOBALI[!PARAM_GLOBALI$id %in% GLOBALI_A_SLEPTI, ]
  rg <- data.frame(id = g$id, nosaukums = paste0(g$nosaukums, ", ", g$mervieniba),
                   noklusejums = as.character(g$vertiba), tips = "num",
                   stringsAsFactors = FALSE)
  rc <- data.frame(id = c("suga", "excel_rezims", "harv_man"),
                   nosaukums = c("Valdošā koku suga", "Excel saderības režīms",
                                 "Harvestera ražīgums ievadīts manuāli"),
                   noklusejums = c("Bērzs", "FALSE", "FALSE"),
                   tips = c("teksts", "log", "log"),
                   stringsAsFactors = FALSE)
  rbind(rm, rg, rc)
}

# Ievieto vērtības ievades laukos; d = data.frame(id, vertiba)
iestatit_ievades <- function(session, d) {
  saraksts <- ievades_saraksts()
  n <- 0
  for (i in seq_len(nrow(d))) {
    id <- trimws(d$id[i])
    v  <- trimws(d$vertiba[i])
    tips <- saraksts$tips[match(id, saraksts$id)]
    if (is.na(tips)) next
    if (tips == "num") {
      x <- suppressWarnings(as.numeric(gsub(",", ".", v, fixed = TRUE)))
      if (is.na(x)) next
      updateNumericInput(session, id, value = x)
    } else if (tips == "log") {
      updateCheckboxInput(session, id, value = toupper(v) %in% c("TRUE", "1", "JĀ", "JA"))
    } else if (tips == "teksts" && v %in% SUGAS) {
      updateSelectInput(session, id, selected = v)
    } else {
      next
    }
    n <- n + 1
  }
  n
}

# CSV ar UTF-8 BOM (lai Excel pareizi atver garumzīmes), atdalītājs ";"
raksti_csv <- function(df, file, dec = ",") {
  con <- file(file, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  cat("\ufeff", file = con)
  write.table(df, con, sep = ";", dec = dec, row.names = FALSE, qmethod = "double", na = "")
}

# Galvenie rādītāji vienai mašīnai: data.frame(Rādītājs, Vērtība, Mērv.) ar formatētām vērtībām
raditaju_tabula <- function(nosaukumi, vertibas, cipari, mervienibas) {
  data.frame(`Rādītājs` = nosaukumi,
             `Vērtība` = mapply(function(v, d) fmt(v, d), vertibas, cipari),
             `Mērv.` = mervienibas,
             check.names = FALSE, stringsAsFactors = FALSE)
}

# -----------------------------------------------------------------------------
# Grafiki (base R)
# -----------------------------------------------------------------------------
# Izmaksu pozīcijas vienai mašīnai: horizontāli stabiņi, vērtība pie katra stabiņa
zimet_komponentes <- function(v, x_nosaukums = "€ / m³") {
  v  <- v[is.finite(v)]
  nm <- names(v)
  op <- par(no.readonly = TRUE)
  on.exit(par(op))
  plot.new()
  kreisa <- max(strwidth(nm, units = "inches", cex = 0.85)) + 0.25
  par(mai = c(0.75, kreisa, 0.1, 0.55), las = 1, col.axis = TEKSTS_2, fg = TEKSTS_2,
      cex.axis = 0.85, xpd = FALSE)
  y  <- rev(seq_along(v))
  xm <- max(v) * 1.15
  plot(NA, xlim = c(0, xm), ylim = c(0.4, length(v) + 0.6), axes = FALSE, xlab = "", ylab = "",
       xaxs = "i", yaxs = "i")
  iedalas <- pretty(c(0, max(v)))
  cipari  <- max(0, ceiling(-log10(diff(iedalas)[1]) - 1e-9))
  abline(v = iedalas, col = REZGIS)
  rect(0, y - 0.32, v, y + 0.32, col = KRASAS[["harv"]], border = NA)
  axis(1, at = iedalas, col = NA, col.ticks = TEKSTS_2, labels = fmt(iedalas, cipari))
  mtext(x_nosaukums, side = 1, line = 2.4, col = TEKSTS_2, cex = 0.85)
  text(0, y, nm, pos = 2, xpd = TRUE, cex = 0.85, col = TEKSTS)
  text(v, y, fmt(v, 2), pos = 4, xpd = TRUE, cex = 0.8, col = TEKSTS)
}

# Tiešās etiķetes līniju galos, izvairoties no pārklāšanās
izkliedet <- function(y, min_atst) {
  o <- order(y); ys <- y[o]
  if (length(ys) > 1) for (i in 2:length(ys)) ys[i] <- max(ys[i], ys[i - 1] + min_atst)
  out <- y; out[o] <- ys; out
}

# Jutīguma grafiks; serijas = kolonnas no jutiba() rezultāta (harv, forw, truck, kopa)
zimet_jutibu <- function(df, x_nosaukums, serijas = names(RADIT_A)) {
  nos <- c(MASINAS, kopa = "Kopā")
  y <- as.matrix(df[, serijas, drop = FALSE])
  x <- df$vertiba
  rng <- range(y, na.rm = TRUE); rng[1] <- min(0, rng[1]); rng[2] <- rng[2] * 1.08

  op <- par(mar = c(4.5, 4.5, 1.5, 8.5), las = 1, col.axis = TEKSTS_2,
            col.lab = TEKSTS_2, fg = TEKSTS_2, cex.axis = 0.9)
  on.exit(par(op))
  plot(range(x, na.rm = TRUE), rng, type = "n", axes = FALSE, xlab = x_nosaukums,
       ylab = "€ / m³ apaļo kokmateriālu", yaxs = "i")
  abline(h = pretty(rng), col = REZGIS)
  axis(1, col = NA, col.ticks = TEKSTS_2)
  axis(2, at = pretty(rng), col = NA, col.ticks = NA)
  bazes <- which(df$izmaina_proc == 0)
  if (length(bazes) == 1) {
    abline(v = x[bazes], lty = 2, col = "#999999")
    text(x[bazes], par("usr")[3] + diff(rng) * 0.04, "pašreizējā vērtība",
         pos = 4, cex = 0.8, col = TEKSTS_2)
  }
  for (s in serijas) {
    lines(x, y[, s], col = KRASAS[[s]], lwd = if (s == "kopa") 3 else 2)
    if (length(bazes) == 1) points(x[bazes], y[bazes, s], pch = 21, bg = KRASAS[[s]],
                                   col = "white", cex = 1.4, lwd = 2)
  }
  pilni <- which(stats::complete.cases(y))
  if (length(pilni) > 0) {
    pedejais <- max(pilni)
    yl <- izkliedet(y[pedejais, ], diff(rng) * 0.06)
    text(par("usr")[2], yl, paste0(nos[serijas], " ", fmt(y[pedejais, ], 2)),
         pos = 4, xpd = TRUE, col = TEKSTS, cex = 0.85)
  }
  if (length(serijas) > 1) {
    legend(x = par("usr")[1], y = par("usr")[4], yjust = 0, xpd = TRUE, horiz = TRUE,
           legend = nos[serijas], col = KRASAS[serijas], lwd = ifelse(serijas == "kopa", 3, 2),
           bty = "n", cex = 0.85, text.col = TEKSTS)
  }
}

# Mērvienība jutīguma parametram
jutibas_mervieniba <- function(def) {
  if (def$id == "razig_reiz") return("m³/E15 h")
  i <- match(def$id, PARAM_GLOBALI$id)
  if (!is.na(i)) return(PARAM_GLOBALI$mervieniba[i])
  i <- match(def$id, PARAM_MASINAS$id)
  if (!is.na(i)) return(PARAM_MASINAS$mervieniba[i])
  ""
}
