# =============================================================================
# Ražošanas izmaksu kalkulators — palīgfunkcijas lietotnes saskarnei
# =============================================================================

# Krāsas (fiksēta secība; mašīnas krāsa nemainās starp grafikiem)
KRASAS      <- c(harv = "#257de0", forw = "#f47230", truck = "#00b894", kopa = "#191919")
KOMP_KRASAS <- c("#257de0", "#f47230", "#00b894", "#f2a600")  # investīcijas, personāls, ekspl., peļņa
TEKSTS      <- "#191919"
TEKSTS_2    <- "#666666"
REZGIS      <- "#e5e5e5"

# Skaitļu formatēšana (latviski: komats, tūkstošu atdalītājs — atstarpe)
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
# Ievades lauku ģeneratori
# -----------------------------------------------------------------------------
# Tabula: parametrs | mērvienība | Harvesters | Forvarders | Kokvedējs
masinu_ievades <- function(sadala) {
  rows <- PARAM_MASINAS[PARAM_MASINAS$sadala == sadala, ]
  tags$table(
    class = "table table-sm ievade",
    tags$thead(tags$tr(
      tags$th("Parametrs", style = "width:46%"), tags$th("Mērvienība"),
      unname(lapply(MASINAS, function(x) tags$th(x, style = "width:14%")))
    )),
    tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
      r <- rows[i, ]
      tags$tr(
        tags$td(r$nosaukums),
        tags$td(class = "mv", r$mervieniba),
        unname(lapply(names(MASINAS), function(m) {
          v <- r[[m]]
          if (is.na(v)) {
            tags$td(class = "text-muted text-center", "—")
          } else {
            tags$td(numericInput(paste0(r$id, "__", m), label = NULL, value = v,
                                 step = if (is.na(r$solis)) NA else r$solis,
                                 width = "100%"))
          }
        }))
      )
    }))
  )
}

# Tabula: parametrs | mērvienība | vērtība
globalie_ievades <- function(sadala) {
  rows <- PARAM_GLOBALI[PARAM_GLOBALI$sadala == sadala, ]
  tags$table(
    class = "table table-sm ievade",
    tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
      r <- rows[i, ]
      tags$tr(
        tags$td(r$nosaukums, style = "width:58%"),
        tags$td(class = "mv", r$mervieniba),
        tags$td(numericInput(r$id, label = NULL, value = r$vertiba,
                             min = r$min, max = r$max, step = r$solis, width = "100%"))
      )
    }))
  )
}

# Visu ievades lauku saraksts (saglabāšanai, ielādei un noklusējuma atjaunošanai)
ievades_saraksts <- function() {
  rm <- do.call(rbind, lapply(seq_len(nrow(PARAM_MASINAS)), function(i) {
    v  <- unlist(PARAM_MASINAS[i, names(MASINAS)])
    ms <- names(MASINAS)[!is.na(v)]
    if (length(ms) == 0) return(NULL)
    data.frame(id = paste0(PARAM_MASINAS$id[i], "__", ms),
               nosaukums = paste0(PARAM_MASINAS$nosaukums[i], ", ",
                                  PARAM_MASINAS$mervieniba[i], " — ", MASINAS[ms]),
               noklusejums = as.character(v[ms]), tips = "num",
               stringsAsFactors = FALSE)
  }))
  rg <- data.frame(id = PARAM_GLOBALI$id,
                   nosaukums = paste0(PARAM_GLOBALI$nosaukums, ", ", PARAM_GLOBALI$mervieniba),
                   noklusejums = as.character(PARAM_GLOBALI$vertiba), tips = "num",
                   stringsAsFactors = FALSE)
  rc <- data.frame(id = c("suga", "excel_rezims", "harv_man", "forw_man"),
                   nosaukums = c("Valdošā koku suga", "Excel saderības režīms",
                                 "Harvestera ražīgums ievadīts manuāli",
                                 "Forvardera ražīgums ievadīts manuāli"),
                   noklusejums = c("Bērzs", "FALSE", "FALSE", "FALSE"),
                   tips = c("teksts", "log", "log", "log"),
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
  cat("﻿", file = con)
  write.table(df, con, sep = ";", dec = dec, row.names = FALSE, qmethod = "double", na = "")
}

# -----------------------------------------------------------------------------
# Grafiki (base R)
# -----------------------------------------------------------------------------
zimet_struktura <- function(r) {
  m   <- names(MASINAS)
  mat <- rbind("Investīcijas" = r$invest[m], "Personāls" = r$personals[m],
               "Ekspluatācija" = r$ekspl[m], "Plānotā peļņa" = r$pelna[m])
  mat <- sweep(mat, 2, r$apalie[m], "/")
  colnames(mat) <- MASINAS[m]
  kopa <- colSums(mat)
  ymax <- max(kopa) * 1.30

  op <- par(mar = c(2.5, 4.5, 0.5, 0.5), las = 1, col.axis = TEKSTS_2,
            col.lab = TEKSTS_2, fg = TEKSTS_2, cex.axis = 0.9)
  on.exit(par(op))
  plot.new()
  bp <- barplot(mat, plot = FALSE, space = 0.7)
  plot.window(xlim = c(min(bp) - 0.8, max(bp) + 0.8), ylim = c(0, ymax), xaxs = "i", yaxs = "i")
  abline(h = pretty(c(0, max(kopa))), col = REZGIS, lwd = 1)
  op2 <- par(lwd = 2)
  barplot(mat, col = KOMP_KRASAS, border = "white", space = 0.7, axes = FALSE,
          add = TRUE, names.arg = colnames(mat), col.axis = TEKSTS)
  par(op2)
  axis(2, at = pretty(c(0, max(kopa))), col = NA, col.ticks = NA)
  mtext("€ / m³ apaļo kokmateriālu", side = 2, line = 3.2, las = 0, col = TEKSTS_2, cex = 0.9)
  text(bp, kopa, fmt(kopa, 2), pos = 3, col = TEKSTS, font = 2)
  legend("top", legend = rownames(mat), fill = KOMP_KRASAS, border = "white",
         bty = "n", horiz = TRUE, cex = 0.85, text.col = TEKSTS, x.intersp = 0.5)
}

# Tiešās etiķetes līniju galos, izvairoties no pārklāšanās
izkliedet <- function(y, min_atst) {
  o <- order(y); ys <- y[o]
  if (length(ys) > 1) for (i in 2:length(ys)) ys[i] <- max(ys[i], ys[i - 1] + min_atst)
  out <- y; out[o] <- ys; out
}

zimet_jutibu <- function(df, x_nosaukums) {
  serijas <- c("harv", "forw", "truck", "kopa")
  nos     <- c(MASINAS, kopa = "Kopā")
  y <- as.matrix(df[, serijas])
  x <- df$vertiba
  rng <- range(y, na.rm = TRUE); rng[1] <- min(0, rng[1]); rng[2] <- rng[2] * 1.08

  op <- par(mar = c(4.5, 4.5, 2.5, 8.5), las = 1, col.axis = TEKSTS_2,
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
  # tiešās etiķetes pie pēdējā aprēķināmā punkta
  pedejais <- max(which(stats::complete.cases(y)))
  if (is.finite(pedejais)) {
    yl <- izkliedet(y[pedejais, ], diff(rng) * 0.06)
    text(par("usr")[2], yl, paste0(nos[serijas], " ", fmt(y[pedejais, ], 2)),
         pos = 4, xpd = TRUE, col = TEKSTS, cex = 0.85)
  }
  legend(x = par("usr")[1], y = par("usr")[4], yjust = 0, xpd = TRUE, horiz = TRUE,
         legend = nos[serijas], col = KRASAS[serijas], lwd = c(2, 2, 2, 3),
         bty = "n", cex = 0.85, text.col = TEKSTS)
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
