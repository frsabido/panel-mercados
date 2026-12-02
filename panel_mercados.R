# =============================================================================
#  PANEL DE MERCADOS  ·  versión HTML de app.R
# -----------------------------------------------------------------------------
#  Descarga los datos de Yahoo Finance y genera panel_mercados.html, un único
#  fichero que se abre en cualquier navegador (no necesita Shiny ni servidor):
#    1. La jornada en orden horario: Asia -> Europa -> EE. UU.
#    2. Índices, divisas y materias primas/tipos: último dato, variación a
#       1, 5 y 20 sesiones y minigráfico de seis meses, con banderitas.
#    3. Estacionalidad del DAX y del IBEX: meses, días de la semana, mapa de calor y
#       semanas de vencimiento de futuros.
#    4. Modelo: banda prevista de máximo y mínimo para la próxima sesión del
#       DAX y del IBEX (el modelo evaluado en mercados_var_evaluacion.R).
#  Cambios respecto a app.R: sin credenciales en el código (se quita el login
#  de IG, que además no se usaba), rendimientos en %, el VAR de dirección se
#  sustituye por el modelo de rango (la dirección no se puede predecir) y se
#  quitan los niveles de Gann/Fibonacci (sin respaldo empírico).
#  Uso: source("panel_mercados.R") desde esta carpeta. Paquetes: httr, jsonlite.
# =============================================================================

DIR_TRABAJO <- getwd()
DESCARGAR   <- TRUE
DIR_CACHE   <- "panel_cache"
INFORME     <- Sys.getenv("PANEL_SALIDA", "panel_mercados.html")   # GitHub Actions lo cambia a public/index.html
DESDE       <- as.Date("2005-01-01")

# id | nombre | ticker | grupo | bandera(s) | decimales | hora de cierre aprox. (Madrid) para la jornada
ACT <- read.table(header = TRUE, sep = "|", stringsAsFactors = FALSE, quote = "", text = "
id|nombre|ticker|grupo|bandera|dec|cierre
nikkei|Nikkei 225|^N225|ind|jp|0|07:00
asx|ASX 200|^AXJO|ind|au|0|07:00
hsi|Hang Seng|^HSI|ind|hk|0|09:00
dax|DAX|^GDAXI|ind|de|0|17:30
ibex|IBEX 35|^IBEX|ind|es|0|17:35
sp|S&P 500 (futuro)|ES=F|ind|us|0|22:00
nasdaq|NASDAQ 100 (futuro)|NQ=F|ind|us|0|22:00
eurusd|EUR/USD|EURUSD=X|div|eu,us|4|
gbpusd|GBP/USD|GBPUSD=X|div|gb,us|4|
audusd|AUD/USD|AUDUSD=X|div|au,us|4|
usdjpy|USD/JPY|JPY=X|div|us,jp|2|
eurchf|EUR/CHF|EURCHF=X|div|eu,ch|4|
eurcad|EUR/CAD|EURCAD=X|div|eu,ca|4|
btc|Bitcoin|BTC-USD|div|btc|0|
oro|Oro|GC=F|mat|oro|0|
crudo|Petróleo WTI|CL=F|mat|crudo|2|
bono10|Bono EE. UU. 10 años|^TNX|mat|bono|2|
vix|VIX|^VIX|mat|vix|2|
")

setwd(DIR_TRABAJO); dir.create(DIR_CACHE, showWarnings = FALSE)
suppressPackageStartupMessages({ library(httr); library(jsonlite) })
set_config(config(http_version = 2, connecttimeout = 60))
`%||%` <- function(a, b) if (is.null(a)) b else a

# ── 1. DATOS ─────────────────────────────────────────────────────────────────
de_yahoo <- function(tk) {
  url <- sprintf("https://query1.finance.yahoo.com/v8/finance/chart/%s?period1=%d&period2=%d&interval=1d",
                 URLencode(tk, reserved = TRUE), as.integer(as.POSIXct(DESDE, tz = "UTC")), as.integer(Sys.time()))
  r <- NULL
  for (i in 1:4) {
    r <- tryCatch(GET(url, timeout(90), add_headers(`User-Agent` = "Mozilla/5.0 (Windows NT 10.0; Win64; x64)")), error = function(e) NULL)
    if (!is.null(r) && status_code(r) == 200) break
    r <- NULL; Sys.sleep(4 * i)
  }
  if (is.null(r)) return(NULL)
  res <- tryCatch(fromJSON(content(r, as = "text", encoding = "UTF-8"))$chart$result, error = function(e) NULL)
  if (is.null(res) || !length(res$timestamp)) return(NULL)
  tz <- res$meta$exchangeTimezoneName[1] %||% "UTC"; q <- res$indicators$quote[[1]]
  d <- data.frame(fecha = as.Date(as.POSIXct(res$timestamp[[1]], origin = "1970-01-01", tz = tz), tz = tz),
                  o = as.numeric(q$open[[1]]), h = as.numeric(q$high[[1]]), l = as.numeric(q$low[[1]]), c = as.numeric(q$close[[1]]))
  d <- d[!is.na(d$c) & d$c > 0, ]
  d[!duplicated(d$fecha, fromLast = TRUE), ]
}
if (DESCARGAR) for (i in seq_len(nrow(ACT))) {
  d <- de_yahoo(ACT$ticker[i])
  if (!is.null(d)) { saveRDS(d, file.path(DIR_CACHE, paste0(ACT$id[i], ".rds"))); message(sprintf("%-22s hasta %s", ACT$nombre[i], max(d$fecha))) }
  else message(sprintf("%-22s sin datos (se usa la caché si existe)", ACT$nombre[i]))
  Sys.sleep(0.8)
}
S <- lapply(setNames(ACT$id, ACT$id), function(id) { f <- file.path(DIR_CACHE, paste0(id, ".rds")); if (file.exists(f)) readRDS(f) })
ACT <- ACT[!sapply(S[ACT$id], is.null), ]
if (!nrow(ACT)) stop("No hay datos: revisa la conexión.")

# Sesión de hoy aún abierta en Europa: Yahoo da una barra parcial; para el modelo y la
# estacionalidad se usan solo sesiones cerradas.
ahora <- as.POSIXlt(Sys.time(), tz = "Europe/Madrid")
hoy <- as.Date(format(ahora, "%Y-%m-%d"))
cerrada <- function(d, hora) if (nrow(d) && max(d$fecha) == hoy && format(ahora, "%H:%M") < hora) d[-nrow(d), ] else d

# ── 2. FORMATO Y PIEZAS GRÁFICAS ────────────────────────────────────────────
num <- function(x, d = 2) ifelse(is.na(x), "–", formatC(x, format = "f", digits = d, decimal.mark = ",", big.mark = "."))
pct <- function(x, d = 2) ifelse(is.na(x), "–", paste0(ifelse(x > 0, "+", ifelse(x < 0, "−", "")), num(abs(x), d), " %"))
cls <- function(x) ifelse(is.na(x) | x == 0, "nt", ifelse(x > 0, "up", "dn"))
esc <- function(x) { x <- gsub("&", "&amp;", x); x <- gsub("<", "&lt;", x); gsub(">", "&gt;", x) }

FLAG <- list(
  de = '<rect width="30" height="20" fill="#000"/><rect y="6.67" width="30" height="6.67" fill="#DD0000"/><rect y="13.33" width="30" height="6.67" fill="#FFCE00"/>',
  es = '<rect width="30" height="20" fill="#AA151B"/><rect y="5" width="30" height="10" fill="#F1BF00"/>',
  jp = '<rect width="30" height="20" fill="#fff"/><circle cx="15" cy="10" r="6" fill="#BC002D"/>',
  us = paste0('<rect width="30" height="20" fill="#fff"/>', paste0('<rect y="', seq(0, 18, by = 20 / 6.5), '" width="30" height="1.54" fill="#B22234"/>', collapse = ""), '<rect width="13" height="10.8" fill="#3C3B6E"/>'),
  eu = paste0('<rect width="30" height="20" fill="#003399"/>', paste0('<circle cx="', round(15 + 6 * cos(seq(0, 2 * pi, length.out = 13)[-13]), 2), '" cy="', round(10 + 6 * sin(seq(0, 2 * pi, length.out = 13)[-13]), 2), '" r="0.9" fill="#FFCC00"/>', collapse = "")),
  gb = '<rect width="30" height="20" fill="#012169"/><path d="M0,0L30,20M30,0L0,20" stroke="#fff" stroke-width="4"/><path d="M0,0L30,20M30,0L0,20" stroke="#C8102E" stroke-width="1.6"/><path d="M15,0V20M0,10H30" stroke="#fff" stroke-width="6"/><path d="M15,0V20M0,10H30" stroke="#C8102E" stroke-width="3.4"/>',
  ch = '<rect width="30" height="20" fill="#DA291C"/><path d="M15,4V16M9,10H21" stroke="#fff" stroke-width="3.2"/>',
  ca = '<rect width="30" height="20" fill="#fff"/><rect width="7.5" height="20" fill="#D52B1E"/><rect x="22.5" width="7.5" height="20" fill="#D52B1E"/><path d="M15,5L17,9.5L15.8,9.3L16.5,13L15,12.2L13.5,13L14.2,9.3L13,9.5Z" fill="#D52B1E"/>',
  au = '<rect width="30" height="20" fill="#012169"/><path d="M0,0L13,8.5M13,0L0,8.5" stroke="#fff" stroke-width="1.6"/><path d="M6.5,0V8.5M0,4.25H13" stroke="#fff" stroke-width="2.4"/><path d="M6.5,0V8.5M0,4.25H13" stroke="#C8102E" stroke-width="1.2"/><circle cx="7" cy="14.5" r="1.8" fill="#fff"/><circle cx="22" cy="5" r="1" fill="#fff"/><circle cx="25" cy="10" r="1" fill="#fff"/><circle cx="22" cy="16" r="1" fill="#fff"/><circle cx="19" cy="9" r="1" fill="#fff"/>',
  hk = paste0('<rect width="30" height="20" fill="#DE2910"/>', paste0('<ellipse cx="15" cy="7" rx="1.6" ry="3" fill="#fff" transform="rotate(', seq(0, 288, by = 72), ' 15 10)"/>', collapse = "")),
  btc = '<rect width="30" height="20" rx="3" fill="#F7931A"/><text x="15" y="15" font-size="13" font-weight="800" text-anchor="middle" fill="#fff" font-family="Arial">₿</text>',
  oro = '<rect width="30" height="20" rx="3" fill="#2b2b2b"/><path d="M6,15L10,6H20L24,15Z" fill="#E6B422"/><path d="M10,6H20L18.5,9H11.5Z" fill="#F6D365"/>',
  crudo = '<rect width="30" height="20" rx="3" fill="#2b2b2b"/><path d="M15,3C15,3 9,10.5 9,13.5A6,6 0 0 0 21,13.5C21,10.5 15,3 15,3Z" fill="#111" stroke="#666" stroke-width=".8"/>',
  bono = '<rect width="30" height="20" rx="3" fill="#3C3B6E"/><text x="15" y="14" font-size="9" font-weight="800" text-anchor="middle" fill="#fff" font-family="Arial">10A</text>',
  vix = '<rect width="30" height="20" rx="3" fill="#6b2d8c"/><path d="M3,14L8,11L11,15L15,5L19,12L22,9L27,13" fill="none" stroke="#fff" stroke-width="1.6"/>')
bandera <- function(cods) paste0(sapply(strsplit(cods, ",")[[1]], function(k)
  paste0('<svg class="flag" viewBox="0 0 30 20" aria-hidden="true">', FLAG[[k]], '</svg>')), collapse = "")

spark <- function(v, W = 160, H = 38) {
  v <- v[!is.na(v)]; if (length(v) < 3) return("")
  r <- range(v); if (diff(r) == 0) r <- r + c(-1, 1)
  x <- seq(0, W, length.out = length(v)); y <- 3 + (r[2] - v) / diff(r) * (H - 6)
  col <- if (tail(v, 1) >= v[1]) "var(--up)" else "var(--dn)"
  paste0('<svg class="spk" viewBox="0 0 ', W, ' ', H, '" preserveAspectRatio="none" aria-hidden="true"><polyline points="',
         paste(round(x, 1), round(y, 1), sep = ",", collapse = " "), '" fill="none" stroke="', col, '" stroke-width="1.6" vector-effect="non-scaling-stroke"/></svg>')
}

# ── 3. TARJETAS ─────────────────────────────────────────────────────────────
resumen <- function(id) {
  d <- S[[id]]; n <- nrow(d); c <- d$c
  v <- function(k) if (n > k) 100 * (c[n] / c[n - k] - 1) else NA
  list(fecha = d$fecha[n], ult = c[n], v1 = v(1), v5 = v(5), v20 = v(20), sp = tail(c, 126))
}
RS <- lapply(setNames(ACT$id, ACT$id), resumen)
tarjeta <- function(i) {
  a <- ACT[i, ]; r <- RS[[a$id]]
  paste0('<article class="card"><header>', bandera(a$bandera), '<h3>', esc(a$nombre), '</h3></header>',
         '<div class="val">', num(r$ult, a$dec), '</div><div class="dt">', format(r$fecha, "%d/%m/%Y"), '</div>',
         spark(r$sp), '<dl><div><dt>1 sesión</dt><dd class="', cls(r$v1), '">', pct(r$v1), '</dd></div>',
         '<div><dt>5</dt><dd class="', cls(r$v5), '">', pct(r$v5, 1), '</dd></div><div><dt>20</dt><dd class="', cls(r$v20), '">', pct(r$v20, 1), '</dd></div></dl></article>')
}
grupo <- function(g) paste(sapply(which(ACT$grupo == g), tarjeta), collapse = "")

# La jornada en orden horario (índices)
jornada <- {
  ix <- ACT[ACT$grupo == "ind", ]; ix <- ix[order(ix$cierre), ]
  mx <- max(1, max(abs(sapply(ix$id, function(k) RS[[k]]$v1)), na.rm = TRUE))
  paste0('<div class="day">', paste(sapply(seq_len(nrow(ix)), function(j) {
    r <- RS[[ix$id[j]]]; h <- 100 * min(1, abs(r$v1 %||% 0) / mx)
    paste0('<div class="slot"><div class="bwrap"><div class="b ', cls(r$v1), '" style="height:', round(h / 2, 1), '%;', if (isTRUE(r$v1 >= 0)) 'bottom:50%' else 'top:50%', '"></div></div>',
           '<b class="', cls(r$v1), '">', pct(r$v1), '</b>', bandera(ix$bandera[j]), '<span>', esc(sub(" \\(futuro\\)", "", ix$nombre[j])), '</span><small>cierre ', ix$cierre[j], '</small></div>')
  }), collapse = ""), '</div>')
}

# ── 4. ESTACIONALIDAD DEL DAX ───────────────────────────────────────────────
estacionalidad <- function(id, hora, anc) {
  if (is.null(S[[id]])) return(NULL); nm <- ACT$nombre[ACT$id == id]; fl <- ACT$bandera[ACT$id == id]
  d <- cerrada(S[[id]], hora); d$r <- c(NA, 100 * diff(log(d$c))); d <- d[-1, ]
  d$mes <- as.integer(format(d$fecha, "%m")); d$anio <- as.integer(format(d$fecha, "%Y"))
  d$ds <- as.integer(format(d$fecha, "%u"))                     # 1 = lunes
  fm <- d[c(diff(d$mes) != 0, TRUE), ]                          # cierres de fin de mes
  fm$rm <- c(NA, 100 * diff(log(fm$c))); fm <- fm[-1, ]
  if (format(max(d$fecha), "%Y-%m") == format(hoy, "%Y-%m")) fm <- fm[-nrow(fm), ]   # mes en curso, incompleto
  MESES <- c("Ene", "Feb", "Mar", "Abr", "May", "Jun", "Jul", "Ago", "Sep", "Oct", "Nov", "Dic")
  m_media <- tapply(fm$rm, fm$mes, mean); m_pos <- tapply(fm$rm > 0, fm$mes, mean); m_n <- tapply(fm$rm, fm$mes, length)
  d_media <- tapply(d$r, d$ds, mean)[as.character(1:5)]
  heat <- tapply(d$r, list(d$ds, d$mes), median)[as.character(1:5), as.character(1:12)]
  # Vencimientos trimestrales: tercer viernes de mar/jun/sep/dic (o la sesión anterior si fue festivo)
  venc <- do.call(rbind, lapply(unique(d$anio), function(y) do.call(rbind, lapply(c(3, 6, 9, 12), function(m) {
    dias <- seq(as.Date(sprintf("%d-%02d-01", y, m)), by = "day", length.out = 21); v <- dias[format(dias, "%u") == "5"][3]
    k <- max(which(d$fecha <= v)); if (!length(k) || k < 11 || k + 10 > nrow(d)) return(NULL)
    s5 <- function(a, b) sum(d$r[a:b])
    data.frame(mes = m, previa = s5(k - 9, k - 5), venc = s5(k - 4, k), post = s5(k + 1, k + 5), post2 = s5(k + 6, k + 10)) }))))
  barras_v <- function(vals, etq, marca = NULL, W = 560, H = 210, fmt = function(x) num(x, 2)) {
    n <- length(vals); r <- max(abs(vals), na.rm = TRUE) * 1.15; ml <- 8; mb <- 24; mt <- 18
    y0 <- mt + (H - mt - mb) / 2; sc <- (H - mt - mb) / 2 / r; bw <- (W - 2 * ml) / n
    paste0('<svg viewBox="0 0 ', W, ' ', H, '" role="img"><line x1="', ml, '" x2="', W - ml, '" y1="', y0, '" y2="', y0, '" class="ax0"/>',
      paste0('<rect x="', ml + (seq_len(n) - 1) * bw + bw * 0.18, '" width="', bw * 0.64, '" y="', ifelse(vals >= 0, y0 - vals * sc, y0), '" height="', pmax(1, abs(vals) * sc),
             '" class="', ifelse(vals >= 0, "bu", "bd"), ifelse(seq_len(n) %in% marca, " cur", ""), '"><title>', etq, ': ', fmt(vals), '</title></rect>',
             '<text x="', ml + (seq_len(n) - 0.5) * bw, '" y="', H - 6, '" class="tx', ifelse(seq_len(n) %in% marca, " b", ""), '" text-anchor="middle">', etq, '</text>',
             '<text x="', ml + (seq_len(n) - 0.5) * bw, '" y="', ifelse(vals >= 0, y0 - vals * sc - 4, y0 + abs(vals) * sc + 12), '" class="tv" text-anchor="middle">', fmt(vals), '</text>', collapse = ""), '</svg>')
  }
  mh <- max(abs(heat), na.rm = TRUE)
  celda <- function(v) { a <- min(1, abs(v) / mh); sprintf('<td style="background:%s">%s</td>', if (v >= 0) sprintf("rgba(15,138,95,%.2f)", 0.12 + 0.7 * a) else sprintf("rgba(214,40,57,%.2f)", 0.12 + 0.7 * a), num(v, 2)) }
  tab_heat <- paste0('<table class="heat"><tr><th></th>', paste0('<th>', MESES, '</th>', collapse = ""), '</tr>',
    paste(sapply(1:5, function(i) paste0('<tr><th>', c("Lun", "Mar", "Mié", "Jue", "Vie")[i], '</th>', paste(sapply(1:12, function(j) celda(heat[i, j])), collapse = ""), '</tr>')), collapse = ""), '</table>')
  vt <- aggregate(cbind(previa, venc, post, post2) ~ mes, venc, median); vp <- aggregate(cbind(previa, venc, post, post2) ~ mes, venc, function(x) mean(x > 0))
  tab_venc <- paste0('<table class="tb"><tr><th>Vencimiento</th><th class="n">Semana previa</th><th class="n">Semana del vencimiento</th><th class="n">Semana siguiente</th><th class="n">Segunda semana</th></tr>',
    paste(sapply(seq_len(nrow(vt)), function(i) paste0('<tr><td>', c("Marzo", "Junio", "Septiembre", "Diciembre")[match(vt$mes[i], c(3, 6, 9, 12))], '</td>',
      paste(sapply(2:5, function(k) paste0('<td class="n"><span class="', cls(vt[i, k]), '">', pct(vt[i, k]), '</span><small> · ', num(100 * vp[i, k], 0), ' % al alza</small></td>')), collapse = ""), '</tr>')), collapse = ""), '</table>')
  mes_hoy <- as.integer(format(hoy, "%m"))
  paste0('<section class="band" id="', anc, '"><h2 class="fh">', bandera(fl), 'Estacionalidad del ', esc(nm), '</h2>',
    '<p class="note">', format(min(d$fecha), "%Y"), '–', format(max(d$fecha), "%Y"), '. Útil como curiosidad: con unos 20 años de datos, la mayoría de estas diferencias no son significativas.</p>',
    '<div class="two"><div><p class="ft">Rentabilidad media de cada mes (%) · en negrita, el mes actual</p>', barras_v(as.numeric(m_media), MESES, mes_hoy),
    '<p class="ft">Años al alza: ', paste0(MESES, " ", num(100 * as.numeric(m_pos), 0), " %", collapse = " · "), '</p></div>',
    '<div><p class="ft">Rentabilidad media de un día según el día de la semana (%)</p>', barras_v(as.numeric(d_media), c("Lun", "Mar", "Mié", "Jue", "Vie"), as.integer(format(hoy, "%u")), fmt = function(x) num(x, 3)), '</div></div>',
    '<p class="ft" style="margin-top:22px">Mediana del rendimiento diario por día de la semana y mes (%)</p><div class="scroll">', tab_heat, '</div>',
    '<p class="ft" style="margin-top:22px">Semanas alrededor del vencimiento trimestral de futuros y opciones (tercer viernes): mediana de la rentabilidad de cinco sesiones y porcentaje de años al alza</p><div class="scroll">', tab_venc, '</div></section>')
}
EST <- Filter(Negate(is.null), list(dax = estacionalidad("dax", "17:30", "est-dax"), ibex = estacionalidad("ibex", "17:35", "est-ibex")))
est <- if (length(EST)) paste(EST, collapse = "") else NULL

# ── 5. MODELO DE RANGO (DAX e IBEX) ─────────────────────────────────────────
alinear <- function(fechas, aux, valor, mismo_dia = FALSE) {
  if (is.null(aux)) return(rep(0, length(fechas)))
  i <- findInterval(as.numeric(fechas) - if (mismo_dia) 0 else 1, as.numeric(aux$fecha))
  v <- ifelse(i > 0, valor[pmax(i, 1)], NA)
  if (mismo_dia) v[i == 0 | aux$fecha[pmax(i, 1)] != fechas] <- 0
  v
}
FORM <- c(hh = "hh ~ r_1 + hh_1 + ll_1 + rango_1 + es + nk + vix + I(abs(es)) + I(abs(nk))",
          ll = "ll ~ r_1 + hh_1 + ll_1 + rango_1 + es + nk + vix + I(abs(es)) + I(abs(nk))")
modelo <- function(id, hora) {
  d <- cerrada(S[[id]], hora); if (is.null(d) || nrow(d) < 1100) return(NULL)
  es_r <- if (!is.null(S$sp)) 100 * c(NA, diff(log(S$sp$c))); nk_r <- if (!is.null(S$nikkei)) 100 * c(NA, diff(log(S$nikkei$c)))
  vx <- if (!is.null(S$vix)) 100 * c(NA, diff(log(S$vix$c)))
  n <- nrow(d); cp <- c(NA, d$c[-n])
  b <- data.frame(fecha = d$fecha, c = d$c, r = 100 * log(d$c / cp), hh = 100 * log(d$h / cp), ll = 100 * log(d$l / cp))
  b$es <- alinear(b$fecha, S$sp, es_r); b$nk <- alinear(b$fecha, S$nikkei, nk_r, TRUE); b$vix <- alinear(b$fecha, S$vix, vx)
  for (v in c("r", "hh", "ll")) b[[paste0(v, "_1")]] <- c(NA, b[[v]][-n]); b$rango_1 <- b$hh_1 - b$ll_1
  b <- b[complete.cases(b), ]; tr <- tail(b, 1000)
  M <- lapply(FORM, function(f) lm(as.formula(f), tr)); Q <- lapply(M, function(m) quantile(resid(m), c(0.1, 0.9)))
  # Próxima sesión: el siguiente día laborable tras el último cierre
  u <- tail(b, 1); obj <- u$fecha + 1; while (format(obj, "%u") %in% c("6", "7")) obj <- obj + 1
  es_u <- if (!is.null(S$sp)) { k <- max(which(S$sp$fecha < obj)); es_r[k] } else 0
  nk_ok <- !is.null(S$nikkei) && any(S$nikkei$fecha == obj); nk_u <- if (nk_ok) nk_r[which(S$nikkei$fecha == obj)] else 0
  vx_u <- if (!is.null(S$vix)) vx[max(which(S$vix$fecha < obj))] else 0
  nw <- data.frame(r_1 = u$r, hh_1 = u$hh, ll_1 = u$ll, rango_1 = u$hh - u$ll, es = es_u, nk = nk_u, vix = vx_u)
  ph <- predict(M$hh, nw); pl <- predict(M$ll, nw)
  med_rango <- mean(tail(b$hh - b$ll, 14))
  list(fecha = obj, ult = u$c, ult_fecha = u$fecha, max_c = u$c * exp(ph / 100), min_c = u$c * exp(pl / 100),
       max_s = u$c * exp((ph + Q$hh[2]) / 100), min_s = u$c * exp((pl + Q$ll[1]) / 100),
       rango = ph - pl, rango_med = med_rango, nk_ok = nk_ok, es = es_u, nk = nk_u)
}
MOD <- Filter(Negate(is.null), list(dax = modelo("dax", "17:30"), ibex = modelo("ibex", "17:35")))
tarj_mod <- function(id) {
  m <- MOD[[id]]; a <- ACT[ACT$id == id, ]; lo <- m$min_s; hi <- m$max_s; span <- hi - lo
  pos <- function(v) round(100 * (v - lo) / span, 1)
  paste0('<article class="mcard"><header>', bandera(a$bandera), '<h3>', esc(a$nombre), '</h3><span class="note">sesión del ', format(m$fecha, "%d/%m/%Y"), '</span></header>',
    '<div class="rng"><div class="track"><i class="core" style="left:', pos(m$min_c), '%;width:', pos(m$max_c) - pos(m$min_c), '%"></i><b class="ref" style="left:', pos(m$ult), '%"></b></div>',
    '<div class="ends"><span>', num(lo, 0), '</span><span>', num(hi, 0), '</span></div></div>',
    '<dl class="mdl"><div><dt>Mínimo previsto</dt><dd>', num(m$min_c, 0), '</dd></div><div><dt>Cierre anterior</dt><dd>', num(m$ult, 0), '</dd></div><div><dt>Máximo previsto</dt><dd>', num(m$max_c, 0), '</dd></div></dl>',
    '<p class="note">Rango esperado ', num(m$rango, 2), ' % frente a ', num(m$rango_med, 2), ' % de media en las últimas 14 sesiones (',
    if (m$rango > m$rango_med * 1.1) "sesión más movida de lo normal" else if (m$rango < m$rango_med * 0.9) "sesión más tranquila de lo normal" else "en la línea reciente",
    '). Barra: banda del 80 % para mínimo y máximo; tramo oscuro, valores centrales; marca roja, cierre anterior. ',
    'Futuro del S&amp;P de la víspera: ', pct(m$es), '. Nikkei de esa sesión: ', if (m$nk_ok) pct(m$nk) else "aún sin cotizar (se recalcula si se ejecuta después de las 7:00)", '.</p></article>')
}
mod_html <- if (length(MOD)) paste0('<section class="band" id="modelo"><h2>Modelo: cuánto se puede mover la próxima sesión</h2>',
  '<p class="note">Previsión de máximo y mínimo con la información disponible antes de abrir (índice de la víspera, futuro del S&amp;P, Nikkei y VIX), estimada con las 1.000 sesiones anteriores. En la evaluación fuera de muestra de 2018–2026, este modelo prevé el rango un 9–12 % mejor que la media reciente y la banda del 80 % acierta el 78–79 % de los días. La dirección del día no es predecible: el modelo no la da.</p>',
  '<div class="mgrid">', paste(sapply(names(MOD), tarj_mod), collapse = ""), '</div></section>') else ""

# ── 6. HTML ─────────────────────────────────────────────────────────────────
ult_dato <- max(do.call(c, lapply(RS, `[[`, "fecha")))
css <- "
/* VOICE: panel de mercados para mirar cada mañana, claro y rápido.
   IDEA: tablero de salidas de un aeropuerto: banderas, cifras grandes, colores de estado.
   PICTURE: la jornada en orden horario (Asia -> Europa -> EE. UU.) como barras arriba y abajo de una línea.
   COLOUR and TYPE: fondo blanco, tinta casi negra, verde y rojo solo para subidas y bajadas; Archivo.
   LAYOUT: rejilla de tarjetas por grupo, secciones con regla gruesa, todo en una columna en móvil. */
:root{color-scheme:light dark;--bg:light-dark(#fff,#0f1012);--card:light-dark(#fff,#16181b);--ink:light-dark(#111,#f1f1f1);--mut:light-dark(#6b6b6b,#9b9b9b);--grid:light-dark(#e6e6e6,#2a2c30);--up:#0f8a5f;--dn:#d62839;--soft:light-dark(#f4f4f4,#1c1e22)}
:root[data-theme=light]{color-scheme:light}:root[data-theme=dark]{color-scheme:dark}
*{box-sizing:border-box;min-width:0}
body{margin:0;background:var(--bg);color:var(--ink);font:16px/1.5 Archivo,system-ui,sans-serif;overflow-x:clip}
.band{padding:clamp(26px,4vw,52px) max(5vw,16px);max-width:1240px;margin:0 auto}
header.top{border-top:10px solid var(--ink)}
.kick,.note,.ft{color:var(--mut);font-size:14px}.kick{margin:0 0 6px}.ft{margin:0 0 6px}
h1{font-stretch:112%;font-weight:800;font-size:clamp(32px,5vw,50px);line-height:1.05;margin:0 0 10px}
h2{font-stretch:112%;font-weight:800;font-size:clamp(24px,3vw,32px);line-height:1.1;margin:0 0 14px;border-top:3px solid var(--ink);padding-top:12px}
h3{font-size:15px;font-weight:700;margin:0}
h2.fh{display:flex;align-items:center;gap:12px}h2.fh .flag{width:36px;height:24px}
p{max-width:72ch;margin:0 0 10px}
nav{display:flex;flex-wrap:wrap;gap:6px 16px;font-size:14px;margin-top:8px}nav a{color:var(--ink)}
.flag{width:24px;height:16px;border-radius:2px;box-shadow:0 0 0 1px rgba(0,0,0,.12);flex:none}.flag+.flag{margin-left:-6px}
.day{display:grid;grid-template-columns:repeat(7,minmax(0,1fr));gap:8px;margin-top:10px;border-bottom:1px solid var(--grid)}
.slot{display:flex;flex-direction:column;align-items:center;gap:4px;padding-bottom:12px;text-align:center}
.bwrap{position:relative;width:100%;height:150px}.bwrap::after{content:'';position:absolute;left:0;right:0;top:50%;border-top:1px solid var(--mut)}
.b{position:absolute;left:30%;right:30%;border-radius:3px}.b.up{background:var(--up)}.b.dn{background:var(--dn)}.b.nt{background:var(--mut)}
.slot b{font-size:15px;font-variant-numeric:tabular-nums;white-space:nowrap}.slot span{font-size:14px;font-weight:700}.slot small{font-size:12px;color:var(--mut)}
.up{color:var(--up)}.dn{color:var(--dn)}.nt{color:var(--mut)}
.grid{display:grid;grid-template-columns:repeat(auto-fill,minmax(210px,1fr));gap:14px}
.card{background:var(--card);border:1px solid var(--grid);border-radius:10px;padding:14px 14px 10px;display:flex;flex-direction:column;gap:2px}
.card header{display:flex;align-items:center;gap:8px;margin-bottom:6px}
.val{font-stretch:118%;font-weight:800;font-size:28px;line-height:1.05;font-variant-numeric:tabular-nums;white-space:nowrap}
.dt{font-size:12px;color:var(--mut)}
.spk{width:100%;height:38px;margin:6px 0 4px;display:block}
.card dl{display:grid;grid-template-columns:1.3fr 1fr 1fr;margin:0;border-top:1px solid var(--grid);padding-top:6px}
.card dt{font-size:11px;color:var(--mut)}.card dd{margin:0;font-size:14px;font-weight:700;font-variant-numeric:tabular-nums;white-space:nowrap}
.two{display:grid;grid-template-columns:minmax(0,1fr) minmax(0,1fr);gap:clamp(18px,3vw,40px)}
svg .ax0{stroke:var(--mut)}svg .bu{fill:var(--up)}svg .bd{fill:var(--dn)}svg .cur{stroke:var(--ink);stroke-width:2}
svg .tx{fill:var(--mut);font-size:13px;font-family:Archivo,system-ui,sans-serif}svg .tx.b{fill:var(--ink);font-weight:800}
svg .tv{fill:var(--ink);font-size:11px;font-family:Archivo,system-ui,sans-serif;font-variant-numeric:tabular-nums}
.two svg{width:100%;height:auto;display:block}
table{border-collapse:collapse;font-size:14px}.scroll{overflow-x:auto}
.heat{width:100%}.heat th{font-size:12px;color:var(--mut);font-weight:600;padding:4px}.heat td{text-align:center;padding:7px 4px;font-variant-numeric:tabular-nums;font-size:13px;border:2px solid var(--bg);color:var(--ink)}
.tb{width:100%}.tb th{text-align:left;font-size:13px;color:var(--mut);border-bottom:2px solid var(--ink);padding:8px 10px 8px 0}.tb td{border-bottom:1px solid var(--grid);padding:8px 10px 8px 0}
.tb .n{text-align:right;white-space:nowrap}.tb small{color:var(--mut);font-size:12px}.tb span{font-weight:700;font-variant-numeric:tabular-nums}
.mgrid{display:grid;grid-template-columns:repeat(auto-fit,minmax(320px,1fr));gap:18px}
.mcard{border:1px solid var(--grid);border-radius:10px;padding:16px}.mcard header{display:flex;align-items:center;gap:8px;flex-wrap:wrap;margin-bottom:14px}
.rng .track{position:relative;height:22px;background:var(--soft);border-radius:11px}
.rng .core{position:absolute;top:0;bottom:0;background:var(--ink);border-radius:11px;opacity:.85}
.rng .ref{position:absolute;top:-5px;bottom:-5px;width:3px;margin-left:-1px;background:var(--dn)}
.rng .ends{display:flex;justify-content:space-between;font-size:13px;color:var(--mut);margin-top:4px;font-variant-numeric:tabular-nums}
.mdl{display:grid;grid-template-columns:repeat(3,minmax(0,1fr));margin:12px 0}.mdl dt{font-size:12px;color:var(--mut)}.mdl dd{margin:0;font-stretch:118%;font-weight:800;font-size:22px;font-variant-numeric:tabular-nums;white-space:nowrap}
footer{font-size:13px;color:var(--mut)}
@media(max-width:820px){.day{grid-template-columns:repeat(4,minmax(0,1fr))}.two{grid-template-columns:minmax(0,1fr)}}
@media(max-width:480px){.day{grid-template-columns:repeat(3,minmax(0,1fr))}.bwrap{height:110px}.val{font-size:24px}}"
html <- paste0('<!DOCTYPE html><html lang="es"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>Panel de mercados</title>',
  '<link rel="preconnect" href="https://fonts.googleapis.com"><link rel="preconnect" href="https://fonts.gstatic.com" crossorigin><link href="https://fonts.googleapis.com/css2?family=Archivo:wdth,wght@100..125,400..800&display=swap" rel="stylesheet">',
  '<style>', css, '</style></head><body>',
  '<header class="band top"><p class="kick">Panel de mercados · generado el ', format(Sys.time(), "%d/%m/%Y a las %H:%M", tz = "Europe/Madrid"), ' · datos de Yahoo Finance hasta el ', format(ult_dato, "%d/%m/%Y"), '</p>',
  '<h1>La jornada, de Tokio a Nueva York</h1>',
  '<nav><a href="#indices">Índices</a><a href="#divisas">Divisas</a><a href="#materias">Materias primas y tipos</a>', if (!is.null(EST$dax)) '<a href="#est-dax">Estacionalidad DAX</a>', if (!is.null(EST$ibex)) '<a href="#est-ibex">Estacionalidad IBEX</a>', if (length(MOD)) '<a href="#modelo">Modelo</a>', '</nav>',
  jornada, '<p class="note" style="margin-top:8px">Variación de la última sesión de cada índice, ordenados por la hora a la que cierran en Madrid. S&amp;P 500 y NASDAQ son los futuros, que siguen cotizando después del cierre europeo.</p></header>',
  '<section class="band" id="indices"><h2>Índices</h2><div class="grid">', grupo("ind"), '</div></section>',
  '<section class="band" id="divisas"><h2>Divisas</h2><div class="grid">', grupo("div"), '</div></section>',
  '<section class="band" id="materias"><h2>Materias primas y tipos</h2><div class="grid">', grupo("mat"), '</div><p class="note" style="margin-top:10px">El bono a 10 años se expresa como rentabilidad en %; su variación es la del propio tipo.</p></section>',
  est %||% "", mod_html,
  '<footer class="band">Minigráficos: últimos seis meses. Variaciones a 1, 5 y 20 sesiones. Información para seguimiento, no recomendación de inversión.</footer>',
  '</body></html>')
con <- file(INFORME, open = "w", encoding = "UTF-8"); writeLines(html, con); close(con)
message("\nPanel: ", normalizePath(INFORME))
if (interactive()) browseURL(INFORME)
