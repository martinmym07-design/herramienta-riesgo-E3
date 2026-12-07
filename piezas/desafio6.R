# =============================================================================
# Desafio 6 - Pieza 5 de la maqueta: habilidad o suerte? y que modelo de riesgo pronostica mejor?
# Curso FIN443 Programacion en Finanzas - UAI
# Nombre: Martin Andres Munoz Hernandez   RUT: 21688533-3
# Uso: Rscript desafio6.R   (en la carpeta con las 6 bases del D4, SU cartera.csv, tbill_3m.csv y parametros_D6.csv)
# Salidas: resultados_D6.csv (25 filas) y calidad_D6.csv (4 filas)
# No usa setwd() ni rutas de su computador: lee y escribe en la carpeta actual.
# =============================================================================
if (!requireNamespace("data.table", quietly = TRUE))
  install.packages("data.table", repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(library(data.table))
t_ini <- Sys.time()

# ---------------------------------------------------------------------------
# Utilidades de lectura robusta (separador, decimal y formato de fecha automaticos)
# ---------------------------------------------------------------------------
leer_csv <- function(f, chr = character(0), keep = NULL) {
  lin <- readLines(f, n = 60L, warn = FALSE)
  lin <- iconv(lin, "UTF-8", "ASCII", sub = "")                  # fuera BOM, tildes y otros no ASCII
  sep <- if (grepl(";", lin[1], fixed = TRUE)) ";" else if (grepl("\t", lin[1], fixed = TRUE)) "\t" else ","
  # en archivos con ";" la coma es decimal si aparece entre digitos
  dec <- if (sep != "," && any(grepl("[0-9],[0-9]", lin[-1]))) "," else "."
  hdr <- names(fread(f, sep = sep, nrows = 0L))
  hl  <- tolower(trimws(hdr))
  sel <- if (is.null(keep)) hdr else hdr[hl %in% keep]
  cc  <- hdr[hl %in% chr]
  d <- fread(f, sep = sep, dec = dec, select = sel,
             colClasses = if (length(cc)) list(character = cc) else NULL,
             data.table = TRUE, showProgress = FALSE)
  setnames(d, tolower(trimws(names(d))))
  d
}

# a numero (por si alguna columna llego como texto con coma decimal)
a_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  as.numeric(sub(",", ".", trimws(x), fixed = TRUE))
}

# fecha (texto) -> entero (dias desde 1970-01-01); formatos dd/mm/aaaa, dd-mm-aaaa, aaaa-mm-dd, aaaa/mm/dd
# Se parsean solo los valores unicos (rapido con millones de filas).
a_fecha <- function(x) {
  if (inherits(x, "Date") || inherits(x, "IDate")) return(as.integer(x))
  u  <- unique(x)
  u2 <- trimws(as.character(u))
  d  <- rep(NA_real_, length(u2))
  # cada formato se aplica solo a los textos que lo cumplen EXACTAMENTE (regex), para no confundir dd-mm-aaaa con aaaa-mm-dd
  pats <- list(c("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", "%Y-%m-%d"), c("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", "%d/%m/%Y"),
               c("^[0-9]{2}-[0-9]{2}-[0-9]{4}$", "%d-%m-%Y"), c("^[0-9]{4}/[0-9]{2}/[0-9]{2}$", "%Y/%m/%d"))
  for (p in pats) {
    i <- which(is.na(d) & grepl(p[1], u2))
    if (length(i)) d[i] <- as.numeric(as.Date(u2[i], format = p[2]))
  }
  as.integer(d)[match(x, u)]
}
dstr <- function(x) format(as.Date(x, origin = "1970-01-01"), "%Y-%m-%d")

# ---------------------------------------------------------------------------
# 0. Parametros y cartera
# ---------------------------------------------------------------------------
par <- leer_csv("parametros_D6.csv", chr = c("inicio", "fin_estimacion"))
inicio <- a_fecha(as.character(par$inicio[1]))
FIN_IS <- a_fecha(as.character(par$fin_estimacion[1]))
alfa   <- a_num(par$alfa[1]);   v <- as.integer(a_num(par$ventana[1])); lam <- a_num(par$lambda[1])
ga_d4  <- a_num(par$garch_alfa_d4[1]); gb_d4 <- a_num(par$garch_beta_d4[1])
RUT <- "21688533-3"
if (file.exists("cartera.csv")) {
  cart <- leer_csv("cartera.csv", chr = "id")
} else {
  cart <- leer_csv("carteras_D4.csv", chr = c("rut", "id"))
  cart <- cart[gsub("[^0-9kK-]", "", rut) == RUT, .(id, peso)]
  if (!nrow(cart)) stop("No se encontro el RUT ", RUT, " en carteras_D4.csv")
}
cart[, peso := a_num(peso)]
cart <- cart[, .(peso = sum(peso)), by = id]            # por si un id viniera repetido

# ---------------------------------------------------------------------------
# 1. LEER maestro, tipo de cambio, eventos, salidas
# ---------------------------------------------------------------------------
mae <- leer_csv("maestro_emisores.csv", chr = c("id", "ticker", "bolsa", "moneda", "desde", "hasta"))
mae[, `:=`(desde = a_fecha(desde), hasta = a_fecha(hasta))]
ids_all <- unique(mae$id)
mae[, idn := match(id, ids_all)]

tc <- leer_csv("tipo_cambio.csv", chr = "fecha")
setnames(tc, c("fecha", "clp"))
tc[, `:=`(fecha = a_fecha(fecha), clp = a_num(clp))]
tc <- tc[!is.na(fecha) & !is.na(clp)]
tc <- tc[!duplicated(fecha, fromLast = TRUE)]             # una fila por fecha (la ultima)
setorder(tc, fecha)

ev <- leer_csv("eventos_corporativos.csv", chr = c("ticker", "fecha", "tipo"))
ev[, `:=`(fecha = a_fecha(fecha), valor = a_num(valor), tipo = toupper(trimws(tipo)))]

sal <- leer_csv("salidas_de_bolsa.csv", chr = c("id", "ultimo_dia", "evento"))
sal[, `:=`(ultimo_dia = a_fecha(ultimo_dia), retorno_final = a_num(retorno_final), idn = match(id, ids_all))]

# ---------------------------------------------------------------------------
# 2. PRECIOS: leer, filas corregidas (version mas alta), ticker -> id segun vigencia
# ---------------------------------------------------------------------------
procesar_precios <- function(f, bol) {
  d <- leer_csv(f, chr = c("fecha", "date", "ticker"),
                keep = c("fecha", "date", "ticker", "cierre", "close", "version"))
  if ("date"  %in% names(d)) setnames(d, "date",  "fecha")
  if ("close" %in% names(d)) setnames(d, "close", "cierre")
  if (!"version" %in% names(d)) d[, version := 1L]
  n_filas <- nrow(d)
  d[, `:=`(fecha = a_fecha(fecha), cierre = a_num(cierre), version = a_num(version))]
  dias <- sort(unique(d$fecha))                          # fechas de esta bolsa (todas las filas)
  # filas corregidas: si se repite fecha-ticker vale la version mas alta
  setorder(d, ticker, fecha, -version)
  n <- nrow(d)
  dup <- c(FALSE, d$ticker[-1L] == d$ticker[-n] & d$fecha[-1L] == d$fecha[-n])
  n_dup <- sum(dup)
  d <- d[!dup]
  d[, version := NULL]
  # ticker -> id vigente en la fecha (desde <= fecha <= hasta) dentro de la bolsa
  mb <- mae[bolsa == bol, .(ticker, desde, hasta, idn)]
  d[, idn := mb[d, on = .(ticker, desde <= fecha, hasta >= fecha), mult = "first", idn]]
  list(px = d, n_filas = n_filas, n_dup = n_dup, dias = dias)
}

cat("Leyendo precios de Santiago...\n")
scl <- procesar_precios("precios_SCL.csv", "SCL")
cat("Leyendo precios de Nueva York...\n")
nyc <- procesar_precios("precios_NYC.csv", "NYC")

FILAS_SCL <- scl$n_filas; FILAS_NYC <- nyc$n_filas
PARES_DUPLICADOS <- scl$n_dup + nyc$n_dup
dias <- sort(unique(c(scl$dias, nyc$dias)))              # dias habiles del fondo
nd <- length(dias)

px <- rbindlist(list(scl$px[!is.na(idn), .(idn, fecha, P = cierre, scl = TRUE)],
                     nyc$px[!is.na(idn), .(idn, fecha, P = cierre, scl = FALSE)]))
rm(scl, nyc); invisible(gc())

# ---------------------------------------------------------------------------
# 3. Salidas de bolsa: filas posteriores al ultimo_dia no cuentan
# ---------------------------------------------------------------------------
sal_ok <- sal[!is.na(idn) & !is.na(ultimo_dia), .(idn, ultimo_dia, retorno_final)]
sal_ok <- sal_ok[!duplicated(idn)]
px[sal_ok, on = "idn", ult := i.ultimo_dia]
post <- !is.na(px$ult) & px$fecha > px$ult
FILAS_POST_SALIDA <- sum(post)
px <- px[!post]
px[, ult := NULL]

# ---------------------------------------------------------------------------
# 4. Eventos: split (factor k) y dividendo (D) por emisor y fecha
# ---------------------------------------------------------------------------
ev[, idn := mae[ev, on = .(ticker, desde <= fecha, hasta >= fecha), mult = "first", idn]]
ev_ok <- ev[!is.na(idn)]
ev_ag <- ev_ok[, .(k = prod(ifelse(tipo == "SPLIT", valor, 1)),
                   D = sum(ifelse(tipo == "DIVIDENDO", valor, 0))), by = .(idn, fecha)]
px[ev_ag, on = .(idn, fecha), `:=`(k = i.k, D = i.D)]
px[is.na(k), k := 1]
px[is.na(D), D := 0]

# calidad: eventos de los emisores de la cartera
idn_cart <- match(cart$id, ids_all)
SPLITS_CARTERA      <- ev_ok[idn %in% idn_cart, sum(tipo == "SPLIT")]
DIVIDENDOS_CARTERA  <- ev_ok[idn %in% idn_cart, sum(tipo == "DIVIDENDO")]

# ---------------------------------------------------------------------------
# 5. Tipo de cambio: ultimo valor disponible anterior (o del mismo dia)
# ---------------------------------------------------------------------------
DIAS_FONDO_SIN_TC <- sum(!(dias %in% tc$fecha))
pos <- findInterval(dias, tc$fecha)                       # ultima fecha de tc <= dia
X_dia <- tc$clp[pmax(pos, 1L)]                            # (antes de la 1a fecha de tc: usa la primera)

# ---------------------------------------------------------------------------
# 6. Retorno total en USD entre filas consecutivas de cada emisor
#    r_t = ((P_t k_t + D_t)/X_t) / (P_t'/X_t') - 1
# ---------------------------------------------------------------------------
setorder(px, idn, fecha)
n_px <- nrow(px)
X <- rep(1, n_px)                                         # Nueva York: X = 1
isc <- which(px$scl)
X[isc] <- X_dia[match(px$fecha[isc], dias)]
val  <- (px$P * px$k + px$D) / X
base <- px$P / X
mismo <- c(FALSE, px$idn[-1L] == px$idn[-n_px])
prev  <- c(NA_real_, base[-n_px])
r <- val / prev - 1
r[!mismo] <- NA_real_                                     # primera fila de cada emisor: sin retorno
rr <- data.table(idn = px$idn, fecha = px$fecha, r = r)[!is.na(r)]
rm(px, X, val, base, prev, r, mismo); invisible(gc())

# retorno final de los emisores que salen: primer dia habil del fondo posterior al ultimo_dia
k_sig <- findInterval(sal_ok$ultimo_dia, dias) + 1L
ok <- k_sig <= nd
rr_sal <- data.table(idn = sal_ok$idn[ok], fecha = dias[k_sig[ok]], r = sal_ok$retorno_final[ok])
rr_sal <- rr_sal[!is.na(r)]
rr <- rbindlist(list(rr, rr_sal))

# ---------------------------------------------------------------------------
# 7. Indice de mercado (promedio simple de los emisores con retorno ese dia) y cartera
# ---------------------------------------------------------------------------
mk <- rr[, .(s = sum(r), c = .N), by = fecha]
rm_dia <- numeric(nd)
ii <- match(mk$fecha, dias)
rm_dia[ii] <- mk$s / mk$c                                 # sin emisores con retorno: 0

rr[, w := cart$peso[match(idn, idn_cart)]]
cp <- rr[!is.na(w), .(rp = sum(r * w)), by = fecha]
rp_dia <- numeric(nd)
rp_dia[match(cp$fecha, dias)] <- cp$rp
rm(rr, mk, cp); invisible(gc())


use <- dias >= inicio
fechas <- dias[use]
rt <- rp_dia[use]                    # retorno total diario de la cartera (USD)
rmk <- rm_dia[use]                   # indice de mercado equiponderado
N <- length(rt)
cat("Dias de la muestra:", N, "| ultimo dia del panel:", dstr(fechas[N]), "\n")

# ---------------------------------------------------------------------------
# B. Tasa libre de riesgo: tbill_3m.csv (DATE, DTB3 en % anual) tal como lo publica el proveedor
# ---------------------------------------------------------------------------
lin <- readLines("tbill_3m.csv", warn = FALSE)
lin <- iconv(lin, "UTF-8", "ASCII", sub = "")                 # fuera BOM y otros no ASCII
lin <- lin[nzchar(trimws(lin)) & !grepl("^\\s*#", lin)]
sp  <- if (grepl(";", lin[1], fixed = TRUE)) ";" else if (grepl("\t", lin[1], fixed = TRUE)) "\t" else ","
tb  <- fread(text = paste(lin, collapse = "\n"), sep = sp, colClasses = "character", data.table = TRUE,
             showProgress = FALSE, header = TRUE)
setnames(tb, tolower(trimws(names(tb))))
FILAS_TBILL <- nrow(tb)
fch <- gsub("[\"' ]", "", as.character(tb[[1L]]))
vtx <- gsub("[\"' ]", "", as.character(tb[[2L]]))
# fecha: ISO (aaaa-mm-dd o aaaa/mm/dd) o con barras/guiones de dos campos; mes/dia o dia/mes se decide con los datos
es_iso <- grepl("^[0-9]{4}[-/][0-9]{1,2}[-/][0-9]{1,2}$", fch)
f_ini  <- sub("^([0-9]{1,2})[-/]([0-9]{1,2})[-/]([0-9]{4})$", "\\1", fch)
f_med  <- sub("^([0-9]{1,2})[-/]([0-9]{1,2})[-/]([0-9]{4})$", "\\2", fch)
f_fin  <- sub("^([0-9]{1,2})[-/]([0-9]{1,2})[-/]([0-9]{4})$", "\\3", fch)
es_2c  <- grepl("^[0-9]{1,2}[-/][0-9]{1,2}[-/][0-9]{4}$", fch)
p1 <- suppressWarnings(as.integer(f_ini[es_2c])); p2 <- suppressWarnings(as.integer(f_med[es_2c]))
dmy <- any(p1 > 12, na.rm = TRUE) && !any(p2 > 12, na.rm = TRUE)      # primer campo = dia solo si es evidente
dia_tb <- rep(NA_integer_, length(fch))
if (any(es_iso)) {
  s <- gsub("/", "-", fch[es_iso])
  dia_tb[es_iso] <- as.integer(as.Date(s, format = "%Y-%m-%d"))
}
if (any(es_2c)) {
  dd <- if (dmy) f_ini[es_2c] else f_med[es_2c]
  mm <- if (dmy) f_med[es_2c] else f_ini[es_2c]
  dia_tb[es_2c] <- as.integer(as.Date(sprintf("%s-%02d-%02d", f_fin[es_2c], as.integer(mm), as.integer(dd)),
                                      format = "%Y-%m-%d"))
}
val_tb <- suppressWarnings(as.numeric(sub(",", ".", vtx, fixed = TRUE)))   # "." , NA, ND, vacio -> NA
ok_tb  <- !is.na(dia_tb) & !is.na(val_tb)
TBILL_FALTANTES <- sum(is.na(val_tb) | is.na(dia_tb))
tbv <- data.table(f = dia_tb[ok_tb], y = val_tb[ok_tb])
tbv <- tbv[!duplicated(f, fromLast = TRUE)]                   # una cotizacion por fecha (la ultima)
setorder(tbv, f)
DIAS_FONDO_SIN_TBILL <- sum(!(fechas %in% tbv$f))             # sin cotizacion valida ese mismo dia
pos_tb <- findInterval(fechas, tbv$f)                         # ultima cotizacion valida en o antes del dia
rf_pct <- tbv$y[pmax(pos_tb, 1L)]                             # (antes de la primera: usa la primera)
rf <- rf_pct / 100 / 252
ex  <- rt  - rf                                               # exceso de la cartera
exm <- rmk - rf                                               # exceso del mercado

# ---------------------------------------------------------------------------
# Muestras: dentro de muestra (DM) hasta fin_estimacion; fuera de muestra (FM) despues
# ---------------------------------------------------------------------------
is_ <- which(fechas <= FIN_IS); n <- length(is_)
oos <- which(fechas > FIN_IS);  n_oos <- length(oos)
stopifnot(n > 10)
RF_PROMEDIO_PCT <- mean(rf_pct[is_])
cat("n IS =", n, "| n OOS =", n_oos, "\n")

# ---------------------------------------------------------------------------
# C. Habilidad o suerte (DM): t clasico y Newey-West (Bartlett, L = floor(4 (n/100)^(2/9)))
# ---------------------------------------------------------------------------
e <- ex[is_]; ebar <- mean(e)
T_CLASICO <- ebar / (sd(e) / sqrt(n))
L <- floor(4 * (n / 100)^(2 / 9))
gam <- function(x, j) sum((x[(j + 1L):n] - mean(x)) * (x[1L:(n - j)] - mean(x))) / n
Vh <- gam(e, 0L)
if (L >= 1L) for (j in 1:L) Vh <- Vh + 2 * (1 - j / (L + 1)) * gam(e, j)
T_NW <- ebar / sqrt(Vh / n)

X <- cbind(1, exm[is_])
XtXi <- solve(crossprod(X))
bh <- as.numeric(XtXi %*% crossprod(X, e))
u <- as.numeric(e - X %*% bh)
ALFA_ANUAL <- 252 * bh[1]; BETA <- bh[2]
se_cl <- sqrt(diag(XtXi) * sum(u^2) / (n - 2))
S <- crossprod(X * u)                                          # sum u_t^2 x_t x_t'
if (L >= 1L) for (j in 1:L) {
  Gj <- crossprod(X[(j + 1L):n, , drop = FALSE] * u[(j + 1L):n], X[1L:(n - j), , drop = FALSE] * u[1L:(n - j)])
  S <- S + (1 - j / (L + 1)) * (Gj + t(Gj))
}
V_nw <- XtXi %*% S %*% XtXi
se_nw <- sqrt(diag(V_nw))
T_ALFA_CLASICO <- bh[1] / se_cl[1]
T_ALFA_NW <- bh[1] / se_nw[1]
T_BETA_NW <- bh[2] / se_nw[2]

# ---------------------------------------------------------------------------
# D. GARCH(1,1) estimado por grilla (DM), sobre rt (no el exceso), media cero, varianza objetivo
# ---------------------------------------------------------------------------
r_is <- rt[is_]
s0 <- var(r_is)
sig2_garch <- function(r, a, b) {                              # sigma2_1 = s0; sigma2_t = w + a r_{t-1}^2 + b sigma2_{t-1}
  m <- length(r); s2 <- numeric(m); s2[1L] <- s0; w <- (1 - a - b) * s0
  for (t in seq_len(m - 1L)) s2[t + 1L] <- w + a * r[t]^2 + b * s2[t]
  s2
}
logver <- function(r, s2) -0.5 * sum(log(2 * pi) + log(s2) + r^2 / s2)
mejor_ll <- -Inf; GARCH_ALFA <- NA_real_; GARCH_BETA <- NA_real_
for (a in round(seq(0.01, 0.30, by = 0.01), 2)) for (b in round(seq(0.50, 0.98, by = 0.01), 2)) {
  if (a + b >= 0.995) next
  ll <- logver(r_is, sig2_garch(r_is, a, b))
  if (ll > mejor_ll) { mejor_ll <- ll; GARCH_ALFA <- a; GARCH_BETA <- b }   # empate: el primero
}
GARCH_PERSISTENCIA <- GARCH_ALFA + GARCH_BETA
GARCH_VIDA_MEDIA <- log(0.5) / log(GARCH_PERSISTENCIA)
GARCH_LOGVER <- mejor_ll
LOGVER_D4 <- logver(r_is, sig2_garch(r_is, ga_d4, gb_d4))
sig2_rm_f <- function(r) {                                     # RiskMetrics con el mismo s0 y el mismo arranque
  m <- length(r); s2 <- numeric(m); s2[1L] <- s0
  for (t in seq_len(m - 1L)) s2[t + 1L] <- lam * s2[t] + (1 - lam) * r[t]^2
  s2
}
LOGVER_RM <- logver(r_is, sig2_rm_f(r_is))
cat(sprintf("GARCH grilla: alfa=%.2f beta=%.2f ll=%.3f | D4 ll=%.3f | RM ll=%.3f\n",
            GARCH_ALFA, GARCH_BETA, GARCH_LOGVER, LOGVER_D4, LOGVER_RM))

# ---------------------------------------------------------------------------
# E. Validacion fuera de muestra: pronostico de t solo con informacion hasta t-1
# ---------------------------------------------------------------------------
sg_all <- sig2_garch(rt, GARCH_ALFA, GARCH_BETA)               # parten el primer dia de la muestra con s0
sr_all <- sig2_rm_f(rt)
sg_next <- (1 - GARCH_ALFA - GARCH_BETA) * s0 + GARCH_ALFA * rt[N]^2 + GARCH_BETA * sg_all[N]
VOL_GARCH_SIGUIENTE <- sqrt(252 * sg_next)
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))
kupiec_p <- function(I, p) {
  T <- length(I); Nn <- sum(I); ph <- Nn / T
  lr <- -2 * (xlogy(T - Nn, 1 - p) + xlogy(Nn, p) - xlogy(T - Nn, 1 - ph) - xlogy(Nn, ph))
  unname(pchisq(lr, 1, lower.tail = FALSE))
}
if (n_oos > 0L) {
  h_hist <- vapply(oos, function(t) var(rt[(t - v):(t - 1L)]), numeric(1))
  h_rm <- sr_all[oos]; h_g <- sg_all[oos]; r_o <- rt[oos]
  qlike <- function(h) mean(log(h) + r_o^2 / h)
  QLIKE_HIST <- qlike(h_hist); QLIKE_EWMA <- qlike(h_rm); QLIKE_GARCH <- qlike(h_g)
  MEJOR_MODELO <- which.min(c(QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH))
  inc <- as.integer(-r_o > qnorm(alfa) * sqrt(h_g))
  INCUMPL_GARCH_OOS <- sum(inc)
  KUPIEC_PVALOR_GARCH_OOS <- kupiec_p(inc, 1 - alfa)
} else {
  QLIKE_HIST <- QLIKE_EWMA <- QLIKE_GARCH <- NA_real_; MEJOR_MODELO <- NA_integer_
  INCUMPL_GARCH_OOS <- 0L; KUPIEC_PVALOR_GARCH_OOS <- NA_real_
}

# ---------------------------------------------------------------------------
# Salidas: resultados_D6.csv (25 filas) y calidad_D6.csv (4 filas)
# ---------------------------------------------------------------------------
fmt <- function(x) ifelse(is.na(x), "NA", sprintf("%.15g", x))
res <- data.table(
  metrica = c("N_IS", "MEDIA_EXCESO", "T_CLASICO", "NW_LAGS", "T_NW", "ALFA_ANUAL", "BETA", "T_ALFA_CLASICO",
              "T_ALFA_NW", "T_BETA_NW", "GARCH_ALFA", "GARCH_BETA", "GARCH_PERSISTENCIA", "GARCH_VIDA_MEDIA",
              "GARCH_LOGVER", "LOGVER_D4", "LOGVER_RM", "N_OOS", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH",
              "MEJOR_MODELO", "INCUMPL_GARCH_OOS", "KUPIEC_PVALOR_GARCH_OOS", "VOL_GARCH_SIGUIENTE"),
  valor = fmt(c(n, ebar, T_CLASICO, L, T_NW, ALFA_ANUAL, BETA, T_ALFA_CLASICO, T_ALFA_NW, T_BETA_NW,
                GARCH_ALFA, GARCH_BETA, GARCH_PERSISTENCIA, GARCH_VIDA_MEDIA, GARCH_LOGVER, LOGVER_D4, LOGVER_RM,
                n_oos, QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH, MEJOR_MODELO, INCUMPL_GARCH_OOS,
                KUPIEC_PVALOR_GARCH_OOS, VOL_GARCH_SIGUIENTE)))
stopifnot(nrow(res) == 25)
fwrite(res, "resultados_D6.csv", quote = FALSE)
cal <- data.table(indicador = c("FILAS_TBILL", "TBILL_FALTANTES", "DIAS_FONDO_SIN_TBILL", "RF_PROMEDIO_PCT"),
                  valor = fmt(c(FILAS_TBILL, TBILL_FALTANTES, DIAS_FONDO_SIN_TBILL, RF_PROMEDIO_PCT)))
fwrite(cal, "calidad_D6.csv", quote = FALSE)
print(res); print(cal)
cat(sprintf("Listo en %.1f minutos. Archivos: resultados_D6.csv, calidad_D6.csv\n",
            as.numeric(difftime(Sys.time(), t_ini, units = "mins"))))
