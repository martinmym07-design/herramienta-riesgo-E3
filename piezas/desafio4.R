# =============================================================================
# Desafío 4 - Pieza 3 de la maqueta: riesgo de una cartera regional con datos crudos
# Nombre: ____________________   RUT: ____________
# Uso: Rscript desafio4.R   (en la carpeta con los 7 archivos de datos y SU cartera.csv)
# Salidas: riesgo.csv (31 filas), calidad_datos.csv (9 filas) y backtest.csv
# No use setwd() ni rutas de su computador: lea y escriba en la carpeta actual.
# =============================================================================
par  <- read.csv("parametros_riesgo.csv", colClasses = c(inicio = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))     # sus 20 filas de carteras_D4.csv

# 1. LEER: maestro, precios de Santiago (formato chileno, fecha dd/mm/aaaa) y de Nueva York (internacional),
#    tipo de cambio (fecha dd-mm-aaaa), eventos y salidas. Mire cada archivo antes de programar.

# 2. LIMPIAR: filas corregidas (manda la versión más alta), ticker -> id según la fecha de vigencia,
#    filas posteriores a la salida de bolsa (no cuentan).

# 3. CRUZAR: tipo de cambio (último disponible), splits y dividendos por ticker vigente,
#    retorno total en USD entre filas consecutivas de cada emisor, días hábiles del fondo,
#    retorno final de las salidas, retorno de la cartera y pérdidas desde 'inicio'.
#    Índice de mercado equiponderado con TODOS los emisores (necesita la base completa).

# 4. RIESGO: VaR y ES (histórico y normal), backtest histórico/normal/RiskMetrics/GARCH/FHS,
#    Kupiec, Christoffersen y Z2 de Acerbi-Székely. VaR del día siguiente (RM, GARCH, FHS).
#    Contra el mercado: retorno acumulado del índice, beta y VaR histórico activo.

# 5. ESCRIBIR riesgo.csv, calidad_datos.csv y backtest.csv (punto decimal).



# =============================================================================
# Desafio 4 - Pieza 3 de la maqueta: riesgo de una cartera regional con datos crudos
# Curso FIN443 Programacion en Finanzas - UAI
# Nombre: ____________________   RUT: 21688533-3
# Uso: Rscript desafio4.R   (en la carpeta con los 7 archivos de datos + parametros)
# Salidas: riesgo.csv (31 filas), calidad_datos.csv (9 filas) y backtest.csv
# No usa setwd() ni rutas absolutas: lee y escribe en la carpeta actual.
# Requiere el paquete data.table (se intenta instalar si falta).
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
  lin <- sub("^\ufeff", "", lin)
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
par <- leer_csv("parametros_riesgo.csv", chr = "inicio")
alfa   <- as.numeric(par$alfa[1]);  v <- as.integer(par$ventana[1])
lam    <- as.numeric(par$lambda[1]); ga <- as.numeric(par$garch_alfa[1]); gb <- as.numeric(par$garch_beta[1])
inicio <- a_fecha(as.character(par$inicio[1]))
# Cartera: usa cartera.csv si existe; si no, toma las filas de este RUT desde carteras_D4.csv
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
rp <- rp_dia[use]                                         # retorno de la cartera
rmk <- rm_dia[use]                                        # retorno del indice
n  <- length(rp)
L  <- -rp                                                 # perdida
z  <- qnorm(alfa)

# ---------------------------------------------------------------------------
# 8. RIESGO: toda la muestra
# ---------------------------------------------------------------------------
VAR_HIST <- unname(quantile(L, alfa, type = 7))
ES_HIST  <- mean(L[L >= VAR_HIST])
rbar <- mean(rp); s <- sd(rp)
VAR_NORMAL <- -rbar + s * z
ES_NORMAL  <- -rbar + s * dnorm(z) / (1 - alfa)

# ---------------------------------------------------------------------------
# 9. Backtest: t = v+1..n con las v perdidas anteriores (sin look-ahead)
# ---------------------------------------------------------------------------
tt <- (v + 1L):n
nb <- length(tt)
var_h <- es_h <- var_n <- numeric(nb)
for (j in seq_len(nb)) {
  t  <- tt[j]
  wv <- L[(t - v):(t - 1L)]
  q  <- unname(quantile(wv, alfa, type = 7))
  var_h[j] <- q
  es_h[j]  <- mean(wv[wv >= q])
  var_n[j] <- mean(wv) + sd(wv) * z                       # = -rbar + s z con r = -L
}

# RiskMetrics y GARCH(1,1) (parametros dados, media cero)
sig2_rm <- sig2_g <- numeric(n + 1L)
s0 <- var(rp[1:v])
sig2_rm[v + 1L] <- s0
sig2_g[v + 1L]  <- s0
omega <- (1 - ga - gb) * s0
for (t in (v + 2L):(n + 1L)) {
  sig2_rm[t] <- lam * sig2_rm[t - 1L] + (1 - lam) * rp[t - 1L]^2
  sig2_g[t]  <- omega + ga * rp[t - 1L]^2 + gb * sig2_g[t - 1L]
}
var_rm    <- z * sqrt(sig2_rm[tt])
var_garch <- z * sqrt(sig2_g[tt])
VAR_RM_SIGUIENTE    <- z * sqrt(sig2_rm[n + 1L])
VAR_GARCH_SIGUIENTE <- z * sqrt(sig2_g[n + 1L])

# FHS: perdidas estandarizadas con la sigma de RiskMetrics
e <- rep(NA_real_, n)
e[(v + 1L):n] <- L[(v + 1L):n] / sqrt(sig2_rm[(v + 1L):n])
var_fhs_all <- rep(NA_real_, n)
if (n >= 2L * v + 1L) {
  for (t in (2L * v + 1L):n)
    var_fhs_all[t] <- sqrt(sig2_rm[t]) * unname(quantile(e[(t - v):(t - 1L)], alfa, type = 7))
}
VAR_FHS_SIGUIENTE <- sqrt(sig2_rm[n + 1L]) * unname(quantile(e[(n - v + 1L):n], alfa, type = 7))
var_fhs <- var_fhs_all[tt]

Lb <- L[tt]
inc_h <- as.integer(Lb > var_h)
inc_n <- as.integer(Lb > var_n)
inc_rm <- as.integer(Lb > var_rm)
inc_g <- as.integer(Lb > var_garch)
inc_f <- ifelse(is.na(var_fhs), NA_integer_, as.integer(Lb > var_fhs))

# ---------------------------------------------------------------------------
# 10. Kupiec, Christoffersen, Z2
# ---------------------------------------------------------------------------
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))      # 0 * ln 0 = 0
kupiec <- function(I, p) {
  T <- length(I); N <- sum(I); ph <- N / T
  lr <- -2 * (xlogy(T - N, 1 - p) + xlogy(N, p) - xlogy(T - N, 1 - ph) - xlogy(N, ph))
  c(lr = lr, pv = unname(pchisq(lr, 1, lower.tail = FALSE)))
}
christ <- function(I, p) {
  a <- I[-length(I)]; b <- I[-1L]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1)
  n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  p01 <- if (n00 + n01 > 0) n01 / (n00 + n01) else 0
  p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0
  pi_ <- (n01 + n11) / (n00 + n01 + n10 + n11)
  ll0 <- xlogy(n00 + n10, 1 - pi_) + xlogy(n01 + n11, pi_)
  ll1 <- xlogy(n00, 1 - p01) + xlogy(n01, p01) + xlogy(n10, 1 - p11) + xlogy(n11, p11)
  lr_ind <- -2 * (ll0 - ll1)
  ku <- kupiec(I, p)
  lr_cc <- ku["lr"] + lr_ind
  lr_cc <- unname(lr_cc); lr_ind <- unname(lr_ind)
  c(lr_ind = lr_ind, pv_ind = unname(pchisq(lr_ind, 1, lower.tail = FALSE)),
    lr_cc = lr_cc,   pv_cc  = unname(pchisq(lr_cc, 2, lower.tail = FALSE)))
}
p0 <- 1 - alfa
ku  <- kupiec(inc_h, p0);  ch  <- christ(inc_h, p0)
kuR <- kupiec(inc_rm, p0); chR <- christ(inc_rm, p0)
kuG <- kupiec(inc_g, p0);  chG <- christ(inc_g, p0)
inc_f_ok <- inc_f[!is.na(inc_f)]
kuF <- kupiec(inc_f_ok, p0)
Z2 <- sum(Lb * inc_h / es_h) / (nb * (1 - alfa)) - 1

# ---------------------------------------------------------------------------
# 11. Contra el mercado (en la muestra)
# ---------------------------------------------------------------------------
RET_ACUM          <- prod(1 + rp) - 1
RET_ACUM_MERCADO  <- prod(1 + rmk) - 1
BETA_MERCADO      <- cov(rp, rmk) / var(rmk)
VAR_HIST_ACTIVO   <- unname(quantile(rmk - rp, alfa, type = 7))

# ---------------------------------------------------------------------------
# 12. ESCRIBIR salidas (punto decimal)
# ---------------------------------------------------------------------------
fmt <- function(x) ifelse(is.na(x), "", sprintf("%.15g", x))
riesgo <- data.table(
  metrica = c("VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "VAR_RM_SIGUIENTE", "VAR_GARCH_SIGUIENTE",
              "VAR_FHS_SIGUIENTE", "N_DIAS", "RET_ACUM", "BT_N_OBS", "BT_INCUMPL_HIST", "BT_INCUMPL_NORMAL",
              "BT_INCUMPL_RM", "BT_INCUMPL_GARCH", "KUPIEC_LR", "KUPIEC_PVALOR", "CHRIST_LR_IND",
              "CHRIST_PVALOR_IND", "CHRIST_LR_CC", "CHRIST_PVALOR_CC", "KUPIEC_PVALOR_RM", "CHRIST_PVALOR_CC_RM",
              "KUPIEC_PVALOR_GARCH", "CHRIST_PVALOR_CC_GARCH", "BT_N_OBS_FHS", "BT_INCUMPL_FHS",
              "KUPIEC_PVALOR_FHS", "ES_BT_Z2", "RET_ACUM_MERCADO", "BETA_MERCADO", "VAR_HIST_ACTIVO"),
  valor = c(VAR_HIST, ES_HIST, VAR_NORMAL, ES_NORMAL, VAR_RM_SIGUIENTE, VAR_GARCH_SIGUIENTE,
            VAR_FHS_SIGUIENTE, n, RET_ACUM, nb, sum(inc_h), sum(inc_n),
            sum(inc_rm), sum(inc_g), ku["lr"], ku["pv"], ch["lr_ind"],
            ch["pv_ind"], ch["lr_cc"], ch["pv_cc"], kuR["pv"], chR["pv_cc"],
            kuG["pv"], chG["pv_cc"], length(inc_f_ok), sum(inc_f_ok),
            kuF["pv"], Z2, RET_ACUM_MERCADO, BETA_MERCADO, VAR_HIST_ACTIVO))
riesgo[, valor := fmt(valor)]
fwrite(riesgo, "riesgo.csv", quote = FALSE)

calidad <- data.table(
  indicador = c("FILAS_SCL", "FILAS_NYC", "DIAS_FONDO", "PARES_DUPLICADOS", "EMISORES_CON_CAMBIO_TICKER",
                "DIAS_FONDO_SIN_TC", "FILAS_POST_SALIDA", "SPLITS_CARTERA", "DIVIDENDOS_CARTERA"),
  valor = c(FILAS_SCL, FILAS_NYC, nd, PARES_DUPLICADOS, mae[, uniqueN(ticker), by = id][V1 > 1L, .N],
            DIAS_FONDO_SIN_TC, FILAS_POST_SALIDA, SPLITS_CARTERA, DIVIDENDOS_CARTERA))
calidad[, valor := fmt(valor)]
fwrite(calidad, "calidad_datos.csv", quote = FALSE)

bt <- data.table(fecha = dstr(fechas[tt]), perdida = fmt(Lb), var_hist = fmt(var_h), es_hist = fmt(es_h),
                 var_normal = fmt(var_n), var_rm = fmt(var_rm), var_garch = fmt(var_garch), var_fhs = fmt(var_fhs),
                 incumpl_hist = inc_h, incumpl_normal = inc_n, incumpl_rm = inc_rm, incumpl_garch = inc_g,
                 incumpl_fhs = inc_f)
fwrite(bt, "backtest.csv", quote = FALSE, na = "")

cat(sprintf("Listo en %.1f minutos. Archivos: riesgo.csv, calidad_datos.csv, backtest.csv\n",
            as.numeric(difftime(Sys.time(), t_ini, units = "mins"))))












