# =============================================================================
# Desafio 5 - Pieza 4 de la maqueta: cubrimos el fondo? Opciones, curva y riesgo de tasas
# Nombre: Martin Andres Munoz Hernandez   RUT: 21688533-3
# Uso: Rscript desafio5.R   (en la carpeta con las 6 bases del D4, SU cartera.csv y los 3 archivos nuevos)
# Salidas: resultados_D5.csv (35 filas) y calidad_tasas.csv (11 filas)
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
par <- leer_csv("parametros_D5.csv", chr = c("fecha_valoracion", "inicio"))
FVAL   <- a_fecha(par$fecha_valoracion[1])
inicio <- a_fecha(par$inicio[1])
v      <- as.integer(a_num(par$ventana[1]))
lam    <- a_num(par$lambda[1]);      ga <- a_num(par$garch_alfa[1]);  gb <- a_num(par$garch_beta[1])
S0     <- a_num(par$s0[1]);          k_put <- a_num(par$k_put[1]);    Tm <- a_num(par[["t"]][1])
H      <- as.integer(a_num(par$horizonte_dias[1]))
Nbin   <- as.integer(a_num(par$n_binomial[1]))
n_mc   <- as.integer(a_num(par$n_mc[1])); semilla <- as.integer(a_num(par$semilla_mc[1]))
shock  <- a_num(par$shock_pb[1]) / 10000
DIAS_ANIO <- 252

# Cartera del D4: cartera.csv (si no existe, las filas de este RUT en carteras_D4.csv)
RUT <- "21688533-3"
if (file.exists("cartera.csv")) {
  cart <- leer_csv("cartera.csv", chr = "id")
} else {
  cart <- leer_csv("carteras_D4.csv", chr = c("rut", "id"))
  cart <- cart[gsub("[^0-9kK-]", "", rut) == RUT, .(id, peso)]
  if (!nrow(cart)) stop("No se encontro el RUT ", RUT, " en carteras_D4.csv")
}
cart[, peso := a_num(peso)]
cart <- cart[, .(peso = sum(peso)), by = id]
stopifnot(nrow(cart) > 0, abs(sum(cart$peso) - 1) < 1e-6)

# ---------------------------------------------------------------------------
# 1. CURVA: tasas_mercado.csv -> cotizaciones validas -> z continua -> Nelson-Siegel-Svensson
# ---------------------------------------------------------------------------
lin <- readLines("tasas_mercado.csv", warn = FALSE)
lin <- iconv(lin, "UTF-8", "ASCII", sub = "")                  # fuera BOM, tildes y otros no ASCII
lin <- lin[nzchar(trimws(lin)) & !grepl("^\\s*#", lin)]          # fuera comentarios del proveedor y lineas vacias
sep <- if (grepl(";", lin[1], fixed = TRUE)) ";" else if (grepl("\t", lin[1], fixed = TRUE)) "\t" else ","
dec <- if (sep != "," && any(grepl("[0-9],[0-9]", lin[-1]))) "," else "."
tm  <- fread(text = paste(lin, collapse = "\n"), sep = sep, dec = dec, colClasses = "character",
             data.table = TRUE, showProgress = FALSE)
setnames(tm, tolower(trimws(names(tm))))
if (!"version" %in% names(tm)) tm[, version := "1"]
FILAS_TASAS <- nrow(tm)
tm[, `:=`(instrumento = trimws(instrumento), plazo_n = a_num(plazo), version_n = a_num(version),
          estado_n = tolower(trimws(estado)))]
tm[is.na(version_n), version_n := 0]
tm[, pct_txt := grepl("%", tasa, fixed = TRUE)]
tm[, tasa_n := a_num(gsub("%", "", tasa, fixed = TRUE))]

# regla 1: si un instrumento aparece mas de una vez vale la version mas alta
tm[, ord := .I]
setorder(tm, instrumento, -version_n, -ord)
tm[, vieja := duplicated(instrumento)]
FILAS_VERSION_ANTIGUA <- sum(tm$vieja)
# regla 2: las cotizaciones que no estan en estado ok no se usan (entre las que quedan)
tm[, stale := !vieja & estado_n != "ok"]
FILAS_STALE <- sum(tm$stale)
us <- tm[!vieja & !stale & !is.na(tasa_n) & !is.na(plazo_n)]
TASAS_USADAS <- nrow(us)

# unidad del plazo -> anios
u <- tolower(trimws(us$unidad))
us[, uni := ifelse(grepl("^d", u), "dias", ifelse(grepl("^m", u), "meses", "anos"))]
us[, m := ifelse(uni == "dias", plazo_n / 365, ifelse(uni == "meses", plazo_n / 12, plazo_n))]
# escala de la tasa: porcentaje (se divide por 100) o fraccion. Una tasa del Tesoro mayor que 0,30
# como fraccion (30%) no existe: eso esta en porcentaje.
us[, en_pct := pct_txt | tasa_n > 0.30]
us[, y := ifelse(en_pct, tasa_n / 100, tasa_n)]
# convencion -> tasa cero continua z
cv <- tolower(trimws(us$convencion)); cv <- gsub("[ -]", "_", cv)
us[, conv := ifelse(grepl("efect", cv), "efectiva_anual",
              ifelse(grepl("semest", cv), "nominal_semestral",
              ifelse(grepl("trimest", cv), "nominal_trimestral",
              ifelse(grepl("mensual", cv), "nominal_mensual", "continua"))))]
us[, z := ifelse(conv == "efectiva_anual", log1p(y),
           ifelse(conv == "nominal_semestral", 2 * log1p(y / 2),
           ifelse(conv == "nominal_trimestral", 4 * log1p(y / 4),
           ifelse(conv == "nominal_mensual", 12 * log1p(y / 12), y))))]
setorder(us, m)
print(us[, .(instrumento, m = round(m, 4), conv, y, z = round(z, 6))])

# NSS: z(m) = b0 + b1 f1(m,t1) + b2 (f1(m,t1) - e^{-m/t1}) + b3 (f1(m,t2) - e^{-m/t2})
f1 <- function(m, tau) {
  x <- m / tau
  ifelse(x < 1e-8, 1 - x / 2, -expm1(-x) / x)          # limite 1 cuando m -> 0
}
base_nss <- function(m, t1, t2) {
  a <- f1(m, t1); b <- f1(m, t2)
  cbind(1, a, a - exp(-m / t1), b - exp(-m / t2))
}
grid1 <- seq(0.25, 5, by = 0.25)
grid2 <- seq(5.5, 20, by = 0.5)
mejor <- list(sse = Inf)
for (t1 in grid1) for (t2 in grid2) {
  Xm <- base_nss(us$m, t1, t2)
  b  <- lm.fit(Xm, us$z)$coefficients
  b[is.na(b)] <- 0
  sse <- sum((us$z - Xm %*% b)^2)
  if (sse < mejor$sse - 1e-18) mejor <- list(sse = sse, t1 = t1, t2 = t2, b = unname(b))   # empate: el primero
}
nss_b <- mejor$b; nss_t1 <- mejor$t1; nss_t2 <- mejor$t2
NSS_RMSE_PB <- sqrt(mejor$sse / nrow(us)) * 10000
zcur <- function(m) {
  m <- as.numeric(m)
  as.numeric(base_nss(m, nss_t1, nss_t2) %*% nss_b)
}
r_T <- zcur(Tm)
cat(sprintf("NSS: b=(%s) tau1=%.2f tau2=%.1f RMSE=%.3f pb  r_T=%.6f\n",
            paste(sprintf("%.5f", nss_b), collapse = ", "), nss_t1, nss_t2, NSS_RMSE_PB, r_T))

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
tc <- tc[fecha <= FVAL]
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
  d <- d[fecha <= FVAL]                                    # solo datos hasta la fecha de valoracion
  # ticker -> id vigente en la fecha (desde <= fecha <= hasta) dentro de la bolsa
  mb <- mae[bolsa == bol, .(ticker, desde, hasta, idn)]
  d[, idn := mb[d, on = .(ticker, desde <= fecha, hasta >= fecha), mult = "first", idn]]
  list(px = d, n_filas = n_filas, n_dup = n_dup, dias = dias)
}

cat("Leyendo precios de Santiago...\n")
scl <- procesar_precios("precios_SCL.csv", "SCL")
cat("Leyendo precios de Nueva York...\n")
nyc <- procesar_precios("precios_NYC.csv", "NYC")

dias <- sort(unique(c(scl$dias, nyc$dias)))              # dias habiles del fondo
dias <- dias[dias <= FVAL]                               # solo hasta la fecha de valoracion
nd <- length(dias)

px <- rbindlist(list(scl$px[!is.na(idn), .(idn, fecha, P = cierre, scl = TRUE)],
                     nyc$px[!is.na(idn), .(idn, fecha, P = cierre, scl = FALSE)]))
rm(scl, nyc); invisible(gc())

# ---------------------------------------------------------------------------
# 3. Salidas de bolsa: filas posteriores al ultimo_dia no cuentan; solo salidas <= valoracion
# ---------------------------------------------------------------------------
sal_ok <- sal[!is.na(idn) & !is.na(ultimo_dia) & ultimo_dia <= FVAL, .(idn, ultimo_dia, retorno_final)]
sal_ok <- sal_ok[!duplicated(idn)]
px[sal_ok, on = "idn", ult := i.ultimo_dia]
post <- !is.na(px$ult) & px$fecha > px$ult
px <- px[!post]
px[, ult := NULL]

# ---------------------------------------------------------------------------
# 4. Eventos: split (factor k) y dividendo (D) por emisor y fecha (solo hasta la valoracion)
# ---------------------------------------------------------------------------
ev <- ev[fecha <= FVAL]
ev[, idn := mae[ev, on = .(ticker, desde <= fecha, hasta >= fecha), mult = "first", idn]]
ev_ok <- ev[!is.na(idn)]
ev_ag <- ev_ok[, .(k = prod(ifelse(tipo == "SPLIT", valor, 1)),
                   D = sum(ifelse(tipo == "DIVIDENDO", valor, 0))), by = .(idn, fecha)]
px[ev_ag, on = .(idn, fecha), `:=`(k = i.k, D = i.D)]
px[is.na(k), k := 1]
px[is.na(D), D := 0]
idn_cart <- match(cart$id, ids_all)

# ---------------------------------------------------------------------------
# 5. Tipo de cambio: ultimo valor disponible anterior (o del mismo dia)
# ---------------------------------------------------------------------------
pos <- findInterval(dias, tc$fecha)
X_dia <- tc$clp[pmax(pos, 1L)]

# ---------------------------------------------------------------------------
# 6. Retornos en USD entre filas consecutivas de cada emisor, dos versiones:
#    total  r_t = ((P_t k_t + D_t)/X_t) / (P_t'/X_t') - 1   (con dividendos)
#    precio r_t = ((P_t k_t      )/X_t) / (P_t'/X_t') - 1   (cuota sin dividendos)
# ---------------------------------------------------------------------------
setorder(px, idn, fecha)
n_px <- nrow(px)
X <- rep(1, n_px)
isc <- which(px$scl)
X[isc] <- X_dia[match(px$fecha[isc], dias)]
val_t <- (px$P * px$k + px$D) / X
val_p <- (px$P * px$k) / X
base  <- px$P / X
mismo <- c(FALSE, px$idn[-1L] == px$idn[-n_px])
prev  <- c(NA_real_, base[-n_px])
r_t <- val_t / prev - 1
r_p <- val_p / prev - 1
r_t[!mismo] <- NA_real_
r_p[!mismo] <- NA_real_
rr <- data.table(idn = px$idn, fecha = px$fecha, r_t = r_t, r_p = r_p)[!is.na(r_t)]
rm(px, X, val_t, val_p, base, prev, r_t, r_p, mismo); invisible(gc())

# retorno final de los emisores que salen (igual en ambas versiones)
k_sig <- findInterval(sal_ok$ultimo_dia, dias) + 1L
ok <- k_sig <= nd
rr_sal <- data.table(idn = sal_ok$idn[ok], fecha = dias[k_sig[ok]],
                     r_t = sal_ok$retorno_final[ok], r_p = sal_ok$retorno_final[ok])
rr_sal <- rr_sal[!is.na(r_t)]
rr <- rbindlist(list(rr, rr_sal))

# ---------------------------------------------------------------------------
# 7. Retorno diario de la cartera (pesos fijos, como en el D4), total y sin dividendos
# ---------------------------------------------------------------------------
rr[, w := cart$peso[match(idn, idn_cart)]]
cp <- rr[!is.na(w), .(rt = sum(r_t * w), rpx = sum(r_p * w)), by = fecha]
rt_dia <- numeric(nd); rp_dia <- numeric(nd)
ip <- match(cp$fecha, dias)
rt_dia[ip] <- cp$rt
rp_dia[ip] <- cp$rpx
rm(rr, cp); invisible(gc())

use <- dias >= inicio
fechas <- dias[use]
rt <- rt_dia[use]                    # cartera con dividendos
rp <- rp_dia[use]                    # cuota sin dividendos (la que se usa para las sigmas)
n  <- length(rp)
cat("Ultimo dia de datos usado:", dstr(fechas[n]), " | dias de la muestra:", n, "\n")
stopifnot(fechas[n] <= FVAL)

# ---------------------------------------------------------------------------
# 2b. SUBYACENTE: q, sigma historica, EWMA y GARCH del horizonte (cuota sin dividendos)
# ---------------------------------------------------------------------------
# q = ln(1 + suma de d_t) en los ultimos 252 dias; d_t = parte del retorno diario que viene de dividendos
u252 <- (max(1L, n - 252L + 1L)):n
d_t  <- rt[u252] - rp[u252]
Q_DIV <- log1p(sum(d_t))
# sigma historica: desv. estandar muestral de los ultimos `ventana` retornos de precio x sqrt(252)
ult <- (n - v + 1L):n
sig_hist <- sd(rp[ult]) * sqrt(DIAS_ANIO)
# RiskMetrics y GARCH(1,1) como en el D4 (arranque: varianza de la primera ventana, media cero)
s0 <- var(rp[1:v])
omega <- (1 - ga - gb) * s0
sig2_g <- sig2_rm <- numeric(n + 1L)
sig2_g[v + 1L] <- s0; sig2_rm[v + 1L] <- s0
for (t in (v + 2L):(n + 1L)) {
  sig2_g[t]  <- omega + ga * rp[t - 1L]^2 + gb * sig2_g[t - 1L]
  sig2_rm[t] <- lam * sig2_rm[t - 1L] + (1 - lam) * rp[t - 1L]^2
}
sig_ewma <- sqrt(DIAS_ANIO * sig2_rm[n + 1L])
# varianza diaria esperada: E[s2_{n+k}] = s0 + (a+b)^(k-1) (s2_{n+1} - s0); promedio de los H dias
kk <- seq_len(H)
var_h_dia <- s0 + (ga + gb)^(kk - 1) * (sig2_g[n + 1L] - s0)
sig_garch <- sqrt(DIAS_ANIO * mean(var_h_dia))
cat(sprintf("n=%d q=%.5f sig_hist=%.5f sig_ewma=%.5f sig_garch=%.5f\n", n, Q_DIV, sig_hist, sig_ewma, sig_garch))

# ---------------------------------------------------------------------------
# 3. OPCIONES europeas sobre la cuota (S0, K = k_put S0, plazo T, tasa r = z(T), dividendo q)
# ---------------------------------------------------------------------------
K <- k_put * S0
bs <- function(S, K, r, q, sg, T) {
  d1 <- (log(S / K) + (r - q + sg^2 / 2) * T) / (sg * sqrt(T))
  d2 <- d1 - sg * sqrt(T)
  list(put  = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1),
       call = S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2),
       d1 = d1, d2 = d2)
}
b0 <- bs(S0, K, r_T, Q_DIV, sig_garch, Tm)
BS_PUT <- b0$put; BS_CALL <- b0$call
PARIDAD <- BS_CALL - BS_PUT - (S0 * exp(-Q_DIV * Tm) - K * exp(-r_T * Tm))
# binomial CRR (put europea)
dt <- Tm / Nbin
uu <- exp(sig_garch * sqrt(dt)); dd <- 1 / uu
pp <- (exp((r_T - Q_DIV) * dt) - dd) / (uu - dd)
j  <- 0:Nbin
V  <- pmax(K - S0 * uu^(2 * j - Nbin), 0)
disc <- exp(-r_T * dt)
for (i in Nbin:1) V <- disc * (pp * V[2:(i + 1)] + (1 - pp) * V[1:i])
BIN_PUT <- V[1]
# Monte Carlo antitetico: n_mc/2 normales; cada par promedia los pagos con +Z y -Z
set.seed(semilla)
nh <- n_mc %/% 2L
Z  <- rnorm(nh)
drift <- (r_T - Q_DIV - sig_garch^2 / 2) * Tm
st <- sig_garch * sqrt(Tm)
pay <- (pmax(K - S0 * exp(drift + st * Z), 0) + pmax(K - S0 * exp(drift - st * Z), 0)) / 2
MC_PUT <- exp(-r_T * Tm) * mean(pay)
MC_SE  <- exp(-r_T * Tm) * sd(pay) / sqrt(nh)
# griegas de la put
PUT_DELTA <- -exp(-Q_DIV * Tm) * pnorm(-b0$d1)
PUT_GAMMA <- exp(-Q_DIV * Tm) * dnorm(b0$d1) / (S0 * sig_garch * sqrt(Tm))
PUT_VEGA  <- S0 * exp(-Q_DIV * Tm) * dnorm(b0$d1) * sqrt(Tm) / 100       # por 1 punto porcentual de sigma
PROB_EJERCICIO <- pnorm(-b0$d2)
# sensibilidad a sigma
BS_PUT_SIGMA_HIST <- bs(S0, K, r_T, Q_DIV, sig_hist, Tm)$put
BS_PUT_SIGMA_EWMA <- bs(S0, K, r_T, Q_DIV, sig_ewma, Tm)$put
# perdida maxima cubierta (la prima se financia al plazo)
PERDIDA_MAX <- (S0 - K + BS_PUT * exp(r_T * Tm)) / S0
# collar de costo cero: strike de la call vendida (> S0) cuyo precio iguala al de la put
fcol <- function(Kc) bs(S0, Kc, r_T, Q_DIV, sig_garch, Tm)$call - BS_PUT
COLLAR_K <- uniroot(fcol, c(S0, S0 * 20), tol = 1e-12, extendInt = "no")$root
cat(sprintf("put=%.5f call=%.5f paridad=%.2e bin=%.5f mc=%.5f (se %.5f) Kc=%.4f\n",
            BS_PUT, BS_CALL, PARIDAD, BIN_PUT, MC_PUT, MC_SE, COLLAR_K))

# ---------------------------------------------------------------------------
# 4. BONOS vigentes: flujos, valor con la curva NSS, duracion, convexidad, DV01 y shock
# ---------------------------------------------------------------------------
bo <- leer_csv("bonos_fondo.csv", chr = c("bono", "vencimiento"))
bo[, `:=`(nom = a_num(nominal_usd_mm), cup = a_num(cupon_anual_pct), fr = a_num(frecuencia), ven = a_fecha(vencimiento))]
BONOS_VENCIDOS <- sum(bo$ven <= FVAL, na.rm = TRUE)
bv <- bo[!is.na(ven) & ven > FVAL]
N_BONOS <- nrow(bv)
sumar_meses <- function(dias, k) {                   # dias (enteros) + k meses, con el dia ajustado a fin de mes
  f <- as.Date(dias, origin = "1970-01-01")
  y <- as.integer(format(f, "%Y")); m <- as.integer(format(f, "%m")); d <- as.integer(format(f, "%d"))
  mm <- (m - 1L) + k
  y2 <- y + mm %/% 12L; m2 <- mm %% 12L + 1L
  ult <- as.integer(format(as.Date(sprintf("%04d-%02d-01", y2 + (m2 == 12L), ifelse(m2 == 12L, 1L, m2 + 1L))) - 1, "%d"))
  as.integer(as.Date(sprintf("%04d-%02d-%02d", y2, m2, pmin(d, ult))))
}
flujos <- rbindlist(lapply(seq_len(N_BONOS), function(i) {
  b <- bv[i]
  paso <- 12 / b$fr
  kmax <- ceiling((b$ven - FVAL) / (paso * 28)) + 2
  fechas <- sumar_meses(rep(b$ven, kmax + 1L), -paso * (0:kmax))
  fechas <- fechas[fechas > FVAL]
  cf <- rep(b$nom * b$cup / 100 / b$fr, length(fechas))
  cf[fechas == b$ven] <- cf[fechas == b$ven] + b$nom
  data.table(bono = b$bono, t = (fechas - FVAL) / 365, cf = cf)
}))
valor <- function(shift = 0) sum(flujos$cf * exp(-(zcur(flujos$t) + shift) * flujos$t))
h <- 0.0001
V0 <- valor(0); Vm <- valor(-h); Vp <- valor(h)
DUR  <- (Vm - Vp) / (2 * V0 * h)
CONV <- (Vp + Vm - 2 * V0) / (V0 * h^2)
DV01 <- (Vm - Vp) / 2
CAMBIO_REAL <- valor(shock) / V0 - 1
CAMBIO_DUR  <- -DUR * shock
CAMBIO_DC   <- -DUR * shock + 0.5 * CONV * shock^2
cat(sprintf("bonos vigentes=%d valor=%.5f D=%.4f C=%.3f DV01=%.5f shock real=%.5f dur=%.5f dur+conv=%.5f\n",
            N_BONOS, V0, DUR, CONV, DV01, CAMBIO_REAL, CAMBIO_DUR, CAMBIO_DC))

# ---------------------------------------------------------------------------
# 5. ESCRIBIR resultados_D5.csv y calidad_tasas.csv (punto decimal, fracciones)
# ---------------------------------------------------------------------------
fmt <- function(x) sprintf("%.15g", x)
res <- data.table(
  metrica = c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3", "NSS_TAU1", "NSS_TAU2", "NSS_RMSE_PB", "R_T",
              "N_DIAS_HIST", "Q_DIVIDENDOS", "SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T", "BS_PUT", "BS_CALL",
              "PARIDAD", "BIN_PUT", "MC_PUT", "MC_SE", "PUT_DELTA", "PUT_GAMMA", "PUT_VEGA", "PROB_EJERCICIO",
              "BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA", "PERDIDA_MAX_CUBIERTA", "COLLAR_K_CALL",
              "N_BONOS_VIGENTES", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "DV01",
              "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV"),
  valor = fmt(c(nss_b, nss_t1, nss_t2, NSS_RMSE_PB, r_T, n, Q_DIV, sig_hist, sig_ewma, sig_garch, BS_PUT, BS_CALL,
                PARIDAD, BIN_PUT, MC_PUT, MC_SE, PUT_DELTA, PUT_GAMMA, PUT_VEGA, PROB_EJERCICIO,
                BS_PUT_SIGMA_HIST, BS_PUT_SIGMA_EWMA, PERDIDA_MAX, COLLAR_K,
                N_BONOS, V0, DUR, CONV, DV01, CAMBIO_REAL, CAMBIO_DUR, CAMBIO_DC)))
stopifnot(nrow(res) == 35)
fwrite(res, "resultados_D5.csv", quote = FALSE)

cal <- data.table(
  indicador = c("FILAS_TASAS", "FILAS_VERSION_ANTIGUA", "FILAS_STALE", "TASAS_USADAS", "TASAS_EN_PORCENTAJE",
                "PLAZOS_EN_DIAS", "PLAZOS_EN_MESES", "TASAS_CONTINUAS", "TASAS_EFECTIVAS",
                "TASAS_NOMINAL_SEMESTRAL", "BONOS_VENCIDOS"),
  valor = c(FILAS_TASAS, FILAS_VERSION_ANTIGUA, FILAS_STALE, TASAS_USADAS, sum(us$en_pct),
            sum(us$uni == "dias"), sum(us$uni == "meses"), sum(us$conv == "continua"),
            sum(us$conv == "efectiva_anual"), sum(us$conv == "nominal_semestral"), BONOS_VENCIDOS))
stopifnot(nrow(cal) == 11)
fwrite(cal, "calidad_tasas.csv", quote = FALSE)
print(res); print(cal)
cat(sprintf("Listo en %.1f minutos. Archivos: resultados_D5.csv, calidad_tasas.csv\n",
            as.numeric(difftime(Sys.time(), t_ini, units = "mins"))))
