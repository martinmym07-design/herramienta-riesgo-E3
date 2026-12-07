# =============================================================================
# FIN443 - E3 Parte B: herramienta de riesgo de cartera (D4 + D5 + D6 en un comando)
# Nombre: Martin Andres Munoz Hernandez   RUT: 21688533-3
# Uso:  Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Escribe <carpeta_salida>/resultados_E3.csv (metrica,valor) con las 30 metricas de metricas_E3.csv,
# mas las salidas completas de cada desafio. No modifica la carpeta de datos: trabaja en una carpeta
# temporal con copias de los archivos. No usa rutas fijas de ningun computador.
# =============================================================================
t_ini <- Sys.time()
a <- commandArgs(trailingOnly = TRUE)
if (length(a) < 3) {   # para usar con Source en RStudio: edite aqui las 3 lineas (con Rscript use los argumentos)
  a <- c("base_E3", "21688533-3", "salida")
  message("Sin argumentos: usando carpeta_datos = ", a[1], ", RUT = ", a[2], ", carpeta_salida = ", a[3])
}
datos <- normalizePath(a[1], mustWork = TRUE)
rut   <- toupper(gsub("[^0-9kK-]", "", a[2]))
dir.create(a[3], recursive = TRUE, showWarnings = FALSE)
sal   <- normalizePath(a[3], mustWork = TRUE)

# carpeta de las piezas (junto a este script)
args_all <- commandArgs(trailingOnly = FALSE)
f <- sub("^--file=", "", args_all[grep("^--file=", args_all)])
aqui <- if (length(f)) dirname(normalizePath(f[1])) else getwd()
piezas <- file.path(aqui, "piezas")
for (p in c("desafio4.R", "desafio5.R", "desafio6.R"))
  if (!file.exists(file.path(piezas, p))) stop("Falta piezas/", p)

# --- 1. carpeta de trabajo temporal con copia de los datos ------------------------------------
req <- c("maestro_emisores.csv", "precios_SCL.csv", "precios_NYC.csv", "tipo_cambio.csv",
         "eventos_corporativos.csv", "salidas_de_bolsa.csv", "parametros_riesgo.csv",
         "tasas_mercado.csv", "bonos_fondo.csv", "parametros_D5.csv", "tbill_3m.csv",
         "parametros_D6.csv", "carteras_E3.csv")
falta <- req[!file.exists(file.path(datos, req))]
if (length(falta)) stop("Faltan archivos de datos: ", paste(falta, collapse = ", "))
trab <- tempfile("e3_trabajo_"); dir.create(trab)
ok <- file.copy(file.path(datos, req), trab)
if (!all(ok)) stop("No pude copiar los datos a la carpeta temporal")

# --- 2. cartera del RUT -------------------------------------------------------------------------
ct <- read.csv(file.path(datos, "carteras_E3.csv"), colClasses = "character", strip.white = TRUE)
names(ct) <- tolower(trimws(names(ct)))
ct$rutn <- toupper(gsub("[^0-9kK-]", "", ct$rut))
mi <- ct[ct$rutn == rut, c("id", "peso")]
if (!nrow(mi)) stop("No se encontro el RUT ", rut, " en carteras_E3.csv")
mi$peso <- as.numeric(gsub(",", ".", mi$peso))
cat(sprintf("RUT %s: %d emisores, suma de pesos %.4f\n", rut, nrow(mi), sum(mi$peso)))
write.csv(mi, file.path(trab, "cartera.csv"), row.names = FALSE, quote = FALSE)

# --- 3. correr D4, D5 y D6 (cada uno en su proceso, en la carpeta temporal) --------------------
rscript <- file.path(R.home("bin"), "Rscript")
corre <- function(pieza, salida_esperada) {
  t0 <- Sys.time()
  cat(sprintf("[%s] corriendo %s ...\n", format(Sys.time(), "%H:%M:%S"), pieza))
  old <- setwd(trab); on.exit(setwd(old), add = TRUE)
  log <- system2(rscript, shQuote(file.path(piezas, pieza)), stdout = TRUE, stderr = TRUE)
  st <- attr(log, "status"); if (is.null(st)) st <- 0L
  writeLines(log, file.path(sal, sub("\\.R$", ".log", pieza)))
  if (st != 0L || !file.exists(salida_esperada))
    stop(pieza, " fallo (codigo ", st, "). Ultimas lineas:\n", paste(tail(log, 8), collapse = "\n"))
  cat(sprintf("          %s listo en %.1f min\n", pieza, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
corre("desafio4.R", file.path(trab, "riesgo.csv"))
corre("desafio5.R", file.path(trab, "resultados_D5.csv"))
corre("desafio6.R", file.path(trab, "resultados_D6.csv"))

# --- 4. las 30 metricas en el orden de metricas_E3.csv -----------------------------------------
mk <- file.path(datos, "metricas_E3.csv")
orden <- c("N_DIAS","RET_ACUM","VAR_HIST","ES_HIST","VAR_NORMAL","ES_NORMAL","BT_INCUMPL_HIST","KUPIEC_PVALOR",
  "CHRIST_PVALOR_CC","BETA_MERCADO","R_T","Q_DIVIDENDOS","SIGMA_HIST","BS_PUT","PUT_DELTA","COLLAR_K_CALL",
  "VALOR_BONOS","DURACION_MOD","CONVEXIDAD","CAMBIO_SHOCK_REAL","T_CLASICO","T_NW","ALFA_ANUAL","T_ALFA_NW",
  "GARCH_ALFA","GARCH_BETA","QLIKE_HIST","QLIKE_EWMA","QLIKE_GARCH","MEJOR_MODELO")
if (file.exists(mk)) { m <- read.csv(mk, colClasses = "character")$metrica; if (length(m) == 30) orden <- m }
lee <- function(f) { d <- read.csv(file.path(trab, f), colClasses = "character"); setNames(d[[2]], d[[1]]) }
todo <- c(lee("riesgo.csv"), lee("resultados_D5.csv"), lee("resultados_D6.csv"))
if (any(!orden %in% names(todo))) stop("Faltan metricas: ", paste(setdiff(orden, names(todo)), collapse = ", "))
res <- data.frame(metrica = orden, valor = unname(todo[orden]), stringsAsFactors = FALSE)
write.csv(res, file.path(sal, "resultados_E3.csv"), row.names = FALSE, quote = FALSE)

# salidas completas de cada desafio (sin datos del curso)
for (g in c("riesgo.csv", "calidad_datos.csv", "backtest.csv", "resultados_D5.csv", "calidad_tasas.csv",
            "resultados_D6.csv", "calidad_D6.csv", "cartera.csv"))
  if (file.exists(file.path(trab, g))) file.copy(file.path(trab, g), file.path(sal, g), overwrite = TRUE)
unlink(trab, recursive = TRUE)   # (no usar on.exit aqui: con Source se ejecutaria de inmediato)
cat(sprintf("Listo en %.1f minutos. Resultado: %s\n", as.numeric(difftime(Sys.time(), t_ini, units = "mins")),
            file.path(sal, "resultados_E3.csv")))
