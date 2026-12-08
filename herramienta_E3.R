# =============================================================================
# Programación en Finanzas (FIN443) - UAI 2026 - Examen E3, Parte B
# Herramienta de riesgo: une en un solo comando las piezas del D4, D5 y D6.
# Autor: Mateo Campos (RUT 21570546-3)
# -----------------------------------------------------------------------------
# Uso (desde la carpeta del repositorio):
#   Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Ejemplo:
#   Rscript herramienta_E3.R ../base_E3 21570546-3 salida
#
# Qué hace:
#   1. Toma la cartera del RUT desde <carpeta_datos>/carteras_E3.csv.
#   2. Copia las bases a una carpeta temporal de trabajo (la carpeta de datos
#      no se modifica nunca) y escribe ahí cartera.csv (id,peso).
#   3. Ejecuta, en ese orden, mis programas de los desafíos 4, 5 y 6
#      (codigo/desafio4.R, codigo/desafio5.R, codigo/desafio6.R), cada uno en
#      su propio proceso de R.
#   4. Junta las 30 métricas pedidas en <carpeta_salida>/resultados_E3.csv
#      (metrica,valor; punto decimal; fracciones) y deja las salidas completas
#      de cada desafío en <carpeta_salida>/detalle/.
# Solo R base: no instala ni usa paquetes. Sin rutas fijas de ningún computador.
# =============================================================================

t0 <- Sys.time()
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3) {
  stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>", call. = FALSE)
}
DATOS  <- args[1]
RUT    <- args[2]
SALIDA <- args[3]

# ---- 1. Dónde está esta herramienta (para encontrar codigo/) ---------------
# Rscript pasa la ruta del script como --file=...; así la herramienta funciona
# aunque se llame desde otra carpeta.
arg_file <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
DIR_HERR <- if (length(arg_file)) dirname(normalizePath(sub("^--file=", "", arg_file[1]))) else getwd()
DIR_COD  <- file.path(DIR_HERR, "codigo")
PIEZAS   <- file.path(DIR_COD, c("desafio4.R", "desafio5.R", "desafio6.R"))
if (!all(file.exists(PIEZAS))) stop("No encuentro codigo/desafio4.R, desafio5.R y desafio6.R junto a la herramienta.", call. = FALSE)

# ---- 2. Revisar los datos ----------------------------------------------------
if (!dir.exists(DATOS)) stop("No existe la carpeta de datos: ", DATOS, call. = FALSE)
DATOS <- normalizePath(DATOS)
ARCHIVOS <- c("maestro_emisores.csv", "precios_SCL.csv", "precios_NYC.csv", "tipo_cambio.csv",
              "eventos_corporativos.csv", "salidas_de_bolsa.csv", "parametros_riesgo.csv",
              "tasas_mercado.csv", "bonos_fondo.csv", "parametros_D5.csv",
              "tbill_3m.csv", "parametros_D6.csv", "carteras_E3.csv")
faltan <- ARCHIVOS[!file.exists(file.path(DATOS, ARCHIVOS))]
if (length(faltan)) stop("Faltan archivos en la carpeta de datos: ", paste(faltan, collapse = ", "), call. = FALSE)

# ---- 3. La cartera del RUT ---------------------------------------------------
# Se comparan RUT sin puntos ni espacios y con la K en mayúscula, para que
# 21.570.546-3 y 21570546-3 sean el mismo.
norm_rut <- function(x) toupper(gsub("[. ]", "", trimws(x)))
carteras <- read.csv(file.path(DATOS, "carteras_E3.csv"), colClasses = "character")
cart <- carteras[norm_rut(carteras$rut) == norm_rut(RUT), c("id", "peso")]
if (nrow(cart) == 0) stop("El RUT ", RUT, " no está en carteras_E3.csv", call. = FALSE)
cart$peso <- as.numeric(cart$peso)
if (abs(sum(cart$peso) - 1) > 1e-6) message("AVISO: los pesos de la cartera suman ", sum(cart$peso))
message(sprintf("Cartera del RUT %s: %d emisores.", RUT, nrow(cart)))

# ---- 4. Carpeta de trabajo temporal (la de datos no se toca) ----------------
TRABAJO <- file.path(tempdir(), paste0("E3_trabajo_", format(Sys.time(), "%H%M%S")))
dir.create(TRABAJO, recursive = TRUE, showWarnings = FALSE)
ok_copia <- file.copy(file.path(DATOS, ARCHIVOS), TRABAJO, overwrite = TRUE)
if (!all(ok_copia)) stop("No pude copiar los datos a la carpeta de trabajo.", call. = FALSE)
write.csv(cart, file.path(TRABAJO, "cartera.csv"), row.names = FALSE, quote = FALSE)

dir.create(SALIDA, recursive = TRUE, showWarnings = FALSE)
SALIDA  <- normalizePath(SALIDA)
DETALLE <- file.path(SALIDA, "detalle")
dir.create(DETALLE, showWarnings = FALSE)

# ---- 5. Ejecutar las tres piezas ---------------------------------------------
RSCRIPT <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
dir_orig <- getwd()
on.exit(setwd(dir_orig), add = TRUE)
for (i in seq_along(PIEZAS)) {
  nombre <- basename(PIEZAS[i])
  message("Ejecutando ", nombre, " ...")
  log <- file.path(DETALLE, sub("\\.R$", "_log.txt", nombre))
  err <- file.path(DETALLE, sub("\\.R$", "_avisos.txt", nombre))
  setwd(TRABAJO)
  st <- system2(RSCRIPT, shQuote(PIEZAS[i]), stdout = log, stderr = err)
  setwd(dir_orig)
  if (!identical(as.integer(st), 0L)) stop(nombre, " terminó con error; revise ", err, call. = FALSE)
}

# ---- 6. Juntar las 30 métricas -----------------------------------------------
leer <- function(f) {
  x <- read.csv(file.path(TRABAJO, f), stringsAsFactors = FALSE)
  setNames(as.numeric(x$valor), x$metrica)
}
todo <- c(leer("riesgo.csv"), leer("resultados_D5.csv"), leer("resultados_D6.csv"))
METRICAS <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL",
              "BT_INCUMPL_HIST", "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO",
              "R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL",
              "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL",
              "T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA",
              "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")
falta_m <- METRICAS[!METRICAS %in% names(todo) | is.na(todo[METRICAS])]
if (length(falta_m)) stop("No se calcularon: ", paste(falta_m, collapse = ", "), call. = FALSE)
valores <- todo[METRICAS]

# Se escribe a mano para controlar el formato: punto decimal y 15 cifras.
con <- file(file.path(SALIDA, "resultados_E3.csv"), open = "w")
writeLines("metrica,valor", con)
writeLines(paste(METRICAS, sprintf("%.15g", valores), sep = ","), con)
close(con)

# Salidas completas de cada desafío, para revisar o explicar cualquier cifra.
for (f in c("riesgo.csv", "calidad_datos.csv", "backtest.csv", "resultados_D5.csv",
            "calidad_tasas.csv", "resultados_D6.csv", "calidad_D6.csv", "cartera.csv")) {
  if (file.exists(file.path(TRABAJO, f))) file.copy(file.path(TRABAJO, f), DETALLE, overwrite = TRUE)
}
unlink(TRABAJO, recursive = TRUE)

# ---- 7. Resumen en pantalla --------------------------------------------------
print(data.frame(metrica = METRICAS, valor = format(signif(unname(valores), 7), scientific = FALSE, drop0trailing = TRUE)), row.names = FALSE)
message(sprintf("Listo en %.1f segundos. Escribí %s",
                as.numeric(difftime(Sys.time(), t0, units = "secs")),
                file.path(SALIDA, "resultados_E3.csv")))
