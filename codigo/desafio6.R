# =============================================================================
# Desafío 6 - ¿habilidad o suerte? ¿Qué modelo de riesgo pronostica mejor?
# Mateo Campos - RUT 21.570.546-3
# Programación en Finanzas (FIN443) - UAI - Magíster en Finanzas 2026
#
# Uso:  Rscript desafio6.R        (sin argumentos, en la carpeta con los datos)
#
# Lee las 6 bases del D4, cartera.csv, tbill_3m.csv y parametros_D6.csv de la
# carpeta actual, y escribe resultados_D6.csv (25 filas) y calidad_D6.csv (4).
# Sólo R base: sin paquetes, sin setwd(), sin rutas propias, sin source().
# -----------------------------------------------------------------------------
# LO QUE TRAE MAL EL ARCHIVO DEL PROVEEDOR (detectado abriéndolo antes de programar)
#   1. Las fechas vienen en MM/DD/AAAA, no en ISO como el resto de las bases.
#      Leídas como DD/MM fallan 2.237 de 3.694 filas; como MM/DD, ninguna.
#   2. 33 filas traen un punto en vez de un número: es como el proveedor marca
#      "sin cotización". Hay que descartarlas ANTES de arrastrar.
#   3. No hay un dato para cada día del fondo: el archivo sólo trae días hábiles
#      de EE.UU. y el fondo también opera en Santiago. De ahí el arrastre.
#   Las tres cosas se miden en calidad_D6.csv.
# =============================================================================
t0 <- Sys.time()
avisos <- character(0)
avisar <- function(...) { m <- paste0(...); avisos <<- c(avisos, m); cat("AVISO: ", m, "\n", sep = "") }

# --- parámetros --------------------------------------------------------------
p <- read.csv("parametros_D6.csv", stringsAsFactors = FALSE)
INICIO <- as.integer(as.Date(trimws(as.character(p$inicio[1]))))
FIN_IS <- as.integer(as.Date(trimws(as.character(p$fin_estimacion[1]))))
ALFA   <- as.numeric(p$alfa[1])
if (ALFA > 1) { ALFA <- ALFA / 100; avisar("alfa venía en porcentaje (", p$alfa[1], "); se usa ", ALFA, ".") }
# alfa es el NIVEL DE CONFIANZA (0,99 en el archivo público). Si llegara como la
# cola (0,01), las dos lecturas describen el mismo VaR, así que se convierte en
# vez de producir un VaR al 1 % de confianza, que no significa nada.
if (ALFA < 0.5) { avisar("alfa llegó como cola (", ALFA, "); se usa el nivel de confianza ", 1 - ALFA, "."); ALFA <- 1 - ALFA }
VENT   <- as.integer(p$ventana[1])
LAMBDA <- as.numeric(p$lambda[1])
G_A_D4 <- as.numeric(p$garch_alfa_d4[1])
G_B_D4 <- as.numeric(p$garch_beta_d4[1])
Z      <- qnorm(ALFA)
if (is.na(INICIO) || is.na(FIN_IS)) stop("No pude leer inicio / fin_estimacion de parametros_D6.csv")
if (FIN_IS <= INICIO) stop("fin_estimacion debe ser posterior a inicio.")

cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))

# =============================================================================
# 1. LECTOR DEL DESAFIO 4 (reglas 1 a 7, sin cambios)
# =============================================================================
# 1.1 Precios. scan() con dec="," lee el formato chileno sin conversión posterior.
leer_precios <- function(archivo, sep, dec, fmt) {
  if (!file.exists(archivo)) stop("Falta el archivo ", archivo)
  s <- scan(archivo, what = list(f = "", t = "", p = 0, NULL, v = 0L), sep = sep, dec = dec,
            skip = 1, quote = "\"", quiet = TRUE, fill = TRUE, na.strings = c("", "NA"))
  fu <- unique(s$f)
  list(fecha = as.integer(as.Date(fu, fmt))[match(s$f, fu)],
       tk = s$t, px = s$p, ver = s$v, n = length(s$f))
}
scl <- leer_precios("precios_SCL.csv", ";", ",", "%d/%m/%Y")
nyc <- leer_precios("precios_NYC.csv", ",", ".", "%Y-%m-%d")
fecha <- c(scl$fecha, nyc$fecha); tk_ch <- c(scl$tk, nyc$tk)
px    <- c(scl$px,    nyc$px);    ver   <- c(scl$ver, nyc$ver)
esSCL <- c(rep(TRUE, scl$n), rep(FALSE, nyc$n))
rm(scl, nyc); invisible(gc())
tk_niv <- sort(unique(tk_ch)); tk <- match(tk_ch, tk_niv); rm(tk_ch); invisible(gc())

# 1.2 Días hábiles del fondo: todas las fechas de cualquiera de las dos bolsas.
dias <- sort(unique(fecha)); DIAS_FONDO <- length(dias)

mae <- read.csv("maestro_emisores.csv", colClasses = "character")
mae$desde_i <- as.integer(as.Date(trimws(mae$desde)))
mae$hasta_i <- as.integer(as.Date(trimws(mae$hasta)))
id_niv <- sort(unique(mae$id))
tc <- read.csv("tipo_cambio.csv", sep = ";", dec = ",", colClasses = c("character", "numeric"))
tc_f <- as.integer(as.Date(trimws(tc[[1]]), "%d-%m-%Y"))
o <- order(tc_f); tc_f <- tc_f[o]; tc_v <- tc[[2]][o]
ev <- read.csv("eventos_corporativos.csv", colClasses = c("character","character","character","numeric"))
ev$fecha_i <- as.integer(as.Date(trimws(ev$fecha)))
sal <- read.csv("salidas_de_bolsa.csv", sep = ";", dec = ",",
                colClasses = c("character","character","character","numeric"))
sal$ultimo_i <- as.integer(as.Date(trimws(sal$ultimo_dia)))

# 2.1 Regla 2: si un par fecha-ticker se repite, manda la version más alta.
o <- order(tk, fecha, ver)
fecha <- fecha[o]; tk <- tk[o]; px <- px[o]; esSCL <- esSCL[o]
rm(o, ver); invisible(gc())
N <- length(tk)
dup <- c(tk[-N] == tk[-1] & fecha[-N] == fecha[-1], FALSE)
keep <- !dup; rm(dup); invisible(gc())
fecha <- fecha[keep]; tk <- tk[keep]; px <- px[keep]; esSCL <- esSCL[keep]
rm(keep, N); invisible(gc())

# 2.2 Regla 3: ticker -> emisor vigente en esa fecha, con clave compuesta.
K <- 10000000
m_tk <- match(mae$ticker, tk_niv); usa <- !is.na(m_tk)
mk <- m_tk[usa] * K + mae$desde_i[usa]; mh <- mae$hasta_i[usa]; mid <- match(mae$id[usa], id_niv)
o <- order(mk); mk <- mk[o]; mh <- mh[o]; mid <- mid[o]
asignar_id <- function(tk_v, fecha_v) {
  i <- findInterval(tk_v * K + fecha_v, mk)
  r <- rep(NA_integer_, length(i)); ok <- i > 0
  ok[ok] <- (mk[i[ok]] %/% K == tk_v[ok]) & (fecha_v[ok] <= mh[i[ok]])
  r[ok] <- mid[i[ok]]; r
}
emi <- asignar_id(tk, fecha)
val <- !is.na(emi)
if (any(!val)) avisar(sum(!val), " filas de precios no corresponden a ningún emisor vigente en su fecha; se descartan.")
fecha <- fecha[val]; px <- px[val]; esSCL <- esSCL[val]; emi <- emi[val]
rm(val, tk); invisible(gc())

# 2.3 Regla 4: nada después del último día cotizado.
sal_i <- match(sal$id, id_niv)
ult <- rep(NA_integer_, length(id_niv)); ult[sal_i[!is.na(sal_i)]] <- sal$ultimo_i[!is.na(sal_i)]
post <- !is.na(ult[emi]) & fecha > ult[emi]
fecha <- fecha[!post]; px <- px[!post]; esSCL <- esSCL[!post]; emi <- emi[!post]
rm(post); invisible(gc())

# 3.1 Regla 5: tipo de cambio del día; si falta, el último disponible anterior.
j <- findInterval(dias, tc_f)
tc_dia <- rep(NA_real_, DIAS_FONDO); tc_dia[j > 0] <- tc_v[j[j > 0]]
if (anyNA(tc_dia)) avisar(sum(is.na(tc_dia)), " días del fondo son anteriores al primer tipo de cambio.")

# 3.2 Eventos -> emisor. Varios splits el mismo día se multiplican; los dividendos se suman.
ev_tk <- match(ev$ticker, tk_niv); ev_ok <- !is.na(ev_tk)
ev_emi <- rep(NA_integer_, nrow(ev)); ev_emi[ev_ok] <- asignar_id(ev_tk[ev_ok], ev$fecha_i[ev_ok])
ev_ok <- !is.na(ev_emi)
es_split <- ev_ok & toupper(trimws(ev$tipo)) == "SPLIT"
es_divi  <- ev_ok & toupper(trimws(ev$tipo)) == "DIVIDENDO"
cart_i <- match(cart$id, id_niv)
if (anyNA(cart_i)) stop("Hay ids de cartera.csv que no están en maestro_emisores.csv")
clave_ev <- function(e, f) e * K + f
k_fac <- tapply(ev$valor[es_split], clave_ev(ev_emi[es_split], ev$fecha_i[es_split]), prod)
d_val <- tapply(ev$valor[es_divi],  clave_ev(ev_emi[es_divi],  ev$fecha_i[es_divi]),  sum)

# 3.3 Regla 6: retorno TOTAL en USD entre filas consecutivas del mismo emisor.
o <- order(emi, fecha); emi <- emi[o]; fecha <- fecha[o]; px <- px[o]; esSCL <- esSCL[o]
rm(o); invisible(gc())
cl <- clave_ev(emi, fecha)
ubicar <- function(claves, valores, por_defecto) {
  out <- rep(por_defecto, length(cl))
  if (!length(claves)) return(out)
  q <- findInterval(claves, cl); hit <- q > 0
  hit[hit] <- cl[q[hit]] == claves[hit]
  out[q[hit]] <- valores[hit]; out
}
kf <- ubicar(as.numeric(names(k_fac)), as.numeric(k_fac), 1)
dv <- ubicar(as.numeric(names(d_val)), as.numeric(d_val), 0)
rm(cl); invisible(gc())
X <- rep(1, length(fecha)); iS <- which(esSCL)
X[iS] <- tc_dia[match(fecha[iS], dias)]
num <- (px * kf + dv) / X
den <- px / X
primera <- !duplicated(emi)
ret <- c(NA_real_, num[-1] / den[-length(den)] - 1); ret[primera] <- NA_real_
rm(num, den, kf, dv, X, px, esSCL); invisible(gc())
hay <- !is.na(ret)
r_emi <- emi[hay]; r_fecha <- fecha[hay]; r_val <- ret[hay]
rm(ret, emi, fecha, hay); invisible(gc())

# 3.4 Regla 4 (segunda parte): el retorno_final el primer día hábil POSTERIOR.
sal_emi <- sal_i[!is.na(sal_i)]; sal_ult <- sal$ultimo_i[!is.na(sal_i)]
sal_ret <- sal$retorno_final[!is.na(sal_i)]
pos <- findInterval(sal_ult, dias) + 1; tiene <- pos <= DIAS_FONDO
sal_emi <- sal_emi[tiene]; sal_ret <- sal_ret[tiene]; sal_dia <- dias[pos[tiene]]

# 3.5 Índice de mercado equiponderado con TODOS los emisores.
#     rowsum() y tabulate() y no una asignación: si dos emisores salen el mismo día,
#     x[i] <- x[i] + v con i repetido aplica sólo la última (error E11 del D4).
di <- match(r_fecha, dias)
suma <- rowsum(r_val, di, reorder = FALSE)
s_m <- numeric(DIAS_FONDO); s_m[as.integer(rownames(suma))] <- as.numeric(suma)
n_m <- as.numeric(tabulate(di, DIAS_FONDO))
ds <- match(sal_dia, dias)
if (length(ds)) {
  ag <- rowsum(sal_ret, ds, reorder = FALSE); i <- as.integer(rownames(ag))
  s_m[i] <- s_m[i] + as.numeric(ag)
  n_m <- n_m + tabulate(ds, DIAS_FONDO)
}
rm_dia <- ifelse(n_m > 0, s_m / n_m, 0)

# 3.6 Regla 7: cartera de pesos fijos con rebalanceo diario.
peso <- rep(0, length(id_niv)); peso[cart_i] <- cart$peso
en_cart <- peso[r_emi] != 0
rp_dia <- numeric(DIAS_FONDO)
if (any(en_cart)) {
  ap <- rowsum(r_val[en_cart] * peso[r_emi[en_cart]], di[en_cart], reorder = FALSE)
  rp_dia[as.integer(rownames(ap))] <- as.numeric(ap)
}
sc <- peso[sal_emi] != 0
if (any(sc)) {
  ap <- rowsum(sal_ret[sc] * peso[sal_emi[sc]], ds[sc], reorder = FALSE)
  i <- as.integer(rownames(ap)); rp_dia[i] <- rp_dia[i] + as.numeric(ap)
}
rm(r_emi, r_fecha, r_val, di); invisible(gc())

# =============================================================================
# 2. LA TASA LIBRE DE RIESGO (el archivo nuevo)
# =============================================================================
lin <- readLines("tbill_3m.csv", warn = FALSE)
FILAS_TBILL <- length(lin) - 1L                        # filas de datos, como las cuenta el probador

# El separador se cuenta en el encabezado en vez de suponerlo: el archivo público
# usa coma, pero una tasa de otro proveedor podría venir con punto y coma.
cab <- lin[1]
cuenta <- c("," = lengths(regmatches(cab, gregexpr(",", cab, fixed = TRUE))),
            ";" = lengths(regmatches(cab, gregexpr(";", cab, fixed = TRUE))),
            "\t" = lengths(regmatches(cab, gregexpr("\t", cab, fixed = TRUE))))
SEP <- names(cuenta)[which.max(cuenta)]
if (max(cuenta) == 0) SEP <- ","
tb <- read.csv("tbill_3m.csv", sep = SEP, stringsAsFactors = FALSE, colClasses = "character")
if (ncol(tb) < 2) stop("tbill_3m.csv no tiene dos columnas (fecha y tasa) con el separador '", SEP, "'")
# Las columnas se buscan por nombre y sólo si no aparecen se cae a la posición.
nm <- toupper(trimws(names(tb)))
ic <- if (any(nm %in% c("DATE", "FECHA", "DIA"))) which(nm %in% c("DATE", "FECHA", "DIA"))[1] else 1L
iv <- if (any(nm %in% c("DTB3", "TASA", "RATE", "VALOR"))) which(nm %in% c("DTB3", "TASA", "RATE", "VALOR"))[1] else
      (seq_len(ncol(tb))[-ic])[1]
tb_f_txt <- trimws(tb[[ic]]); tb_v_txt <- trimws(tb[[iv]])

# PROBLEMA 1: las fechas vienen en MM/DD/AAAA, no en el ISO de las otras bases.
# No se supone el orden: se prueban los tres y gana el que deja menos fechas
# ilegibles; si dos empatan, el que deja la serie más ordenada en el tiempo
# (el proveedor publica por fecha creciente). Con el archivo público, MM/DD deja
# 0 ilegibles y DD/MM deja 2.237, así que el desempate no hace falta; está por si
# la tasa oculta viniera con todos los días ≤ 12, donde los dos órdenes se leen.
cand <- list(as.Date(tb_f_txt, "%m/%d/%Y"), as.Date(tb_f_txt, "%d/%m/%Y"),
             as.Date(tb_f_txt, "%Y-%m-%d"), as.Date(tb_f_txt, "%d-%m-%Y"),
             as.Date(tb_f_txt, "%Y/%m/%d"))
names(cand) <- c("MM/DD/AAAA", "DD/MM/AAAA", "AAAA-MM-DD", "DD-MM-AAAA", "AAAA/MM/DD")
malas <- sapply(cand, function(x) sum(is.na(x)))
orden <- sapply(cand, function(x) { y <- x[!is.na(x)]; if (length(y) < 2) 0 else mean(diff(y) > 0) })
elegido <- which.max((malas == min(malas)) * (1 + orden))
if (min(malas) == length(tb_f_txt)) stop("No pude interpretar ninguna fecha de tbill_3m.csv")
tb_f <- as.integer(cand[[elegido]])
avisar("Formato de fecha del tbill: ", names(cand)[elegido], " (", min(malas), " fechas ilegibles).")

# PROBLEMA 2: el proveedor marca "sin cotizacion" con un punto. as.numeric() las
# vuelve NA. Son las filas que cuenta TBILL_FALTANTES. El segundo intento con
# coma decimal es para una tasa de otro proveedor; el punto solo sigue siendo NA.
tb_v <- suppressWarnings(as.numeric(tb_v_txt))
rec <- is.na(tb_v) & grepl("^[+-]?[0-9]+,[0-9]+$", tb_v_txt)
if (any(rec)) {
  tb_v[rec] <- suppressWarnings(as.numeric(gsub(",", ".", tb_v_txt[rec], fixed = TRUE)))
  avisar(sum(rec), " tasas venían con coma decimal; se convirtieron.")
}
TBILL_FALTANTES <- sum(is.na(tb_v))

ok_tb <- !is.na(tb_v) & !is.na(tb_f)
tb_f <- tb_f[ok_tb]; tb_v <- tb_v[ok_tb]
o <- order(tb_f); tb_f <- tb_f[o]; tb_v <- tb_v[o]    # por si el archivo no viniera ordenado
dup <- duplicated(tb_f, fromLast = TRUE)               # si se repite una fecha, manda la última
tb_f <- tb_f[!dup]; tb_v <- tb_v[!dup]
if (!length(tb_f)) stop("tbill_3m.csv no dejó ninguna cotización válida.")

# PROBLEMA 3: no hay un dato para cada día del fondo. Se arrastra la última válida
# en o antes de la fecha (findInterval da justo eso sobre un vector ordenado).
jj <- findInterval(dias, tb_f)
dtb3_dia <- rep(NA_real_, DIAS_FONDO); dtb3_dia[jj > 0] <- tb_v[jj[jj > 0]]
rf_dia <- dtb3_dia / 100 / 252

# =============================================================================
# 3. MUESTRAS
# =============================================================================
en_muestra <- dias >= INICIO
if (!any(en_muestra)) stop("Ningún día del fondo cae en o después de inicio.")
d_m   <- dias[en_muestra]
r_m   <- rp_dia[en_muestra]                            # retorno total de la cartera
rmk_m <- rm_dia[en_muestra]                            # índice de mercado
rf_m  <- rf_dia[en_muestra]
if (anyNA(rf_m)) {
  avisar(sum(is.na(rf_m)), " días de la muestra son anteriores a la primera cotización del tbill: su tasa queda sin definir.")
  rf_m[is.na(rf_m)] <- 0
}
es_is <- d_m <= FIN_IS
N_IS  <- sum(es_is)
N_OOS <- sum(!es_is)
if (N_IS < 30) stop("La muestra dentro de estimación tiene ", N_IS, " días: muy pocos.")

e_m   <- r_m   - rf_m                                  # exceso de la cartera
em_m  <- rmk_m - rf_m                                  # exceso del mercado
e_is  <- e_m[es_is]; em_is <- em_m[es_is]; r_is <- r_m[es_is]

# Indicadores de calidad del archivo nuevo
DIAS_FONDO_SIN_TBILL <- sum(!(d_m %in% tb_f))          # desde inicio hasta el final del panel
RF_PROMEDIO_PCT <- mean(dtb3_dia[en_muestra][es_is], na.rm = TRUE)

# =============================================================================
# 4. ¿HABILIDAD O SUERTE? (dentro de muestra)
# =============================================================================
n <- N_IS
MEDIA_EXCESO <- mean(e_is)
T_CLASICO <- MEDIA_EXCESO / (sd(e_is) / sqrt(n))
NW_LAGS <- floor(4 * (n / 100)^(2 / 9))

# Autocovarianza de orden j dividiendo por n, como la define el enunciado.
gamma_j <- function(x, j) {
  m <- mean(x); N <- length(x)
  if (j == 0) return(sum((x - m)^2) / N)
  sum((x[(j + 1):N] - m) * (x[1:(N - j)] - m)) / N
}
V_NW <- gamma_j(e_is, 0)
if (NW_LAGS >= 1) for (j in 1:NW_LAGS) V_NW <- V_NW + 2 * (1 - j / (NW_LAGS + 1)) * gamma_j(e_is, j)
T_NW <- MEDIA_EXCESO / sqrt(V_NW / n)

# Regresión e = a + b em + u, por MCO
Xm <- cbind(1, em_is)
XtX <- crossprod(Xm)
XtXi <- solve(XtX)
coef <- as.vector(XtXi %*% crossprod(Xm, e_is))
a_hat <- coef[1]; b_hat <- coef[2]
u <- as.vector(e_is - Xm %*% coef)
ALFA_ANUAL <- 252 * a_hat
BETA <- b_hat

# Error estándar clásico: sigma^2 = sum(u^2)/(n-2)
s2_cl <- sum(u^2) / (n - 2)
V_cl <- s2_cl * XtXi
T_ALFA_CLASICO <- a_hat / sqrt(V_cl[1, 1])

# Error estándar de Newey-West, con los mismos pesos y sin corrección por g.l.
S <- crossprod(Xm * u)                                 # sum u_t^2 x_t x_t'
if (NW_LAGS >= 1) for (j in 1:NW_LAGS) {
  w <- 1 - j / (NW_LAGS + 1)
  A <- crossprod(Xm[(j + 1):n, , drop = FALSE] * (u[(j + 1):n] * u[1:(n - j)]),
                 Xm[1:(n - j), , drop = FALSE])        # sum u_t u_{t-j} x_t x_{t-j}'
  S <- S + w * (A + t(A))
}
V_nw <- XtXi %*% S %*% XtXi
T_ALFA_NW <- a_hat / sqrt(V_nw[1, 1])
T_BETA_NW <- b_hat / sqrt(V_nw[2, 2])

# =============================================================================
# 5. GARCH(1,1) ESTIMADO POR GRILLA (dentro de muestra, sobre r)
# =============================================================================
S0 <- var(r_is)
if (!is.finite(S0) || S0 <= 0) stop("La varianza dentro de muestra no es positiva.")

# Sendero de varianzas con un par (a, b). Devuelve NULL si el par no es admisible.
# El redondeo de a+b es necesario: en binario 0,07+0,93 da 0,99999999999999989 y
# sin redondear un par del borde se colaría como admisible.
# 'restringir' separa dos cosas que el enunciado separa: el tope de 0,995 es de
# LA GRILLA. Los parámetros del D4 vienen dados y hay que evaluarlos como vengan;
# si se les aplicara el tope y la tasa oculta trajera, digamos, 0,10 y 0,90,
# LOGVER_D4 saldría -Inf y rompería el contrato de "todos los valores numéricos".
sendero <- function(a, b, x, s0, restringir = TRUE) {
  if (restringir && round(a + b, 10) >= 0.995) return(NULL)
  om <- (1 - a - b) * s0
  N <- length(x); s2 <- numeric(N); s2[1] <- s0
  for (t in 2:N) s2[t] <- om + a * x[t - 1]^2 + b * s2[t - 1]
  if (any(s2 <= 0)) return(NULL)
  s2
}
logver <- function(s2, x) if (is.null(s2)) -Inf else -0.5 * sum(log(2 * pi) + log(s2) + x^2 / s2)

A_GRID <- round(seq(0.01, 0.30, by = 0.01), 2)
B_GRID <- round(seq(0.50, 0.98, by = 0.01), 2)
mejor_l <- -Inf; GARCH_ALFA <- NA_real_; GARCH_BETA <- NA_real_
for (a in A_GRID) for (b in B_GRID) {
  l <- logver(sendero(a, b, r_is, S0), r_is)
  if (l > mejor_l) { mejor_l <- l; GARCH_ALFA <- a; GARCH_BETA <- b }   # estricto: empate = el primero
}
if (!is.finite(mejor_l)) stop("Ningún par de la grilla resultó admisible.")
GARCH_LOGVER <- mejor_l
GARCH_PERSISTENCIA <- GARCH_ALFA + GARCH_BETA
GARCH_VIDA_MEDIA <- log(0.5) / log(GARCH_PERSISTENCIA)
if (GARCH_ALFA %in% range(A_GRID) || GARCH_BETA %in% range(B_GRID))
  avisar("El óptimo de la grilla cae en un borde (alfa=", GARCH_ALFA, ", beta=", GARCH_BETA,
         "): la grilla puede estar cortando el máximo.")

# Mismo s0 y mismo arranque para los otros dos modelos
LOGVER_D4 <- logver(sendero(G_A_D4, G_B_D4, r_is, S0, restringir = FALSE), r_is)
if (!is.finite(LOGVER_D4)) {
  avisar("Con los parámetros del D4 (", G_A_D4, ", ", G_B_D4, ") la varianza se vuelve no positiva; ",
         "se informa la verosimilitud de una varianza constante igual a s0.")
  LOGVER_D4 <- logver(rep(S0, n), r_is)
}

s2_rm_is <- numeric(n); s2_rm_is[1] <- S0
if (n >= 2) for (t in 2:n) s2_rm_is[t] <- LAMBDA * s2_rm_is[t - 1] + (1 - LAMBDA) * r_is[t - 1]^2
LOGVER_RM <- logver(s2_rm_is, r_is)

# =============================================================================
# 6. VALIDACION FUERA DE MUESTRA
# =============================================================================
# Las dos recursiones parten el PRIMER DIA DE LA MUESTRA con s0 y avanzan día a
# día hasta el final del panel. Así, el pronóstico del día t usa r_{t-1} y nunca
# r_t: esa es la pregunta clave del enunciado.
NT <- length(r_m)
OMEGA <- (1 - GARCH_PERSISTENCIA) * S0
h_ga <- numeric(NT); h_rm <- numeric(NT)
h_ga[1] <- S0; h_rm[1] <- S0
if (NT >= 2) for (t in 2:NT) {
  rr <- r_m[t - 1]^2
  h_ga[t] <- OMEGA + GARCH_ALFA * rr + GARCH_BETA * h_ga[t - 1]
  h_rm[t] <- LAMBDA * h_rm[t - 1] + (1 - LAMBDA) * rr
}
# Histórica: varianza muestral de los 'ventana' retornos anteriores a t. Se toman
# del PANEL completo, no sólo de la muestra: son retornos que existían al cierre
# de t-1, y así el pronóstico sigue definido aunque 'inicio' quede muy cerca de
# 'fin_estimacion'. Con los datos públicos la ventana cae entera dentro de la
# muestra y el número no cambia; es sólo por si la fecha oculta es otra.
off <- which(en_muestra)[1] - 1L
h_hi <- rep(NA_real_, NT); corto <- 0L
for (t in 1:NT) {
  fin <- off + t - 1L; ini <- max(1L, fin - VENT + 1L)
  if (fin - ini + 1L >= 2L) {
    h_hi[t] <- var(rp_dia[ini:fin])
    if (fin - ini + 1L < VENT) corto <- corto + 1L
  }
}

idx_oos <- which(!es_is)
if (!length(idx_oos)) stop("No hay días fuera de muestra: fin_estimacion cae al final del panel.")
if (corto > 0) avisar(corto, " días no alcanzan ", VENT, " retornos previos en el panel; la ventana se acorta en esos días.")
if (any(is.na(h_hi[idx_oos]))) stop("No hay al menos 2 retornos previos para el pronóstico histórico.")
r_oos <- r_m[idx_oos]

qlike <- function(h, x) mean(log(h) + x^2 / h)
QLIKE_HIST  <- qlike(h_hi[idx_oos], r_oos)
QLIKE_EWMA  <- qlike(h_rm[idx_oos], r_oos)
QLIKE_GARCH <- qlike(h_ga[idx_oos], r_oos)
MEJOR_MODELO <- which.min(c(QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH))

# VaR del GARCH al nivel alfa: incumplimiento si la pérdida supera z * sigma.
inc <- as.integer(-r_oos > Z * sqrt(h_ga[idx_oos]))
INCUMPL_GARCH_OOS <- sum(inc)
xlx <- function(x, y) if (x == 0) 0 else x * log(y)   # 0 * ln 0 = 0
kupiec_p <- function(I) {
  TT <- length(I); NN <- sum(I); pp <- 1 - ALFA; ph <- NN / TT
  LR <- -2 * (xlx(TT - NN, 1 - pp) + xlx(NN, pp) - xlx(TT - NN, 1 - ph) - xlx(NN, ph))
  pchisq(LR, 1, lower.tail = FALSE)
}
KUPIEC_PVALOR_GARCH_OOS <- kupiec_p(inc)

# Un paso más de la recursión: el día siguiente al último del panel.
s2_sig <- OMEGA + GARCH_ALFA * r_m[NT]^2 + GARCH_BETA * h_ga[NT]
VOL_GARCH_SIGUIENTE <- sqrt(252 * s2_sig)

# =============================================================================
# 7. SALIDA
# =============================================================================
res <- data.frame(
  metrica = c("N_IS","MEDIA_EXCESO","T_CLASICO","NW_LAGS","T_NW",
              "ALFA_ANUAL","BETA","T_ALFA_CLASICO","T_ALFA_NW","T_BETA_NW",
              "GARCH_ALFA","GARCH_BETA","GARCH_PERSISTENCIA","GARCH_VIDA_MEDIA",
              "GARCH_LOGVER","LOGVER_D4","LOGVER_RM",
              "N_OOS","QLIKE_HIST","QLIKE_EWMA","QLIKE_GARCH","MEJOR_MODELO",
              "INCUMPL_GARCH_OOS","KUPIEC_PVALOR_GARCH_OOS","VOL_GARCH_SIGUIENTE"),
  valor = c(N_IS, MEDIA_EXCESO, T_CLASICO, NW_LAGS, T_NW,
            ALFA_ANUAL, BETA, T_ALFA_CLASICO, T_ALFA_NW, T_BETA_NW,
            GARCH_ALFA, GARCH_BETA, GARCH_PERSISTENCIA, GARCH_VIDA_MEDIA,
            GARCH_LOGVER, LOGVER_D4, LOGVER_RM,
            N_OOS, QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH, MEJOR_MODELO,
            INCUMPL_GARCH_OOS, KUPIEC_PVALOR_GARCH_OOS, VOL_GARCH_SIGUIENTE),
  stringsAsFactors = FALSE)
cal <- data.frame(
  indicador = c("FILAS_TBILL","TBILL_FALTANTES","DIAS_FONDO_SIN_TBILL","RF_PROMEDIO_PCT"),
  valor = c(FILAS_TBILL, TBILL_FALTANTES, DIAS_FONDO_SIN_TBILL, RF_PROMEDIO_PCT),
  stringsAsFactors = FALSE)

# Se escriben los bytes directamente: write.csv con fileEncoding escribe el nombre
# de una columna con tilde como <U+00D3> en un R sin locale UTF-8 (error E1 del D2).
escribir <- function(df, archivo) {
  con <- file(archivo, "wb")
  on.exit(close(con))
  writeLines(paste(names(df), collapse = ","), con, useBytes = TRUE)
  # %.15g y no un número fijo de decimales: con 10 decimales una media diaria de
  # 4,7e-4 queda con sólo 7 cifras significativas y la comparación con otro
  # programa falla por el formato, no por el cálculo.
  writeLines(paste(df[[1]], sprintf("%.15g", df[[2]]), sep = ","), con, useBytes = TRUE)
}
escribir(res, "resultados_D6.csv")
escribir(cal, "calidad_D6.csv")

cat("\n================================================================\n")
cat("DESAFIO 6 | Mateo Campos | RUT 21.570.546-3\n")
cat("================================================================\n")
for (i in seq_len(nrow(res))) cat(sprintf("  %-26s %18.10f\n", res$metrica[i], res$valor[i]))
cat("  ----- calidad del archivo del proveedor -----\n")
for (i in seq_len(nrow(cal))) cat(sprintf("  %-26s %18.10f\n", cal$indicador[i], cal$valor[i]))
cat(sprintf("\n  Avisos: %d | %.0f segundos\n", length(avisos), as.numeric(Sys.time() - t0, units = "secs")))
