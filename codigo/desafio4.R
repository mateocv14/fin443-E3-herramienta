# =============================================================================
# Programación en Finanzas (FIN443) - UAI 2026 - Desafío 4
# Pieza 3 de la maqueta: riesgo de una cartera regional con datos crudos
# Nombre: Mateo Campos    RUT: 21570546-3
# -----------------------------------------------------------------------------
# Uso:  Rscript desafio4.R      (en la carpeta con los 7 archivos de datos y cartera.csv)
# Salidas: riesgo.csv (31 filas), calidad_datos.csv (9 filas), backtest.csv
# Solo R base. Sin setwd(), sin rutas propias: lee y escribe en la carpeta actual.
#
# NOTA DE RENDIMIENTO: son ~17 millones de filas de precios. Todo se trabaja con
# vectores atómicos (enteros y numéricos), nunca con data.frame por fila, y las
# fechas y tickers se convierten UNA vez sobre sus valores únicos y después se
# mapean con match(). Parsear 17 millones de strings de fecha tardaría ~90 s;
# parsear los ~3.600 valores únicos tarda milésimas.
# =============================================================================

t_inicio <- Sys.time()
avisar <- function(...) message("AVISO: ", ...)

# ---- 0. Parámetros y cartera ------------------------------------------------
par  <- read.csv("parametros_riesgo.csv", colClasses = c(inicio = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))
ALFA   <- as.numeric(par$alfa)
VENT   <- as.integer(par$ventana)
INICIO <- as.integer(as.Date(trimws(par$inicio)))
LAMBDA <- as.numeric(par$lambda)
G_A    <- as.numeric(par$garch_alfa)
G_B    <- as.numeric(par$garch_beta)
Z      <- qnorm(ALFA)

# =============================================================================
# 1. LEER
# =============================================================================
# 1.1 Precios. scan() con dec="," lee el formato chileno sin conversión posterior.
#     El volumen no interviene en ninguna regla: se descarta con NULL al leer.
leer_precios <- function(archivo, sep, dec, fmt) {
  if (!file.exists(archivo)) stop("Falta el archivo ", archivo)
  s <- scan(archivo, what = list(f = "", t = "", p = 0, NULL, v = 0L), sep = sep, dec = dec,
            skip = 1, quote = "\"", quiet = TRUE, fill = TRUE, na.strings = c("", "NA"))
  fu <- unique(s$f)                                  # fechas únicas: se parsean una sola vez
  list(fecha = as.integer(as.Date(fu, fmt))[match(s$f, fu)],
       tk = s$t, px = s$p, ver = s$v, n = length(s$f))
}
scl <- leer_precios("precios_SCL.csv", ";", ",", "%d/%m/%Y")
nyc <- leer_precios("precios_NYC.csv", ",", ".", "%Y-%m-%d")
FILAS_SCL <- scl$n; FILAS_NYC <- nyc$n

# Se unen las dos bolsas. 'esSCL' recuerda de qué archivo viene cada fila, que es
# lo que decide si el precio está en pesos (hay que pasarlo a dólares) o ya en dólares.
fecha <- c(scl$fecha, nyc$fecha)
tk_ch <- c(scl$tk,    nyc$tk)
px    <- c(scl$px,    nyc$px)
ver   <- c(scl$ver,   nyc$ver)
esSCL <- c(rep(TRUE, FILAS_SCL), rep(FALSE, FILAS_NYC))
rm(scl, nyc); invisible(gc())

# Tickers a enteros (match sobre únicos; mucho más rápido que comparar texto)
tk_niv <- sort(unique(tk_ch))
tk <- match(tk_ch, tk_niv)
rm(tk_ch); invisible(gc())

# 1.2 Días hábiles del fondo: TODAS las fechas que aparecen en cualquiera de las
#     dos bolsas, tal como vienen (antes de limpiar nada). Cada bolsa tiene sus feriados.
dias <- sort(unique(fecha))
DIAS_FONDO <- length(dias)

# 1.3 Maestro de emisores
mae <- read.csv("maestro_emisores.csv", colClasses = "character")
mae$desde_i <- as.integer(as.Date(trimws(mae$desde)))
mae$hasta_i <- as.integer(as.Date(trimws(mae$hasta)))
id_niv <- sort(unique(mae$id))
EMISORES_CON_CAMBIO_TICKER <- sum(table(mae$id) > 1)

# 1.4 Tipo de cambio (formato chileno, fecha dd-mm-aaaa)
tc <- read.csv("tipo_cambio.csv", sep = ";", dec = ",", colClasses = c("character", "numeric"))
tc_f <- as.integer(as.Date(trimws(tc[[1]]), "%d-%m-%Y"))
o <- order(tc_f); tc_f <- tc_f[o]; tc_v <- tc[[2]][o]

# 1.5 Eventos corporativos y salidas de bolsa
ev <- read.csv("eventos_corporativos.csv", colClasses = c("character", "character", "character", "numeric"))
ev$fecha_i <- as.integer(as.Date(trimws(ev$fecha)))
sal <- read.csv("salidas_de_bolsa.csv", sep = ";", dec = ",", colClasses = c("character", "character", "character", "numeric"))
sal$ultimo_i <- as.integer(as.Date(trimws(sal$ultimo_dia)))

# =============================================================================
# 2. LIMPIAR
# =============================================================================
# 2.1 Filas corregidas: si un par fecha-ticker se repite, manda la version más alta.
#     order() por (tk, fecha, ver) y nos quedamos con la ÚLTIMA de cada par: ese es
#     el máximo de version. duplicated(fromLast=TRUE) marca todas menos la última.
#     Como el vector queda ordenado por (ticker, fecha, version), la fila que manda
#     es la ÚLTIMA de cada par: basta comparar cada fila con la siguiente, sin armar
#     ninguna matriz. duplicated(cbind(tk, fecha)) haría lo mismo, pero sobre 17
#     millones de filas copia la matriz entera y agota la memoria.
o <- order(tk, fecha, ver)
fecha <- fecha[o]; tk <- tk[o]; px <- px[o]; ver <- ver[o]; esSCL <- esSCL[o]
rm(o, ver); invisible(gc())
N <- length(tk)
dup <- c(tk[-N] == tk[-1] & fecha[-N] == fecha[-1], FALSE)   # TRUE en las que NO mandan
PARES_DUPLICADOS <- sum(dup)
keep <- !dup; rm(dup); invisible(gc())
fecha <- fecha[keep]; tk <- tk[keep]; px <- px[keep]; esSCL <- esSCL[keep]
rm(keep, N); invisible(gc())

# 2.2 Ticker -> id según la fecha. Un ticker puede haber pertenecido a distintos
#     emisores en distintas épocas, así que no basta con el nombre: hay que mirar
#     si la fecha cae dentro de [desde, hasta].
#     Truco vectorizado: se construye una clave única  ticker * K + fecha  con K
#     mayor que cualquier fecha posible. Como los tramos de un mismo ticker no se
#     solapan, findInterval() sobre las claves de inicio da el tramo candidato en
#     una sola pasada; después se comprueba que la fecha no pase de 'hasta'.
K <- 10000000
m_tk <- match(mae$ticker, tk_niv)
usa  <- !is.na(m_tk)                                  # tickers del maestro que aparecen en precios
mk   <- m_tk[usa] * K + mae$desde_i[usa]
mh   <- mae$hasta_i[usa]
mid  <- match(mae$id[usa], id_niv)
o    <- order(mk); mk <- mk[o]; mh <- mh[o]; mid <- mid[o]
asignar_id <- function(tk_v, fecha_v) {               # devuelve índice de emisor o NA
  i <- findInterval(tk_v * K + fecha_v, mk)
  r <- rep(NA_integer_, length(i))
  ok <- i > 0
  ok[ok] <- (mk[i[ok]] %/% K == tk_v[ok]) & (fecha_v[ok] <= mh[i[ok]])
  r[ok] <- mid[i[ok]]
  r
}
emi <- asignar_id(tk, fecha)
val <- !is.na(emi)                                    # filas que no caen en ningún tramo: se descartan
if (any(!val)) avisar(sum(!val), " filas de precios no corresponden a ningún emisor vigente en su fecha; se descartan.")
fecha <- fecha[val]; px <- px[val]; esSCL <- esSCL[val]; emi <- emi[val]
rm(val, tk); invisible(gc())

# 2.3 Salidas de bolsa: las filas posteriores a ultimo_dia no cuentan.
sal_i <- match(sal$id, id_niv)
ult <- rep(NA_integer_, length(id_niv))               # ultimo_dia por emisor (NA = sigue en bolsa)
ult[sal_i[!is.na(sal_i)]] <- sal$ultimo_i[!is.na(sal_i)]
ret_fin <- rep(NA_real_, length(id_niv))
ret_fin[sal_i[!is.na(sal_i)]] <- sal$retorno_final[!is.na(sal_i)]
post <- !is.na(ult[emi]) & fecha > ult[emi]
FILAS_POST_SALIDA <- sum(post)                        # ya está deduplicado: son pares distintos
fecha <- fecha[!post]; px <- px[!post]; esSCL <- esSCL[!post]; emi <- emi[!post]
rm(post); invisible(gc())

# =============================================================================
# 3. CRUZAR
# =============================================================================
# 3.1 Tipo de cambio por día hábil del fondo: si falta, el último disponible antes.
j <- findInterval(dias, tc_f)
DIAS_FONDO_SIN_TC <- sum(!(dias %in% tc_f))
tc_dia <- rep(NA_real_, DIAS_FONDO)
tc_dia[j > 0] <- tc_v[j[j > 0]]
if (anyNA(tc_dia)) avisar(sum(is.na(tc_dia)), " días del fondo son anteriores al primer tipo de cambio: sus precios de Santiago no se pueden convertir.")

# 3.2 Eventos -> emisor según el ticker vigente en la fecha del evento.
ev_tk  <- match(ev$ticker, tk_niv)
ev_ok  <- !is.na(ev_tk)
ev_emi <- rep(NA_integer_, nrow(ev))
ev_emi[ev_ok] <- asignar_id(ev_tk[ev_ok], ev$fecha_i[ev_ok])
ev_ok <- !is.na(ev_emi)
es_split <- ev_ok & toupper(trimws(ev$tipo)) == "SPLIT"
es_divi  <- ev_ok & toupper(trimws(ev$tipo)) == "DIVIDENDO"

cart_i <- match(cart$id, id_niv)
if (anyNA(cart_i)) stop("Hay ids de cartera.csv que no están en maestro_emisores.csv")
SPLITS_CARTERA     <- sum(es_split & ev_emi %in% cart_i)
DIVIDENDOS_CARTERA <- sum(es_divi  & ev_emi %in% cart_i)

# Se agregan por (emisor, fecha): varios splits el mismo día se multiplican,
# varios dividendos se suman.
clave_ev <- function(e, f) e * K + f
k_ev <- clave_ev(ev_emi[es_split], ev$fecha_i[es_split])
k_fac <- tapply(ev$valor[es_split], k_ev, prod)
d_ev <- clave_ev(ev_emi[es_divi], ev$fecha_i[es_divi])
d_val <- tapply(ev$valor[es_divi], d_ev, sum)
k_clave <- as.numeric(names(k_fac)); k_valor <- as.numeric(k_fac)
d_clave <- as.numeric(names(d_val)); d_valor <- as.numeric(d_val)

# 3.3 Retorno total en USD entre filas consecutivas del mismo emisor:
#        r_t = (P_t k_t + D_t)/X_t  /  (P_t' / X_t')  - 1
#     t' es la fila ANTERIOR DEL MISMO EMISOR, que puede no ser el día anterior del
#     fondo (su bolsa pudo estar cerrada). El dividendo y el split son los del día t.
o <- order(emi, fecha)
emi <- emi[o]; fecha <- fecha[o]; px <- px[o]; esSCL <- esSCL[o]
rm(o); invisible(gc())

# Las claves (emisor, fecha) quedan ordenadas tras el order() anterior, así que se
# localizan los eventos con findInterval (una búsqueda binaria por evento, ~100.000)
# en vez de hashear los 17 millones de filas con match().
cl <- clave_ev(emi, fecha)
ubicar <- function(claves, valores, por_defecto) {
  out <- rep(por_defecto, length(cl))
  if (!length(claves)) return(out)
  p <- findInterval(claves, cl)
  hit <- p > 0
  hit[hit] <- cl[p[hit]] == claves[hit]
  out[p[hit]] <- valores[hit]
  out
}
kf <- ubicar(k_clave, k_valor, 1)
dv <- ubicar(d_clave, d_valor, 0)
rm(cl); invisible(gc())

# Tipo de cambio de la fecha de cada fila (1 en Nueva York: ya está en dólares)
X <- rep(1, length(fecha))
iS <- which(esSCL)
X[iS] <- tc_dia[match(fecha[iS], dias)]

num <- (px * kf + dv) / X                              # valor recibido en t, en USD
den <- px / X                                          # precio en t, en USD, sin evento
primera <- !duplicated(emi)                            # primera fila de cada emisor: no hay retorno
ret <- c(NA_real_, num[-1] / den[-length(den)] - 1)
ret[primera] <- NA_real_
rm(num, den, kf, dv, X, px, esSCL); invisible(gc())

hay <- !is.na(ret)
r_emi <- emi[hay]; r_fecha <- fecha[hay]; r_val <- ret[hay]
rm(ret, emi, fecha, hay); invisible(gc())

# 3.4 Salidas: el emisor entrega retorno_final el primer día hábil del fondo
#     DESPUÉS de ultimo_dia (desde ahí, caja: retorno 0).
sal_emi <- sal_i[!is.na(sal_i)]
sal_ult <- sal$ultimo_i[!is.na(sal_i)]
sal_ret <- sal$retorno_final[!is.na(sal_i)]
pos <- findInterval(sal_ult, dias) + 1                 # primer día del fondo estrictamente posterior
tiene <- pos <= DIAS_FONDO
sal_emi <- sal_emi[tiene]; sal_ret <- sal_ret[tiene]; sal_dia <- dias[pos[tiene]]

# 3.5 Índice de mercado: cada día hábil, promedio simple de los retornos de todos
#     los emisores con retorno ese día, más el retorno_final de los que salen ese día.
# Se suma por día con rowsum() y se cuenta con tabulate(), ambos en C. tapply()
# daría lo mismo pero construye un factor de 17 millones y lo parte en listas.
di <- match(r_fecha, dias)
suma <- rowsum(r_val, di, reorder = FALSE)
s_m <- numeric(DIAS_FONDO); s_m[as.integer(rownames(suma))] <- as.numeric(suma)
n_m <- as.numeric(tabulate(di, DIAS_FONDO))
# CUIDADO: si dos emisores salen de bolsa el MISMO día, s_m[ds] <- s_m[ds] + ... NO
# acumula: en R, la asignación con índices repetidos aplica solo la última. Aquí hay
# 21 días con dos salidas cada uno, así que se agrega con rowsum() y se cuenta con
# tabulate(), que sí suman los repetidos.
ds <- match(sal_dia, dias)
if (length(ds)) {
  ag <- rowsum(sal_ret, ds, reorder = FALSE)
  i <- as.integer(rownames(ag))
  s_m[i] <- s_m[i] + as.numeric(ag)                    # retornos finales del día
  n_m <- n_m + tabulate(ds, DIAS_FONDO)                # y cuántos son
}
rm_dia <- ifelse(n_m > 0, s_m / n_m, 0)

# 3.6 Retorno de la cartera: pesos fijos, rebalanceo diario. Los días sin dato de
#     un emisor su retorno es 0, así que basta sumar w_i r_i,t de los que sí tienen.
peso <- rep(0, length(id_niv)); peso[cart_i] <- cart$peso
en_cart <- peso[r_emi] != 0
rp_dia <- numeric(DIAS_FONDO)
if (any(en_cart)) {
  ap <- rowsum(r_val[en_cart] * peso[r_emi[en_cart]], di[en_cart], reorder = FALSE)
  rp_dia[as.integer(rownames(ap))] <- as.numeric(ap)
}
sc <- peso[sal_emi] != 0                               # el retorno final de un emisor de la cartera
if (any(sc)) {
  ap <- rowsum(sal_ret[sc] * peso[sal_emi[sc]], ds[sc], reorder = FALSE)
  i <- as.integer(rownames(ap)); rp_dia[i] <- rp_dia[i] + as.numeric(ap)
}

# =============================================================================
# 4. RIESGO
# =============================================================================
muestra <- dias >= INICIO
r <- rp_dia[muestra]                                   # retornos de la cartera en la muestra
L <- -r                                                # pérdidas
rmk <- rm_dia[muestra]                                 # índice de mercado en la muestra
n <- length(r)
if (n <= 2 * VENT) stop("La muestra (", n, " días) no alcanza para el backtest FHS (necesita más de ", 2 * VENT, ").")

# 4.1 Toda la muestra
VAR_HIST   <- unname(quantile(L, ALFA))                # cuantil con interpolación lineal (type 7)
ES_HIST    <- mean(L[L >= VAR_HIST])
s_r        <- sd(r)
VAR_NORMAL <- -mean(r) + s_r * Z
ES_NORMAL  <- -mean(r) + s_r * dnorm(Z) / (1 - ALFA)

# 4.2 Backtest: para el día t se usan SOLO las 'ventana' pérdidas anteriores.
#     Incluir el día t sería look-ahead: la pérdida de hoy ayudaría a fijar su propio límite.
idx <- (VENT + 1):n
BT_N_OBS <- length(idx)
var_h <- numeric(BT_N_OBS); es_h <- numeric(BT_N_OBS); var_n <- numeric(BT_N_OBS)
for (k in seq_along(idx)) {
  w <- L[(idx[k] - VENT):(idx[k] - 1)]
  q <- unname(quantile(w, ALFA))
  var_h[k] <- q
  es_h[k]  <- mean(w[w >= q])
  rw <- -w
  var_n[k] <- -mean(rw) + sd(rw) * Z
}

# 4.3 RiskMetrics y GARCH(1,1). sigma^2 del primer día evaluado = varianza muestral
#     de los 'ventana' retornos iniciales; de ahí en adelante, la recursión.
s2_rm <- numeric(BT_N_OBS); s2_ga <- numeric(BT_N_OBS)
s2_ini <- var(r[1:VENT])
OMEGA <- (1 - G_A - G_B) * s2_ini
s2_rm[1] <- s2_ini; s2_ga[1] <- s2_ini
for (k in 2:BT_N_OBS) {
  rr <- r[idx[k] - 1]^2                                # retorno del día anterior
  s2_rm[k] <- LAMBDA * s2_rm[k - 1] + (1 - LAMBDA) * rr
  s2_ga[k] <- OMEGA + G_A * rr + G_B * s2_ga[k - 1]
}
sig_rm <- sqrt(s2_rm); sig_ga <- sqrt(s2_ga)
var_rm <- Z * sig_rm; var_ga <- Z * sig_ga

# 4.4 FHS: pérdidas estandarizadas con la sigma de RiskMetrics; para el día t se usa
#     el cuantil de las 'ventana' estandarizadas anteriores, reescalado por sigma_t.
e <- L[idx] / sig_rm                                   # e_s, s = v+1 .. n
var_fhs <- rep(NA_real_, BT_N_OBS)
k0 <- VENT + 1                                         # primer k con v estandarizadas previas (t = 2v+1)
for (k in k0:BT_N_OBS) var_fhs[k] <- sig_rm[k] * unname(quantile(e[(k - VENT):(k - 1)], ALFA))
BT_N_OBS_FHS <- BT_N_OBS - VENT

# 4.5 Incumplimientos
Lb <- L[idx]
inc_h <- as.integer(Lb > var_h); inc_n <- as.integer(Lb > var_n)
inc_r <- as.integer(Lb > var_rm); inc_g <- as.integer(Lb > var_ga)
inc_f <- ifelse(is.na(var_fhs), NA_integer_, as.integer(Lb > var_fhs))

# 4.6 Kupiec y Christoffersen.  0 * ln 0 = 0.
xlx <- function(x, y) if (x == 0) 0 else x * log(y)
kupiec <- function(I) {
  T <- length(I); N <- sum(I); p <- 1 - ALFA; ph <- N / T
  LR <- -2 * (xlx(T - N, 1 - p) + xlx(N, p) - xlx(T - N, 1 - ph) - xlx(N, ph))
  c(LR = LR, p = pchisq(LR, 1, lower.tail = FALSE))
}
christoffersen <- function(I) {
  a <- I[-length(I)]; b <- I[-1]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1)
  n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  p01 <- if (n00 + n01 > 0) n01 / (n00 + n01) else 0
  p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0
  p   <- (n01 + n11) / (n00 + n01 + n10 + n11)
  LR <- -2 * (xlx(n00 + n10, 1 - p) + xlx(n01 + n11, p) -
              (xlx(n00, 1 - p01) + xlx(n01, p01) + xlx(n10, 1 - p11) + xlx(n11, p11)))
  c(LR = LR, p = pchisq(LR, 1, lower.tail = FALSE))
}
cc <- function(I) {                                    # cobertura condicional = Kupiec + independencia
  LR <- kupiec(I)["LR"] + christoffersen(I)["LR"]
  c(LR = unname(LR), p = pchisq(unname(LR), 2, lower.tail = FALSE))
}
ku_h <- kupiec(inc_h); ch_h <- christoffersen(inc_h); cc_h <- cc(inc_h)
inc_f_ok <- inc_f[!is.na(inc_f)]

# 4.7 VaR del día siguiente (n+1)
VAR_RM_SIGUIENTE    <- Z * sqrt(LAMBDA * s2_rm[BT_N_OBS] + (1 - LAMBDA) * r[n]^2)
VAR_GARCH_SIGUIENTE <- Z * sqrt(OMEGA + G_A * r[n]^2 + G_B * s2_ga[BT_N_OBS])
sig_sig             <- sqrt(LAMBDA * s2_rm[BT_N_OBS] + (1 - LAMBDA) * r[n]^2)
VAR_FHS_SIGUIENTE   <- sig_sig * unname(quantile(e[(BT_N_OBS - VENT + 1):BT_N_OBS], ALFA))

# 4.8 Z2 de Acerbi y Székely sobre el backtest histórico
ES_BT_Z2 <- sum(Lb * inc_h / es_h) / (BT_N_OBS * (1 - ALFA)) - 1

# 4.9 Contra el mercado (en la muestra)
RET_ACUM         <- prod(1 + r) - 1
RET_ACUM_MERCADO <- prod(1 + rmk) - 1
BETA_MERCADO     <- cov(r, rmk) / var(rmk)
VAR_HIST_ACTIVO  <- unname(quantile(rmk - r, ALFA))

# =============================================================================
# 5. ESCRIBIR
# =============================================================================
riesgo <- data.frame(
  metrica = c("VAR_HIST","ES_HIST","VAR_NORMAL","ES_NORMAL","VAR_RM_SIGUIENTE","VAR_GARCH_SIGUIENTE",
              "VAR_FHS_SIGUIENTE","N_DIAS","RET_ACUM","BT_N_OBS","BT_INCUMPL_HIST","BT_INCUMPL_NORMAL",
              "BT_INCUMPL_RM","BT_INCUMPL_GARCH","KUPIEC_LR","KUPIEC_PVALOR","CHRIST_LR_IND",
              "CHRIST_PVALOR_IND","CHRIST_LR_CC","CHRIST_PVALOR_CC","KUPIEC_PVALOR_RM",
              "CHRIST_PVALOR_CC_RM","KUPIEC_PVALOR_GARCH","CHRIST_PVALOR_CC_GARCH","BT_N_OBS_FHS",
              "BT_INCUMPL_FHS","KUPIEC_PVALOR_FHS","ES_BT_Z2","RET_ACUM_MERCADO","BETA_MERCADO",
              "VAR_HIST_ACTIVO"),
  valor = c(VAR_HIST, ES_HIST, VAR_NORMAL, ES_NORMAL, VAR_RM_SIGUIENTE, VAR_GARCH_SIGUIENTE,
            VAR_FHS_SIGUIENTE, n, RET_ACUM, BT_N_OBS, sum(inc_h), sum(inc_n), sum(inc_r), sum(inc_g),
            unname(ku_h["LR"]), unname(ku_h["p"]), unname(ch_h["LR"]), unname(ch_h["p"]),
            unname(cc_h["LR"]), unname(cc_h["p"]),
            unname(kupiec(inc_r)["p"]), unname(cc(inc_r)["p"]),
            unname(kupiec(inc_g)["p"]), unname(cc(inc_g)["p"]),
            BT_N_OBS_FHS, sum(inc_f_ok), unname(kupiec(inc_f_ok)["p"]),
            ES_BT_Z2, RET_ACUM_MERCADO, BETA_MERCADO, VAR_HIST_ACTIVO),
  stringsAsFactors = FALSE)

calidad <- data.frame(
  indicador = c("FILAS_SCL","FILAS_NYC","DIAS_FONDO","PARES_DUPLICADOS","EMISORES_CON_CAMBIO_TICKER",
                "DIAS_FONDO_SIN_TC","FILAS_POST_SALIDA","SPLITS_CARTERA","DIVIDENDOS_CARTERA"),
  valor = c(FILAS_SCL, FILAS_NYC, DIAS_FONDO, PARES_DUPLICADOS, EMISORES_CON_CAMBIO_TICKER,
            DIAS_FONDO_SIN_TC, FILAS_POST_SALIDA, SPLITS_CARTERA, DIVIDENDOS_CARTERA),
  stringsAsFactors = FALSE)

backtest <- data.frame(
  fecha = format(as.Date(dias[muestra][idx], origin = "1970-01-01")),
  perdida = Lb, var_hist = var_h, es_hist = es_h, var_normal = var_n,
  var_rm = var_rm, var_garch = var_ga, var_fhs = var_fhs,
  incumpl_hist = inc_h, incumpl_normal = inc_n, incumpl_rm = inc_r,
  incumpl_garch = inc_g, incumpl_fhs = inc_f, stringsAsFactors = FALSE)

write.csv(riesgo,   "riesgo.csv",         row.names = FALSE, quote = FALSE)
write.csv(calidad,  "calidad_datos.csv",  row.names = FALSE, quote = FALSE)
write.csv(backtest, "backtest.csv",       row.names = FALSE, quote = FALSE, na = "")

cat(sprintf("Listo en %.1f minutos. n = %d días desde %s; backtest %d días; FHS %d.\n",
            as.numeric(Sys.time() - t_inicio, units = "mins"), n, format(as.Date(INICIO, origin = "1970-01-01")),
            BT_N_OBS, BT_N_OBS_FHS))
print(riesgo, row.names = FALSE, digits = 8)
print(calidad, row.names = FALSE)
