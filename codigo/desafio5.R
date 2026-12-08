# =============================================================================
# Desafío 5 - Pieza 4 de la maqueta: ¿cubrimos el fondo? Opciones, curva y riesgo de tasas
# Nombre: Mateo Campos    RUT: 21570546-3
# Uso: Rscript desafio5.R   (en la carpeta con las 6 bases del D4, SU cartera.csv y los 3 archivos nuevos)
# Salidas: resultados_D5.csv (35 filas) y calidad_tasas.csv (11 filas)
# No usa setwd() ni rutas: lee y escribe en la carpeta actual. Sólo R base.
# =============================================================================
t_inicio <- Sys.time()
avisar <- function(...) cat("AVISO: ", ..., "\n", sep = "")

par  <- read.csv("parametros_D5.csv", colClasses = c(fecha_valoracion = "character", inicio = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))

FVAL   <- as.integer(as.Date(trimws(par$fecha_valoracion)))
INICIO <- as.integer(as.Date(trimws(par$inicio)))
VENT   <- as.integer(par$ventana)
LAMBDA <- as.numeric(par$lambda)
G_A    <- as.numeric(par$garch_alfa)
G_B    <- as.numeric(par$garch_beta)
S0     <- as.numeric(par$S0)
KPUT   <- as.numeric(par$k_put)
TT     <- as.numeric(par$T)
HOR    <- as.integer(par$horizonte_dias)
NBIN   <- as.integer(par$N_binomial)
NMC    <- as.integer(par$n_mc)
SEMILLA<- as.integer(par$semilla_mc)
SHOCK  <- as.numeric(par$shock_pb) / 10000      # puntos base -> fracción
K      <- KPUT * S0


# =============================================================================
# 1. LA CURVA
# =============================================================================
# 1.1 Lectura. El archivo trae una NOTA DEL PROVEEDOR como primera línea, que
#     empieza con '#'. Se descartan esas líneas antes de parsear. Se usa el mismo
#     criterio que el probador del profesor: una fila de datos es una línea cuyo
#     primer carácter no es '#', menos el encabezado.
lineas <- readLines("tasas_mercado.csv", warn = FALSE)
lineas <- lineas[grepl("^[^#]", lineas)]
tas <- read.csv(text = paste(lineas, collapse = "\n"), stringsAsFactors = FALSE)
FILAS_TASAS <- nrow(tas)
for (j in c("instrumento", "unidad", "convencion", "estado")) tas[[j]] <- trimws(tas[[j]])

# 1.2 Cotizaciones corregidas: si la misma cotización aparece más de una vez,
#     vale la version más alta. Una cotización se identifica por instrumento,
#     plazo y unidad (supuesto S2): el mismo nombre a otro plazo sería otra
#     cotización, no una corrección.
#     El enunciado enuncia esta regla ANTES que la del estado, y el contrato pide
#     FILAS_VERSION_ANTIGUA antes que FILAS_STALE: se aplican en ese orden, así
#     las dos reglas no se pisan y las descartadas suman exactamente.
clave <- paste(tas$instrumento, tas$plazo, tas$unidad, sep = "\r")
o <- order(clave, tas$version)
tas <- tas[o, ]; clave <- clave[o]
manda <- !duplicated(clave, fromLast = TRUE)        # la última de cada clave = version más alta
FILAS_VERSION_ANTIGUA <- sum(!manda)
tas <- tas[manda, ]

# 1.3 Cotizaciones que no están en estado ok: no se usan.
es_ok <- tolower(tas$estado) == "ok"
FILAS_STALE <- sum(!es_ok)
tas <- tas[es_ok, ]
TASAS_USADAS <- nrow(tas)
if (TASAS_USADAS < 4) stop("Quedan menos de 4 cotizaciones válidas: no se puede ajustar NSS (4 betas).")

# 1.4 Plazo a años. El proveedor mezcla unidades.
u <- tolower(tas$unidad)
m_anos <- ifelse(u %in% c("anos", "años", "ano", "año", "years", "y"), tas$plazo,
          ifelse(u %in% c("meses", "mes", "months", "m"),              tas$plazo / 12,
          ifelse(u %in% c("dias", "días", "dia", "día", "days", "d"),   tas$plazo / 365, NA)))
if (anyNA(m_anos)) stop("Unidad de plazo desconocida: ", paste(unique(u[is.na(m_anos)]), collapse = ", "))
PLAZOS_EN_DIAS  <- sum(u %in% c("dias", "días", "dia", "día", "days", "d"))
PLAZOS_EN_MESES <- sum(u %in% c("meses", "mes", "months", "m"))

# 1.5 Escala. En el mismo archivo conviven 0.046185 y 4.341: la misma tasa escrita
#     en fracción y en porcentaje. Ninguna tasa del Tesoro llega al 100 %, así que
#     un valor mayor que 1 sólo puede estar en porcentaje (supuesto S3).
en_pct <- tas$tasa > 1
TASAS_EN_PORCENTAJE <- sum(en_pct)
y <- ifelse(en_pct, tas$tasa / 100, tas$tasa)

# 1.6 A tasa cero CONTINUA según la convención de cada fila.
#     ATENCIÓN: la nota del proveedor afirma que todo el archivo está en
#     capitalización continua, pero la columna 'convencion' dice otra cosa en 11 de
#     las 15 cotizaciones usadas. Se le cree a los datos, no a la nota (problema P1).
cv <- tolower(tas$convencion)
TASAS_CONTINUAS         <- sum(cv == "continua")
TASAS_EFECTIVAS         <- sum(cv == "efectiva_anual")
TASAS_NOMINAL_SEMESTRAL <- sum(cv == "nominal_semestral")
if (TASAS_CONTINUAS + TASAS_EFECTIVAS + TASAS_NOMINAL_SEMESTRAL != TASAS_USADAS)
  stop("Convención desconocida: ", paste(unique(cv), collapse = ", "))
z_obs <- ifelse(cv == "continua",      y,                       # ya es continua
         ifelse(cv == "efectiva_anual", log(1 + y),             # z = ln(1 + y_a)
                                        2 * log(1 + y / 2)))    # z = 2 ln(1 + y_2s/2)

# 1.7 Ajuste Nelson-Siegel-Svensson.
#     factor_ns(x) = (1 - exp(-x))/x, con su límite 1 en x = 0.
#     -expm1(-x) calcula 1 - exp(-x) sin la cancelación catastrófica que sufre la
#     resta literal en plazos diminutos.
factor_ns <- function(x) { r <- -expm1(-x) / x; r[x == 0] <- 1; r }
base_nss <- function(m, t1, t2) {
  f1 <- factor_ns(m / t1); e1 <- exp(-m / t1)
  f2 <- factor_ns(m / t2); e2 <- exp(-m / t2)
  cbind(1, f1, f1 - e1, f2 - e2)                   # las betas entran LINEALES
}
# Dados tau1 y tau2 la curva es lineal en los betas: MCO. Se recorre la grilla
# completa (20 x 30 = 600 pares) y se elige el de menor suma de cuadrados; si dos
# empatan manda el primero con tau1 creciente y, dentro de él, tau2 creciente.
G1 <- seq(0.25, 5, by = 0.25)
G2 <- seq(5.5, 20, by = 0.5)
mejor_ssr <- Inf; NSS_TAU1 <- NA; NSS_TAU2 <- NA; beta <- rep(NA_real_, 4)
for (t1 in G1) for (t2 in G2) {
  Xd <- base_nss(m_anos, t1, t2)
  aj <- qr.solve(Xd, z_obs)                        # MCO por descomposición QR
  ssr <- sum((z_obs - Xd %*% aj)^2)
  if (ssr < mejor_ssr - 1e-15) {                   # '<' estricto: en empate manda el primero
    mejor_ssr <- ssr; NSS_TAU1 <- t1; NSS_TAU2 <- t2; beta <- as.numeric(aj)
  }
}
NSS_B0 <- beta[1]; NSS_B1 <- beta[2]; NSS_B2 <- beta[3]; NSS_B3 <- beta[4]
NSS_RMSE_PB <- sqrt(mejor_ssr / TASAS_USADAS) * 10000

z_curva <- function(m) as.numeric(base_nss(m, NSS_TAU1, NSS_TAU2) %*% beta)
R_T <- z_curva(TT)                                 # tasa libre de riesgo de la opción


# =============================================================================
# 2. EL SUBYACENTE: el lector del D4, sólo hasta la fecha de valoración
# =============================================================================
# 2.1 Precios. El volumen no interviene en ninguna regla: se descarta al leer.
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

# SOLO INFORMACIÓN DISPONIBLE A LA FECHA DE VALORACIÓN. Este filtro va antes de
# todo lo demás, incluso antes de definir los días hábiles del fondo: un día
# posterior a la valoración no existe para este ejercicio.
vis <- fecha <= FVAL
fecha <- fecha[vis]; tk_ch <- tk_ch[vis]; px <- px[vis]; ver <- ver[vis]; esSCL <- esSCL[vis]
rm(vis); invisible(gc())

tk_niv <- sort(unique(tk_ch)); tk <- match(tk_ch, tk_niv); rm(tk_ch); invisible(gc())
dias <- sort(unique(fecha)); DIAS_FONDO <- length(dias)   # regla 1 del D4

mae <- read.csv("maestro_emisores.csv", colClasses = "character")
mae$desde_i <- as.integer(as.Date(trimws(mae$desde)))
mae$hasta_i <- as.integer(as.Date(trimws(mae$hasta)))
id_niv <- sort(unique(mae$id))
tc <- read.csv("tipo_cambio.csv", sep = ";", dec = ",", colClasses = c("character", "numeric"))
tc_f <- as.integer(as.Date(trimws(tc[[1]]), "%d-%m-%Y"))
o <- order(tc_f); tc_f <- tc_f[o]; tc_v <- tc[[2]][o]
ev <- read.csv("eventos_corporativos.csv", colClasses = c("character", "character", "character", "numeric"))
ev$fecha_i <- as.integer(as.Date(trimws(ev$fecha)))
sal <- read.csv("salidas_de_bolsa.csv", sep = ";", dec = ",",
                colClasses = c("character", "character", "character", "numeric"))
sal$ultimo_i <- as.integer(as.Date(trimws(sal$ultimo_dia)))

# 2.2 Regla 2: si un par fecha-ticker se repite, manda la version más alta.
o <- order(tk, fecha, ver)
fecha <- fecha[o]; tk <- tk[o]; px <- px[o]; ver <- ver[o]; esSCL <- esSCL[o]
rm(o, ver); invisible(gc())
N <- length(tk)
dup <- c(tk[-N] == tk[-1] & fecha[-N] == fecha[-1], FALSE)
keep <- !dup; rm(dup); invisible(gc())
fecha <- fecha[keep]; tk <- tk[keep]; px <- px[keep]; esSCL <- esSCL[keep]
rm(keep, N); invisible(gc())

# 2.3 Regla 3: ticker -> emisor según la vigencia en esa fecha.
K10 <- 10000000
m_tk <- match(mae$ticker, tk_niv); usa <- !is.na(m_tk)
mk <- m_tk[usa] * K10 + mae$desde_i[usa]; mh <- mae$hasta_i[usa]; mid <- match(mae$id[usa], id_niv)
o <- order(mk); mk <- mk[o]; mh <- mh[o]; mid <- mid[o]
asignar_id <- function(tk_v, fecha_v) {
  i <- findInterval(tk_v * K10 + fecha_v, mk)
  r <- rep(NA_integer_, length(i)); ok <- i > 0
  ok[ok] <- (mk[i[ok]] %/% K10 == tk_v[ok]) & (fecha_v[ok] <= mh[i[ok]])
  r[ok] <- mid[i[ok]]; r
}
emi <- asignar_id(tk, fecha)
val <- !is.na(emi)
if (any(!val)) avisar(sum(!val), " filas de precios no corresponden a ningún emisor vigente en su fecha; se descartan.")
fecha <- fecha[val]; px <- px[val]; esSCL <- esSCL[val]; emi <- emi[val]
rm(val, tk); invisible(gc())

# 2.4 Regla 4: las filas posteriores a ultimo_dia no cuentan.
sal_i <- match(sal$id, id_niv)
ult <- rep(NA_integer_, length(id_niv)); ult[sal_i[!is.na(sal_i)]] <- sal$ultimo_i[!is.na(sal_i)]
post <- !is.na(ult[emi]) & fecha > ult[emi]
fecha <- fecha[!post]; px <- px[!post]; esSCL <- esSCL[!post]; emi <- emi[!post]
rm(post); invisible(gc())

# 2.5 Regla 5: tipo de cambio del día; si falta, el último disponible anterior.
j <- findInterval(dias, tc_f)
tc_dia <- rep(NA_real_, DIAS_FONDO); tc_dia[j > 0] <- tc_v[j[j > 0]]
if (anyNA(tc_dia)) avisar(sum(is.na(tc_dia)), " días del fondo son anteriores al primer tipo de cambio.")

# 2.6 Eventos -> emisor.
ev_tk <- match(ev$ticker, tk_niv); ev_ok <- !is.na(ev_tk)
ev_emi <- rep(NA_integer_, nrow(ev))
ev_emi[ev_ok] <- asignar_id(ev_tk[ev_ok], ev$fecha_i[ev_ok])
ev_ok <- !is.na(ev_emi)
es_split <- ev_ok & toupper(trimws(ev$tipo)) == "SPLIT"
es_divi  <- ev_ok & toupper(trimws(ev$tipo)) == "DIVIDENDO"
cart_i <- match(cart$id, id_niv)
if (anyNA(cart_i)) stop("Hay ids de cartera.csv que no están en maestro_emisores.csv")
clave_ev <- function(e, f) e * K10 + f
k_ev  <- clave_ev(ev_emi[es_split], ev$fecha_i[es_split]); k_fac <- tapply(ev$valor[es_split], k_ev, prod)
d_ev  <- clave_ev(ev_emi[es_divi],  ev$fecha_i[es_divi]);  d_val <- tapply(ev$valor[es_divi],  d_ev, sum)
k_clave <- as.numeric(names(k_fac)); k_valor <- as.numeric(k_fac)
d_clave <- as.numeric(names(d_val)); d_valor <- as.numeric(d_val)

# 2.7 Regla 6, DOS VECES. El retorno total incluye el dividendo; el retorno de la
#     CUOTA no, porque el fondo reparte los dividendos a sus aportantes. La opción
#     es sobre la cuota. La diferencia entre ambos es la parte de dividendo, que es
#     lo único que entra en q.
o <- order(emi, fecha); emi <- emi[o]; fecha <- fecha[o]; px <- px[o]; esSCL <- esSCL[o]
rm(o); invisible(gc())
cl <- clave_ev(emi, fecha)
ubicar <- function(claves, valores, por_defecto) {
  out <- rep(por_defecto, length(cl))
  if (!length(claves)) return(out)
  p <- findInterval(claves, cl); hit <- p > 0
  hit[hit] <- cl[p[hit]] == claves[hit]
  out[p[hit]] <- valores[hit]; out
}
kf <- ubicar(k_clave, k_valor, 1)      # factor de split del día
dv <- ubicar(d_clave, d_valor, 0)      # dividendo del día, en la moneda de su bolsa
rm(cl); invisible(gc())
X <- rep(1, length(fecha)); iS <- which(esSCL)
X[iS] <- tc_dia[match(fecha[iS], dias)]

den     <- px / X                                   # precio en t, en USD, sin evento
num_px  <- (px * kf) / X                            # sólo precio ajustado por el split
num_tot <- (px * kf + dv) / X                       # precio ajustado + dividendo
primera <- !duplicated(emi)
nL <- length(den)
ret_px  <- c(NA_real_, num_px[-1]  / den[-nL] - 1); ret_px[primera]  <- NA_real_
ret_div <- c(NA_real_, (num_tot[-1] - num_px[-1]) / den[-nL]); ret_div[primera] <- NA_real_
rm(num_px, num_tot, den, kf, dv, X, px, esSCL); invisible(gc())

hay <- !is.na(ret_px)
r_emi <- emi[hay]; r_fecha <- fecha[hay]; r_px <- ret_px[hay]; r_div <- ret_div[hay]
rm(ret_px, ret_div, emi, fecha, hay); invisible(gc())

# 2.8 Regla 4 (segunda parte): el emisor que sale de bolsa entrega su retorno_final
#     el primer día hábil POSTERIOR a ultimo_dia. Es un cambio de valor de la cuota,
#     no un dividendo: aporta a la cuota y 0 a q.
sal_emi <- sal_i[!is.na(sal_i)]; sal_ult <- sal$ultimo_i[!is.na(sal_i)]
sal_ret <- sal$retorno_final[!is.na(sal_i)]
pos <- findInterval(sal_ult, dias) + 1
tiene <- pos <= DIAS_FONDO
sal_emi <- sal_emi[tiene]; sal_ret <- sal_ret[tiene]; sal_dia <- dias[pos[tiene]]

# 2.9 Regla 7: cartera de pesos fijos con rebalanceo diario.
peso <- rep(0, length(id_niv)); peso[cart_i] <- cart$peso
di <- match(r_fecha, dias)
en_cart <- peso[r_emi] != 0
rp_px <- numeric(DIAS_FONDO); rp_dv <- numeric(DIAS_FONDO)
if (any(en_cart)) {
  w <- peso[r_emi[en_cart]]
  ap <- rowsum(r_px[en_cart]  * w, di[en_cart], reorder = FALSE)
  rp_px[as.integer(rownames(ap))] <- as.numeric(ap)
  ad <- rowsum(r_div[en_cart] * w, di[en_cart], reorder = FALSE)
  rp_dv[as.integer(rownames(ad))] <- as.numeric(ad)
}
ds <- match(sal_dia, dias); sc <- peso[sal_emi] != 0
if (any(sc)) {   # rowsum() y no una asignación directa: dos salidas el mismo día se acumulan
  ap <- rowsum(sal_ret[sc] * peso[sal_emi[sc]], ds[sc], reorder = FALSE)
  i <- as.integer(rownames(ap)); rp_px[i] <- rp_px[i] + as.numeric(ap)
}

# 2.10 La muestra: desde 'inicio' hasta la fecha de valoración.
muestra <- dias >= INICIO
r  <- rp_px[muestra]                                # retornos de la CUOTA (sin dividendo)
dd <- rp_dv[muestra]                                # parte de dividendo
n  <- length(r)
N_DIAS_HIST <- n
if (n < 2 * VENT) stop("La muestra tiene ", n, " días: no alcanza para una ventana de ", VENT, ".")
if (max(dias) != FVAL) avisar("El último día con datos (", format(as.Date(max(dias), origin = "1970-01-01")),
                              ") no es la fecha de valoración: no hubo cotizaciones ese día.")

# 2.11 q: rendimiento por dividendo continuo, con los últimos 252 días de la muestra.
k252 <- max(1, n - 251)
Q_DIVIDENDOS <- log(1 + sum(dd[k252:n]))

# 2.12 Las tres sigmas, todas con los retornos de PRECIO.
SIGMA_HIST <- sd(r[(n - VENT + 1):n]) * sqrt(252)

# RiskMetrics del D4: arranca en la varianza muestral de los primeros 'ventana'
# retornos y recorre toda la muestra; la del día siguiente es la que se anualiza.
s2_ini <- var(r[1:VENT])
s2_rm <- numeric(n); s2_rm[VENT] <- s2_ini
for (t in (VENT + 1):n) s2_rm[t] <- LAMBDA * s2_rm[t - 1] + (1 - LAMBDA) * r[t - 1]^2
s2_rm_next <- LAMBDA * s2_rm[n] + (1 - LAMBDA) * r[n]^2
SIGMA_EWMA <- sqrt(s2_rm_next * 252)

# GARCH(1,1) con los mismos parámetros y el mismo arranque que el D4.
OMEGA <- (1 - G_A - G_B) * s2_ini
s2_ga <- numeric(n); s2_ga[VENT] <- s2_ini
for (t in (VENT + 1):n) s2_ga[t] <- OMEGA + G_A * r[t - 1]^2 + G_B * s2_ga[t - 1]
s2_next <- OMEGA + G_A * r[n]^2 + G_B * s2_ga[n]     # varianza del día n+1
# Pronóstico a varios días: s2_{n+k} = s2_largo + (a+b)^(k-1) (s2_{n+1} - s2_largo).
# La sigma del horizonte es la que corresponde a la varianza diaria PROMEDIO de los
# próximos HOR días (el día siguiente es el primero), anualizada.
ab <- G_A + G_B
s2_largo <- if (ab < 1) OMEGA / (1 - ab) else s2_next
kk <- 0:(HOR - 1)
s2_path <- s2_largo + ab^kk * (s2_next - s2_largo)
SIGMA_GARCH_T <- sqrt(mean(s2_path) * 252)           # la sigma de la valoración


# =============================================================================
# 3. LAS OPCIONES
# =============================================================================
# Black-Scholes con dividendo continuo (Merton 1973).
bs <- function(S, K, r, q, s, T) {
  d1 <- (log(S / K) + (r - q + s * s / 2) * T) / (s * sqrt(T))
  d2 <- d1 - s * sqrt(T)
  list(put  = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1),
       call = S * exp(-q * T) * pnorm(d1)  - K * exp(-r * T) * pnorm(d2),
       d1 = d1, d2 = d2)
}
o <- bs(S0, K, R_T, Q_DIVIDENDOS, SIGMA_GARCH_T, TT)
BS_PUT  <- o$put
BS_CALL <- o$call
PARIDAD <- BS_CALL - BS_PUT - (S0 * exp(-Q_DIVIDENDOS * TT) - K * exp(-R_T * TT))

# Binomial CRR. Para una opción EUROPEA la inducción hacia atrás equivale a
# descontar el valor esperado bajo la binomial(N, p); se usa dbinom, que es exacto
# y evita los 500 pasos. La verificación lo contrasta con la inducción explícita.
dt <- TT / NBIN
uu <- exp(SIGMA_GARCH_T * sqrt(dt)); dnn <- 1 / uu
pp <- (exp((R_T - Q_DIVIDENDOS) * dt) - dnn) / (uu - dnn)
if (pp <= 0 || pp >= 1) stop("La probabilidad neutral al riesgo de la binomial quedó fuera de (0,1): ", pp)
jj <- 0:NBIN
ST_bin <- S0 * uu^jj * dnn^(NBIN - jj)
BIN_PUT <- exp(-R_T * TT) * sum(dbinom(jj, NBIN, pp) * pmax(K - ST_bin, 0))

# Monte Carlo con variables antitéticas: n_mc/2 normales; cada par promedia el pago
# con +Z y con -Z. El error estándar se calcula sobre los promedios de cada par,
# que son independientes entre sí (los dos miembros de un par no lo son).
set.seed(SEMILLA)
npar <- NMC %/% 2
Z <- rnorm(npar)
drift <- (R_T - Q_DIVIDENDOS - SIGMA_GARCH_T^2 / 2) * TT
difu  <- SIGMA_GARCH_T * sqrt(TT)
pago <- (pmax(K - S0 * exp(drift + difu * Z), 0) + pmax(K - S0 * exp(drift - difu * Z), 0)) / 2
MC_PUT <- exp(-R_T * TT) * mean(pago)
MC_SE  <- exp(-R_T * TT) * sd(pago) / sqrt(npar)

# Griegas de la put y probabilidad neutral al riesgo de ejercicio.
PUT_DELTA <- -exp(-Q_DIVIDENDOS * TT) * pnorm(-o$d1)
PUT_GAMMA <- exp(-Q_DIVIDENDOS * TT) * dnorm(o$d1) / (S0 * SIGMA_GARCH_T * sqrt(TT))
PUT_VEGA  <- S0 * exp(-Q_DIVIDENDOS * TT) * dnorm(o$d1) * sqrt(TT) * 0.01   # por 1 punto porcentual
PROB_EJERCICIO <- pnorm(-o$d2)

# La misma put con las otras dos sigmas: sensibilidad al supuesto de volatilidad.
BS_PUT_SIGMA_HIST <- bs(S0, K, R_T, Q_DIVIDENDOS, SIGMA_HIST, TT)$put
BS_PUT_SIGMA_EWMA <- bs(S0, K, R_T, Q_DIVIDENDOS, SIGMA_EWMA, TT)$put

# Pérdida máxima cubierta: con la put comprada, el peor caso es terminar en K
# habiendo pagado la prima, financiada al plazo.
PERDIDA_MAX_CUBIERTA <- (S0 - K + BS_PUT * exp(R_T * TT)) / S0

# Collar de costo cero: la call vendida cuyo precio iguala al de la put. El precio
# de la call cae con K, así que la ecuación tiene una sola raíz: bisección.
f_collar <- function(Kc) bs(S0, Kc, R_T, Q_DIVIDENDOS, SIGMA_GARCH_T, TT)$call - BS_PUT
hi <- S0
while (f_collar(hi) > 0 && hi < S0 * 1000) hi <- hi * 2
if (f_collar(S0) <= 0) stop("La call en el dinero ya vale menos que la put: no hay collar de costo cero con Kc > S0.")
COLLAR_K_CALL <- uniroot(f_collar, c(S0, hi), tol = 1e-12)$root


# =============================================================================
# 4. LOS BONOS
# =============================================================================
bon <- read.csv("bonos_fondo.csv", colClasses = c("character", "numeric", "numeric", "numeric", "character"))
bon$venc_i <- as.integer(as.Date(trimws(bon$vencimiento)))
# Una fecha que no existe (un 29 de febrero en un año no bisiesto) se convierte en NA
# sin avisar: se detiene con un mensaje claro en vez de arrastrar el NA.
if (anyNA(bon$venc_i)) stop("Vencimiento ilegible en bonos_fondo.csv: ",
                            paste(bon$bono[is.na(bon$venc_i)], bon$vencimiento[is.na(bon$venc_i)],
                                  sep = "=", collapse = ", "))
if (any(!is.finite(bon$nominal_usd_mm) | !is.finite(bon$cupon_anual_pct) | !is.finite(bon$frecuencia)))
  stop("Hay nominal, cupón o frecuencia no numéricos en bonos_fondo.csv")
vig <- bon$venc_i > FVAL                      # vencido = vence en la fecha de valoración o antes
BONOS_VENCIDOS <- sum(!vig)
N_BONOS_VIGENTES <- sum(vig)
if (BONOS_VENCIDOS > 0) avisar(BONOS_VENCIDOS, " bono(s) ya vencido(s) a la fecha de valoración: se excluyen.")

# Resta de meses respetando el fin de mes: si el día del vencimiento no existe en el
# mes destino (un 31 en febrero), se usa el último día de ese mes.
sumar_meses <- function(d, k) {
  lt <- as.POSIXlt(as.Date(d, origin = "1970-01-01"))
  dia0 <- lt$mday
  tot <- (lt$year + 1900) * 12 + lt$mon + k
  anio <- tot %/% 12; mes <- tot %% 12 + 1
  prim <- as.Date(sprintf("%04d-%02d-01", anio, mes))
  ultd <- as.integer(format(seq(prim, by = "month", length.out = 2)[2] - 1, "%d"))
  as.integer(prim) + (pmin(dia0, ultd) - 1)
}

# Flujos de cada bono vigente: hacia atrás desde el vencimiento, cada 12/frecuencia
# meses, conservando los posteriores a la fecha de valoración. En el vencimiento se
# paga además el nominal.
flujo_t <- numeric(0); flujo_cf <- numeric(0)
for (i in which(vig)) {
  fr <- bon$frecuencia[i]
  if (!(fr %in% c(1, 2, 3, 4, 6, 12))) stop("Frecuencia de cupón no divide 12 en el bono ", bon$bono[i])
  paso <- 12 / fr
  cupon <- bon$nominal_usd_mm[i] * (bon$cupon_anual_pct[i] / 100) / fr
  fechas <- integer(0); k <- 0
  repeat {
    f <- sumar_meses(bon$venc_i[i], -paso * k)
    if (f <= FVAL) break
    fechas <- c(fechas, f); k <- k + 1
    if (k > 2000) stop("Demasiadas fechas de cupón en el bono ", bon$bono[i])
  }
  cf <- rep(cupon, length(fechas))
  cf[fechas == bon$venc_i[i]] <- cf[fechas == bon$venc_i[i]] + bon$nominal_usd_mm[i]
  flujo_t  <- c(flujo_t,  (fechas - FVAL) / 365)
  flujo_cf <- c(flujo_cf, cf)
}
valor_con <- function(h) sum(flujo_cf * exp(-(z_curva(flujo_t) + h) * flujo_t))
h <- 1e-4                                      # 1 punto base
V0 <- valor_con(0); Vm <- valor_con(-h); Vp <- valor_con(h)
VALOR_BONOS  <- V0
DURACION_MOD <- (Vm - Vp) / (2 * V0 * h)
CONVEXIDAD   <- (Vp + Vm - 2 * V0) / (V0 * h^2)
DV01         <- (Vm - Vp) / 2                  # millones de USD por 1 pb

CAMBIO_SHOCK_REAL      <- valor_con(SHOCK) / V0 - 1
CAMBIO_SHOCK_DURACION  <- -DURACION_MOD * SHOCK
CAMBIO_SHOCK_DUR_CONV  <- -DURACION_MOD * SHOCK + 0.5 * CONVEXIDAD * SHOCK^2


# =============================================================================
# 5. ESCRIBIR
# =============================================================================
res <- data.frame(
  metrica = c("NSS_B0","NSS_B1","NSS_B2","NSS_B3","NSS_TAU1","NSS_TAU2","NSS_RMSE_PB","R_T",
              "N_DIAS_HIST","Q_DIVIDENDOS","SIGMA_HIST","SIGMA_EWMA","SIGMA_GARCH_T",
              "BS_PUT","BS_CALL","PARIDAD","BIN_PUT","MC_PUT","MC_SE","PUT_DELTA","PUT_GAMMA",
              "PUT_VEGA","PROB_EJERCICIO","BS_PUT_SIGMA_HIST","BS_PUT_SIGMA_EWMA",
              "PERDIDA_MAX_CUBIERTA","COLLAR_K_CALL","N_BONOS_VIGENTES","VALOR_BONOS",
              "DURACION_MOD","CONVEXIDAD","DV01","CAMBIO_SHOCK_REAL","CAMBIO_SHOCK_DURACION",
              "CAMBIO_SHOCK_DUR_CONV"),
  valor = c(NSS_B0, NSS_B1, NSS_B2, NSS_B3, NSS_TAU1, NSS_TAU2, NSS_RMSE_PB, R_T,
            N_DIAS_HIST, Q_DIVIDENDOS, SIGMA_HIST, SIGMA_EWMA, SIGMA_GARCH_T,
            BS_PUT, BS_CALL, PARIDAD, BIN_PUT, MC_PUT, MC_SE, PUT_DELTA, PUT_GAMMA,
            PUT_VEGA, PROB_EJERCICIO, BS_PUT_SIGMA_HIST, BS_PUT_SIGMA_EWMA,
            PERDIDA_MAX_CUBIERTA, COLLAR_K_CALL, N_BONOS_VIGENTES, VALOR_BONOS,
            DURACION_MOD, CONVEXIDAD, DV01, CAMBIO_SHOCK_REAL, CAMBIO_SHOCK_DURACION,
            CAMBIO_SHOCK_DUR_CONV))
write.csv(res, "resultados_D5.csv", row.names = FALSE, quote = FALSE)

cal <- data.frame(
  indicador = c("FILAS_TASAS","FILAS_VERSION_ANTIGUA","FILAS_STALE","TASAS_USADAS",
                "TASAS_EN_PORCENTAJE","PLAZOS_EN_DIAS","PLAZOS_EN_MESES","TASAS_CONTINUAS",
                "TASAS_EFECTIVAS","TASAS_NOMINAL_SEMESTRAL","BONOS_VENCIDOS"),
  valor = c(FILAS_TASAS, FILAS_VERSION_ANTIGUA, FILAS_STALE, TASAS_USADAS,
            TASAS_EN_PORCENTAJE, PLAZOS_EN_DIAS, PLAZOS_EN_MESES, TASAS_CONTINUAS,
            TASAS_EFECTIVAS, TASAS_NOMINAL_SEMESTRAL, BONOS_VENCIDOS))
write.csv(cal, "calidad_tasas.csv", row.names = FALSE, quote = FALSE)

cat(sprintf("Listo en %.1f minutos. %d tasas usadas de %d; n = %d días hasta %s; %d bonos vigentes.\n",
            as.numeric(Sys.time() - t_inicio, units = "mins"), TASAS_USADAS, FILAS_TASAS,
            n, format(as.Date(FVAL, origin = "1970-01-01")), N_BONOS_VIGENTES))
print(res, row.names = FALSE, digits = 8)
print(cal, row.names = FALSE)
