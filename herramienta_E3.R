# =============================================================================
# FIN443 - Examen E3, Parte B: herramienta de riesgo (D4 + D5 + D6 en un solo comando)
# Autor: Vicente Parodi  -  RUT 21.527.326-1
# -----------------------------------------------------------------------------
# Uso:   Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Ej.:   Rscript herramienta_E3.R base_E3 21527326-1 salida
#
# Lee los CSV crudos de <carpeta_datos> (no los modifica), toma la cartera del <RUT> desde
# carteras_E3.csv y escribe en <carpeta_salida>:
#   resultados_E3.csv  (metrica,valor: las 30 métricas del examen, en orden)
#   riesgo_D4.csv, backtest_D4.csv, calidad_datos_D4.csv   (salida completa del D4)
#   resultados_D5.csv, calidad_tasas_D5.csv                (salida completa del D5)
#   resultados_D6.csv, calidad_D6.csv                      (salida completa del D6)
# Solo usa R base (paquetes stats y utils), así que no hay que instalar nada.
# Las piezas D4 y D5 parten de las pautas comentadas publicadas (ver LEEME.md); la D6 sigue el
# enunciado del desafío 6.
# =============================================================================
options(stringsAsFactors = FALSE, warn = 1)
t_inicio <- Sys.time()

# ---- 0. Argumentos -----------------------------------------------------------------------------
args <- commandArgs(TRUE)
if (length(args) < 3) stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>")
DATOS <- args[1]; RUT <- args[2]; SALIDA <- args[3]
if (!file.exists(file.path(DATOS, "maestro_emisores.csv"))) {     # por si los CSV quedaron en una subcarpeta
  m <- list.files(DATOS, pattern = "^maestro_emisores\\.csv$", recursive = TRUE, full.names = TRUE)
  if (!length(m)) stop("No encuentro maestro_emisores.csv en ", DATOS)
  DATOS <- dirname(m[1])
}
dir.create(SALIDA, showWarnings = FALSE, recursive = TRUE)
f <- function(a) file.path(DATOS, a)
msg <- function(...) cat(sprintf("[%5.0f s] ", as.numeric(difftime(Sys.time(), t_inicio, units = "secs"))), ..., "\n", sep = "")

# ---- 1. Cartera del RUT ------------------------------------------------------------------------
# El RUT se compara sin puntos ni espacios (21.527.326-1 = 21527326-1) y con la K en mayúscula.
norm_rut <- function(x) toupper(gsub("[^0-9kK]", "", x))
carteras <- read.csv(f("carteras_E3.csv"), colClasses = c("character", "character", "numeric"))
cart <- carteras[norm_rut(carteras$rut) == norm_rut(RUT), c("id", "peso")]
if (nrow(cart) == 0) stop("El RUT ", RUT, " no está en carteras_E3.csv")
msg("Cartera del RUT ", RUT, ": ", nrow(cart), " emisores, pesos suman ", format(sum(cart$peso)))

# ---- 2. Lector de datos crudos (reglas 1 a 8 del D4) -------------------------------------------
leer_bases <- function() {
  mae <- read.csv(f("maestro_emisores.csv"), colClasses = "character")
  scl <- read.table(f("precios_SCL.csv"), sep = ";", dec = ",", header = TRUE, colClasses = c("character", "character", "numeric", "numeric", "integer"))
  nyc <- read.csv(f("precios_NYC.csv"), colClasses = c("character", "character", "numeric", "numeric", "integer"))
  tc  <- read.table(f("tipo_cambio.csv"), sep = ";", dec = ",", header = TRUE, colClasses = c("character", "numeric"))
  eve <- read.csv(f("eventos_corporativos.csv"), colClasses = c("character", "character", "character", "numeric"))
  sal <- read.table(f("salidas_de_bolsa.csv"), sep = ";", dec = ",", header = TRUE, colClasses = c("character", "character", "character", "numeric"))
  scl$fecha <- format(as.Date(scl$fecha, "%d/%m/%Y")); tc$fecha <- format(as.Date(tc$fecha, "%d-%m-%Y"))   # fechas a ISO
  x <- rbind(data.frame(fecha = scl$fecha, ticker = scl$ticker, precio = scl$cierre, version = scl$version, bolsa = "SCL"),
             data.frame(fecha = nyc$date, ticker = nyc$ticker, precio = nyc$close, version = nyc$version, bolsa = "NYC"))
  list(mae = mae, x = x, tc = tc, eve = eve, sal = sal, FE = sort(unique(x$fecha)),   # FE: días hábiles del fondo
       filas_scl = nrow(scl), filas_nyc = nrow(nyc))
}

# Devuelve, para cada día del fondo: retorno total y retorno de precio de la cartera (USD) y el índice de mercado.
retornos <- function(B, cart) {
  mae <- B$mae; tc <- B$tc; eve <- B$eve; sal <- B$sal; FE <- B$FE; x <- B$x
  # (a) filas corregidas: por fecha y ticker vale la versión más alta
  x <- x[order(x$fecha, x$ticker, -x$version), ]
  x <- x[!duplicated(x[, c("fecha", "ticker")]), ]
  # (b) ticker -> id vigente en esa fecha (desde <= fecha <= hasta)
  a_id <- function(tk, fe) { m <- match(tk, mae$ticker); ifelse(!is.na(m) & fe >= mae$desde[m] & fe <= mae$hasta[m], mae$id[m], NA) }
  x$id <- a_id(x$ticker, x$fecha); x <- x[!is.na(x$id), ]
  # (c) filas posteriores al último día de transacción: no cuentan
  u <- sal$ultimo_dia[match(x$id, sal$id)]; x <- x[is.na(u) | x$fecha <= u, ]
  # (d) tipo de cambio: último disponible en o antes de la fecha (solo Santiago)
  tc <- tc[order(tc$fecha), ]
  fx <- function(fe) tc$clp_por_usd[findInterval(as.numeric(as.Date(fe)), as.numeric(as.Date(tc$fecha)))]
  x$fx <- 1; s <- x$bolsa == "SCL"; x$fx[s] <- fx(x$fecha[s])
  # (e) splits y dividendos, asignados al id del ticker vigente en la fecha del evento
  eve$id <- a_id(eve$ticker, eve$fecha); key <- paste(x$id, x$fecha)
  x$k <- 1; x$D <- 0
  es <- eve[eve$tipo == "SPLIT", ];     x$k[match(paste(es$id, es$fecha), key, 0)] <- es$valor[paste(es$id, es$fecha) %in% key]
  ed <- eve[eve$tipo == "DIVIDENDO", ]; x$D[match(paste(ed$id, ed$fecha), key, 0)] <- ed$valor[paste(ed$id, ed$fecha) %in% key]
  # (f) retorno entre filas consecutivas del mismo emisor: total (con dividendo) y de precio (sin dividendo)
  x <- x[order(x$id, x$fecha), ]; n <- nrow(x); mismo <- c(FALSE, x$id[-1] == x$id[-n])
  ant <- c(NA, (x$precio / x$fx)[-n])
  rt <- ((x$precio * x$k + x$D) / x$fx) / ant - 1; rp <- (x$precio * x$k / x$fx) / ant - 1
  rt[!mismo] <- NA; rp[!mismo] <- NA
  t_sal <- function(i) findInterval(as.numeric(as.Date(sal$ultimo_dia[i])), as.numeric(as.Date(FE))) + 1
  # (g) cartera: pesos fijos; 0 los días sin fila; retorno_final el primer día hábil tras la salida
  serie <- function(r) {
    R <- matrix(0, length(FE), nrow(cart)); ok <- !is.na(r) & x$id %in% cart$id
    R[cbind(match(x$fecha[ok], FE), match(x$id[ok], cart$id))] <- r[ok]
    for (i in which(sal$id %in% cart$id)) { t <- t_sal(i); if (t <= length(FE)) R[t, match(sal$id[i], cart$id)] <- sal$retorno_final[i] }
    as.vector(R %*% cart$peso)
  }
  # (h) índice de mercado: promedio simple de todos los emisores con retorno ese día (+ salidas de ese día)
  okr <- !is.na(rt); dia <- match(x$fecha[okr], FE)
  S <- numeric(length(FE)); N <- numeric(length(FE))
  sr <- rowsum(rt[okr], dia, reorder = TRUE); nr <- rowsum(rep(1, sum(okr)), dia, reorder = TRUE)
  S[as.integer(rownames(sr))] <- sr; N[as.integer(rownames(nr))] <- nr
  for (i in which(sal$id %in% x$id)) { t <- t_sal(i); if (t <= length(FE)) { S[t] <- S[t] + sal$retorno_final[i]; N[t] <- N[t] + 1 } }
  list(fecha = FE, total = serie(rt), precio = serie(rp), rm = ifelse(N > 0, S / pmax(N, 1), 0))
}

calidad_d4 <- function(B, cart) {
  mae <- B$mae; sal <- B$sal; eve <- B$eve
  x <- B$x[, c("fecha", "ticker")]; u <- unique(x)
  u$id <- mae$id[match(u$ticker, mae$ticker)]; ud <- sal$ultimo_dia[match(u$id, sal$id)]
  eve$id <- mae$id[match(eve$ticker, mae$ticker)]
  data.frame(indicador = c("FILAS_SCL", "FILAS_NYC", "DIAS_FONDO", "PARES_DUPLICADOS", "EMISORES_CON_CAMBIO_TICKER",
                           "DIAS_FONDO_SIN_TC", "FILAS_POST_SALIDA", "SPLITS_CARTERA", "DIVIDENDOS_CARTERA"),
             valor = c(B$filas_scl, B$filas_nyc, length(B$FE), sum(duplicated(x)), sum(table(mae$id) > 1),
                       sum(!(B$FE %in% B$tc$fecha)), sum(!is.na(ud) & u$fecha > ud),
                       sum(eve$tipo == "SPLIT" & eve$id %in% cart$id), sum(eve$tipo == "DIVIDENDO" & eve$id %in% cart$id)))
}

# ---- 3. D4: riesgo, backtest del VaR y comparación con el mercado ------------------------------
xl <- function(a, p) if (a == 0) 0 else a * log(p)                     # 0 * ln 0 = 0
kupiec <- function(I, alfa) { T <- length(I); N <- sum(I); p0 <- 1 - alfa
  -2 * (xl(T - N, 1 - p0) + xl(N, p0) - xl(T - N, 1 - N / T) - xl(N, N / T)) }
christ_ind <- function(I) { a <- I[-length(I)]; b <- I[-1]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1); n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  p01 <- n01 / (n00 + n01); p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0; p1 <- (n01 + n11) / (n00 + n01 + n10 + n11)
  -2 * (xl(n00 + n10, 1 - p1) + xl(n01 + n11, p1) - (xl(n00, 1 - p01) + xl(n01, p01) + xl(n10, 1 - p11) + xl(n11, p11))) }
pv1 <- function(x) 1 - pchisq(x, 1); pv2 <- function(x) 1 - pchisq(x, 2)

riesgo_d4 <- function(ser, par) {
  alfa <- par$alfa; v <- par$ventana; lam <- par$lambda; ga <- par$garch_alfa; gb <- par$garch_beta
  usar <- ser$fecha >= par$inicio; L <- -ser$total[usar]; fe <- ser$fecha[usar]; n <- length(L); r <- -L; rmu <- ser$rm[usar]
  q <- function(x) unname(quantile(x, alfa, type = 7)); z <- qnorm(alfa)
  VH <- q(L); m <- mean(r); s <- sd(L)
  tt <- (v + 1):n; desde <- function(t) (t - v):(t - 1)                # ventana: las v pérdidas ANTERIORES
  vh <- vapply(tt, function(t) q(L[desde(t)]), 0)
  eh <- vapply(seq_along(tt), function(j) { x <- L[desde(tt[j])]; mean(x[x >= vh[j]]) }, 0)
  vn <- vapply(tt, function(t) { x <- L[desde(t)]; mean(x) + sd(x) * z }, 0)
  s0 <- var(r[1:v])
  s2 <- numeric(n); s2[v + 1] <- s0                                     # RiskMetrics
  for (t in (v + 2):n) s2[t] <- lam * s2[t - 1] + (1 - lam) * r[t - 1]^2
  g2 <- numeric(n); g2[v + 1] <- s0; om <- (1 - ga - gb) * s0            # GARCH(1,1) con parámetros dados
  for (t in (v + 2):n) g2[t] <- om + ga * r[t - 1]^2 + gb * g2[t - 1]
  vr <- z * sqrt(s2[tt]); vg <- z * sqrt(g2[tt])
  s2n <- lam * s2[n] + (1 - lam) * r[n]^2; g2n <- om + ga * r[n]^2 + gb * g2[n]
  e <- rep(NA_real_, n); e[(v + 1):n] <- L[(v + 1):n] / sqrt(s2[(v + 1):n])   # FHS
  t2 <- (2 * v + 1):n
  vf <- vapply(t2, function(t) sqrt(s2[t]) * q(e[(t - v):(t - 1)]), 0)
  VFS <- sqrt(s2n) * q(e[(n - v + 1):n])
  Ih <- as.integer(L[tt] > vh); In <- as.integer(L[tt] > vn); Ir <- as.integer(L[tt] > vr); Ig <- as.integer(L[tt] > vg)
  If <- as.integer(L[t2] > vf)
  uc <- kupiec(Ih, alfa); li <- christ_ind(Ih)
  Z2 <- sum(L[tt] * Ih / eh) / (length(tt) * (1 - alfa)) - 1
  val <- c(VH, mean(L[L >= VH]), -m + s * z, -m + s * dnorm(z) / (1 - alfa), z * sqrt(s2n), z * sqrt(g2n), VFS,
           n, prod(1 + r) - 1, length(tt), sum(Ih), sum(In), sum(Ir), sum(Ig),
           uc, pv1(uc), li, pv1(li), uc + li, pv2(uc + li),
           pv1(kupiec(Ir, alfa)), pv2(kupiec(Ir, alfa) + christ_ind(Ir)), pv1(kupiec(Ig, alfa)), pv2(kupiec(Ig, alfa) + christ_ind(Ig)),
           length(t2), sum(If), pv1(kupiec(If, alfa)), Z2,
           prod(1 + rmu) - 1, cov(r, rmu) / var(rmu), q(rmu - r))
  met <- c("VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "VAR_RM_SIGUIENTE", "VAR_GARCH_SIGUIENTE",
    "VAR_FHS_SIGUIENTE", "N_DIAS", "RET_ACUM", "BT_N_OBS", "BT_INCUMPL_HIST", "BT_INCUMPL_NORMAL", "BT_INCUMPL_RM",
    "BT_INCUMPL_GARCH", "KUPIEC_LR", "KUPIEC_PVALOR", "CHRIST_LR_IND", "CHRIST_PVALOR_IND", "CHRIST_LR_CC",
    "CHRIST_PVALOR_CC", "KUPIEC_PVALOR_RM", "CHRIST_PVALOR_CC_RM", "KUPIEC_PVALOR_GARCH", "CHRIST_PVALOR_CC_GARCH",
    "BT_N_OBS_FHS", "BT_INCUMPL_FHS", "KUPIEC_PVALOR_FHS", "ES_BT_Z2", "RET_ACUM_MERCADO", "BETA_MERCADO", "VAR_HIST_ACTIVO")
  bt <- data.frame(fecha = fe[tt], perdida = L[tt], var_hist = vh, es_hist = eh, var_normal = vn, var_rm = vr, var_garch = vg,
                   var_fhs = NA_real_, incumpl_hist = Ih, incumpl_normal = In, incumpl_rm = Ir, incumpl_garch = Ig, incumpl_fhs = NA_integer_)
  bt$var_fhs[match(t2, tt)] <- vf; bt$incumpl_fhs[match(t2, tt)] <- If
  list(riesgo = data.frame(metrica = met, valor = val), backtest = bt)
}

# ---- 4. D5: curva NSS, opciones sobre la cartera y riesgo de tasas de los bonos ----------------
nss_base <- function(m, t1, t2) { f1 <- (1 - exp(-m / t1)) / (m / t1)
  cbind(1, f1, f1 - exp(-m / t1), (1 - exp(-m / t2)) / (m / t2) - exp(-m / t2)) }
curva <- function() {
  d <- read.csv(f("tasas_mercado.csv"), comment.char = "#", stringsAsFactors = FALSE)   # la nota del proveedor es un comentario
  filas <- nrow(d)
  d <- d[order(d$instrumento, -d$version), ]; antiguas <- sum(duplicated(d$instrumento)); d <- d[!duplicated(d$instrumento), ]
  stale <- sum(d$estado != "ok"); d <- d[d$estado == "ok", ]
  pct <- d$tasa > 0.3; y <- ifelse(pct, d$tasa / 100, d$tasa)          # % o fracción: ninguna tasa del Tesoro supera 30 %
  m <- ifelse(d$unidad == "dias", d$plazo / 365, ifelse(d$unidad == "meses", d$plazo / 12, d$plazo))
  # Se usa la convención de CADA fila (la nota "todo es continuo" del proveedor no calza con los datos)
  z <- ifelse(d$convencion == "continua", y, ifelse(d$convencion == "efectiva_anual", log(1 + y), 2 * log(1 + y / 2)))
  mejor <- list(sse = Inf)
  for (t1 in seq(0.25, 5, by = 0.25)) for (t2 in seq(5.5, 20, by = 0.5)) {
    X <- nss_base(m, t1, t2); b <- qr.coef(qr(X), z); sse <- sum((z - X %*% b)^2)
    if (sse < mejor$sse - 1e-18) mejor <- list(sse = sse, b = unname(b), t1 = t1, t2 = t2)
  }
  mejor$rmse_pb <- sqrt(mejor$sse / length(z)) * 1e4
  mejor$z <- function(t) as.vector(nss_base(t, mejor$t1, mejor$t2) %*% mejor$b)
  mejor$calidad <- c(filas, antiguas, stale, length(z), sum(pct), sum(d$unidad == "dias"), sum(d$unidad == "meses"),
                     sum(d$convencion == "continua"), sum(d$convencion == "efectiva_anual"), sum(d$convencion == "nominal_semestral"))
  mejor
}
bonos <- function(cv, par) {
  b <- read.csv(f("bonos_fondo.csv"), colClasses = c(bono = "character", vencimiento = "character"))
  fv <- as.Date(par$fecha_valoracion); vig <- as.Date(b$vencimiento) > fv     # solo los bonos vigentes
  flujos <- do.call(rbind, lapply(which(vig), function(i) {
    fr <- b$frecuencia[i]; venc <- as.Date(b$vencimiento[i])
    fe <- seq(venc, by = paste0("-", 12 / fr, " months"), length.out = 400); fe <- fe[fe > fv]
    cup <- b$nominal_usd_mm[i] * b$cupon_anual_pct[i] / 100 / fr          # cupón por período
    data.frame(t = as.numeric(fe - fv) / 365, cf = cup + ifelse(fe == venc, b$nominal_usd_mm[i], 0))
  }))
  zt <- cv$z(flujos$t)
  P <- function(s) sum(flujos$cf * exp(-(zt + s) * flujos$t))
  h <- 1e-4; P0 <- P(0); Pu <- P(h); Pd <- P(-h); sh <- par$shock_pb / 1e4
  D <- (Pd - Pu) / (2 * P0 * h); C <- (Pu + Pd - 2 * P0) / (P0 * h^2)
  list(val = c(sum(vig), P0, D, C, (Pd - Pu) / 2, P(sh) / P0 - 1, -D * sh, -D * sh + 0.5 * C * sh^2), vencidos = sum(!vig))
}
bs <- function(S, K, r, q, s, T) { d1 <- (log(S / K) + (r - q + s^2 / 2) * T) / (s * sqrt(T)); d2 <- d1 - s * sqrt(T)
  list(put = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1),
       call = S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2), d1 = d1, d2 = d2) }
opciones <- function(ser, par, r) {
  fv <- par$fecha_valoracion
  usar <- ser$fecha >= par$inicio & ser$fecha <= fv                      # solo información a la fecha de valoración
  rp <- ser$precio[usar]                                                 # retornos de PRECIO (la cuota no incluye dividendos)
  dv <- (ser$total - ser$precio)[usar]                                   # parte del retorno que viene de dividendos
  n <- length(rp); v <- par$ventana; lam <- par$lambda; a <- par$garch_alfa; b <- par$garch_beta; h <- par$horizonte_dias
  s_hist <- sd(rp[(n - v + 1):n]) * sqrt(252)
  s0 <- var(rp[1:v]); s2 <- g2 <- numeric(n); s2[v + 1] <- g2[v + 1] <- s0; om <- (1 - a - b) * s0
  for (t in (v + 2):n) { s2[t] <- lam * s2[t - 1] + (1 - lam) * rp[t - 1]^2; g2[t] <- om + a * rp[t - 1]^2 + b * g2[t - 1] }
  s2n <- lam * s2[n] + (1 - lam) * rp[n]^2; g2n <- om + a * rp[n]^2 + b * g2[n]
  phi <- a + b; vbar <- s0 + (g2n - s0) * (1 - phi^h) / (h * (1 - phi))   # varianza diaria promedio de los próximos h días
  s_ewma <- sqrt(252 * s2n); s_g <- sqrt(252 * vbar)
  q <- log(1 + sum(dv[(n - 251):n]))
  S <- par$S0; K <- par$k_put * S; T <- par$T; N <- par$N_binomial
  o <- bs(S, K, r, q, s_g, T)
  dt <- T / N; u <- exp(s_g * sqrt(dt)); dd <- 1 / u; p <- (exp((r - q) * dt) - dd) / (u - dd); j <- 0:N
  bin <- exp(-r * T) * sum(dbinom(j, N, p) * pmax(K - S * u^j * dd^(N - j), 0))
  set.seed(par$semilla_mc); Z <- rnorm(par$n_mc / 2); mu <- (r - q - s_g^2 / 2) * T; sT <- s_g * sqrt(T)
  pay <- 0.5 * (pmax(K - S * exp(mu + sT * Z), 0) + pmax(K - S * exp(mu - sT * Z), 0))
  kc <- uniroot(function(k) bs(S, k, r, q, s_g, T)$call - o$put, c(S, 10 * S), tol = 1e-12)$root
  c(n, q, s_hist, s_ewma, s_g,
    o$put, o$call, o$call - o$put - (S * exp(-q * T) - K * exp(-r * T)), bin,
    exp(-r * T) * mean(pay), exp(-r * T) * sd(pay) / sqrt(length(pay)),
    -exp(-q * T) * pnorm(-o$d1), exp(-q * T) * dnorm(o$d1) / (S * s_g * sqrt(T)), S * exp(-q * T) * dnorm(o$d1) * sqrt(T) / 100,
    pnorm(-o$d2), bs(S, K, r, q, s_hist, T)$put, bs(S, K, r, q, s_ewma, T)$put, (S - K + o$put * exp(r * T)) / S, kc)
}
resolver_d5 <- function(ser) {
  par <- read.csv(f("parametros_D5.csv"), colClasses = c(fecha_valoracion = "character", inicio = "character"))
  cv <- curva(); r <- cv$z(par$T); bo <- bonos(cv, par)
  met <- c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3", "NSS_TAU1", "NSS_TAU2", "NSS_RMSE_PB", "R_T",
    "N_DIAS_HIST", "Q_DIVIDENDOS", "SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T",
    "BS_PUT", "BS_CALL", "PARIDAD", "BIN_PUT", "MC_PUT", "MC_SE", "PUT_DELTA", "PUT_GAMMA", "PUT_VEGA", "PROB_EJERCICIO",
    "BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA", "PERDIDA_MAX_CUBIERTA", "COLLAR_K_CALL",
    "N_BONOS_VIGENTES", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "DV01",
    "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV")
  cal <- c("FILAS_TASAS", "FILAS_VERSION_ANTIGUA", "FILAS_STALE", "TASAS_USADAS", "TASAS_EN_PORCENTAJE",
    "PLAZOS_EN_DIAS", "PLAZOS_EN_MESES", "TASAS_CONTINUAS", "TASAS_EFECTIVAS", "TASAS_NOMINAL_SEMESTRAL", "BONOS_VENCIDOS")
  list(resultados = data.frame(metrica = met, valor = c(cv$b, cv$t1, cv$t2, cv$rmse_pb, r, opciones(ser, par, r), bo$val)),
       calidad = data.frame(indicador = cal, valor = c(cv$calidad, bo$vencidos)))
}

# ---- 5. D6: ¿habilidad o suerte? (Newey-West) y ¿qué volatilidad pronostica mejor? (GARCH, QLIKE) ----
# Varianza GARCH(1,1) con media cero: h1 = s0, h_t = w + a r_{t-1}^2 + b h_{t-1}  (w = (1-a-b) s0)
camino_garch <- function(r, a, b, s0) { m <- length(r)
  as.vector(stats::filter(c(s0, (1 - a - b) * s0 + a * r[-m]^2), b, method = "recursive")) }
camino_rm <- function(r, lam, s0) { m <- length(r)                       # RiskMetrics: h_t = lam h_{t-1} + (1-lam) r_{t-1}^2
  as.vector(stats::filter(c(s0, (1 - lam) * r[-m]^2), lam, method = "recursive")) }
logver <- function(r, h) -0.5 * sum(log(2 * pi) + log(h) + r^2 / h)

resolver_d6 <- function(ser) {
  p6 <- read.csv(f("parametros_D6.csv"), colClasses = c(inicio = "character", fin_estimacion = "character"))
  # Tasa libre de riesgo: fechas mm/dd/aaaa, desordenadas; "." = sin dato; DTB3 en % anual
  tb <- read.csv(f("tbill_3m.csv"), colClasses = "character", strip.white = TRUE)
  names(tb)[1:2] <- c("DATE", "DTB3")                                  # por posición (evita problemas de BOM o espacios)
  ftb <- as.Date(tb$DATE, "%m/%d/%Y")
  if (all(is.na(ftb))) ftb <- as.Date(tb$DATE)                          # por si viniera en formato ISO
  ytb <- suppressWarnings(as.numeric(tb$DTB3))
  ok <- !is.na(ytb) & !is.na(ftb)
  tv <- data.frame(f = ftb[ok], y = ytb[ok]); tv <- tv[order(tv$f), ]
  usar <- ser$fecha >= p6$inicio
  fe <- ser$fecha[usar]; r <- ser$total[usar]; rmk <- ser$rm[usar]
  k <- findInterval(as.numeric(as.Date(fe)), as.numeric(tv$f))          # última cotización válida en o antes del día
  if (any(k == 0)) stop("Hay días del fondo sin ninguna cotización previa de la T-bill")
  y <- tv$y[k]; rf <- y / 100 / 252
  e <- r - rf; em <- rmk - rf
  dm <- fe <= p6$fin_estimacion; n <- sum(dm); oos <- which(!dm)
  # (C) media del exceso: t clásico y t de Newey-West (Bartlett, L = floor(4 (n/100)^(2/9)))
  L <- floor(4 * (n / 100)^(2 / 9)); w <- 1 - (1:L) / (L + 1)
  ed <- e[dm]; eb <- mean(ed); dd <- ed - eb
  gam <- function(j) sum(dd[(j + 1):n] * dd[1:(n - j)]) / n
  V <- gam(0) + 2 * sum(w * vapply(1:L, gam, 0))
  t_cl <- eb / (sd(ed) / sqrt(n)); t_nw <- eb / sqrt(V / n)
  # Regresión e_t = a + b em_t + u_t, errores estándar clásico y de Newey-West (sin corrección g.l.)
  X <- cbind(1, em[dm]); XXi <- solve(crossprod(X)); bet <- as.vector(XXi %*% crossprod(X, ed)); u <- as.vector(ed - X %*% bet)
  Vcl <- sum(u^2) / (n - 2) * XXi
  Xu <- X * u; S <- crossprod(Xu)
  for (j in 1:L) { G <- crossprod(Xu[(j + 1):n, , drop = FALSE], Xu[1:(n - j), , drop = FALSE]); S <- S + w[j] * (G + t(G)) }
  Vnw <- XXi %*% S %*% XXi
  # (D) GARCH(1,1) estimado por grilla, sobre r_t (no el exceso), dentro de muestra
  rd <- r[dm]; s0 <- var(rd)
  best <- -Inf
  for (ia in 1:30) for (ib in 50:98) {
    if (ia + ib >= 99.5) next                                            # sin alfa + beta >= 0,995
    l <- logver(rd, camino_garch(rd, ia / 100, ib / 100, s0))
    if (l > best) { best <- l; A <- ia / 100; Bb <- ib / 100 }           # empates: queda el primero
  }
  l_d4 <- logver(rd, camino_garch(rd, p6$garch_alfa_d4, p6$garch_beta_d4, s0))
  l_rm <- logver(rd, camino_rm(rd, p6$lambda, s0))
  # (E) fuera de muestra: pronósticos con información hasta t-1
  v <- p6$ventana
  hH <- vapply(oos, function(t) var(r[(t - v):(t - 1)]), 0)
  hR <- camino_rm(r, p6$lambda, s0)[oos]
  hGall <- camino_garch(r, A, Bb, s0); hG <- hGall[oos]
  ql <- function(h) mean(log(h) + r[oos]^2 / h)
  QL <- c(ql(hH), ql(hR), ql(hG))
  Ig <- as.integer(-r[oos] > qnorm(p6$alfa) * sqrt(hG))
  N <- length(r); h_sig <- (1 - A - Bb) * s0 + A * r[N]^2 + Bb * hGall[N]
  met <- c("N_IS", "MEDIA_EXCESO", "T_CLASICO", "NW_LAGS", "T_NW", "ALFA_ANUAL", "BETA", "T_ALFA_CLASICO", "T_ALFA_NW", "T_BETA_NW",
    "GARCH_ALFA", "GARCH_BETA", "GARCH_PERSISTENCIA", "GARCH_VIDA_MEDIA", "GARCH_LOGVER", "LOGVER_D4", "LOGVER_RM",
    "N_OOS", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO", "INCUMPL_GARCH_OOS", "KUPIEC_PVALOR_GARCH_OOS", "VOL_GARCH_SIGUIENTE")
  val <- c(n, eb, t_cl, L, t_nw, 252 * bet[1], bet[2], bet[1] / sqrt(Vcl[1, 1]), bet[1] / sqrt(Vnw[1, 1]), bet[2] / sqrt(Vnw[2, 2]),
           A, Bb, A + Bb, log(0.5) / log(A + Bb), best, l_d4, l_rm,
           length(oos), QL, which.min(QL), sum(Ig), pv1(kupiec(Ig, p6$alfa)), sqrt(252 * h_sig))
  mismo_dia <- as.Date(fe) %in% tv$f
  cal <- data.frame(indicador = c("FILAS_TBILL", "TBILL_FALTANTES", "DIAS_FONDO_SIN_TBILL", "RF_PROMEDIO_PCT"),
                    valor = c(nrow(tb), sum(is.na(ytb)), sum(!mismo_dia), mean(y[dm])))
  list(resultados = data.frame(metrica = met, valor = val), calidad = cal)
}

# ---- 6. Ejecución ------------------------------------------------------------------------------
escribir <- function(d, a) write.csv(d, file.path(SALIDA, a), row.names = FALSE, quote = FALSE)
msg("Leyendo datos crudos de ", normalizePath(DATOS))
B <- leer_bases()
ser <- retornos(B, cart); msg("Retornos listos: ", length(ser$fecha), " días hábiles del fondo")
par4 <- read.csv(f("parametros_riesgo.csv"), colClasses = c(inicio = "character"))
d4 <- riesgo_d4(ser, par4); msg("D4 listo (riesgo y backtest)")
d5 <- resolver_d5(ser); msg("D5 listo (curva, opciones y bonos)")
d6 <- resolver_d6(ser); msg("D6 listo (Newey-West, GARCH y validación fuera de muestra)")
escribir(d4$riesgo, "riesgo_D4.csv"); escribir(d4$backtest, "backtest_D4.csv"); escribir(calidad_d4(B, cart), "calidad_datos_D4.csv")
escribir(d5$resultados, "resultados_D5.csv"); escribir(d5$calidad, "calidad_tasas_D5.csv")
escribir(d6$resultados, "resultados_D6.csv"); escribir(d6$calidad, "calidad_D6.csv")

todo <- rbind(d4$riesgo, d5$resultados, d6$resultados)
E3 <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST", "KUPIEC_PVALOR",
  "CHRIST_PVALOR_CC", "BETA_MERCADO", "R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL",
  "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL", "T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW",
  "GARCH_ALFA", "GARCH_BETA", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")
res <- data.frame(metrica = E3, valor = todo$valor[match(E3, todo$metrica)])
escribir(res, "resultados_E3.csv")
print(res, digits = 10, row.names = FALSE)
msg("Listo. Resultados en ", normalizePath(file.path(SALIDA, "resultados_E3.csv")))
