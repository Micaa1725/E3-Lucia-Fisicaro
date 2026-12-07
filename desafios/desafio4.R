# =============================================================================
# Desafío 4 - Pieza 3 de la maqueta: riesgo de una cartera regional con datos crudos
# Nombre: Lucia Fisicaro   RUT: 21869561-2
# Uso: Rscript desafio4.R   (en la carpeta con los 7 archivos de datos y SU cartera.csv)
# Salidas: riesgo.csv (31 filas), calidad_datos.csv (9 filas) y backtest.csv
# No use setwd() ni rutas de su computador: lea y escriba en la carpeta actual.
# =============================================================================
t_inicio <- Sys.time()
suppressPackageStartupMessages(library(data.table))

sep_par <- if (grepl(";", readLines("parametros_riesgo.csv", n = 1))) ";" else ","
par  <- read.csv("parametros_riesgo.csv", sep = sep_par, dec = if (sep_par == ";") "," else ".",
                 colClasses = c(inicio = "character"))
cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))     # sus 20 filas de carteras_D4.csv
inicio <- as.Date(par$inicio, tryFormats = c("%Y-%m-%d", "%d-%m-%Y", "%d/%m/%Y"))

# ---- Funciones de apoyo ------------------------------------------------------
# revisar(): imprime OK o ALERTA. No detiene el programa (si los datos ocultos traen algo raro,
# el código debe seguir corriendo), pero deja el aviso en la consola.
revisar <- function(cond, txt) cat(if (isTRUE(cond)) "  OK     " else "  ALERTA ", txt, "\n")

# a_fecha(): convierte texto a fecha. Convierte solo las fechas distintas (unas 3.700) y las reparte
# a los millones de filas; es mucho más rápido que convertir fila por fila.
a_fecha <- function(x, formato) { u <- unique(x); d <- as.Date(u, formato); d[match(x, u)] }

# a_numero(): convierte texto a número aceptando formato chileno ("1.176,37") o internacional ("1176.37").
a_numero <- function(x) {
  x <- trimws(as.character(x))
  chileno <- grepl(",", x)
  x[chileno] <- gsub(",", ".", gsub(".", "", x[chileno], fixed = TRUE), fixed = TRUE)
  as.numeric(x)
}

cat("\n=== PARTE 1: LEER Y LIMPIAR ===\n")

# =============================================================================
# 1. LEER
# =============================================================================
# Santiago: separador ; y coma decimal, fecha dd/mm/aaaa.  Nueva York: separador , y punto, fecha aaaa-mm-dd.
# Se leen solo las columnas que se usan (el volumen no se necesita) para ahorrar memoria.
scl <- fread("precios_SCL.csv", sep = ";", dec = ",", select = c("fecha", "ticker", "cierre", "version"),
             colClasses = list(character = c("fecha", "ticker")))
nyc <- fread("precios_NYC.csv", sep = ",", dec = ".", select = c("date", "ticker", "close", "version"),
             colClasses = list(character = c("date", "ticker")))
FILAS_SCL <- nrow(scl)      # filas de datos tal como vienen (fread no cuenta el encabezado)
FILAS_NYC <- nrow(nyc)
if (!is.numeric(scl$cierre)) scl[, cierre := a_numero(cierre)]
if (!is.numeric(nyc$close))  nyc[, close  := a_numero(close)]

# Se juntan las dos bolsas en una sola tabla con nombres comunes.
pr <- rbindlist(list(
  scl[, .(fecha = a_fecha(fecha, "%d/%m/%Y"), ticker, precio = cierre, version)],
  nyc[, .(fecha = a_fecha(date,  "%Y-%m-%d"), ticker, precio = close,  version)]))
rm(scl, nyc); invisible(gc())
revisar(!anyNA(pr$fecha),  "todas las fechas de precios se leyeron")
revisar(!anyNA(pr$precio), "todos los precios se leyeron como número")
revisar(all(pr$precio > 0, na.rm = TRUE), "todos los precios son positivos")
pr <- pr[!is.na(fecha) & !is.na(precio)]

# =============================================================================
# 2. LIMPIAR
# =============================================================================
# Regla 1: días hábiles del fondo = todas las fechas que aparecen en cualquiera de las dos bolsas.
dias <- sort(unique(pr$fecha))
DIAS_FONDO <- length(dias)

# Regla 2: filas corregidas. Si un par fecha-ticker aparece más de una vez, vale la versión más alta.
# Se ordena por ticker, fecha y versión de MAYOR a menor, y se deja la primera fila de cada par.
PARES_DUPLICADOS <- sum(duplicated(pr, by = c("fecha", "ticker")))
setorder(pr, ticker, fecha, -version)
pr <- unique(pr, by = c("ticker", "fecha"))
revisar(!anyDuplicated(pr, by = c("ticker", "fecha")), "después de limpiar no quedan pares fecha-ticker repetidos")

# Regla 3: ticker -> id. Cada fila se asigna al id cuyo ticker estaba vigente ese día (desde <= fecha <= hasta).
# Es un cruce por ticker Y por rango de fechas (join "no-equi" de data.table).
ma <- fread("maestro_emisores.csv", colClasses = "character")
ma[, `:=`(desde = as.Date(desde), hasta = as.Date(hasta))]
EMISORES_CON_CAMBIO_TICKER <- ma[, .N, by = id][N > 1, .N]
pr[ma, on = .(ticker, fecha >= desde, fecha <= hasta), `:=`(id = i.id, bolsa = i.bolsa)]
n_sin_id <- pr[is.na(id), .N]
cat("  Filas de precios sin id vigente (ticker fuera de su rango de fechas):", n_sin_id, "\n")
pr <- pr[!is.na(id)]
revisar(!anyDuplicated(pr, by = c("id", "fecha")), "cada emisor tiene a lo más un precio por día")

# Regla 4: salidas de bolsa. Las filas posteriores a ultimo_dia no cuentan.
sal <- fread("salidas_de_bolsa.csv", colClasses = "character")        # separador detectado automáticamente
sal[, `:=`(ultimo_dia = as.Date(ultimo_dia), retorno_final = a_numero(retorno_final))]
revisar(!anyNA(sal$ultimo_dia) && !anyNA(sal$retorno_final), "salidas de bolsa leídas (fecha y retorno_final)")
pr[sal, on = "id", ultimo_dia := i.ultimo_dia]
FILAS_POST_SALIDA <- pr[!is.na(ultimo_dia) & fecha > ultimo_dia, .N]   # pares fecha-ticker distintos (ya sin repetidos)
pr <- pr[is.na(ultimo_dia) | fecha <= ultimo_dia]
pr[, ultimo_dia := NULL]

# Regla 5: tipo de cambio. Para un día sin dato se usa el último valor disponible anterior.
tc <- fread("tipo_cambio.csv", sep = ";", colClasses = "character")
setnames(tc, c("fecha", "clp_usd"))
tc[, `:=`(fecha = as.Date(fecha, "%d-%m-%Y"), clp_usd = a_numero(clp_usd))]
tc <- tc[!is.na(fecha) & !is.na(clp_usd)]
DIAS_FONDO_SIN_TC <- sum(!dias %in% tc$fecha)
setkey(tc, fecha)
tc_dia <- tc[J(dias), roll = TRUE]           # roll = TRUE: si falta el día, toma el último anterior
revisar(!anyNA(tc_dia$clp_usd), "todos los días del fondo tienen tipo de cambio (después de rellenar)")

# Eventos corporativos: se asignan al id con el ticker vigente en la fecha del evento (igual que la regla 3).
ev <- fread("eventos_corporativos.csv", colClasses = list(character = c("ticker", "fecha", "tipo")))
ev[, fecha := as.Date(fecha)]
if (!is.numeric(ev$valor)) ev[, valor := a_numero(valor)]
ev[ma, on = .(ticker, fecha >= desde, fecha <= hasta), id := i.id]
SPLITS_CARTERA     <- ev[id %in% cart$id & tipo == "SPLIT", .N]
DIVIDENDOS_CARTERA <- ev[id %in% cart$id & tipo == "DIVIDENDO", .N]

# =============================================================================
# 5a. ESCRIBIR calidad_datos.csv
# =============================================================================
calidad <- data.frame(
  indicador = c("FILAS_SCL", "FILAS_NYC", "DIAS_FONDO", "PARES_DUPLICADOS", "EMISORES_CON_CAMBIO_TICKER",
                "DIAS_FONDO_SIN_TC", "FILAS_POST_SALIDA", "SPLITS_CARTERA", "DIVIDENDOS_CARTERA"),
  valor = c(FILAS_SCL, FILAS_NYC, DIAS_FONDO, PARES_DUPLICADOS, EMISORES_CON_CAMBIO_TICKER,
            DIAS_FONDO_SIN_TC, FILAS_POST_SALIDA, SPLITS_CARTERA, DIVIDENDOS_CARTERA))
write.csv(calidad, "calidad_datos.csv", row.names = FALSE, quote = FALSE)
cat("\n  calidad_datos.csv:\n"); print(calidad, row.names = FALSE)

# =============================================================================
# DIAGNÓSTICO TEMPORAL (para verificar; se puede borrar al final)
# =============================================================================
cat("\n--- Diagnóstico de mi cartera ---\n")
revisar(nrow(cart) == 20 && abs(sum(cart$peso) - 1) < 1e-6, "cartera: 20 emisores y pesos suman 1")
revisar(all(cart$id %in% ma$id), "todos mis emisores están en el maestro")
print(pr[id %in% cart$id, .(bolsa = bolsa[1], filas = .N, primer_dia = min(fecha), ultimo_dia = max(fecha),
                            precio_min = min(precio), precio_max = max(precio)), by = id][order(id)])
cat("Eventos de mi cartera:\n"); print(ev[id %in% cart$id, .N, by = tipo])
cat("Splits de mi cartera:\n"); print(ev[id %in% cart$id & tipo == "SPLIT"])
cat("Eventos del archivo que no calzan con ningún id vigente:", ev[is.na(id), .N], "\n")
cat("Filas de precios que quedan después de limpiar:", nrow(pr), "\n")
cat("Tiempo hasta aquí:", round(as.numeric(difftime(Sys.time(), t_inicio, units = "mins")), 1), "minutos\n")

# =============================================================================
# 3. CRUZAR: retorno total en USD de cada emisor, cartera e índice de mercado
# =============================================================================
cat("\n=== PARTE 2: RETORNOS, CARTERA Y MERCADO ===\n")
pr[, c("ticker", "version") := NULL]     # ya no se necesitan (ahorra memoria)
setorder(pr, id, fecha)                  # cada emisor con sus filas en orden de fecha

# Factor de split (k) y dividendo (D) de cada emisor y día. Si no hay evento: k = 1 y D = 0.
evd <- ev[!is.na(id), .(k = prod(valor[tipo == "SPLIT"]), D = sum(valor[tipo == "DIVIDENDO"])), by = .(id, fecha)]
pr[evd, on = .(id, fecha), `:=`(k = i.k, D = i.D)]
pr[is.na(k), k := 1]
pr[is.na(D), D := 0]

# Tipo de cambio X de cada día (CLP por USD). En Nueva York X = 1 (ya está en dólares).
pr[tc_dia, on = "fecha", X := i.clp_usd]
pr[bolsa == "NYC", X := 1]

# Regla 6: r_t = [(P_t * k_t + D_t) / X_t] / [P_t' / X_t'] - 1,  con t' = la fila ANTERIOR del mismo emisor.
# shift() trae el valor de la fila anterior. La primera fila de cada emisor no tiene anterior: queda sin retorno.
pr[, ret := ((precio * k + D) / X) / (shift(precio) / shift(X)) - 1]
pr[rowid(id) == 1L, ret := NA_real_]

# Regla 4: el emisor que sale entrega su retorno_final el PRIMER día hábil del fondo después de ultimo_dia.
# findInterval() busca la posición del último día del fondo <= ultimo_dia; +1 es el día siguiente.
sal[, dia_final := dias[findInterval(ultimo_dia, dias) + 1]]   # NA si la salida es el último día de la muestra

# Tabla de todos los retornos: los de la regla 6 + los retornos finales de las salidas.
rets <- rbind(pr[!is.na(ret), .(fecha, id, ret)],
              sal[!is.na(dia_final), .(fecha = dia_final, id, ret = retorno_final)])

# Base: un renglón por cada día del fondo. Un día sin retorno cuenta como 0.
base <- data.table(fecha = dias)

# Regla 8: índice de mercado = promedio simple de los retornos de los emisores que tienen retorno ese día.
mkt <- rets[, .(rm = mean(ret), n_emisores = .N), by = fecha]
base[mkt, on = "fecha", `:=`(rm = i.rm, n_emisores = i.n_emisores)]
base[is.na(rm), `:=`(rm = 0, n_emisores = 0L)]

# Regla 7: cartera con pesos fijos: r_p = suma(peso_i * r_i). Emisor sin retorno ese día aporta 0.
rc <- rets[id %in% cart$id]
rc[cart, on = "id", w := i.peso]
port <- rc[, .(rp = sum(w * ret)), by = fecha]
base[port, on = "fecha", rp := i.rp]
base[is.na(rp), rp := 0]

# Muestra: días con fecha >= inicio. Pérdida L = -r_p.
serie <- base[fecha >= inicio]
n  <- nrow(serie)
rp <- serie$rp
rm_ <- serie$rm                         # (rm_ con guion bajo para no tapar la función rm())
L  <- -rp
alfa <- par$alfa

N_DIAS           <- n
RET_ACUM         <- prod(1 + rp) - 1
RET_ACUM_MERCADO <- prod(1 + rm_) - 1
BETA_MERCADO     <- cov(rp, rm_) / var(rm_)
VAR_HIST_ACTIVO  <- unname(quantile(rm_ - rp, alfa))     # lo que el fondo pierde frente al índice

# ---- Chequeos de la parte 2 ---------------------------------------------------
revisar(n == DIAS_FONDO - sum(dias < inicio), "N_DIAS = días del fondo desde 'inicio'")
revisar(!anyNA(rp) && !anyNA(rm_), "la cartera y el mercado tienen un valor todos los días")
revisar(all(is.finite(rets$ret)), "no hay retornos infinitos (precio anterior 0 o tipo de cambio faltante)")
revisar(abs(coef(lm(rp ~ rm_))[2] - BETA_MERCADO) < 1e-10, "beta: la fórmula y la regresión dan lo mismo (dos caminos)")

# =============================================================================
# DIAGNÓSTICO TEMPORAL DE LA PARTE 2 (para verificar; se puede borrar al final)
# =============================================================================
cat("\n--- Diagnóstico parte 2 ---\n")
cat("N_DIAS:", N_DIAS, "| RET_ACUM:", round(RET_ACUM, 4), "| RET_ACUM_MERCADO:", round(RET_ACUM_MERCADO, 4),
    "| BETA:", round(BETA_MERCADO, 4), "| VAR_HIST_ACTIVO:", round(VAR_HIST_ACTIVO, 5), "\n")
cat("Retorno diario de la cartera (muestra):\n"); print(summary(rp)); cat("Desv. estándar:", sd(rp), "\n")
cat("Retorno diario del mercado (muestra):\n");   print(summary(rm_)); cat("Desv. estándar:", sd(rm_), "\n")
cat("Emisores que entran al índice cada día:\n"); print(summary(serie$n_emisores))
cat("Días de la muestra con mercado = 0 (nadie con retorno):", sum(serie$n_emisores == 0), "\n")

cat("\nLos 10 retornos diarios más extremos de MI cartera (revisar si alguno es un error de datos):\n")
cols <- c("id", "fecha", "precio", "k", "D", "X", "ret")
ext <- pr[id %in% cart$id & !is.na(ret)][order(-abs(ret))][1:10, ..cols]
print(ext)

cat("\nEl día del split de mi cartera (con k, el retorno debe verse normal):\n")
sp <- ev[id %in% cart$id & tipo == "SPLIT", .(id, fecha)]
for (j in seq_len(nrow(sp))) {
  ii <- which(pr$id == sp$id[j] & pr$fecha == sp$fecha[j])
  if (length(ii)) print(pr[(ii - 1):ii, ..cols])
}

cat("\nUn día con dividendo de un emisor de Santiago de mi cartera (para calcular a mano en Excel):\n")
dv <- pr[id %in% cart$id & bolsa == "SCL" & D > 0][1]
if (nrow(dv)) { ii <- which(pr$id == dv$id & pr$fecha == dv$fecha); print(pr[(ii - 1):ii, ..cols]) }

cat("\nSalidas de bolsa de mi cartera (día en que entregan su retorno_final):\n")
print(sal[id %in% cart$id, .(id, ultimo_dia, evento, retorno_final, dia_final)])

cat("\nEventos de mi cartera en días SIN precio del emisor (no entrarían al retorno):",
    nrow(ev[id %in% cart$id][!pr, on = .(id, fecha)]), "\n")
cat("Tiempo hasta aquí:", round(as.numeric(difftime(Sys.time(), t_inicio, units = "mins")), 1), "minutos\n")

# =============================================================================
# 4. RIESGO
# =============================================================================
# Las fórmulas van dentro de funciones para poder probarlas aparte con datos inventados
# (eso lo hace validar_montecarlo.R).

# 0 * ln(0) = 0 (convención de la clase): si la cantidad es 0, el término vale 0.
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))

# Test de Kupiec: ¿la cantidad de incumplimientos es la esperada (p = 1 - alfa)?
kupiec <- function(I, p) {
  T <- length(I); N <- sum(I); ph <- N / T
  LR <- -2 * (xlogy(T - N, 1 - p) + xlogy(N, p) - xlogy(T - N, 1 - ph) - xlogy(N, ph))
  c(LR = LR, p = pchisq(LR, 1, lower.tail = FALSE))
}

# Test de Christoffersen: ¿los incumplimientos vienen agrupados? (n_ij = días que pasan del estado i al j)
christoffersen <- function(I, p) {
  a0 <- I[-length(I)]; a1 <- I[-1]
  n00 <- sum(a0 == 0 & a1 == 0); n01 <- sum(a0 == 0 & a1 == 1)
  n10 <- sum(a0 == 1 & a1 == 0); n11 <- sum(a0 == 1 & a1 == 1)
  p01 <- n01 / (n00 + n01); p11 <- n11 / (n10 + n11); pi_ <- (n01 + n11) / (n00 + n01 + n10 + n11)
  l0 <- xlogy(n00 + n10, 1 - pi_) + xlogy(n01 + n11, pi_)                                   # una sola probabilidad
  l1 <- xlogy(n00, 1 - p01) + xlogy(n01, p01) + xlogy(n10, 1 - p11) + xlogy(n11, p11)       # una por estado
  LR_ind <- -2 * (l0 - l1)
  LR_cc  <- unname(kupiec(I, p)["LR"]) + LR_ind
  c(LR_ind = LR_ind, p_ind = pchisq(LR_ind, 1, lower.tail = FALSE),
    LR_cc = LR_cc, p_cc = pchisq(LR_cc, 2, lower.tail = FALSE))
}

# Todo el riesgo de una serie de pérdidas L. Devuelve las métricas y la tabla del backtest.
calcular_riesgo <- function(L, fechas, alfa, v, lambda, a, b) {
  n <- length(L); r <- -L; z <- qnorm(alfa); p <- 1 - alfa
  q <- function(x) quantile(x, alfa, names = FALSE)        # cuantil con interpolación lineal (type 7)
  m <- list()
  
  # Regla de riesgo 1: toda la muestra
  m$VAR_HIST   <- q(L)
  m$ES_HIST    <- mean(L[L >= m$VAR_HIST])
  m$VAR_NORMAL <- -mean(r) + sd(r) * z
  m$ES_NORMAL  <- -mean(r) + sd(r) * dnorm(z) / (1 - alfa)
  
  # Regla 2: backtest histórico y normal. El día t usa SOLO las v pérdidas anteriores: L[(t-v):(t-1)].
  bt <- (v + 1):n
  var_h <- es_h <- var_n <- rep(NA_real_, n)
  for (t in bt) {
    w <- L[(t - v):(t - 1)]
    var_h[t] <- q(w)
    es_h[t]  <- mean(w[w >= var_h[t]])
    var_n[t] <- mean(w) + sd(w) * z                 # = -media(r) + s z, con r = -w
  }
  
  # Regla 3: RiskMetrics. sigma2[t] es la varianza para el día t (usa información hasta t-1).
  s2 <- rep(NA_real_, n + 1)
  s2[v + 1] <- var(r[1:v])
  for (t in (v + 2):(n + 1)) s2[t] <- lambda * s2[t - 1] + (1 - lambda) * r[t - 1]^2
  var_rm <- z * sqrt(s2[1:n])
  
  # Regla 4: GARCH(1,1) con a y b dados (no se estima). omega fija la varianza de largo plazo en s2[v+1].
  g2 <- rep(NA_real_, n + 1)
  g2[v + 1] <- var(r[1:v])
  omega <- (1 - a - b) * g2[v + 1]
  for (t in (v + 2):(n + 1)) g2[t] <- omega + a * r[t - 1]^2 + b * g2[t - 1]
  var_g <- z * sqrt(g2[1:n])
  
  # Regla 5: FHS. Pérdidas estandarizadas e = L / sigma (RiskMetrics) y cuantil de las v anteriores.
  e <- rep(NA_real_, n)
  e[(v + 1):n] <- L[(v + 1):n] / sqrt(s2[(v + 1):n])
  var_f <- rep(NA_real_, n)
  bt_f <- if (2 * v + 1 <= n) (2 * v + 1):n else integer(0)
  for (t in bt_f) var_f[t] <- sqrt(s2[t]) * q(e[(t - v):(t - 1)])
  
  # Regla 6: VaR del día siguiente (n + 1)
  m$VAR_RM_SIGUIENTE    <- z * sqrt(s2[n + 1])
  m$VAR_GARCH_SIGUIENTE <- z * sqrt(g2[n + 1])
  m$VAR_FHS_SIGUIENTE   <- sqrt(s2[n + 1]) * q(e[(n - v + 1):n])
  
  # Incumplimiento: la pérdida del día supera su VaR
  inc <- function(vv) as.integer(L > vv)
  I_h <- inc(var_h)[bt]; I_n <- inc(var_n)[bt]; I_rm <- inc(var_rm)[bt]; I_g <- inc(var_g)[bt]
  I_f <- inc(var_f)[bt_f]
  
  m$N_DIAS   <- n
  m$RET_ACUM <- prod(1 + r) - 1
  m$BT_N_OBS <- length(bt)
  m$BT_INCUMPL_HIST <- sum(I_h); m$BT_INCUMPL_NORMAL <- sum(I_n)
  m$BT_INCUMPL_RM   <- sum(I_rm); m$BT_INCUMPL_GARCH <- sum(I_g)
  
  # Regla 7: tests (sin sufijo = VaR histórico)
  ku <- kupiec(I_h, p); ch <- christoffersen(I_h, p)
  m$KUPIEC_LR <- ku[["LR"]]; m$KUPIEC_PVALOR <- ku[["p"]]
  m$CHRIST_LR_IND <- ch[["LR_ind"]]; m$CHRIST_PVALOR_IND <- ch[["p_ind"]]
  m$CHRIST_LR_CC  <- ch[["LR_cc"]];  m$CHRIST_PVALOR_CC  <- ch[["p_cc"]]
  m$KUPIEC_PVALOR_RM    <- kupiec(I_rm, p)[["p"]]; m$CHRIST_PVALOR_CC_RM    <- christoffersen(I_rm, p)[["p_cc"]]
  m$KUPIEC_PVALOR_GARCH <- kupiec(I_g, p)[["p"]];  m$CHRIST_PVALOR_CC_GARCH <- christoffersen(I_g, p)[["p_cc"]]
  m$BT_N_OBS_FHS   <- length(bt_f)
  m$BT_INCUMPL_FHS <- sum(I_f)
  m$KUPIEC_PVALOR_FHS <- if (length(bt_f)) kupiec(I_f, p)[["p"]] else NA_real_
  
  # Regla 8: backtest del ES (Acerbi y Székely): Z2 > 0 = el ES subestima el riesgo
  m$ES_BT_Z2 <- sum(L[bt] * I_h / es_h[bt]) / (length(bt) * (1 - alfa)) - 1
  
  tabla <- data.frame(fecha = fechas[bt], perdida = L[bt], var_hist = var_h[bt], es_hist = es_h[bt],
                      var_normal = var_n[bt], var_rm = var_rm[bt], var_garch = var_g[bt], var_fhs = var_f[bt],
                      incumpl_hist = I_h, incumpl_normal = I_n, incumpl_rm = I_rm, incumpl_garch = I_g,
                      incumpl_fhs = inc(var_f)[bt])
  tabla$incumpl_fhs[is.na(tabla$var_fhs)] <- NA        # vacío antes de 2v + 1
  list(m = m, bt = tabla, s2 = s2, g2 = g2, omega = omega)
}

cat("\n=== PARTE 3: RIESGO ===\n")
res <- calcular_riesgo(L, serie$fecha, alfa, par$ventana, par$lambda, par$garch_alfa, par$garch_beta)
m <- res$m
m$RET_ACUM_MERCADO <- RET_ACUM_MERCADO
m$BETA_MERCADO     <- BETA_MERCADO
m$VAR_HIST_ACTIVO  <- VAR_HIST_ACTIVO

# =============================================================================
# 5. ESCRIBIR riesgo.csv y backtest.csv (punto decimal)
# =============================================================================
orden <- c("VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "VAR_RM_SIGUIENTE", "VAR_GARCH_SIGUIENTE",
           "VAR_FHS_SIGUIENTE", "N_DIAS", "RET_ACUM", "BT_N_OBS", "BT_INCUMPL_HIST", "BT_INCUMPL_NORMAL",
           "BT_INCUMPL_RM", "BT_INCUMPL_GARCH", "KUPIEC_LR", "KUPIEC_PVALOR", "CHRIST_LR_IND", "CHRIST_PVALOR_IND",
           "CHRIST_LR_CC", "CHRIST_PVALOR_CC", "KUPIEC_PVALOR_RM", "CHRIST_PVALOR_CC_RM", "KUPIEC_PVALOR_GARCH",
           "CHRIST_PVALOR_CC_GARCH", "BT_N_OBS_FHS", "BT_INCUMPL_FHS", "KUPIEC_PVALOR_FHS", "ES_BT_Z2",
           "RET_ACUM_MERCADO", "BETA_MERCADO", "VAR_HIST_ACTIVO")
riesgo <- data.frame(metrica = orden, valor = sapply(orden, function(k) as.numeric(m[[k]])), row.names = NULL)
write.csv(riesgo, "riesgo.csv", row.names = FALSE, quote = FALSE)
bt_out <- res$bt
bt_out$fecha <- format(bt_out$fecha, "%Y-%m-%d")
write.csv(bt_out, "backtest.csv", row.names = FALSE, quote = FALSE, na = "")

# ---- Chequeos de la parte 3 ---------------------------------------------------
v <- par$ventana; z <- qnorm(alfa)
revisar(m$ES_HIST >= m$VAR_HIST && m$ES_NORMAL >= m$VAR_NORMAL, "ES >= VaR (histórico y normal)")
revisar(abs(m$RET_ACUM - RET_ACUM) < 1e-12, "RET_ACUM: la parte 2 y la parte 3 dan lo mismo")
revisar(abs(res$bt$var_hist[1] - quantile(L[1:v], alfa, names = FALSE)) < 1e-12,
        "primer día del backtest: su VaR usa las pérdidas 1..v (sin mirar el futuro)")
# Dos caminos para RiskMetrics y GARCH: el loop vs. el filtro recursivo de R (stats::filter)
x_rm <- stats::filter((1 - par$lambda) * (-L[(v + 1):N_DIAS])^2, par$lambda, method = "recursive", init = res$s2[v + 1])
revisar(max(abs(res$s2[(v + 2):(N_DIAS + 1)] - x_rm)) < 1e-12, "RiskMetrics: loop y stats::filter coinciden")
x_g <- stats::filter(res$omega + par$garch_alfa * (-L[(v + 1):N_DIAS])^2, par$garch_beta, method = "recursive", init = res$g2[v + 1])
revisar(max(abs(res$g2[(v + 2):(N_DIAS + 1)] - x_g)) < 1e-12, "GARCH: loop y stats::filter coinciden")
# Dos caminos para Kupiec: la fórmula vs. el cociente de verosimilitud binomial (dbinom)
Ih <- res$bt$incumpl_hist; Tn <- length(Ih); Nn <- sum(Ih)
revisar(abs(m$KUPIEC_LR - (-2 * (dbinom(Nn, Tn, 1 - alfa, log = TRUE) - dbinom(Nn, Tn, Nn / Tn, log = TRUE)))) < 1e-8,
        "Kupiec: fórmula y binomial coinciden")
revisar(abs(m$CHRIST_LR_CC - m$KUPIEC_LR - m$CHRIST_LR_IND) < 1e-8, "LR_cc = LR de Kupiec + LR de independencia")
revisar(all(unlist(m[grep("PVALOR", names(m))]) >= 0 & unlist(m[grep("PVALOR", names(m))]) <= 1, na.rm = TRUE),
        "p-valores entre 0 y 1")
revisar(sum(res$bt$incumpl_fhs, na.rm = TRUE) == m$BT_INCUMPL_FHS && sum(!is.na(res$bt$var_fhs)) == m$BT_N_OBS_FHS,
        "backtest.csv cuadra con riesgo.csv (FHS)")

# =============================================================================
# DIAGNÓSTICO TEMPORAL DE LA PARTE 3 (material para el memo; se puede borrar al final)
# =============================================================================
cat("\n--- riesgo.csv ---\n"); print(riesgo, row.names = FALSE, digits = 6)
cat("\n--- Comparación de modelos (para la decisión del memo) ---\n")
bt <- res$bt
cmp <- data.frame(
  modelo = c("histórico", "normal", "RiskMetrics", "GARCH", "FHS"),
  obs = c(m$BT_N_OBS, m$BT_N_OBS, m$BT_N_OBS, m$BT_N_OBS, m$BT_N_OBS_FHS),
  incumpl = c(m$BT_INCUMPL_HIST, m$BT_INCUMPL_NORMAL, m$BT_INCUMPL_RM, m$BT_INCUMPL_GARCH, m$BT_INCUMPL_FHS),
  esperados = round((1 - alfa) * c(rep(m$BT_N_OBS, 4), m$BT_N_OBS_FHS), 1),
  p_kupiec = round(c(m$KUPIEC_PVALOR, kupiec(bt$incumpl_normal, 1 - alfa)[["p"]], m$KUPIEC_PVALOR_RM,
                     m$KUPIEC_PVALOR_GARCH, m$KUPIEC_PVALOR_FHS), 4),
  p_christ_cc = round(c(m$CHRIST_PVALOR_CC, christoffersen(bt$incumpl_normal, 1 - alfa)[["p_cc"]],
                        m$CHRIST_PVALOR_CC_RM, m$CHRIST_PVALOR_CC_GARCH,
                        christoffersen(na.omit(bt$incumpl_fhs), 1 - alfa)[["p_cc"]]), 4),
  var_promedio = round(sapply(bt[c("var_hist", "var_normal", "var_rm", "var_garch", "var_fhs")], mean, na.rm = TRUE), 5),
  cambio_diario_var = round(sapply(bt[c("var_hist", "var_normal", "var_rm", "var_garch", "var_fhs")],
                                   function(x) sd(diff(na.omit(x)))), 5))   # estabilidad: más chico = más estable
print(cmp, row.names = FALSE)

cat("\nCaídas de más de 40% en un día sin split registrado (posibles splits faltantes) - cociente precio hoy / ayer:\n")
pr[, cociente := precio / shift(precio)]
print(table(round(pr[!is.na(ret) & ret < -0.4, cociente], 2)))
cat("Cuántas son de mi cartera:", pr[!is.na(ret) & ret < -0.4 & id %in% cart$id, .N], "\n")
pr[, cociente := NULL]

cat("\nTiempo total:", round(as.numeric(difftime(Sys.time(), t_inicio, units = "mins")), 1), "minutos\n")