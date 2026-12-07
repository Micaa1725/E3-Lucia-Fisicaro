# =============================================================================
# Desafío 6 - Pieza 5 de la maqueta: ¿habilidad o suerte? ¿Qué modelo de volatilidad pronostica mejor?
# Nombre: Lucia Fisicaro   RUT: 21869561-2
# Uso: Rscript desafio6.R   (en la carpeta con las 6 bases del D4, SU cartera.csv, tbill_3m.csv y parametros_D6.csv)
# Salidas: resultados_D6.csv (25 filas) y calidad_D6.csv (4 filas)
#          + memo_cifras_D6.csv (todas las cifras del memo, cada una calculada aquí) y bitacora_tbill_D6.csv
# No use setwd() ni rutas de su computador: lea y escriba en la carpeta actual.
# =============================================================================
t_inicio <- Sys.time()
options(warn = 1)
if (!requireNamespace("data.table", quietly = TRUE))
  install.packages("data.table", repos = "https://cloud.r-project.org")
suppressPackageStartupMessages(library(data.table))

# ---- Funciones de apoyo ------------------------------------------------------
# revisar(): imprime OK o ALERTA. Nunca detiene el programa (con datos ocultos raros debe seguir corriendo).
revisar <- function(cond, txt) cat(if (isTRUE(cond)) "  OK     " else "  ALERTA ", txt, "\n")

# a_fecha(): convierte solo las fechas distintas y las reparte (rápido con millones de filas).
a_fecha <- function(x, formato) { u <- unique(x); d <- as.Date(u, formato); d[match(x, u)] }

# a_numero(): texto -> número. Acepta "1.176,37", "1176,37", "1176.37", " 4.39 ", "4.39%".
# Los marcadores de dato faltante de los proveedores ("." de FRED, "", NA, ND, ...) quedan como NA.
a_numero <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- trimws(gsub("%", "", as.character(x), fixed = TRUE))
  x[x %in% c("", ".", "NA", "N/A", "n/a", "ND", "NaN", "-", "#N/A", "null", "NULL", "na")] <- NA
  chileno <- !is.na(x) & grepl(",", x, fixed = TRUE)
  x[chileno] <- gsub(",", ".", gsub(".", "", x[chileno], fixed = TRUE), fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

# a_fecha_flex(): prueba varios formatos y elige el que convierte más fechas plausibles (años 1950-2100).
# Desempate (ej. mm/dd vs dd/mm cuando todos los días son <= 12): menos fines de semana y fechas en orden.
FORMATOS <- c("%Y-%m-%d", "%m/%d/%Y", "%d/%m/%Y", "%d-%m-%Y", "%m-%d-%Y", "%Y/%m/%d", "%d.%m.%Y", "%Y%m%d")
a_fecha_flex <- function(x, formatos = FORMATOS, devolver_formato = FALSE) {
  x <- trimws(as.character(x)); u <- unique(x[!is.na(x) & x != ""])
  if (!length(u)) return(if (devolver_formato) list(d = as.Date(rep(NA, length(x))), f = NA) else as.Date(rep(NA, length(x))))
  puntaje <- sapply(formatos, function(f) {
    d <- as.Date(u, f); ok <- !is.na(d) & as.integer(format(d, "%Y")) >= 1950 & as.integer(format(d, "%Y")) <= 2100
    finde <- if (any(ok)) mean(format(d[ok], "%u") %in% c("6", "7")) else 1
    orden <- if (sum(ok) > 1) mean(diff(as.numeric(d[ok])) > 0) else 0
    sum(ok) * 10 - finde + orden / 10            # primero cuántas convierte; luego desempates
  })
  f <- formatos[which.max(puntaje)]
  d <- as.Date(u, f); d[!is.na(d) & (as.integer(format(d, "%Y")) < 1950 | as.integer(format(d, "%Y")) > 2100)] <- NA
  out <- d[match(x, u)]
  if (devolver_formato) list(d = out, f = f) else out
}

# leer_flex(): lee un csv pequeño detectando el separador (; , o tabulador) en el encabezado.
# Todo se lee como texto (las conversiones las hacemos nosotros, con control).
leer_flex <- function(archivo) {
  lin <- readLines(archivo, warn = FALSE, encoding = "UTF-8")
  lin <- gsub("\r$", "", lin, useBytes = TRUE)                                 # fin de línea de Windows
  b1 <- charToRaw(lin[1])                                                        # BOM de Excel (bytes EF BB BF)
  if (length(b1) >= 3 && all(b1[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))) lin[1] <- rawToChar(b1[-(1:3)])
  lin <- lin[nzchar(trimws(lin))]                             # líneas vacías fuera
  cuenta <- c(";" = lengths(regmatches(lin[1], gregexpr(";", lin[1], fixed = TRUE))),
              "," = lengths(regmatches(lin[1], gregexpr(",", lin[1], fixed = TRUE))),
              "\t" = lengths(regmatches(lin[1], gregexpr("\t", lin[1], fixed = TRUE))))
  sep <- names(cuenta)[which.max(cuenta)]
  df <- read.table(text = lin, sep = sep, header = TRUE, colClasses = "character", quote = "\"'",
                   fill = TRUE, strip.white = TRUE, na.strings = character(0), comment.char = "",
                   check.names = FALSE)
  names(df) <- tolower(gsub("[^A-Za-z0-9_]", "", iconv(names(df), from = "", to = "ASCII", sub = "")))
  df
}

# 0 * ln(0) = 0 (convención de la clase).
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))
# Test de Kupiec (igual que en el D4): ¿la cantidad de incumplimientos es la esperada (p = 1 - alfa)?
kupiec <- function(I, p) {
  T <- length(I); N <- sum(I)
  if (T == 0) return(c(LR = NA_real_, p = NA_real_))
  ph <- N / T
  LR <- -2 * (xlogy(T - N, 1 - p) + xlogy(N, p) - xlogy(T - N, 1 - ph) - xlogy(N, ph))
  c(LR = LR, p = pchisq(LR, 1, lower.tail = FALSE))
}

# =============================================================================
# 0. PARÁMETROS Y CARTERA
# =============================================================================
cat("\n=== PARTE 0: PARÁMETROS Y CARTERA ===\n")
pr_raw <- leer_flex("parametros_D6.csv")
par <- list(
  inicio         = a_fecha_flex(pr_raw$inicio[1]),
  fin_estimacion = a_fecha_flex(pr_raw$fin_estimacion[1]),
  alfa           = a_numero(pr_raw$alfa[1]),
  ventana        = as.integer(round(a_numero(pr_raw$ventana[1]))),
  lambda         = a_numero(pr_raw$lambda[1]),
  garch_alfa_d4  = a_numero(pr_raw$garch_alfa_d4[1]),
  garch_beta_d4  = a_numero(pr_raw$garch_beta_d4[1]))
if (isTRUE(par$alfa > 1)) { cat("  ALERTA alfa > 1: se interpreta en % y se divide por 100\n"); par$alfa <- par$alfa / 100 }
revisar(!anyNA(unlist(par[c("alfa", "ventana", "lambda", "garch_alfa_d4", "garch_beta_d4")])) &&
          !is.na(par$inicio) && !is.na(par$fin_estimacion), "parámetros leídos (fechas y números)")
revisar(par$fin_estimacion > par$inicio, "fin_estimacion es posterior a inicio")
print(data.frame(parametro = names(par), valor = sapply(par, function(z) as.character(z))), row.names = FALSE)

ca_raw <- leer_flex("cartera.csv")
cart <- data.table(id = trimws(ca_raw[[1]]), peso = a_numero(ca_raw[[2]]))
revisar(nrow(cart) == 20 && abs(sum(cart$peso) - 1) < 1e-6, "cartera: 20 emisores y pesos suman 1")
revisar(!anyDuplicated(cart$id), "cartera: sin emisores repetidos")

# =============================================================================
# 1. RETORNOS (regla A del enunciado: retorno total diario en USD de la cartera e índice equiponderado)
# =============================================================================
cat("\n=== PARTE 1: RETORNOS DE LA CARTERA Y DEL MERCADO ===\n")
# Santiago: separador ; y coma decimal, fecha dd/mm/aaaa.  Nueva York: separador , y punto, fecha aaaa-mm-dd.
scl <- fread("precios_SCL.csv", sep = ";", dec = ",", select = c("fecha", "ticker", "cierre", "version"),
             colClasses = list(character = c("fecha", "ticker")))
nyc <- fread("precios_NYC.csv", sep = ",", dec = ".", select = c("date", "ticker", "close", "version"),
             colClasses = list(character = c("date", "ticker")))
if (!is.numeric(scl$cierre)) scl[, cierre := a_numero(cierre)]
if (!is.numeric(nyc$close))  nyc[, close  := a_numero(close)]
if (!is.numeric(scl$version)) scl[, version := a_numero(version)]
if (!is.numeric(nyc$version)) nyc[, version := a_numero(version)]
pr <- rbindlist(list(
  scl[, .(fecha = a_fecha(fecha, "%d/%m/%Y"), ticker = trimws(ticker), precio = cierre, version)],
  nyc[, .(fecha = a_fecha(date,  "%Y-%m-%d"), ticker = trimws(ticker), precio = close,  version)]))
rm(scl, nyc); invisible(gc())
revisar(!anyNA(pr$fecha),  "todas las fechas de precios se leyeron")
revisar(!anyNA(pr$precio), "todos los precios se leyeron como número")
pr <- pr[!is.na(fecha) & !is.na(precio)]

# Regla 1: días hábiles del fondo = fechas que aparecen en cualquiera de las dos bolsas.
dias <- sort(unique(pr$fecha))
# Regla 2: filas corregidas -> vale la versión más alta de cada par fecha-ticker.
setorder(pr, ticker, fecha, -version)
pr <- unique(pr, by = c("ticker", "fecha"))
# Regla 3: ticker -> id vigente ese día (cruce por ticker y rango de fechas).
ma <- fread("maestro_emisores.csv", colClasses = "character")
ma[, `:=`(id = trimws(id), ticker = trimws(ticker), desde = as.Date(desde), hasta = as.Date(hasta))]
pr[ma, on = .(ticker, fecha >= desde, fecha <= hasta), `:=`(id = i.id, bolsa = i.bolsa)]
pr <- pr[!is.na(id)]
revisar(!anyDuplicated(pr, by = c("id", "fecha")), "cada emisor tiene a lo más un precio por día")
revisar(all(cart$id %in% ma$id), "todos mis emisores están en el maestro")
# Regla 4: salidas de bolsa: las filas posteriores a ultimo_dia no cuentan.
sal <- fread("salidas_de_bolsa.csv", colClasses = "character")
sal[, `:=`(id = trimws(id), ultimo_dia = as.Date(ultimo_dia), retorno_final = a_numero(retorno_final))]
pr[sal, on = "id", ultimo_dia := i.ultimo_dia]
pr <- pr[is.na(ultimo_dia) | fecha <= ultimo_dia]
pr[, ultimo_dia := NULL]
# Regla 5: tipo de cambio: un día sin dato usa el último valor anterior.
tc <- fread("tipo_cambio.csv", sep = ";", colClasses = "character")
setnames(tc, c("fecha", "clp_usd"))
tc[, `:=`(fecha = as.Date(fecha, "%d-%m-%Y"), clp_usd = a_numero(clp_usd))]
tc <- tc[!is.na(fecha) & !is.na(clp_usd)]
setkey(tc, fecha)
tc_dia <- tc[J(dias), roll = TRUE]
revisar(!anyNA(tc_dia$clp_usd), "todos los días del fondo tienen tipo de cambio (después de rellenar)")
# Eventos corporativos: al id con el ticker vigente en la fecha del evento.
ev <- fread("eventos_corporativos.csv", colClasses = list(character = c("ticker", "fecha", "tipo")))
ev[, `:=`(fecha = as.Date(fecha), ticker = trimws(ticker), tipo = toupper(trimws(tipo)))]
if (!is.numeric(ev$valor)) ev[, valor := a_numero(valor)]
ev[ma, on = .(ticker, fecha >= desde, fecha <= hasta), id := i.id]

pr[, c("ticker", "version") := NULL]
setorder(pr, id, fecha)
evd <- ev[!is.na(id), .(k = prod(valor[tipo == "SPLIT"]), D = sum(valor[tipo == "DIVIDENDO"])), by = .(id, fecha)]
pr[evd, on = .(id, fecha), `:=`(k = i.k, D = i.D)]
pr[is.na(k), k := 1]
pr[is.na(D), D := 0]
pr[tc_dia, on = "fecha", X := i.clp_usd]
pr[bolsa == "NYC", X := 1]
# Regla 6: r_t = [(P_t k_t + D_t)/X_t] / [P_t'/X_t'] - 1, t' = fila anterior del mismo emisor.
pr[, ret := ((precio * k + D) / X) / (shift(precio) / shift(X)) - 1]
pr[rowid(id) == 1L, ret := NA_real_]
# Regla 4: retorno_final el primer día hábil del fondo después de ultimo_dia.
sal[, dia_final := dias[findInterval(ultimo_dia, dias) + 1]]
rets <- rbind(pr[!is.na(ret), .(fecha, id, ret)],
              sal[!is.na(dia_final) & !is.na(retorno_final), .(fecha = dia_final, id, ret = retorno_final)])
revisar(all(is.finite(rets$ret)), "no hay retornos infinitos")
rets <- rets[is.finite(ret)]
base <- data.table(fecha = dias)
# Regla 8: índice de mercado equiponderado con TODOS los emisores que tienen retorno ese día.
mkt <- rets[, .(rm = mean(ret), n_emisores = .N), by = fecha]
base[mkt, on = "fecha", `:=`(rm = i.rm, n_emisores = i.n_emisores)]
base[is.na(rm), `:=`(rm = 0, n_emisores = 0L)]
# Regla 7: cartera con pesos fijos; emisor sin retorno ese día aporta 0.
rc <- rets[id %in% cart$id]
rc[cart, on = "id", w := i.peso]
port <- rc[, .(rp = sum(w * ret)), by = fecha]
base[port, on = "fecha", rp := i.rp]
base[is.na(rp), rp := 0]
rm(pr, rets, rc); invisible(gc())
cat("  Días del fondo:", length(dias), "| desde", format(min(dias)), "hasta", format(max(dias)), "\n")
cat("  Tiempo hasta aquí:", round(as.numeric(difftime(Sys.time(), t_inicio, units = "mins")), 1), "minutos\n")

# =============================================================================
# 2. TASA LIBRE DE RIESGO (tbill_3m.csv, tal como la publica el proveedor)
# =============================================================================
cat("\n=== PARTE 2: TASA LIBRE DE RIESGO ===\n")
# Problemas del archivo público (revisados antes de programar):
#  (a) fechas en formato de EE.UU. mm/dd/aaaa (no dd/mm ni aaaa-mm-dd);
#  (b) "." = sin dato (feriados del mercado de EE.UU. u otros días sin cotización);
#  (c) DTB3 viene en % ANUAL: hay que dividir por 100 y por 252;
#  (d) no hay fila para todos los días del fondo (Chile abre días que EE.UU. cierra; el archivo termina antes o después del panel).
# Por robustez también se manejan: separador ; o tab, coma decimal, BOM, espacios, filas desordenadas,
# fechas repetidas (vale la última fila válida del archivo) y tasas inverosímiles (fuera de [-5, 30] % se tratan como inválidas).
lin_tb <- readLines("tbill_3m.csv", warn = FALSE)
FILAS_TBILL <- length(lin_tb) - 1                         # filas de datos del archivo (sin el encabezado)
tb_raw <- leer_flex("tbill_3m.csv")
col_fecha <- c(grep("date|fecha", names(tb_raw)), 1)[1]
col_tasa  <- c(grep("dtb3|tasa|rate|valor|value", names(tb_raw)), setdiff(seq_along(tb_raw), col_fecha)[1])[1]
fx <- a_fecha_flex(tb_raw[[col_fecha]], devolver_formato = TRUE)
tb <- data.table(fila = seq_len(nrow(tb_raw)), texto_fecha = tb_raw[[col_fecha]], texto_tasa = tb_raw[[col_tasa]],
                 fecha = fx$d, dtb3 = a_numero(tb_raw[[col_tasa]]))
cat("  Formato de fecha detectado:", fx$f, "| columnas usadas:", names(tb_raw)[col_fecha], "y", names(tb_raw)[col_tasa], "\n")
TBILL_FALTANTES <- sum(is.na(tb$dtb3))                    # filas sin dato (".", vacío, NA, texto no numérico)
tb[, valida := !is.na(fecha) & !is.na(dtb3) & dtb3 >= -5 & dtb3 <= 30]
revisar(sum(is.na(tb$fecha)) == 0, paste("todas las fechas de tbill se leyeron (no leídas:", sum(is.na(tb$fecha)), ")"))
revisar(sum(!is.na(tb$dtb3) & !tb$valida & !is.na(tb$fecha)) == 0,
        paste("tasas plausibles en % anual (inverosímiles descartadas:", sum(!is.na(tb$dtb3) & !tb$valida & !is.na(tb$fecha)), ")"))
revisar(!is.unsorted(tb$fecha[!is.na(tb$fecha)]), "filas de tbill en orden de fecha (si no, se ordenan)")
n_fechas_rep <- sum(duplicated(tb$fecha[tb$valida]))
revisar(n_fechas_rep == 0, paste("fechas de tbill sin repetir entre filas válidas (repetidas:", n_fechas_rep, ")"))
tbv <- tb[valida == TRUE][order(fecha, fila)]
tbv <- tbv[, .SD[.N], by = fecha]                          # fecha repetida: vale la última fila válida del archivo
setkey(tbv, fecha)
revisar(nrow(tbv) > 0, "hay al menos una cotización válida de tbill")

# Regla B: cada día del fondo usa la última cotización válida en o antes de esa fecha.
rf_dia <- tbv[J(base$fecha), .(fecha = x.fecha, dtb3), roll = TRUE]
rf_dia[, fecha := base$fecha]
sin_previa <- is.na(rf_dia$dtb3)
if (any(sin_previa & base$fecha >= par$inicio)) {         # solo si el archivo parte después de inicio
  cat("  ALERTA", sum(sin_previa & base$fecha >= par$inicio),
      "días de la muestra no tienen cotización previa: se usa la primera disponible (no hay otra opción)\n")
  rf_dia[sin_previa, dtb3 := tbv$dtb3[1]]
}
base[, dtb3 := rf_dia$dtb3]
base[, rf := dtb3 / 100 / 252]
base[, cot_mismo_dia := fecha %in% tbv$fecha]

# =============================================================================
# 3. MUESTRAS
# =============================================================================
serie <- base[fecha >= par$inicio]
N   <- nrow(serie)
r   <- serie$rp                      # retorno de la cartera (para GARCH y validación: sin restar rf)
rmk <- serie$rm                      # índice de mercado
es_is <- serie$fecha <= par$fin_estimacion
n   <- sum(es_is)                    # n = días dentro de muestra
N_IS <- n
idx_oos <- which(!es_is)
DIAS_FONDO_SIN_TBILL <- sum(!serie$cot_mismo_dia)
RF_PROMEDIO_PCT <- mean(serie$dtb3[es_is])
e_all  <- serie$rp - serie$rf
em_all <- serie$rm - serie$rf
e  <- e_all[es_is]; em <- em_all[es_is]
revisar(n > 2 && !anyNA(e) && !anyNA(em), "muestra dentro de muestra con datos (sin NA)")
revisar(all(serie$dtb3 >= 0), "rf no negativa en la muestra")
cat("  Muestra:", N, "días | DM:", n, "días (", format(serie$fecha[1]), "a", format(max(serie$fecha[es_is])),
    ") | FM:", length(idx_oos), "días\n")

# =============================================================================
# 4. ¿HABILIDAD O SUERTE? (dentro de muestra) - Newey-West escrito a mano
# =============================================================================
cat("\n=== PARTE 3: HABILIDAD O SUERTE (HAC) ===\n")
lags_regla <- function(n) floor(4 * (n / 100)^(2 / 9))

# Media con t clásico y t de Newey-West (pesos de Bartlett, gamma con 1/n).
nw_media <- function(x, L) {
  n <- length(x); m <- mean(x); d <- x - m
  g <- sapply(0:L, function(j) sum(d[(j + 1):n] * d[1:(n - j)]) / n)
  V <- g[1] + if (L > 0) 2 * sum((1 - (1:L) / (L + 1)) * g[-1]) else 0
  list(media = m, t_clasico = m / (sd(x) / sqrt(n)), V = V, se_nw = sqrt(V / n), t_nw = m / sqrt(V / n), gamma = g)
}

# MCO y = a + b x con error estándar clásico y de Newey-West (sandwich, sin corrección por g.l.).
ols_hac <- function(y, x, L) {
  n <- length(y); X <- cbind(1, x)
  XtXi <- solve(crossprod(X))
  coef <- unname(drop(XtXi %*% crossprod(X, y)))
  u <- drop(y - X %*% coef)
  V_cl <- sum(u^2) / (n - 2) * XtXi
  Xu <- X * u                                        # fila t = u_t x_t'
  S <- crossprod(Xu)                                 # sum u_t^2 x_t x_t'
  if (L > 0) for (j in 1:L) {
    G <- crossprod(Xu[(j + 1):n, , drop = FALSE], Xu[1:(n - j), , drop = FALSE])   # sum u_t u_{t-j} x_t x_{t-j}'
    S <- S + (1 - j / (L + 1)) * (G + t(G))
  }
  V_nw <- XtXi %*% S %*% XtXi
  se_cl <- unname(sqrt(diag(V_cl))); se_nw <- unname(sqrt(diag(V_nw)))
  list(a = coef[1], b = coef[2], se_cl = se_cl, se_nw = se_nw, t_cl = coef / se_cl, t_nw = coef / se_nw, u = u)
}

L <- lags_regla(n)
hm <- nw_media(e, L)
hr <- ols_hac(e, em, L)
MEDIA_EXCESO <- hm$media; T_CLASICO <- hm$t_clasico; NW_LAGS <- L; T_NW <- hm$t_nw
ALFA_ANUAL <- 252 * hr$a; BETA <- hr$b
T_ALFA_CLASICO <- hr$t_cl[1]; T_ALFA_NW <- hr$t_nw[1]; T_BETA_NW <- hr$t_nw[2]
cat(sprintf("  media exceso %.6f | t clásico %.3f | L %d | t NW %.3f\n", MEDIA_EXCESO, T_CLASICO, L, T_NW))
cat(sprintf("  alfa anual %.4f | beta %.4f | t alfa clásico %.3f | t alfa NW %.3f | t beta NW %.3f\n",
            ALFA_ANUAL, BETA, T_ALFA_CLASICO, T_ALFA_NW, T_BETA_NW))

# =============================================================================
# 5. GARCH(1,1) ESTIMADO POR GRILLA (dentro de muestra, sobre r_t, media cero)
# =============================================================================
cat("\n=== PARTE 4: GARCH(1,1) ===\n")
# sigma2_1 = s0; sigma2_t = omega + a r_{t-1}^2 + b sigma2_{t-1}. Con stats::filter (rápido); el loop se usa para verificar.
garch_s2 <- function(r, a, b, s0, omega = (1 - a - b) * s0) {
  m <- length(r)
  if (m == 1) return(s0)
  c(s0, as.numeric(stats::filter(omega + a * r[-m]^2, b, method = "recursive", init = s0)))
}
garch_s2_loop <- function(r, a, b, s0, omega = (1 - a - b) * s0) {
  s2 <- numeric(length(r)); s2[1] <- s0
  for (t in seq_along(r)[-1]) s2[t] <- omega + a * r[t - 1]^2 + b * s2[t - 1]
  s2
}
logver <- function(r, s2) -0.5 * sum(log(2 * pi) + log(s2) + r^2 / s2)

r_is <- r[es_is]
s0 <- var(r_is)                                        # varianza objetivo y arranque
grilla <- CJ(ai = 1:30, bi = 50:98)                    # en centésimas: evita errores de punto flotante
grilla <- grilla[ai + bi < 99.5]                       # sin pares con alfa + beta >= 0,995
setorder(grilla, ai, bi)                               # orden del enunciado: alfa y luego beta crecientes
grilla[, `:=`(a = ai / 100, b = bi / 100)]
grilla[, ll := mapply(function(a, b) logver(r_is, garch_s2(r_is, a, b, s0)), a, b)]
k_max <- which.max(grilla$ll)                          # which.max devuelve el PRIMERO si hay empate
GARCH_ALFA <- grilla$a[k_max]; GARCH_BETA <- grilla$b[k_max]
GARCH_PERSISTENCIA <- GARCH_ALFA + GARCH_BETA
GARCH_VIDA_MEDIA <- log(0.5) / log(GARCH_PERSISTENCIA)
GARCH_LOGVER <- grilla$ll[k_max]
LOGVER_D4 <- logver(r_is, garch_s2(r_is, par$garch_alfa_d4, par$garch_beta_d4, s0))
rm_s2 <- function(r, lambda, s0) garch_s2(r, 1 - lambda, lambda, s0, omega = 0)   # RiskMetrics = GARCH con omega 0
LOGVER_RM <- logver(r_is, rm_s2(r_is, par$lambda, s0))
cat(sprintf("  alfa %.2f beta %.2f | persistencia %.2f | vida media %.2f días | ll %.3f | ll D4 %.3f | ll RM %.3f\n",
            GARCH_ALFA, GARCH_BETA, GARCH_PERSISTENCIA, GARCH_VIDA_MEDIA, GARCH_LOGVER, LOGVER_D4, LOGVER_RM))

# =============================================================================
# 6. VALIDACIÓN FUERA DE MUESTRA
# =============================================================================
cat("\n=== PARTE 5: FUERA DE MUESTRA ===\n")
# Las recursiones parten el PRIMER día de la muestra con s0 y avanzan día a día por toda la muestra
# (DM + FM) con los parámetros fijos. h_t solo usa r_1..r_{t-1}.
v <- par$ventana; z <- qnorm(par$alfa)
s2_g  <- garch_s2(r, GARCH_ALFA, GARCH_BETA, s0)
s2_rm <- rm_s2(r, par$lambda, s0)
h_hist <- rep(NA_real_, N)
for (t in idx_oos) {
  ini <- max(1, t - v)
  h_hist[t] <- var(r[ini:(t - 1)])
}
n_trunc <- sum(idx_oos - v < 1)
revisar(n_trunc == 0, paste("ventana histórica completa en FM (días con menos de", v, "retornos previos en la muestra:", n_trunc, "; usan los disponibles)"))
qlike <- function(h, rr) mean(log(h) + rr^2 / h)
N_OOS <- length(idx_oos)
r_oos <- r[idx_oos]
QLIKE_HIST  <- if (N_OOS) qlike(h_hist[idx_oos], r_oos) else NA_real_
QLIKE_EWMA  <- if (N_OOS) qlike(s2_rm[idx_oos], r_oos) else NA_real_
QLIKE_GARCH <- if (N_OOS) qlike(s2_g[idx_oos], r_oos) else NA_real_
MEJOR_MODELO <- if (N_OOS) which.min(c(QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH)) else NA_integer_
inc_g <- as.integer(-r_oos > z * sqrt(s2_g[idx_oos]))
INCUMPL_GARCH_OOS <- sum(inc_g)
KUPIEC_PVALOR_GARCH_OOS <- kupiec(inc_g, 1 - par$alfa)[["p"]]
s2_sig <- (1 - GARCH_ALFA - GARCH_BETA) * s0 + GARCH_ALFA * r[N]^2 + GARCH_BETA * s2_g[N]   # día N + 1
VOL_GARCH_SIGUIENTE <- sqrt(252 * s2_sig)
cat(sprintf("  N_OOS %d | QLIKE hist %.4f EWMA %.4f GARCH %.4f | mejor %s | incumpl %d | Kupiec p %.4f | vol sig %.4f\n",
            N_OOS, QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH, MEJOR_MODELO, INCUMPL_GARCH_OOS,
            KUPIEC_PVALOR_GARCH_OOS, VOL_GARCH_SIGUIENTE))

# =============================================================================
# 7. ESCRIBIR resultados_D6.csv y calidad_D6.csv (punto decimal, fracciones)
# =============================================================================
res <- data.frame(metrica = c("N_IS", "MEDIA_EXCESO", "T_CLASICO", "NW_LAGS", "T_NW",
                              "ALFA_ANUAL", "BETA", "T_ALFA_CLASICO", "T_ALFA_NW", "T_BETA_NW",
                              "GARCH_ALFA", "GARCH_BETA", "GARCH_PERSISTENCIA", "GARCH_VIDA_MEDIA", "GARCH_LOGVER", "LOGVER_D4", "LOGVER_RM",
                              "N_OOS", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO", "INCUMPL_GARCH_OOS", "KUPIEC_PVALOR_GARCH_OOS",
                              "VOL_GARCH_SIGUIENTE"))
res$valor <- sapply(res$metrica, function(k) as.numeric(get(k)))
write.csv(res, "resultados_D6.csv", row.names = FALSE, quote = FALSE)
cal <- data.frame(indicador = c("FILAS_TBILL", "TBILL_FALTANTES", "DIAS_FONDO_SIN_TBILL", "RF_PROMEDIO_PCT"))
cal$valor <- sapply(cal$indicador, function(k) as.numeric(get(k)))
write.csv(cal, "calidad_D6.csv", row.names = FALSE, quote = FALSE)
cat("\n--- resultados_D6.csv ---\n"); print(res, row.names = FALSE, digits = 8)
cat("\n--- calidad_D6.csv ---\n");    print(cal, row.names = FALSE, digits = 8)

# =============================================================================
# 8. VERIFICACIONES (dos caminos para cada cifra). Nunca detienen el programa.
# =============================================================================
cat("\n=== PARTE 6: VERIFICACIONES ===\n")
invisible(tryCatch({
  # Newey-West con el ejemplo de los 6 días de la clase 5b: se 0,782; t clásico 2,74; t NW 2,56.
  ej <- nw_media(c(2, 3, 4, 3, 1, -1), 1)
  revisar(abs(ej$se_nw - 0.782) < 5e-4 && abs(ej$t_clasico - 2.74) < 5e-3 && abs(ej$t_nw - 2.56) < 5e-3,
          sprintf("Newey-West, ejemplo de clase: se %.4f (0,782), t clásico %.3f (2,74), t NW %.3f (2,56)", ej$se_nw, ej$t_clasico, ej$t_nw))
  # L = 0: queda el clásico con 1/n en vez de 1/(n-1)
  h0 <- nw_media(e, 0)
  revisar(abs(h0$t_nw / T_CLASICO - sqrt((n) / (n - 1))) < 1e-10, "Newey-West con L = 0 = t clásico x sqrt(n/(n-1))")
  # Regresión: coeficientes y t clásicos vs lm()
  fit <- lm(e ~ em); sm <- summary(fit)$coefficients
  revisar(max(abs(coef(fit) - c(hr$a, hr$b))) < 1e-12 && max(abs(sm[, 3] - hr$t_cl)) < 1e-8, "MCO y t clásicos = lm()")
  revisar(abs(hr$b - cov(e, em) / var(em)) < 1e-10, "beta = cov/var (dos caminos)")
  # Regresión con L = 0 = White (HC0)
  h00 <- ols_hac(e, em, 0)
  if (requireNamespace("sandwich", quietly = TRUE)) {
    nwp <- sandwich::NeweyWest(fit, lag = L, prewhite = FALSE, adjust = FALSE)
    revisar(max(abs(sqrt(diag(nwp)) / hr$se_nw - 1)) < 1e-8,
            sprintf("errores NW de la regresión = sandwich::NeweyWest(lag=%d, prewhite=FALSE, adjust=FALSE)", L))
    nwm <- sandwich::NeweyWest(lm(e ~ 1), lag = L, prewhite = FALSE, adjust = FALSE)
    revisar(abs(sqrt(nwm[1, 1]) - hm$se_nw) < 1e-12, "error NW de la media = sandwich::NeweyWest")
    revisar(max(abs(sqrt(diag(sandwich::vcovHC(fit, type = "HC0"))) - h00$se_nw)) < 1e-12, "regresión con L = 0 = White (HC0)")
  } else cat("  (paquete sandwich no instalado: se omite la comparación)\n")
  # GARCH: ejemplo de clase (alfa 0,10, beta 0,85, varianza 1; días de 2 y -1): 1,30 y 1,255
  g_ej <- garch_s2(c(2, -1, 0), 0.10, 0.85, 1)
  revisar(abs(g_ej[2] - 1.30) < 1e-12 && abs(g_ej[3] - 1.255) < 1e-12, sprintf("GARCH, ejemplo de clase: %.3f y %.3f (1,30 y 1,255)", g_ej[2], g_ej[3]))
  revisar(max(abs(garch_s2(r, GARCH_ALFA, GARCH_BETA, s0) - garch_s2_loop(r, GARCH_ALFA, GARCH_BETA, s0))) < 1e-15 + 1e-10 * s0,
          "GARCH: stats::filter y loop coinciden")
  revisar(max(abs(rm_s2(r, par$lambda, s0) - garch_s2_loop(r, 1 - par$lambda, par$lambda, s0, 0))) < 1e-10 * s0, "RiskMetrics: filter y loop coinciden")
  revisar(abs(LOGVER_RM - logver(r_is, garch_s2_loop(r_is, 1 - par$lambda, par$lambda, s0, 0))) < 1e-8, "log-verosimilitud RM con loop")
  revisar(abs(GARCH_LOGVER - sum(dnorm(r_is, 0, sqrt(garch_s2_loop(r_is, GARCH_ALFA, GARCH_BETA, s0)), log = TRUE))) < 1e-6,
          "log-verosimilitud GARCH = suma de dnorm(log=TRUE)")
  revisar(GARCH_LOGVER >= max(grilla$ll) && GARCH_LOGVER >= LOGVER_D4 - 1e-9 * abs(LOGVER_D4) ||
            par$garch_alfa_d4 + par$garch_beta_d4 >= 0.995, "el máximo de la grilla no es peor que los parámetros del D4")
  revisar(nrow(grilla) == sum(outer(1:30, 50:98, "+") < 100), paste("pares en la grilla:", nrow(grilla)))
  # Sin mirar el futuro: si se cambia r_t de los días FM, el pronóstico de ese mismo día no cambia.
  r2 <- r; r2[idx_oos] <- r2[idx_oos] * 5
  s2g2 <- garch_s2(r2, GARCH_ALFA, GARCH_BETA, s0); s2rm2 <- rm_s2(r2, par$lambda, s0)
  if (N_OOS) {
    t1 <- idx_oos[1]
    revisar(abs(s2g2[t1] - s2_g[t1]) < 1e-18 && abs(s2rm2[t1] - s2_rm[t1]) < 1e-18 &&
              abs(var(r2[max(1, t1 - v):(t1 - 1)]) - h_hist[t1]) < 1e-18,
            "primer día FM: ningún pronóstico usa r_t del mismo día")
    r3 <- r; r3[N] <- r3[N] * 10
    revisar(garch_s2(r3, GARCH_ALFA, GARCH_BETA, s0)[N] == s2_g[N], "el pronóstico del último día no usa su propio retorno")
    revisar(isTRUE(all.equal(s2_g[idx_oos][-1], ((1 - GARCH_ALFA - GARCH_BETA) * s0 + GARCH_ALFA * r[idx_oos - 1]^2 + GARCH_BETA * s2_g[idx_oos - 1])[-1])),
            "h_t FM = omega + alfa r_{t-1}^2 + beta h_{t-1} (cálculo directo)")
    # Kupiec vs cociente binomial
    revisar(abs(kupiec(inc_g, 1 - par$alfa)[["LR"]] - (-2 * (dbinom(sum(inc_g), N_OOS, 1 - par$alfa, log = TRUE) -
                                                               dbinom(sum(inc_g), N_OOS, sum(inc_g) / N_OOS, log = TRUE)))) < 1e-8, "Kupiec: fórmula y binomial coinciden")
  }
  revisar(abs(VOL_GARCH_SIGUIENTE - sqrt(252 * garch_s2(c(r, 0), GARCH_ALFA, GARCH_BETA, s0)[N + 1])) < 1e-12,
          "VOL_GARCH_SIGUIENTE: fórmula y recursión extendida coinciden")
  revisar(abs(RF_PROMEDIO_PCT - mean(base[fecha >= par$inicio & fecha <= par$fin_estimacion, dtb3])) < 1e-12, "RF_PROMEDIO_PCT (dos caminos)")
}, error = function(err) cat("  ALERTA: una verificación falló con error:", conditionMessage(err), "\n")))

# =============================================================================
# 9. CIFRAS DEL MEMO: cada número del memo sale de una línea de esta sección
#    -> bitacora_tbill_D6.csv y memo_cifras_D6.csv (no son parte del contrato; no afectan las salidas)
# =============================================================================
cat("\n=== PARTE 7: CIFRAS PARA EL MEMO ===\n")
invisible(tryCatch({
  memo <- list()
  anota <- function(seccion, cifra, valor, descripcion)
    memo[[length(memo) + 1]] <<- data.frame(seccion = seccion, cifra = cifra,
                                            valor = if (is.numeric(valor)) format(valor, digits = 10) else as.character(valor), descripcion = descripcion)
  
  # ---- 9.1 Bitácora de tbill_3m.csv: cuánto cambian el alfa y los t si se ignora cada problema ----
  # habil(): recalcula la parte 3 con otra rf (NA = día sin tasa, se descarta como haría un cruce ingenuo).
  habil <- function(rf_vec) {
    ok <- es_is & !is.na(rf_vec)
    ee <- serie$rp[ok] - rf_vec[ok]; mm <- serie$rm[ok] - rf_vec[ok]; LL <- lags_regla(length(ee))
    a <- nw_media(ee, LL); b <- ols_hac(ee, mm, LL)
    c(N_IS = length(ee), NW_LAGS = LL, MEDIA_EXCESO = a$media, T_CLASICO = a$t_clasico, T_NW = a$t_nw,
      ALFA_ANUAL = 252 * b$a, BETA = b$b, T_ALFA_CLASICO = b$t_cl[1], T_ALFA_NW = b$t_nw[1], T_BETA_NW = b$t_nw[2])
  }
  # rf_desde(): rf diaria por "última cotización válida en o antes" para una tabla (fecha, dtb3) dada.
  rf_desde <- function(fechas, tasas, divisor = 100 * 252, rellenar = TRUE) {
    tt <- data.table(fecha = fechas, dtb3 = tasas)[!is.na(fecha) & !is.na(dtb3)]
    tt <- tt[, .(dtb3 = dtb3[.N]), by = fecha]; setkey(tt, fecha)
    if (!nrow(tt)) return(rep(NA_real_, N))
    tt[J(serie$fecha), dtb3, roll = if (rellenar) TRUE else FALSE] / divisor
  }
  alt_f <- switch(fx$f, "%m/%d/%Y" = "%d/%m/%Y", "%d/%m/%Y" = "%m/%d/%Y", "%Y-%m-%d" = "%Y-%d-%m", "%m/%d/%Y")
  d_alt <- as.Date(tb$texto_fecha, alt_f)
  tasa_punto_cero <- ifelse(is.na(tb$dtb3) & !is.na(tb$fecha), 0, tb$dtb3)
  esc <- list(
    "0 Correcto (fecha bien leída, '.' = sin dato, última válida, /100/252)" = serie$rf,
    "1 Fecha leída con el formato equivocado"                                = rf_desde(d_alt, ifelse(tb$valida, tb$dtb3, NA)),
    "2 '.' convertido en 0 (tasa 0 esos días)"                               = rf_desde(tb$fecha, tasa_punto_cero),
    "3 Cruce exacto por fecha: días sin cotización ese día se pierden"       = rf_desde(tb$fecha, ifelse(tb$valida, tb$dtb3, NA), rellenar = FALSE),
    "4 Cruce exacto por fecha: días sin cotización con rf = 0"               = { x <- rf_desde(tb$fecha, ifelse(tb$valida, tb$dtb3, NA), rellenar = FALSE); x[is.na(x)] <- 0; x },
    "5 DTB3 sin dividir por 100 (% tomado como fracción)"                    = serie$dtb3 / 252,
    "6 DTB3 sin dividir por 252 (tasa anual usada como diaria)"              = serie$dtb3 / 100,
    "7 Sin tasa libre de riesgo (rf = 0)"                                    = rep(0, N))
  bit <- do.call(rbind, lapply(names(esc), function(k) data.frame(escenario = k, t(habil(esc[[k]])), check.names = FALSE)))
  for (k in c("MEDIA_EXCESO", "T_CLASICO", "T_NW", "ALFA_ANUAL", "BETA", "T_ALFA_CLASICO", "T_ALFA_NW"))
    bit[[paste0("DIF_", k)]] <- bit[[k]] - bit[[k]][1]
  write.csv(bit, "bitacora_tbill_D6.csv", row.names = FALSE)
  cat("\n--- bitacora_tbill_D6.csv (cuánto cambian las cifras si se ignora cada problema) ---\n")
  print(bit[, c("escenario", "N_IS", "MEDIA_EXCESO", "T_NW", "ALFA_ANUAL", "T_ALFA_CLASICO", "T_ALFA_NW")], row.names = FALSE, digits = 5)
  revisar(max(abs(unlist(bit[1, names(habil(serie$rf))]) - c(N_IS, NW_LAGS, MEDIA_EXCESO, T_CLASICO, T_NW, ALFA_ANUAL, BETA,
                                                             T_ALFA_CLASICO, T_ALFA_NW, T_BETA_NW))) < 1e-10, "bitácora: el escenario correcto reproduce resultados_D6.csv")
  
  # Cuántas filas / días afecta cada problema
  fin_panel <- max(serie$fecha)
  en_muestra <- !is.na(tb$fecha) & tb$fecha >= par$inicio & tb$fecha <= fin_panel
  anota("tbill", "FILAS_TBILL", FILAS_TBILL, "filas de datos del archivo")
  anota("tbill", "formato_fecha", fx$f, "formato de fecha detectado en el archivo")
  anota("tbill", "filas_fecha_no_leida", sum(is.na(tb$fecha)), "filas cuya fecha no se pudo leer")
  anota("tbill", "filas_fecha_no_leida_formato_equivocado", sum(is.na(d_alt)), paste("filas que NO se leen si se usa", alt_f))
  anota("tbill", "filas_fecha_mal_ubicada_formato_equivocado", sum(!is.na(d_alt) & !is.na(tb$fecha) & d_alt != tb$fecha),
        paste("filas que se leen con", alt_f, "pero quedan en otra fecha"))
  anota("tbill", "TBILL_FALTANTES", TBILL_FALTANTES, "filas sin dato ('.', vacío o no numérico)")
  anota("tbill", "faltantes_en_muestra", sum(is.na(tb$dtb3) & en_muestra), "filas sin dato con fecha dentro de la muestra (inicio a fin del panel)")
  anota("tbill", "faltantes_en_DM", sum(is.na(tb$dtb3) & en_muestra & tb$fecha <= par$fin_estimacion), "filas sin dato dentro de muestra")
  anota("tbill", "tasas_inverosimiles", sum(!is.na(tb$dtb3) & !tb$valida & !is.na(tb$fecha)), "filas con tasa fuera de [-5, 30] % (tratadas como inválidas)")
  anota("tbill", "fechas_repetidas", n_fechas_rep, "fechas repetidas entre filas válidas")
  anota("tbill", "DIAS_FONDO_SIN_TBILL", DIAS_FONDO_SIN_TBILL, "días de la muestra sin cotización válida ese mismo día")
  anota("tbill", "dias_muestra_sin_fila", sum(!serie$fecha %in% tb$fecha), "días de la muestra cuya fecha no aparece en el archivo")
  anota("tbill", "dias_muestra_con_punto", sum(serie$fecha %in% tb$fecha[is.na(tb$dtb3)]), "días de la muestra cuya fila trae '.'")
  anota("tbill", "dias_DM_sin_tbill", sum(!serie$cot_mismo_dia[es_is]), "días DM sin cotización válida ese día")
  anota("tbill", "dias_FM_sin_tbill", sum(!serie$cot_mismo_dia[!es_is]), "días FM sin cotización válida ese día")
  anota("tbill", "ultima_fecha_tbill_valida", format(max(tbv$fecha)), "última cotización válida del archivo")
  anota("tbill", "ultima_fecha_panel", format(fin_panel), "último día del panel de precios")
  anota("tbill", "dias_panel_despues_ultima_tbill", sum(serie$fecha > max(tbv$fecha)), "días de la muestra posteriores a la última cotización (usan la última)")
  anota("tbill", "RF_PROMEDIO_PCT", RF_PROMEDIO_PCT, "promedio de DTB3 usado en DM (% anual)")
  anota("tbill", "rf_min_pct_DM", min(serie$dtb3[es_is]), "DTB3 mínima usada en DM (% anual)")
  anota("tbill", "rf_max_pct_DM", max(serie$dtb3[es_is]), "DTB3 máxima usada en DM (% anual)")
  if (N_OOS) anota("tbill", "rf_promedio_pct_FM", mean(serie$dtb3[!es_is]), "promedio de DTB3 usado en FM (% anual)")
  anota("tbill", "rf_anual_acumulada_DM", prod(1 + serie$rf[es_is])^(252 / n) - 1, "rf anualizada compuesta en DM (fracción)")
  
  # ---- 9.2 ¿Habilidad o suerte? ----
  rho <- acf(e, lag.max = max(L, 3), plot = FALSE)$acf[-1]
  fit <- lm(e ~ em)
  se_cl_media <- sd(e) / sqrt(n)
  anota("habilidad", "N_IS", n, "días dentro de muestra")
  anota("habilidad", "fecha_inicio_DM", format(serie$fecha[1]), "primer día DM")
  anota("habilidad", "fecha_fin_DM", format(max(serie$fecha[es_is])), "último día DM")
  anota("habilidad", "MEDIA_EXCESO", MEDIA_EXCESO, "exceso medio diario (fracción)")
  anota("habilidad", "exceso_anual_x252", 252 * MEDIA_EXCESO, "exceso medio x 252 (fracción anual)")
  anota("habilidad", "sd_exceso_diaria", sd(e), "desviación estándar diaria del exceso")
  anota("habilidad", "sd_exceso_anual", sd(e) * sqrt(252), "desviación estándar anualizada del exceso")
  anota("habilidad", "sharpe_anual", MEDIA_EXCESO / sd(e) * sqrt(252), "Sharpe anualizado (media/sd x raíz de 252)")
  anota("habilidad", "se_media_clasico", se_cl_media, "error estándar clásico de la media (s/raíz n)")
  anota("habilidad", "se_media_NW", hm$se_nw, "error estándar Newey-West de la media")
  anota("habilidad", "razon_se_NW_clasico_media", hm$se_nw / se_cl_media, "se NW / se clásico (media)")
  anota("habilidad", "T_CLASICO", T_CLASICO, "t clásico de la media")
  anota("habilidad", "T_NW", T_NW, "t Newey-West de la media")
  anota("habilidad", "NW_LAGS", L, "rezagos de Newey-West")
  for (j in seq_len(min(3, length(rho)))) anota("habilidad", paste0("autocorr_exceso_lag", j), rho[j], paste("autocorrelación del exceso, rezago", j))
  anota("habilidad", "suma_autocorr_ponderada_L", if (L > 0) sum((1 - (1:L) / (L + 1)) * rho[1:L]) else 0,
        "suma de autocorrelaciones con pesos de Bartlett (si ~0, NW ~ clásico)")
  anota("habilidad", "banda_95_autocorr", 1.96 / sqrt(n), "banda +-1,96/raíz n para autocorrelaciones")
  anota("habilidad", "ALFA_ANUAL", ALFA_ANUAL, "alfa anual (252 a)")
  anota("habilidad", "alfa_diario", hr$a, "alfa diario a")
  anota("habilidad", "se_alfa_anual_clasico", 252 * hr$se_cl[1], "error estándar clásico del alfa anual")
  anota("habilidad", "se_alfa_anual_NW", 252 * hr$se_nw[1], "error estándar NW del alfa anual")
  anota("habilidad", "IC95_alfa_anual_NW_inf", ALFA_ANUAL - 1.96 * 252 * hr$se_nw[1], "IC 95 % del alfa anual con NW (inferior)")
  anota("habilidad", "IC95_alfa_anual_NW_sup", ALFA_ANUAL + 1.96 * 252 * hr$se_nw[1], "IC 95 % del alfa anual con NW (superior)")
  anota("habilidad", "T_ALFA_CLASICO", T_ALFA_CLASICO, "t clásico del alfa")
  anota("habilidad", "T_ALFA_NW", T_ALFA_NW, "t NW del alfa")
  anota("habilidad", "BETA", BETA, "beta contra el mercado")
  anota("habilidad", "se_beta_clasico", hr$se_cl[2], "error estándar clásico de la beta")
  anota("habilidad", "se_beta_NW", hr$se_nw[2], "error estándar NW de la beta")
  anota("habilidad", "T_BETA_CLASICO", hr$t_cl[2], "t clásico de la beta (H0: beta = 0)")
  anota("habilidad", "T_BETA_NW", T_BETA_NW, "t NW de la beta (H0: beta = 0)")
  anota("habilidad", "t_beta_igual_1_NW", (BETA - 1) / hr$se_nw[2], "t NW de H0: beta = 1")
  anota("habilidad", "R2_regresion", summary(fit)$r.squared, "R2 de la regresión del exceso contra el mercado")
  anota("habilidad", "autocorr_residuo_lag1", acf(hr$u, lag.max = 1, plot = FALSE)$acf[2], "autocorrelación de los residuos, rezago 1")
  for (k in c("T_CLASICO", "T_NW", "T_ALFA_CLASICO", "T_ALFA_NW", "T_BETA_NW"))
    anota("habilidad", paste0("signif5_", k), as.integer(abs(get(k)) > qnorm(0.975)), paste("1 si |", k, "| > 1,96"))
  anota("habilidad", "cambia_conclusion_media_5pct", as.integer((abs(T_CLASICO) > 1.96) != (abs(T_NW) > 1.96)), "1 si clásico y NW llevan a distinta conclusión (media)")
  anota("habilidad", "cambia_conclusion_alfa_5pct", as.integer((abs(T_ALFA_CLASICO) > 1.96) != (abs(T_ALFA_NW) > 1.96)), "1 si clásico y NW llevan a distinta conclusión (alfa)")
  anota("habilidad", "p_valor_alfa_NW", 2 * pnorm(-abs(T_ALFA_NW)), "p-valor bilateral del alfa con NW (normal)")
  anota("habilidad", "p_valor_media_NW", 2 * pnorm(-abs(T_NW)), "p-valor bilateral de la media con NW (normal)")
  em_lag <- c(NA, em[-n]); dim_fit <- lm(e ~ em + em_lag)
  anota("habilidad", "beta_dimson_suma", sum(coef(dim_fit)[2:3]), "beta de Dimson: beta hoy + beta mercado de ayer")
  anota("habilidad", "beta_mercado_ayer", coef(dim_fit)[3], "coeficiente del mercado de ayer")
  
  # ---- 9.3 ¿La volatilidad se agrupa? ----
  ac2 <- acf(r_is^2, lag.max = 5, plot = FALSE)$acf[-1]
  lb  <- Box.test(r_is^2, lag = 10, type = "Ljung-Box")
  cerca <- grilla[ll >= GARCH_LOGVER - 2]
  anota("garch", "s0_varianza_DM", s0, "varianza muestral de r en DM (varianza objetivo)")
  anota("garch", "vol_anual_largo_plazo", sqrt(252 * s0), "volatilidad anual de largo plazo (raíz de 252 s0)")
  anota("garch", "omega_estimado", (1 - GARCH_PERSISTENCIA) * s0, "omega = (1 - alfa - beta) s0")
  anota("garch", "GARCH_ALFA", GARCH_ALFA, "alfa del máximo de la grilla"); anota("garch", "GARCH_BETA", GARCH_BETA, "beta del máximo")
  anota("garch", "GARCH_PERSISTENCIA", GARCH_PERSISTENCIA, "alfa + beta"); anota("garch", "GARCH_VIDA_MEDIA", GARCH_VIDA_MEDIA, "vida media (días)")
  anota("garch", "GARCH_LOGVER", GARCH_LOGVER, "log-verosimilitud en el máximo")
  anota("garch", "LOGVER_D4", LOGVER_D4, "log-verosimilitud con alfa y beta del D4")
  anota("garch", "LOGVER_RM", LOGVER_RM, "log-verosimilitud de RiskMetrics")
  anota("garch", "LOGVER_CONSTANTE", logver(r_is, rep(s0, n)), "log-verosimilitud con varianza constante s0 (sin agrupamiento)")
  anota("garch", "dif_ll_max_menos_D4", GARCH_LOGVER - LOGVER_D4, "puntos de log-verosimilitud que gana la grilla vs D4")
  anota("garch", "dif_ll_max_menos_RM", GARCH_LOGVER - LOGVER_RM, "puntos que gana la grilla vs RiskMetrics")
  anota("garch", "dif_ll_max_menos_constante", GARCH_LOGVER - logver(r_is, rep(s0, n)), "puntos que gana la grilla vs varianza constante")
  anota("garch", "LR_garch_vs_constante", 2 * (GARCH_LOGVER - logver(r_is, rep(s0, n))), "2 x diferencia de ll (referencia: chi2 con 2 g.l., 5 % = 5,99)")
  anota("garch", "persistencia_D4", par$garch_alfa_d4 + par$garch_beta_d4, "alfa + beta del D4")
  anota("garch", "vida_media_D4", log(0.5) / log(par$garch_alfa_d4 + par$garch_beta_d4), "vida media del GARCH del D4 (días)")
  anota("garch", "persistencia_RM", 1, "RiskMetrics: alfa + beta = (1 - lambda) + lambda = 1 (vida media infinita, no vuelve al nivel normal)")
  anota("garch", "vida_media_RM_lambda", log(0.5) / log(par$lambda), "vida media del peso de un dato en el promedio EWMA: ln 0,5 / ln lambda (días)")
  anota("garch", "pares_grilla", nrow(grilla), "pares evaluados en la grilla")
  anota("garch", "borde_alfa_min", as.integer(GARCH_ALFA == 0.01), "1 si alfa = 0,01 (borde inferior)")
  anota("garch", "borde_alfa_max", as.integer(GARCH_ALFA == 0.30), "1 si alfa = 0,30 (borde superior)")
  anota("garch", "borde_beta_min", as.integer(GARCH_BETA == 0.50), "1 si beta = 0,50 (borde inferior)")
  anota("garch", "borde_beta_max", as.integer(GARCH_BETA == 0.98), "1 si beta = 0,98 (borde superior)")
  anota("garch", "borde_persistencia", as.integer(round(100 * GARCH_PERSISTENCIA) == 99), "1 si alfa + beta = 0,99 (límite alfa + beta < 0,995)")
  anota("garch", "pares_a_2_puntos_del_max", nrow(cerca), "pares con ll a menos de 2 puntos del máximo (cima ancha si son muchos)")
  anota("garch", "alfa_min_a_2_puntos", min(cerca$a), "menor alfa entre esos pares"); anota("garch", "alfa_max_a_2_puntos", max(cerca$a), "mayor alfa entre esos pares")
  anota("garch", "beta_min_a_2_puntos", min(cerca$b), "menor beta entre esos pares"); anota("garch", "beta_max_a_2_puntos", max(cerca$b), "mayor beta entre esos pares")
  for (j in 1:5) anota("garch", paste0("autocorr_r2_lag", j), ac2[j], paste("autocorrelación de r^2 en DM, rezago", j))
  anota("garch", "ljung_box_r2_Q10", unname(lb$statistic), "Ljung-Box de r^2, 10 rezagos (agrupamiento)")
  anota("garch", "ljung_box_r2_pvalor", lb$p.value, "p-valor de Ljung-Box de r^2")
  anota("garch", "autocorr_r_lag1", acf(r_is, lag.max = 1, plot = FALSE)$acf[2], "autocorrelación de r en DM, rezago 1")
  anota("garch", "curtosis_r_DM", mean((r_is - mean(r_is))^4) / var(r_is)^2, "curtosis de r en DM (normal = 3)")
  
  # ---- 9.4 ¿Qué modelo usaría mañana? ----
  if (N_OOS) {
    inc_h  <- as.integer(-r_oos > z * sqrt(h_hist[idx_oos]))
    inc_rm <- as.integer(-r_oos > z * sqrt(s2_rm[idx_oos]))
    anota("fuera_muestra", "N_OOS", N_OOS, "días fuera de muestra")
    anota("fuera_muestra", "fecha_inicio_FM", format(serie$fecha[idx_oos[1]]), "primer día FM")
    anota("fuera_muestra", "fecha_fin_FM", format(serie$fecha[N]), "último día FM")
    anota("fuera_muestra", "QLIKE_HIST", QLIKE_HIST, "QLIKE histórica"); anota("fuera_muestra", "QLIKE_EWMA", QLIKE_EWMA, "QLIKE RiskMetrics")
    anota("fuera_muestra", "QLIKE_GARCH", QLIKE_GARCH, "QLIKE GARCH estimado")
    anota("fuera_muestra", "MEJOR_MODELO", MEJOR_MODELO, "1 histórica, 2 RiskMetrics, 3 GARCH")
    anota("fuera_muestra", "dif_QLIKE_GARCH_menos_HIST", QLIKE_GARCH - QLIKE_HIST, "negativo = GARCH mejor que histórica")
    anota("fuera_muestra", "dif_QLIKE_GARCH_menos_EWMA", QLIKE_GARCH - QLIKE_EWMA, "negativo = GARCH mejor que RiskMetrics")
    anota("fuera_muestra", "dif_QLIKE_EWMA_menos_HIST", QLIKE_EWMA - QLIKE_HIST, "negativo = RiskMetrics mejor que histórica")
    anota("fuera_muestra", "incumpl_esperados", N_OOS * (1 - par$alfa), "incumplimientos esperados = N_OOS (1 - alfa)")
    anota("fuera_muestra", "INCUMPL_GARCH_OOS", INCUMPL_GARCH_OOS, "incumplimientos del VaR GARCH estimado")
    anota("fuera_muestra", "KUPIEC_PVALOR_GARCH_OOS", KUPIEC_PVALOR_GARCH_OOS, "p-valor de Kupiec, GARCH estimado")
    anota("fuera_muestra", "tasa_incumpl_GARCH", INCUMPL_GARCH_OOS / N_OOS, "incumplimientos / N_OOS")
    anota("fuera_muestra", "incumpl_HIST", sum(inc_h), "incumplimientos VaR normal con varianza histórica")
    anota("fuera_muestra", "kupiec_p_HIST", kupiec(inc_h, 1 - par$alfa)[["p"]], "p-valor de Kupiec, histórica")
    anota("fuera_muestra", "incumpl_RM", sum(inc_rm), "incumplimientos VaR RiskMetrics")
    anota("fuera_muestra", "kupiec_p_RM", kupiec(inc_rm, 1 - par$alfa)[["p"]], "p-valor de Kupiec, RiskMetrics")
    anota("fuera_muestra", "vol_realizada_FM_anual", sqrt(252 * mean(r_oos^2)), "volatilidad realizada FM anual (raíz de 252 x promedio r^2)")
    anota("fuera_muestra", "vol_prom_pronostico_HIST", sqrt(252 * mean(h_hist[idx_oos])), "volatilidad anual promedio pronosticada, histórica")
    anota("fuera_muestra", "vol_prom_pronostico_RM", sqrt(252 * mean(s2_rm[idx_oos])), "volatilidad anual promedio pronosticada, RiskMetrics")
    anota("fuera_muestra", "vol_prom_pronostico_GARCH", sqrt(252 * mean(s2_g[idx_oos])), "volatilidad anual promedio pronosticada, GARCH")
  }
  anota("fuera_muestra", "VOL_GARCH_SIGUIENTE", VOL_GARCH_SIGUIENTE, "volatilidad anual GARCH para el día siguiente al panel")
  anota("fuera_muestra", "VaR_GARCH_siguiente", z * sqrt(s2_sig), "VaR GARCH del día siguiente al nivel alfa (fracción del valor)")
  anota("fuera_muestra", "vol_RM_siguiente", sqrt(252 * (par$lambda * s2_rm[N] + (1 - par$lambda) * r[N]^2)), "volatilidad anual RiskMetrics del día siguiente")
  anota("fuera_muestra", "vol_HIST_siguiente", sqrt(252 * var(r[max(1, N - v + 1):N])), "volatilidad anual histórica del día siguiente")
  anota("general", "alfa_VaR", par$alfa, "nivel del VaR"); anota("general", "z_alfa", z, "cuantil normal del nivel alfa")
  anota("general", "dias_fondo_total", length(dias), "días hábiles del fondo en el panel")
  anota("general", "N_muestra", N, "días desde inicio hasta el final del panel")
  anota("general", "ret_acum_cartera_DM", prod(1 + r_is) - 1, "retorno acumulado de la cartera en DM")
  anota("general", "ret_acum_mercado_DM", prod(1 + rmk[es_is]) - 1, "retorno acumulado del mercado en DM")
  anota("general", "segundos_ejecucion", as.numeric(difftime(Sys.time(), t_inicio, units = "secs")), "tiempo de ejecución hasta aquí")
  memo_df <- do.call(rbind, memo)
  write.csv(memo_df, "memo_cifras_D6.csv", row.names = FALSE)
  cat("\n--- memo_cifras_D6.csv ---\n"); print(memo_df[, c("seccion", "cifra", "valor")], row.names = FALSE)
}, error = function(err) cat("  ALERTA: la sección del memo falló:", conditionMessage(err), "(resultados_D6.csv y calidad_D6.csv ya están escritos)\n")))

cat("\nTiempo total:", round(as.numeric(difftime(Sys.time(), t_inicio, units = "mins")), 2), "minutos\n")
