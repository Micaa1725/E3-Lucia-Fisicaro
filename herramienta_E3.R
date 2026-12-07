# =============================================================================
# Examen E3 - Parte B: herramienta de riesgo (D4 + D5 + D6 en un solo comando)
# Autora: Lucia Fisicaro   (Programación en Finanzas FIN443, UAI 2026)
#
# Uso:   Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
# Ej.:   Rscript herramienta_E3.R ../base_E3 21869561-2 salida
#
# Lee los archivos crudos de <carpeta_datos> (NO los modifica), toma la cartera del <RUT> desde
# carteras_E3.csv y escribe en <carpeta_salida>:
#   resultados_E3.csv   (contrato: 30 métricas, columnas metrica,valor, punto decimal, fracciones)
#   riesgo_D4.csv, backtest_D4.csv, calidad_datos_D4.csv      (salidas completas del D4)
#   resultados_D5.csv, calidad_tasas_D5.csv                    (salidas completas del D5)
#   resultados_D6.csv, calidad_D6.csv                          (salidas completas del D6)
#   cifras_memo_E3.csv  (los números que usa el memo, cada uno calculado aquí)
#   bitacora_E3.txt     (todo lo que se imprimió: formatos detectados, reglas, chequeos OK/ALERTA)
#
# Origen: las reglas y fórmulas son las de mis desafio4.R, desafio5.R y desafio6.R (copiadas, no
# reinventadas). Lo nuevo es: argumentos por línea de comandos, un solo lector para las tres piezas,
# lectura más tolerante (separador, decimal, fechas, BOM, espacios, mayúsculas) y que una pieza que
# falle no impide escribir las demás (queda NA y una ALERTA en la bitácora).
# Paquete necesario: data.table (install.packages("data.table")). Todo lo demás es R base.
# =============================================================================

# ==== [B0] PREPARACIÓN: argumentos, opciones y funciones de apoyo ====
t_inicio <- Sys.time()
options(scipen = 999, stringsAsFactors = FALSE, warn = 1)
invisible(Sys.setlocale("LC_TIME", "C"))
RNGkind("Mersenne-Twister", "Inversion", "Rejection")

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3)
  stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>", call. = FALSE)
DATOS  <- normalizePath(args[1], mustWork = FALSE)
RUT_IN <- args[2]
SALIDA <- args[3]
if (!dir.exists(DATOS)) stop("No existe la carpeta de datos: ", DATOS, call. = FALSE)
dir.create(SALIDA, showWarnings = FALSE, recursive = TRUE)
if (!dir.exists(SALIDA)) stop("No se pudo crear la carpeta de salida: ", SALIDA, call. = FALSE)
SALIDA <- normalizePath(SALIDA)
if (identical(SALIDA, DATOS)) stop("La carpeta de salida no puede ser la de datos (no se modifican los datos).", call. = FALSE)

if (!requireNamespace("data.table", quietly = TRUE))
  stop("Falta el paquete data.table. Instálelo una vez con: install.packages('data.table')", call. = FALSE)
suppressPackageStartupMessages(library(data.table))
setDTthreads(0)

arch <- function(nombre) {                       # ruta a un archivo de datos (sin importar mayúsculas)
  f <- file.path(DATOS, nombre)
  if (file.exists(f)) return(f)
  cand <- list.files(DATOS, full.names = TRUE)
  hit <- cand[tolower(basename(cand)) == tolower(nombre)]
  if (length(hit)) return(hit[1])
  stop("No encuentro ", nombre, " en ", DATOS, call. = FALSE)
}
out <- function(nombre) file.path(SALIDA, nombre)

# ---- Bitácora: todo lo que se imprime queda también en bitacora_E3.txt ----
LOG <- character(0)
anota <- function(...) { txt <- paste0(...); cat(txt, "\n"); LOG <<- c(LOG, txt) }
N_ALERTAS <- 0L
revisar <- function(cond, txt) {
  ok <- isTRUE(cond); if (!ok) N_ALERTAS <<- N_ALERTAS + 1L
  anota(if (ok) "  OK      " else "  ALERTA  ", txt)
  invisible(ok)
}
alerta <- function(...) { N_ALERTAS <<- N_ALERTAS + 1L; anota("  ALERTA  ", ...) }
mins <- function() round(as.numeric(difftime(Sys.time(), t_inicio, units = "mins")), 2)

# ---- Texto -> número, decidido por COLUMNA ----
# Acepta "1.176,37" y "1176,37" (Chile), "1176.37" y "1,176.37" (internacional), espacios, "%", "$".
# Marcadores de dato faltante ("", ".", NA, ND, -, ...) quedan NA.
FALTANTES <- c("", ".", "NA", "N/A", "n/a", "ND", "NaN", "-", "#N/A", "#N/D", "null", "NULL", "na", "s/i")
a_numero <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- gsub("[[:space:]%$]", "", as.character(x))
  x[x %in% FALTANTES] <- NA
  ok <- !is.na(x)
  con_coma  <- ok & grepl(",", x, fixed = TRUE)
  dot_dec   <- ok & grepl("^[-+]?[0-9]*\\.[0-9]+$", x)                          # 12.5 (punto decimal simple)
  intl_full <- ok & grepl("^[-+]?[0-9]{1,3}(,[0-9]{3})+\\.[0-9]+$", x)           # 1,234.56
  intl_int  <- ok & grepl("^[-+]?[1-9][0-9]{0,2}(,[0-9]{3})+$", x)                # 1,234 (solo si la columna es internacional)
  # Columna internacional: hay 1,234.56, o hay punto decimal y TODAS las comas son de miles. Si no, coma = decimal (Chile).
  intl_col <- any(intl_full) || (any(dot_dec) && any(con_coma) && all(!con_coma | intl_int | intl_full))
  if (intl_col) {
    x <- gsub(",", "", x, fixed = TRUE)
  } else if (any(con_coma)) {
    miles <- ok & grepl("^[-+]?[0-9]{1,3}(\\.[0-9]{3})+(,[0-9]*)?$", x)            # 1.234 o 1.234,56 (punto de miles)
    x[miles] <- gsub(".", "", x[miles], fixed = TRUE)
    x <- gsub(",", ".", x, fixed = TRUE)
  }
  suppressWarnings(as.numeric(x))
}

# ---- Texto -> fecha, decidido por COLUMNA (y rápido: convierte solo los valores distintos) ----
# Acepta aaaa-mm-dd, aaaa/mm/dd, dd/mm/aaaa, dd-mm-aaaa, dd.mm.aaaa, mm/dd/aaaa, aaaammdd y número
# serial de Excel. Para d/m/a vs m/d/a: si algún primer número > 12 es día/mes; si algún segundo
# número > 12 es mes/día; si nada lo resuelve se usa el orden preferido del archivo (y se avisa).
leer_fecha <- function(x, orden_pref = "dmy", nombre = "", anio_max = 2100) {
  x <- trimws(as.character(x)); u <- unique(x[!is.na(x) & !(x %in% FALTANTES)])
  res <- as.Date(rep(NA_character_, length(u)))
  if (length(u)) {
    ymd <- grepl("^[0-9]{4}[-/.][0-9]{1,2}[-/.][0-9]{1,2}$", u)
    xyz <- grepl("^[0-9]{1,2}[-/.][0-9]{1,2}[-/.][0-9]{4}$", u)
    ocho <- grepl("^[0-9]{8}$", u) & !ymd & !xyz
    serial <- grepl("^[0-9]{5}(\\.0+)?$", u)
    p <- strsplit(gsub("[/.]", "-", u), "-", fixed = TRUE)
    comp <- function(i) suppressWarnings(as.integer(vapply(p, function(v) if (length(v) == 3) v[i] else NA_character_, "")))
    c1 <- comp(1); c2 <- comp(2); c3 <- comp(3)
    if (any(ymd)) res[ymd] <- as.Date(sprintf("%04d-%02d-%02d", c1, c2, c3)[ymd], "%Y-%m-%d")
    if (any(xyz)) {
      dmy_col <- any(c1[xyz] > 12, na.rm = TRUE); mdy_col <- any(c2[xyz] > 12, na.rm = TRUE)
      orden <- if (dmy_col && !mdy_col) "dmy" else if (mdy_col && !dmy_col) "mdy" else orden_pref
      if (dmy_col && mdy_col) {
        alerta("fechas de ", nombre, " mezclan día/mes y mes/día: se decide valor por valor")
        es_mdy <- c2 > 12 | (c1 <= 12 & c2 <= 12 & orden_pref == "mdy")
      } else {
        if (!dmy_col && !mdy_col) anota("  (fechas de ", nombre, ": ningún número > 12; se usa el orden ", orden_pref, ")")
        es_mdy <- rep(orden == "mdy", length(u))
      }
      dd <- ifelse(es_mdy, c2, c1); mm <- ifelse(es_mdy, c1, c2)
      res[xyz] <- as.Date(sprintf("%04d-%02d-%02d", c3, mm, dd)[xyz], "%Y-%m-%d")
    }
    if (any(ocho)) res[ocho] <- as.Date(u[ocho], "%Y%m%d")
    if (any(serial & is.na(res))) {
      s <- serial & is.na(res); res[s] <- as.Date(as.numeric(u[s]), origin = "1899-12-30")
    }
    anio <- as.integer(format(res, "%Y"))
    res[!is.na(res) & (anio < 1950 | anio > anio_max)] <- NA
  }
  out <- res[match(x, u)]
  malas <- sum(is.na(out) & !is.na(x) & !(x %in% FALTANTES))
  if (malas) alerta(nombre, ": ", malas, " fechas no se pudieron leer (quedan NA): ej. ",
                    paste(head(unique(x[is.na(out) & !(x %in% FALTANTES)]), 3), collapse = ", "))
  out
}

# ---- Nombres de columnas y categorías: minúsculas, sin tildes, sin espacios ni símbolos ----
normaliza_nombre <- function(x) {
  x <- enc2utf8(trimws(as.character(x)))
  de <- c("\u00e1", "\u00e9", "\u00ed", "\u00f3", "\u00fa", "\u00f1", "\u00fc", "\u00c1", "\u00c9", "\u00cd", "\u00d3", "\u00da", "\u00d1", "\u00dc")
  a  <- c("a", "e", "i", "o", "u", "n", "u", "A", "E", "I", "O", "U", "N", "U")
  for (i in seq_along(de)) x <- gsub(de[i], a[i], x, fixed = TRUE)   # quita tildes (funciona con cualquier configuracion regional)
  gsub("[^a-z0-9_]", "", tolower(x))
}
norm_id <- function(x) toupper(gsub("[[:space:]]", "", as.character(x)))   # tickers e id: sin espacios, mayúsculas

# ---- Lector de archivos chicos: BOM, latin1, comentarios (#), líneas vacías, separador ; , o tab ----
leer_chico <- function(archivo) {
  lin <- readLines(archivo, warn = FALSE, encoding = "UTF-8")
  lin <- sub("\r$", "", lin)
  if (length(lin)) {
    b1 <- charToRaw(lin[1])
    if (length(b1) >= 3 && all(b1[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))) lin[1] <- rawToChar(b1[-(1:3)])
  }
  if (any(!validUTF8(lin))) lin <- iconv(lin, from = "latin1", to = "UTF-8")
  Encoding(lin) <- "UTF-8"
  coment <- lin[grepl("^[[:space:]]*#", lin)]
  datos  <- lin[!grepl("^[[:space:]]*#", lin) & nzchar(trimws(lin))]
  if (!length(datos)) stop(basename(archivo), " está vacío")
  cuenta <- c(";" = lengths(regmatches(datos[1], gregexpr(";", datos[1], fixed = TRUE))),
              "," = lengths(regmatches(datos[1], gregexpr(",", datos[1], fixed = TRUE))),
              "\t" = lengths(regmatches(datos[1], gregexpr("\t", datos[1], fixed = TRUE))))
  sep <- names(which.max(cuenta))
  df <- read.table(text = datos, sep = sep, header = TRUE, colClasses = "character", quote = "\"'",
                   fill = TRUE, strip.white = TRUE, na.strings = character(0), comment.char = "",
                   check.names = FALSE, encoding = "UTF-8")
  names(df) <- normaliza_nombre(names(df))
  list(df = df, comentarios = coment, sep = sep, n_lineas_datos = length(datos) - 1L)
}
col <- function(df, opciones, archivo, pos = NA) {     # busca una columna por nombre (o, en último caso, por posición)
  hit <- intersect(opciones, names(df))
  if (length(hit)) return(df[[hit[1]]])
  if (!is.na(pos) && ncol(df) >= pos) { alerta(archivo, ": no encuentro la columna ", opciones[1], "; uso la columna ", pos); return(df[[pos]]) }
  stop(archivo, ": falta la columna ", paste(opciones, collapse = "/"))
}

# ---- Parámetros: se LEEN de los archivos (nunca se copian a mano) ----
leer_param <- function(archivo) {
  d <- leer_chico(arch(archivo))$df
  if (!nrow(d)) stop(archivo, " no tiene filas de datos")
  as.list(d[1, , drop = FALSE])
}
p_num <- function(P, nombre, archivo) {
  v <- a_numero(P[[normaliza_nombre(nombre)]])
  if (!length(v) || is.na(v)) stop(archivo, ": no pude leer el parámetro ", nombre)
  v
}
p_fecha <- function(P, nombre, archivo) {
  v <- leer_fecha(P[[normaliza_nombre(nombre)]], "dmy", paste(archivo, nombre))
  if (!length(v) || is.na(v)) stop(archivo, ": no pude leer la fecha ", nombre)
  v
}
p_nivel <- function(a, archivo) {                       # nivel del VaR en fracción (0,99); si viene 99 -> 0,99
  if (a > 1 && a < 100) { alerta(archivo, ": alfa venía en % (", a, "): se usa ", a / 100); a <- a / 100 }
  if (!(a > 0.5 && a < 1)) stop(archivo, ": alfa fuera de rango: ", a)
  a
}

# 0 * ln(0) = 0 (convención de la clase)
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))
kupiec <- function(I, p) {
  T <- length(I); N <- sum(I)
  if (T == 0) return(c(LR = NA_real_, p = NA_real_))
  ph <- N / T
  LR <- -2 * (xlogy(T - N, 1 - p) + xlogy(N, p) - xlogy(T - N, 1 - ph) - xlogy(N, ph))
  c(LR = LR, p = pchisq(LR, 1, lower.tail = FALSE))
}
christoffersen <- function(I, p) {
  a0 <- I[-length(I)]; a1 <- I[-1]
  n00 <- sum(a0 == 0 & a1 == 0); n01 <- sum(a0 == 0 & a1 == 1)
  n10 <- sum(a0 == 1 & a1 == 0); n11 <- sum(a0 == 1 & a1 == 1)
  p01 <- n01 / (n00 + n01); p11 <- if ((n10 + n11) > 0) n11 / (n10 + n11) else 0
  pi_ <- (n01 + n11) / (n00 + n01 + n10 + n11)
  l0 <- xlogy(n00 + n10, 1 - pi_) + xlogy(n01 + n11, pi_)
  l1 <- xlogy(n00, 1 - p01) + xlogy(n01, p01) + xlogy(n10, 1 - p11) + xlogy(n11, p11)
  LR_ind <- -2 * (l0 - l1)
  LR_cc  <- unname(kupiec(I, p)["LR"]) + LR_ind
  c(LR_ind = LR_ind, p_ind = pchisq(LR_ind, 1, lower.tail = FALSE),
    LR_cc = LR_cc, p_cc = pchisq(LR_cc, 2, lower.tail = FALSE))
}

R <- list()        # las 30 métricas del contrato (se llenan pieza por pieza)
MEMO <- list()     # cifras adicionales para el memo
ORDEN_E3 <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST",
              "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO",
              "R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL",
              "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL",
              "T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA",
              "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")
# Si existe metricas_E3.csv en la carpeta de datos, se usa SU orden (y se avisa si difiere del esperado).
f_met <- file.path(DATOS, "metricas_E3.csv")
if (file.exists(f_met)) {
  me <- tryCatch(leer_chico(f_met)$df, error = function(e) NULL)
  if (!is.null(me) && "metrica" %in% names(me)) {
    om <- toupper(trimws(me$metrica))
    if (!identical(om, ORDEN_E3)) alerta("metricas_E3.csv trae otro orden/nombres: se usa el del archivo")
    ORDEN_E3 <- om
  }
}

# pieza(): corre un bloque; si falla, avisa y sigue (las métricas de esa pieza quedan NA).
pieza <- function(nombre, expr) {
  tryCatch({ force(expr); TRUE }, error = function(e) {
    alerta("la pieza ", nombre, " falló: ", conditionMessage(e), " -> sus métricas quedan NA")
    FALSE
  })
}

anota("=== HERRAMIENTA E3 ===")
anota("Datos: ", DATOS, " | RUT: ", RUT_IN, " | Salida: ", SALIDA)
anota(R.version.string, " | data.table ", as.character(packageVersion("data.table")))


# ==== [B1] CARTERA DEL RUT (carteras_E3.csv) ====
anota("\n=== [B1] CARTERA ===")
norm_rut <- function(x) toupper(gsub("[^0-9kK]", "", as.character(x)))   # sin puntos, guion ni espacios
lc <- leer_chico(arch("carteras_E3.csv")); ca <- lc$df
ca_rut <- col(ca, c("rut"), "carteras_E3.csv", 1)
ca_id  <- norm_id(col(ca, c("id", "emisor"), "carteras_E3.csv", 2))
ca_w   <- a_numero(col(ca, c("peso", "w", "ponderacion"), "carteras_E3.csv", 3))
sel <- norm_rut(ca_rut) == norm_rut(RUT_IN)
if (!any(sel)) {
  # segundo intento: sin dígito verificador (por si se escribió sin él o con otro formato)
  sin_dv <- function(x) sub("-?[0-9kK]$", "", gsub("[^0-9kK-]", "", as.character(x)))
  sel <- sin_dv(ca_rut) == sin_dv(RUT_IN) | norm_rut(ca_rut) == gsub("[^0-9]", "", RUT_IN)
}
if (!any(sel)) stop("El RUT ", RUT_IN, " no está en carteras_E3.csv (", length(unique(ca_rut)), " RUT en el archivo).", call. = FALSE)
cart <- data.table(id = ca_id[sel], peso = ca_w[sel])
if (anyNA(cart$peso)) { alerta("pesos ilegibles en la cartera: se descartan ", sum(is.na(cart$peso)), " filas"); cart <- cart[!is.na(peso)] }
if (all(cart$peso > 1) && abs(sum(cart$peso) - 100) < 1e-3) { alerta("pesos en %: se dividen por 100"); cart[, peso := peso / 100] }
if (anyDuplicated(cart$id)) { alerta("emisor repetido en la cartera: se suman sus pesos"); cart <- cart[, .(peso = sum(peso)), by = id] }
anota("RUT encontrado: ", sum(sel), " filas | emisores: ", nrow(cart), " | suma de pesos: ", format(sum(cart$peso), digits = 10))
revisar(nrow(cart) == 20, "la cartera tiene 20 emisores")
revisar(abs(sum(cart$peso) - 1) < 1e-6, "los pesos suman 1")


# ==== [B2] LECTOR DEL D4 (reglas 1 a 8): un panel de retornos para TODO el mercado ====
anota("\n=== [B2] LECTOR DE DATOS CRUDOS (reglas del D4) ===")
# Los precios se leen como texto y se convierten con control (no se deja que R adivine).
leer_precios <- function(archivo, orden_fecha) {
  d <- fread(arch(archivo), sep = "auto", colClasses = "character", encoding = "UTF-8", showProgress = FALSE,
             strip.white = TRUE, na.strings = NULL)
  setnames(d, normaliza_nombre(names(d)))
  nf <- intersect(c("fecha", "date"), names(d))[1]
  np <- intersect(c("cierre", "close", "precio", "price"), names(d))[1]
  if (is.na(nf) || is.na(np) || !"ticker" %in% names(d)) stop(archivo, ": faltan columnas fecha/ticker/cierre (tiene: ", paste(names(d), collapse = ","), ")")
  v <- if ("version" %in% names(d)) a_numero(d$version) else rep(1, nrow(d))
  data.table(fecha = leer_fecha(d[[nf]], orden_fecha, archivo), ticker = norm_id(d$ticker),
             precio = a_numero(d[[np]]), version = v, fuente = archivo)
}
scl <- leer_precios("precios_SCL.csv", "dmy")
nyc <- leer_precios("precios_NYC.csv", "ymd")
FILAS_SCL <- nrow(scl); FILAS_NYC <- nrow(nyc)
anota("precios_SCL.csv: ", FILAS_SCL, " filas | precios_NYC.csv: ", FILAS_NYC, " filas")
pr <- rbindlist(list(scl, nyc)); rm(scl, nyc); invisible(gc())
n_mal <- pr[is.na(fecha) | is.na(precio) | !(precio > 0) | ticker == "", .N]
revisar(n_mal == 0, paste0("todas las filas de precios tienen fecha, ticker y precio > 0 (malas: ", n_mal, ", se descartan)"))
pr <- pr[!is.na(fecha) & !is.na(precio) & precio > 0 & ticker != ""]
if (anyNA(pr$version)) { alerta("versiones ilegibles: ", sum(is.na(pr$version)), " filas (se tratan como la versión más baja)"); pr[is.na(version), version := -Inf] }

# Regla 1: días hábiles del fondo = todas las fechas que aparecen en cualquiera de las dos bolsas.
dias <- sort(unique(pr$fecha))
DIAS_FONDO <- length(dias)
anota("Días del fondo: ", DIAS_FONDO, " (", format(min(dias)), " a ", format(max(dias)), ")")

# Regla 2: filas corregidas. Si un par fecha-ticker aparece más de una vez, vale la versión más alta.
PARES_DUPLICADOS <- sum(duplicated(pr, by = c("fecha", "ticker")))
setorder(pr, ticker, fecha, -version)                 # orden estable: si empatan, queda la primera del archivo
pr <- unique(pr, by = c("ticker", "fecha"))
anota("Regla 2 (versiones): ", PARES_DUPLICADOS, " filas repetidas descartadas")

# Regla 3: ticker -> id vigente ese día (desde <= fecha <= hasta).
lm_ <- leer_chico(arch("maestro_emisores.csv")); ma <- as.data.table(lm_$df)
ma <- data.table(id = norm_id(col(ma, "id", "maestro")), ticker = norm_id(col(ma, "ticker", "maestro")),
                 bolsa = toupper(trimws(col(ma, "bolsa", "maestro"))),
                 desde = leer_fecha(col(ma, "desde", "maestro"), "dmy", "maestro desde", 9999),
                 hasta = leer_fecha(col(ma, "hasta", "maestro"), "dmy", "maestro hasta", 9999))
if (anyNA(ma$desde)) { alerta("maestro: 'desde' vacío en ", sum(is.na(ma$desde)), " filas (se usa 1900-01-01)"); ma[is.na(desde), desde := as.Date("1900-01-01")] }
if (anyNA(ma$hasta)) { anota("  maestro: 'hasta' vacío en ", sum(is.na(ma$hasta)), " filas (vigente: 9999-12-31)"); ma[is.na(hasta), hasta := as.Date("9999-12-31")] }
EMISORES_CON_CAMBIO_TICKER <- ma[, .N, by = id][N > 1, .N]
# chequeo: un ticker no puede estar vigente para dos id el mismo día (rangos que se traslapan)
tras <- ma[ma, on = .(ticker, desde <= hasta, hasta >= desde), allow.cartesian = TRUE, nomatch = 0L][id != i.id, .N]
revisar(tras == 0, "maestro: ningún ticker vigente para dos emisores a la vez")
pr[ma, on = .(ticker, fecha >= desde, fecha <= hasta), `:=`(id = i.id, bolsa = i.bolsa)]
n_sin_id <- pr[is.na(id), .N]
anota("Regla 3 (ticker -> id): ", EMISORES_CON_CAMBIO_TICKER, " emisores cambiaron de ticker | filas sin id vigente (se descartan): ", n_sin_id)
pr <- pr[!is.na(id)]
revisar(!anyDuplicated(pr, by = c("id", "fecha")), "cada emisor tiene a lo más un precio por día")
revisar(all(cart$id %in% ma$id), "todos los emisores de la cartera están en el maestro")
revisar(all(cart$id %in% pr$id), "todos los emisores de la cartera tienen precios")

# Regla 4: salidas de bolsa. Filas posteriores a ultimo_dia no cuentan; retorno_final el primer día hábil siguiente.
ls_ <- leer_chico(arch("salidas_de_bolsa.csv")); sa <- ls_$df
sal <- data.table(id = norm_id(col(sa, "id", "salidas", 1)),
                  ultimo_dia = leer_fecha(col(sa, c("ultimo_dia", "fecha"), "salidas", 2), "dmy", "salidas ultimo_dia"),
                  retorno_final = a_numero(col(sa, c("retorno_final", "retorno"), "salidas", 4)))
sal[, evento := if ("evento" %in% names(sa)) sa$evento else NA_character_]
anota("salidas_de_bolsa.csv: separador '", ls_$sep, "', ", nrow(sal), " filas")
if (any(sal$retorno_final < -1, na.rm = TRUE)) {        # un retorno < -100% es imposible: viene en %
  alerta("retorno_final parece venir en % (hay valores < -1): se divide por 100"); sal[, retorno_final := retorno_final / 100]
}
revisar(!anyNA(sal$ultimo_dia) && !anyNA(sal$retorno_final), "salidas de bolsa leídas (fecha y retorno_final)")
sal <- sal[!is.na(id) & !is.na(ultimo_dia)]
if (anyDuplicated(sal$id)) { alerta("emisor con dos salidas de bolsa: se usa la primera"); setorder(sal, id, ultimo_dia); sal <- unique(sal, by = "id") }
pr[sal, on = "id", ultimo_dia := i.ultimo_dia]
FILAS_POST_SALIDA <- pr[!is.na(ultimo_dia) & fecha > ultimo_dia, .N]
pr <- pr[is.na(ultimo_dia) | fecha <= ultimo_dia]
pr[, ultimo_dia := NULL]
sal[, dia_final := dias[findInterval(ultimo_dia, dias) + 1]]      # NA si la salida es el último día del panel
anota("Regla 4 (salidas): ", FILAS_POST_SALIDA, " filas posteriores a la salida descartadas")

# Regla 5: tipo de cambio (CLP por USD). Día sin dato -> último valor disponible anterior (nunca uno futuro).
lt_ <- leer_chico(arch("tipo_cambio.csv")); tcd <- lt_$df
tc <- data.table(fecha = leer_fecha(col(tcd, c("fecha", "date"), "tipo_cambio", 1), "dmy", "tipo_cambio"),
                 clp_usd = a_numero(tcd[[setdiff(names(tcd), c("fecha", "date"))[1]]]))
tc <- tc[!is.na(fecha) & !is.na(clp_usd) & clp_usd > 0]
if (median(tc$clp_usd) < 1) { alerta("tipo de cambio parece USD por CLP: se invierte"); tc[, clp_usd := 1 / clp_usd] }
revisar(median(tc$clp_usd) > 100 && median(tc$clp_usd) < 5000, "tipo de cambio en CLP por USD (cientos)")
if (anyDuplicated(tc$fecha)) { alerta("fechas repetidas en tipo_cambio: vale la última fila"); tc <- tc[, .(clp_usd = clp_usd[.N]), by = fecha] }
DIAS_FONDO_SIN_TC <- sum(!dias %in% tc$fecha)
setkey(tc, fecha)
tc_dia <- tc[J(dias), roll = TRUE]
anota("Regla 5 (tipo de cambio): ", DIAS_FONDO_SIN_TC, " días del fondo sin dato ese día (se rellena con el anterior)")
revisar(!anyNA(tc_dia$clp_usd[dias >= min(tc$fecha)]), "todos los días del fondo tienen tipo de cambio (después de rellenar)")

# Eventos corporativos: al id con el ticker vigente en la fecha del evento.
le_ <- leer_chico(arch("eventos_corporativos.csv")); evd0 <- le_$df
ev <- data.table(ticker = norm_id(col(evd0, "ticker", "eventos", 1)),
                 fecha = leer_fecha(col(evd0, "fecha", "eventos", 2), "dmy", "eventos"),
                 tipo = normaliza_nombre(col(evd0, "tipo", "eventos", 3)),
                 valor = a_numero(col(evd0, "valor", "eventos", 4)))
ev[grepl("^split", tipo), tipo := "SPLIT"]
ev[grepl("^div", tipo), tipo := "DIVIDENDO"]
otros <- ev[!tipo %in% c("SPLIT", "DIVIDENDO"), .N]
revisar(otros == 0, paste0("eventos: solo SPLIT y DIVIDENDO (otros tipos ignorados: ", otros, ")"))
n_ev_malo <- ev[is.na(fecha) | is.na(valor) | (tipo == "SPLIT" & !(valor > 0)) | (tipo == "DIVIDENDO" & valor < 0), .N]
revisar(n_ev_malo == 0, paste0("eventos legibles (fecha y valor válidos; malos descartados: ", n_ev_malo, ")"))
ev <- ev[tipo %in% c("SPLIT", "DIVIDENDO") & !is.na(fecha) & !is.na(valor) &
           !(tipo == "SPLIT" & !(valor > 0)) & !(tipo == "DIVIDENDO" & valor < 0)]
ev_dup <- sum(duplicated(ev))
if (ev_dup) alerta("eventos repetidos exactamente iguales: ", ev_dup, " (se dejan como vienen: regla del D4)")
ev[ma, on = .(ticker, fecha >= desde, fecha <= hasta), id := i.id]
SPLITS_CARTERA     <- ev[id %in% cart$id & tipo == "SPLIT", .N]
DIVIDENDOS_CARTERA <- ev[id %in% cart$id & tipo == "DIVIDENDO", .N]
anota("Eventos: ", ev[tipo == "SPLIT", .N], " splits y ", ev[tipo == "DIVIDENDO", .N], " dividendos | de mi cartera: ",
      SPLITS_CARTERA, " splits y ", DIVIDENDOS_CARTERA, " dividendos | sin id vigente: ", ev[is.na(id), .N])

# Regla 6: retorno total en USD entre filas consecutivas del mismo emisor, separado en parte precio y dividendo:
#   r_t = [(P_t k_t + D_t)/X_t] / [P_t'/X_t'] - 1  =  ret_p (precio, con split y tipo de cambio) + ret_d (dividendo)
pr[, c("ticker", "version", "fuente") := NULL]
setorder(pr, id, fecha)
evs <- ev[!is.na(id), .(k = prod(valor[tipo == "SPLIT"]), D = sum(valor[tipo == "DIVIDENDO"])), by = .(id, fecha)]
pr[evs, on = .(id, fecha), `:=`(k = i.k, D = i.D)]
pr[is.na(k), k := 1]; pr[is.na(D), D := 0]
pr[tc_dia, on = "fecha", X := i.clp_usd]
pr[bolsa == "NYC", X := 1]
pr[, base_ant := shift(precio) / shift(X)]
pr[rowid(id) == 1L, base_ant := NA_real_]           # la primera fila de cada emisor no tiene anterior
pr[, ret   := ((precio * k + D) / X) / base_ant - 1]  # fórmula del D4 (retorno total)
pr[, ret_p := (precio * k / X) / base_ant - 1]        # parte precio (la "cuota" del D5)
pr[, ret_d := (D / X) / base_ant]                     # parte dividendo (solo entra en q)
revisar(max(abs(pr$ret - pr$ret_p - pr$ret_d), na.rm = TRUE) < 1e-12, "retorno total = parte precio + parte dividendo (dos caminos)")

rets <- rbind(pr[!is.na(ret), .(fecha, id, ret, ret_p, ret_d)],
              sal[!is.na(dia_final) & !is.na(retorno_final), .(fecha = dia_final, id, ret = retorno_final, ret_p = retorno_final, ret_d = 0)])
n_inf <- rets[!is.finite(ret), .N]
revisar(n_inf == 0, paste0("no hay retornos infinitos o NA (descartados: ", n_inf, ")"))
rets <- rets[is.finite(ret)]

# Regla 8: índice de mercado = promedio simple de los retornos de todos los emisores con retorno ese día.
base <- data.table(fecha = dias)
mkt <- rets[, .(rm = mean(ret), n_emisores = .N), by = fecha]
base[mkt, on = "fecha", `:=`(rm = i.rm, n_emisores = i.n_emisores)]
base[is.na(rm), `:=`(rm = 0, n_emisores = 0L)]
# Regla 7: cartera con pesos fijos; emisor sin retorno ese día aporta 0.
rc <- rets[id %in% cart$id]
rc[cart, on = "id", w := i.peso]
port <- rc[, .(rp = sum(w * ret), rp_precio = sum(w * ret_p), rd = sum(w * ret_d)), by = fecha]
base[port, on = "fecha", `:=`(rp = i.rp, rp_precio = i.rp_precio, rd = i.rd)]
base[is.na(rp), `:=`(rp = 0, rp_precio = 0, rd = 0)]
revisar(!anyNA(base$rp) && !anyNA(base$rm), "cartera y mercado tienen valor todos los días del fondo")
anota("Retorno diario de la cartera: media ", signif(mean(base$rp), 6), ", desv. ", signif(sd(base$rp), 6),
      ", mín ", signif(min(base$rp), 4), ", máx ", signif(max(base$rp), 4))
# Diagnóstico: caídas > 40% de mi cartera sin split registrado (posibles splits faltantes; NO se corrigen: regla 6)
sosp <- pr[id %in% cart$id & !is.na(ret) & ret < -0.4 & k == 1]
anota("Caídas > 40% de mis emisores en un día sin split registrado: ", nrow(sosp),
      if (nrow(sosp)) paste0(" (", paste(sosp$id, sosp$fecha, round(sosp$ret, 3), collapse = "; "), ")") else "")
anota("Tiempo hasta aquí: ", mins(), " min")


# ==== [B3] PIEZA D4: RIESGO Y BACKTEST DEL VaR ====
anota("\n=== [B3] D4: RIESGO ===")
calcular_riesgo <- function(L, fechas, alfa, v, lambda, a, b) {
  n <- length(L); r <- -L; z <- qnorm(alfa); p <- 1 - alfa
  q <- function(x) quantile(x, alfa, names = FALSE, type = 7)
  m <- list()
  # Regla de riesgo 1: toda la muestra
  m$VAR_HIST   <- q(L)
  m$ES_HIST    <- mean(L[L >= m$VAR_HIST])
  m$VAR_NORMAL <- -mean(r) + sd(r) * z
  m$ES_NORMAL  <- -mean(r) + sd(r) * dnorm(z) / (1 - alfa)
  # Regla 2: backtest histórico y normal; el día t usa SOLO las v pérdidas anteriores L[(t-v):(t-1)]
  bt <- (v + 1):n
  var_h <- es_h <- var_n <- rep(NA_real_, n)
  for (t in bt) {
    w <- L[(t - v):(t - 1)]
    var_h[t] <- q(w)
    es_h[t]  <- mean(w[w >= var_h[t]])
    var_n[t] <- mean(w) + sd(w) * z
  }
  # Regla 3: RiskMetrics
  s2 <- rep(NA_real_, n + 1); s2[v + 1] <- var(r[1:v])
  for (t in (v + 2):(n + 1)) s2[t] <- lambda * s2[t - 1] + (1 - lambda) * r[t - 1]^2
  var_rm <- z * sqrt(s2[1:n])
  # Regla 4: GARCH(1,1) con a y b dados
  g2 <- rep(NA_real_, n + 1); g2[v + 1] <- var(r[1:v]); omega <- (1 - a - b) * g2[v + 1]
  for (t in (v + 2):(n + 1)) g2[t] <- omega + a * r[t - 1]^2 + b * g2[t - 1]
  var_g <- z * sqrt(g2[1:n])
  # Regla 5: FHS
  e <- rep(NA_real_, n); e[(v + 1):n] <- L[(v + 1):n] / sqrt(s2[(v + 1):n])
  var_f <- rep(NA_real_, n)
  bt_f <- if (2 * v + 1 <= n) (2 * v + 1):n else integer(0)
  for (t in bt_f) var_f[t] <- sqrt(s2[t]) * q(e[(t - v):(t - 1)])
  # Regla 6: día siguiente
  m$VAR_RM_SIGUIENTE    <- z * sqrt(s2[n + 1])
  m$VAR_GARCH_SIGUIENTE <- z * sqrt(g2[n + 1])
  m$VAR_FHS_SIGUIENTE   <- sqrt(s2[n + 1]) * q(e[(n - v + 1):n])
  inc <- function(vv) as.integer(L > vv)
  I_h <- inc(var_h)[bt]; I_n <- inc(var_n)[bt]; I_rm <- inc(var_rm)[bt]; I_g <- inc(var_g)[bt]; I_f <- inc(var_f)[bt_f]
  m$N_DIAS <- n; m$RET_ACUM <- prod(1 + r) - 1; m$BT_N_OBS <- length(bt)
  m$BT_INCUMPL_HIST <- sum(I_h); m$BT_INCUMPL_NORMAL <- sum(I_n); m$BT_INCUMPL_RM <- sum(I_rm); m$BT_INCUMPL_GARCH <- sum(I_g)
  # Regla 7: tests (sin sufijo = VaR histórico)
  ku <- kupiec(I_h, p); ch <- christoffersen(I_h, p)
  m$KUPIEC_LR <- ku[["LR"]]; m$KUPIEC_PVALOR <- ku[["p"]]
  m$CHRIST_LR_IND <- ch[["LR_ind"]]; m$CHRIST_PVALOR_IND <- ch[["p_ind"]]
  m$CHRIST_LR_CC <- ch[["LR_cc"]]; m$CHRIST_PVALOR_CC <- ch[["p_cc"]]
  m$KUPIEC_PVALOR_RM <- kupiec(I_rm, p)[["p"]]; m$CHRIST_PVALOR_CC_RM <- christoffersen(I_rm, p)[["p_cc"]]
  m$KUPIEC_PVALOR_GARCH <- kupiec(I_g, p)[["p"]]; m$CHRIST_PVALOR_CC_GARCH <- christoffersen(I_g, p)[["p_cc"]]
  m$BT_N_OBS_FHS <- length(bt_f); m$BT_INCUMPL_FHS <- sum(I_f)
  m$KUPIEC_PVALOR_FHS <- if (length(bt_f)) kupiec(I_f, p)[["p"]] else NA_real_
  # Regla 8: backtest del ES (Acerbi y Székely)
  m$ES_BT_Z2 <- sum(L[bt] * I_h / es_h[bt]) / (length(bt) * (1 - alfa)) - 1
  tabla <- data.frame(fecha = fechas[bt], perdida = L[bt], var_hist = var_h[bt], es_hist = es_h[bt],
                      var_normal = var_n[bt], var_rm = var_rm[bt], var_garch = var_g[bt], var_fhs = var_f[bt],
                      incumpl_hist = I_h, incumpl_normal = I_n, incumpl_rm = I_rm, incumpl_garch = I_g,
                      incumpl_fhs = inc(var_f)[bt])
  tabla$incumpl_fhs[is.na(tabla$var_fhs)] <- NA
  list(m = m, bt = tabla, s2 = s2, g2 = g2, omega = omega)
}

ok_D4 <- pieza("D4", {
  P4 <- leer_param("parametros_riesgo.csv")
  A4 <- p_nivel(p_num(P4, "alfa", "parametros_riesgo"), "parametros_riesgo")
  V4 <- as.integer(round(p_num(P4, "ventana", "parametros_riesgo")))
  I4 <- p_fecha(P4, "inicio", "parametros_riesgo")
  LAM4 <- p_num(P4, "lambda", "parametros_riesgo")
  GA4 <- p_num(P4, "garch_alfa", "parametros_riesgo"); GB4 <- p_num(P4, "garch_beta", "parametros_riesgo")
  anota("Parámetros D4: alfa ", A4, " | ventana ", V4, " | inicio ", format(I4), " | lambda ", LAM4, " | GARCH a, b: ", GA4, ", ", GB4)
  serie4 <- base[fecha >= I4]
  L4 <- -serie4$rp; n4 <- length(L4)
  if (n4 < 2 * V4 + 2) stop("hay ", n4, " días desde inicio: muy pocos para la ventana ", V4)
  res4 <- calcular_riesgo(L4, serie4$fecha, A4, V4, LAM4, GA4, GB4)
  m4 <- res4$m
  m4$RET_ACUM_MERCADO <- prod(1 + serie4$rm) - 1
  m4$BETA_MERCADO     <- cov(serie4$rp, serie4$rm) / var(serie4$rm)
  m4$VAR_HIST_ACTIVO  <- quantile(serie4$rm - serie4$rp, A4, names = FALSE)
  for (k in c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST",
              "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO")) R[[k]] <- m4[[k]]
  orden4 <- c("VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "VAR_RM_SIGUIENTE", "VAR_GARCH_SIGUIENTE",
              "VAR_FHS_SIGUIENTE", "N_DIAS", "RET_ACUM", "BT_N_OBS", "BT_INCUMPL_HIST", "BT_INCUMPL_NORMAL",
              "BT_INCUMPL_RM", "BT_INCUMPL_GARCH", "KUPIEC_LR", "KUPIEC_PVALOR", "CHRIST_LR_IND", "CHRIST_PVALOR_IND",
              "CHRIST_LR_CC", "CHRIST_PVALOR_CC", "KUPIEC_PVALOR_RM", "CHRIST_PVALOR_CC_RM", "KUPIEC_PVALOR_GARCH",
              "CHRIST_PVALOR_CC_GARCH", "BT_N_OBS_FHS", "BT_INCUMPL_FHS", "KUPIEC_PVALOR_FHS", "ES_BT_Z2",
              "RET_ACUM_MERCADO", "BETA_MERCADO", "VAR_HIST_ACTIVO")
  write.csv(data.frame(metrica = orden4, valor = sapply(orden4, function(k) as.numeric(m4[[k]])), row.names = NULL),
            out("riesgo_D4.csv"), row.names = FALSE, quote = FALSE)
  bto <- res4$bt; bto$fecha <- format(bto$fecha, "%Y-%m-%d")
  write.csv(bto, out("backtest_D4.csv"), row.names = FALSE, quote = FALSE, na = "")
  write.csv(data.frame(indicador = c("FILAS_SCL", "FILAS_NYC", "DIAS_FONDO", "PARES_DUPLICADOS", "EMISORES_CON_CAMBIO_TICKER",
                                     "DIAS_FONDO_SIN_TC", "FILAS_POST_SALIDA", "SPLITS_CARTERA", "DIVIDENDOS_CARTERA"),
                       valor = c(FILAS_SCL, FILAS_NYC, DIAS_FONDO, PARES_DUPLICADOS, EMISORES_CON_CAMBIO_TICKER,
                                 DIAS_FONDO_SIN_TC, FILAS_POST_SALIDA, SPLITS_CARTERA, DIVIDENDOS_CARTERA)),
            out("calidad_datos_D4.csv"), row.names = FALSE, quote = FALSE)

  # ---- Chequeos D4 (dos caminos y propiedades) ----
  revisar(n4 == sum(dias >= I4), "N_DIAS = días del fondo desde inicio")
  revisar(m4$ES_HIST >= m4$VAR_HIST && m4$ES_NORMAL >= m4$VAR_NORMAL, "ES >= VaR (histórico y normal)")
  revisar(abs(m4$VAR_HIST - sort(L4)[floor((n4 - 1) * A4) + 1] - ((n4 - 1) * A4 - floor((n4 - 1) * A4)) *
                (sort(L4)[min(n4, floor((n4 - 1) * A4) + 2)] - sort(L4)[floor((n4 - 1) * A4) + 1])) < 1e-14,
          "VaR histórico: quantile() = interpolación lineal escrita a mano")
  revisar(abs(coef(lm(serie4$rp ~ serie4$rm))[2] - m4$BETA_MERCADO) < 1e-10, "beta: cov/var = regresión lm()")
  revisar(abs(res4$bt$var_hist[1] - quantile(L4[1:V4], A4, names = FALSE)) < 1e-14, "primer día del backtest usa solo las pérdidas 1..v (sin mirar el futuro)")
  Ih <- res4$bt$incumpl_hist
  revisar(abs(m4$KUPIEC_LR - (-2 * (dbinom(sum(Ih), length(Ih), 1 - A4, log = TRUE) - dbinom(sum(Ih), length(Ih), sum(Ih) / length(Ih), log = TRUE)))) < 1e-8,
          "Kupiec: fórmula = cociente binomial dbinom()")
  revisar(abs(m4$CHRIST_LR_CC - m4$KUPIEC_LR - m4$CHRIST_LR_IND) < 1e-8, "Christoffersen: LR_cc = LR Kupiec + LR independencia")
  revisar(all(c(m4$KUPIEC_PVALOR, m4$CHRIST_PVALOR_CC) >= 0 & c(m4$KUPIEC_PVALOR, m4$CHRIST_PVALOR_CC) <= 1), "p-valores entre 0 y 1")
  x_rm <- stats::filter((1 - LAM4) * (-L4[(V4 + 1):n4])^2, LAM4, method = "recursive", init = res4$s2[V4 + 1])
  revisar(max(abs(res4$s2[(V4 + 2):(n4 + 1)] - x_rm)) < 1e-12, "RiskMetrics: loop = stats::filter")
  anota(sprintf("N_DIAS %d | RET_ACUM %.6f | VaR hist %.6f | ES hist %.6f | VaR normal %.6f | ES normal %.6f",
                n4, m4$RET_ACUM, m4$VAR_HIST, m4$ES_HIST, m4$VAR_NORMAL, m4$ES_NORMAL))
  anota(sprintf("Backtest (%d días, esperados %.1f): hist %d | normal %d | RM %d | GARCH %d | FHS %d de %d",
                m4$BT_N_OBS, (1 - A4) * m4$BT_N_OBS, m4$BT_INCUMPL_HIST, m4$BT_INCUMPL_NORMAL, m4$BT_INCUMPL_RM,
                m4$BT_INCUMPL_GARCH, m4$BT_INCUMPL_FHS, m4$BT_N_OBS_FHS))
  anota(sprintf("Kupiec p: hist %.4f | RM %.4f | GARCH %.4f | FHS %.4f || Christoffersen cc p: hist %.4f | RM %.4f | GARCH %.4f || beta %.4f",
                m4$KUPIEC_PVALOR, m4$KUPIEC_PVALOR_RM, m4$KUPIEC_PVALOR_GARCH, m4$KUPIEC_PVALOR_FHS,
                m4$CHRIST_PVALOR_CC, m4$CHRIST_PVALOR_CC_RM, m4$CHRIST_PVALOR_CC_GARCH, m4$BETA_MERCADO))

  # ---- Cifras para el memo (comparación de los 5 modelos) ----
  bt <- res4$bt
  modelos <- c("historico", "normal", "riskmetrics", "garch", "fhs")
  cols_v <- c("var_hist", "var_normal", "var_rm", "var_garch", "var_fhs")
  cols_i <- c("incumpl_hist", "incumpl_normal", "incumpl_rm", "incumpl_garch", "incumpl_fhs")
  for (j in seq_along(modelos)) {
    I <- na.omit(bt[[cols_i[j]]]); vv <- na.omit(bt[[cols_v[j]]])
    MEMO[[paste0("D4_", modelos[j], "_obs")]]        <- length(I)
    MEMO[[paste0("D4_", modelos[j], "_incumpl")]]    <- sum(I)
    MEMO[[paste0("D4_", modelos[j], "_esperados")]]  <- (1 - A4) * length(I)
    MEMO[[paste0("D4_", modelos[j], "_p_kupiec")]]   <- kupiec(I, 1 - A4)[["p"]]
    MEMO[[paste0("D4_", modelos[j], "_p_christ_ind")]] <- christoffersen(I, 1 - A4)[["p_ind"]]
    MEMO[[paste0("D4_", modelos[j], "_p_christ_cc")]]  <- christoffersen(I, 1 - A4)[["p_cc"]]
    MEMO[[paste0("D4_", modelos[j], "_var_promedio")]] <- mean(vv)
    MEMO[[paste0("D4_", modelos[j], "_cambio_diario_var")]] <- sd(diff(vv))
  }
  MEMO$D4_alfa <- A4; MEMO$D4_VAR_RM_SIGUIENTE <- m4$VAR_RM_SIGUIENTE; MEMO$D4_VAR_GARCH_SIGUIENTE <- m4$VAR_GARCH_SIGUIENTE
  MEMO$D4_VAR_FHS_SIGUIENTE <- m4$VAR_FHS_SIGUIENTE; MEMO$D4_ES_BT_Z2 <- m4$ES_BT_Z2
  MEMO$D4_RET_ACUM_MERCADO <- m4$RET_ACUM_MERCADO; MEMO$D4_fecha_inicio <- format(min(serie4$fecha)); MEMO$D4_fecha_fin <- format(max(serie4$fecha))
  MEMO$D4_caidas_sin_split_cartera <- nrow(sosp)
  MEMO$D4_PARES_DUPLICADOS <- PARES_DUPLICADOS; MEMO$D4_FILAS_POST_SALIDA <- FILAS_POST_SALIDA
  MEMO$D4_DIAS_FONDO_SIN_TC <- DIAS_FONDO_SIN_TC; MEMO$D4_SPLITS_CARTERA <- SPLITS_CARTERA; MEMO$D4_DIVIDENDOS_CARTERA <- DIVIDENDOS_CARTERA
  MEMO$D4_salidas_cartera <- paste(sal[id %in% cart$id, paste(id, evento, format(ultimo_dia), round(retorno_final, 4))], collapse = "; ")
})
anota("Tiempo hasta aquí: ", mins(), " min")


# ==== [B4] PIEZA D5 (parte 1): CURVA DE TASAS NSS ====
anota("\n=== [B4] D5: CURVA DE TASAS ===")
GRILLA_TAU1 <- seq(0.25, 5, by = 0.25)     # Regla A
GRILLA_TAU2 <- seq(5.5, 20, by = 0.5)
DIAS_ANIO <- 252; DIAS_Q <- 252; DIAS_BONO <- 365; H_DURACION <- 1e-4; TOPE_PCT <- 0.20

# detectar_pct(): TRUE si la tasa viene en %. Compara cada tasa (como fracción y como %) con la mediana de sus
# 2 vecinas de plazo a cada lado y se queda con la escala más cercana; repite hasta que no cambie. > 0,20 siempre es %.
detectar_pct <- function(tasa, m, k = 2, tope = TOPE_PCT) {
  n <- length(tasa); pct <- tasa > tope; pos <- tasa > 0
  if (n < 3) return(pct)
  o <- order(m)
  for (it in 1:10) {
    y <- ifelse(pct, tasa / 100, tasa); nuevo <- pct
    for (j in seq_len(n)) {
      i <- o[j]; if (!pos[i] || tasa[i] > tope) next
      vec <- o[setdiff(max(1, j - k):min(n, j + k), j)]; vec <- vec[y[vec] > 0]
      if (!length(vec)) next
      ref <- median(log(y[vec]))
      nuevo[i] <- abs(log(tasa[i] / 100) - ref) < abs(log(tasa[i]) - ref)
    }
    if (identical(nuevo, pct)) break
    pct <- nuevo
  }
  pct
}
preparar_tasas <- function(raw) {
  x <- data.frame(fila = seq_len(nrow(raw)),
                  instrumento = gsub("_", "-", toupper(gsub("[[:space:]]", "", col(raw, "instrumento", "tasas")))),
                  plazo = a_numero(col(raw, "plazo", "tasas")), unidad = normaliza_nombre(col(raw, "unidad", "tasas")),
                  tasa = a_numero(col(raw, "tasa", "tasas")), convencion = normaliza_nombre(col(raw, "convencion", "tasas")),
                  estado = normaliza_nombre(col(raw, "estado", "tasas")), version = a_numero(col(raw, "version", "tasas")))
  x$version[is.na(x$version)] <- -Inf
  cnt <- list(FILAS_TASAS = nrow(x))
  # Regla A1: versión más alta por instrumento (si empatan, la primera fila). A2 después: solo estado "ok".
  x <- x[order(x$instrumento, -x$version, x$fila), ]
  antigua <- duplicated(x$instrumento); cnt$FILAS_VERSION_ANTIGUA <- sum(antigua); x <- x[!antigua, ]
  no_ok <- is.na(x$estado) | x$estado != "ok"; cnt$FILAS_STALE <- sum(no_ok); x <- x[!no_ok, ]
  x <- x[order(x$fila), ]
  malas <- is.na(x$tasa) | is.na(x$plazo) | x$plazo <= 0
  if (any(malas)) { alerta("filas de tasas ilegibles (se descartan): ", paste(x$fila[malas], collapse = ", ")); x <- x[!malas, ] }
  # Regla A4: plazo en años
  x$tipo_plazo <- ifelse(grepl("^(a|y)", x$unidad), "anos", ifelse(grepl("^d", x$unidad), "dias",
                  ifelse(grepl("^m", x$unidad), "meses", ifelse(grepl("^seme|^semi|^half", x$unidad), "semestres",
                  ifelse(grepl("^(s|w)", x$unidad), "semanas", NA)))))
  if (anyNA(x$tipo_plazo)) { alerta("unidad de plazo desconocida (fila descartada): ", paste(x$unidad[is.na(x$tipo_plazo)], collapse = ", ")); x <- x[!is.na(x$tipo_plazo), ] }
  div <- unname(c(anos = 1, dias = 365, meses = 12, semanas = 52, semestres = 2)[x$tipo_plazo])
  x$m <- x$plazo / div
  # Regla A3: escala (fracción o %)
  x$en_pct <- detectar_pct(x$tasa, x$m)
  x$y <- ifelse(x$en_pct, x$tasa / 100, x$tasa)
  # Regla A5: convención -> cero continua
  x$tipo_conv <- ifelse(grepl("cont", x$convencion), "continua", ifelse(grepl("sem", x$convencion), "nominal_semestral",
                 ifelse(grepl("efec|anual|annual", x$convencion), "efectiva_anual", NA)))
  if (anyNA(x$tipo_conv)) { alerta("convención desconocida (fila descartada): ", paste(x$convencion[is.na(x$tipo_conv)], collapse = ", ")); x <- x[!is.na(x$tipo_conv), ] }
  x$z <- ifelse(x$tipo_conv == "continua", x$y, ifelse(x$tipo_conv == "efectiva_anual", log(1 + x$y), 2 * log(1 + x$y / 2)))
  x <- x[order(x$m, x$instrumento), ]
  list(tab = x, cnt = cnt)
}
f1 <- function(m, tau) { x <- m / tau; ifelse(x < 1e-8, 1 - x / 2, (1 - exp(-x)) / x) }
nss_X <- function(m, t1, t2) cbind(1, f1(m, t1), f1(m, t1) - exp(-m / t1), f1(m, t2) - exp(-m / t2))
z_nss <- function(m, b, t1, t2) drop(nss_X(m, t1, t2) %*% b)
ajustar_nss <- function(m, z) {
  if (length(m) < 4) stop("hay menos de 4 tasas válidas: no se puede ajustar NSS")
  mejor <- list(ssr = Inf)
  for (t1 in GRILLA_TAU1) for (t2 in GRILLA_TAU2) {
    fit <- lm.fit(nss_X(m, t1, t2), z)
    if (anyNA(fit$coefficients)) next
    ssr <- sum(fit$residuals^2)
    if (ssr < mejor$ssr) mejor <- list(ssr = ssr, b = unname(fit$coefficients), t1 = t1, t2 = t2)
  }
  if (!is.finite(mejor$ssr)) stop("NSS: ningún par de la grilla tiene solución única")
  mejor$rmse_pb <- sqrt(mejor$ssr / length(m)) * 1e4
  mejor$z <- function(mm) z_nss(mm, mejor$b, mejor$t1, mejor$t2)
  mejor
}

M5 <- list(); Q5 <- list(); curva <- NULL
P5 <- tryCatch(leer_param("parametros_D5.csv"), error = function(e) { alerta("parametros_D5.csv: ", conditionMessage(e)); NULL })
ok_curva <- pieza("D5 curva", {
  if (is.null(P5)) stop("sin parámetros D5")
  T_OPC <- p_num(P5, "T", "parametros_D5")
  lt <- leer_chico(arch("tasas_mercado.csv"))
  anota("tasas_mercado.csv: separador '", lt$sep, "', ", nrow(lt$df), " filas, ", length(lt$comentarios), " comentarios del proveedor (NO se usan; manda la columna convencion)")
  for (cm in lt$comentarios) anota("    ", cm)
  prep <- preparar_tasas(lt$df); tas <- prep$tab
  curva <- ajustar_nss(tas$m, tas$z)
  Q5$FILAS_TASAS <- prep$cnt$FILAS_TASAS; Q5$FILAS_VERSION_ANTIGUA <- prep$cnt$FILAS_VERSION_ANTIGUA
  Q5$FILAS_STALE <- prep$cnt$FILAS_STALE; Q5$TASAS_USADAS <- nrow(tas); Q5$TASAS_EN_PORCENTAJE <- sum(tas$en_pct)
  Q5$PLAZOS_EN_DIAS <- sum(tas$tipo_plazo == "dias"); Q5$PLAZOS_EN_MESES <- sum(tas$tipo_plazo == "meses")
  Q5$TASAS_CONTINUAS <- sum(tas$tipo_conv == "continua"); Q5$TASAS_EFECTIVAS <- sum(tas$tipo_conv == "efectiva_anual")
  Q5$TASAS_NOMINAL_SEMESTRAL <- sum(tas$tipo_conv == "nominal_semestral")
  M5$NSS_B0 <- curva$b[1]; M5$NSS_B1 <- curva$b[2]; M5$NSS_B2 <- curva$b[3]; M5$NSS_B3 <- curva$b[4]
  M5$NSS_TAU1 <- curva$t1; M5$NSS_TAU2 <- curva$t2; M5$NSS_RMSE_PB <- curva$rmse_pb
  M5$R_T <- curva$z(T_OPC); R$R_T <- M5$R_T
  ti <- tas[, c("instrumento", "plazo", "tipo_plazo", "tasa", "en_pct", "tipo_conv", "m", "z")]; ti$error_pb <- (ti$z - curva$z(ti$m)) * 1e4
  o <- capture.output(print(ti, row.names = FALSE, digits = 6)); LOG <- c(LOG, o); cat(o, sep = "\n")
  anota(sprintf("NSS: B0=%.6f B1=%.6f B2=%.6f B3=%.6f tau1=%.2f tau2=%.2f RMSE=%.3f pb | r = z(%.2f) = %.6f",
                M5$NSS_B0, M5$NSS_B1, M5$NSS_B2, M5$NSS_B3, M5$NSS_TAU1, M5$NSS_TAU2, M5$NSS_RMSE_PB, T_OPC, M5$R_T))
  # chequeos
  X_ <- nss_X(tas$m, curva$t1, curva$t2)
  revisar(max(abs(solve(crossprod(X_), crossprod(X_, tas$z)) - curva$b)) < 1e-8, "NSS: lm.fit = ecuaciones normales (X'X)^-1 X'z")
  revisar(abs(curva$z(1e-6) - (M5$NSS_B0 + M5$NSS_B1)) < 1e-6 && abs(curva$z(1e4) - M5$NSS_B0) < 1e-3, "límites de la curva: z(0) = B0+B1, z(inf) = B0")
  revisar(all(tas$z > -0.01 & tas$z < 0.20), "todas las tasas cero quedan entre -1% y 20% después de convertir")
  revisar(M5$R_T > -0.01 && M5$R_T < 0.15, "r = z(T) en fracción y en rango razonable")
  revisar(Q5$TASAS_USADAS == Q5$FILAS_TASAS - Q5$FILAS_VERSION_ANTIGUA - Q5$FILAS_STALE, "TASAS_USADAS = filas - versiones antiguas - stale")
  MEMO$D5_TASAS_USADAS <- nrow(tas); MEMO$D5_TASAS_EN_PORCENTAJE <- sum(tas$en_pct); MEMO$D5_FILAS_STALE <- Q5$FILAS_STALE
  MEMO$D5_FILAS_VERSION_ANTIGUA <- Q5$FILAS_VERSION_ANTIGUA; MEMO$D5_NSS_RMSE_PB <- curva$rmse_pb
})


# ==== [B5] PIEZA D5 (parte 2): SUBYACENTE (cuota sin dividendos), q, sigmas y OPCIONES ====
anota("\n=== [B5] D5: SUBYACENTE Y OPCIONES ===")
bs <- function(S, K, r, q, sig, T, tipo = "put") {
  d1 <- (log(S / K) + (r - q + sig^2 / 2) * T) / (sig * sqrt(T)); d2 <- d1 - sig * sqrt(T)
  if (tipo == "put") K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1)
  else               S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2)
}
ok_opc <- pieza("D5 subyacente y opciones", {
  if (is.null(P5)) stop("sin parámetros D5")
  FV <- p_fecha(P5, "fecha_valoracion", "parametros_D5"); I5 <- p_fecha(P5, "inicio", "parametros_D5")
  V5 <- as.integer(round(p_num(P5, "ventana", "parametros_D5"))); LAM5 <- p_num(P5, "lambda", "parametros_D5")
  GA5 <- p_num(P5, "garch_alfa", "parametros_D5"); GB5 <- p_num(P5, "garch_beta", "parametros_D5")
  S0 <- p_num(P5, "S0", "parametros_D5"); KP <- p_num(P5, "k_put", "parametros_D5"); T_OPC <- p_num(P5, "T", "parametros_D5")
  HOR <- as.integer(round(p_num(P5, "horizonte_dias", "parametros_D5")))
  if (KP >= 2 && KP < 200) { alerta("k_put venía en % (", KP, "): se usa ", KP / 100); KP <- KP / 100 }
  if (!(KP > 0 && KP < 2)) stop("k_put debe ser fracción de S0; vino ", KP)
  K <- KP * S0
  anota("Parámetros D5: fecha valoración ", format(FV), " | inicio ", format(I5), " | ventana ", V5, " | lambda ", LAM5,
        " | GARCH ", GA5, ", ", GB5, " | S0 ", S0, " | K ", K, " | T ", T_OPC, " | horizonte ", HOR)
  # Solo información disponible a la fecha de valoración (nada posterior)
  serie5 <- base[fecha >= I5 & fecha <= FV]
  r_cuota <- serie5$rp_precio; d_div <- serie5$rd; n5 <- length(r_cuota)
  revisar(max(serie5$fecha) <= FV, "el último día usado no es posterior a la fecha de valoración")
  if (n5 <= V5 || n5 < DIAS_Q) stop("muy pocos días (", n5, ") para la ventana o para los 252 días de q")
  M5$N_DIAS_HIST <- n5
  M5$Q_DIVIDENDOS <- log(1 + sum(tail(d_div, DIAS_Q)))
  M5$SIGMA_HIST <- sd(tail(r_cuota, V5)) * sqrt(DIAS_ANIO)
  s2 <- rep(NA_real_, n5 + 1); s2[V5 + 1] <- var(r_cuota[1:V5])
  for (t in (V5 + 2):(n5 + 1)) s2[t] <- LAM5 * s2[t - 1] + (1 - LAM5) * r_cuota[t - 1]^2
  M5$SIGMA_EWMA <- sqrt(s2[n5 + 1] * DIAS_ANIO)
  g2 <- rep(NA_real_, n5 + 1); g2[V5 + 1] <- var(r_cuota[1:V5]); omega <- (1 - GA5 - GB5) * g2[V5 + 1]
  for (t in (V5 + 2):(n5 + 1)) g2[t] <- omega + GA5 * r_cuota[t - 1]^2 + GB5 * g2[t - 1]
  VL <- omega / (1 - GA5 - GB5)
  pron <- VL + (GA5 + GB5)^(0:(HOR - 1)) * (g2[n5 + 1] - VL)
  M5$SIGMA_GARCH_T <- sqrt(mean(pron) * DIAS_ANIO)
  R$Q_DIVIDENDOS <- M5$Q_DIVIDENDOS; R$SIGMA_HIST <- M5$SIGMA_HIST
  # chequeos de las sigmas y q (dos caminos)
  pron2 <- numeric(HOR); pron2[1] <- g2[n5 + 1]
  if (HOR > 1) for (h in 2:HOR) pron2[h] <- omega + (GA5 + GB5) * pron2[h - 1]
  revisar(max(abs(pron - pron2)) < 1e-15, "pronóstico GARCH: fórmula cerrada = recursión")
  revisar(abs(log(1 + sum(tail(serie5$rp - serie5$rp_precio, DIAS_Q))) - M5$Q_DIVIDENDOS) < 1e-12, "q: suma d_t = (retorno total - retorno de la cuota)")
  revisar(all(c(M5$SIGMA_HIST, M5$SIGMA_EWMA, M5$SIGMA_GARCH_T) > 0.01 & c(M5$SIGMA_HIST, M5$SIGMA_EWMA, M5$SIGMA_GARCH_T) < 1), "las tres sigmas anuales en fracción")
  revisar(M5$Q_DIVIDENDOS >= 0 && M5$Q_DIVIDENDOS < 0.15, "q en fracción y rango razonable")
  anota(sprintf("n=%d | q=%.6f | sigma hist=%.6f | EWMA=%.6f | GARCH horizonte=%.6f", n5, M5$Q_DIVIDENDOS, M5$SIGMA_HIST, M5$SIGMA_EWMA, M5$SIGMA_GARCH_T))

  # ---- Opciones (necesitan r de la curva) ----
  if (is.null(curva)) stop("sin curva no hay r: las opciones quedan NA")
  r <- M5$R_T; q <- M5$Q_DIVIDENDOS; sig <- M5$SIGMA_GARCH_T
  d1 <- (log(S0 / K) + (r - q + sig^2 / 2) * T_OPC) / (sig * sqrt(T_OPC)); d2 <- d1 - sig * sqrt(T_OPC)
  M5$BS_PUT <- bs(S0, K, r, q, sig, T_OPC, "put"); M5$BS_CALL <- bs(S0, K, r, q, sig, T_OPC, "call")
  M5$PARIDAD <- M5$BS_CALL - M5$BS_PUT - (S0 * exp(-q * T_OPC) - K * exp(-r * T_OPC))
  N_BIN <- as.integer(round(p_num(P5, "N_binomial", "parametros_D5")))
  binomial_put <- function(S, K, r, q, sig, T, N) {
    dt <- T / N; u <- exp(sig * sqrt(dt)); d <- 1 / u; p <- (exp((r - q) * dt) - d) / (u - d); desc <- exp(-r * dt)
    v <- pmax(K - S * u^(0:N) * d^(N:0), 0)
    for (i in N:1) v <- desc * (p * v[2:(i + 1)] + (1 - p) * v[1:i])
    v
  }
  M5$BIN_PUT <- binomial_put(S0, K, r, q, sig, T_OPC, N_BIN)
  N_MC <- as.integer(round(p_num(P5, "n_mc", "parametros_D5"))); SEM <- as.integer(round(p_num(P5, "semilla_mc", "parametros_D5")))
  set.seed(SEM); Z <- rnorm(N_MC %/% 2)
  pp <- (pmax(K - S0 * exp((r - q - sig^2 / 2) * T_OPC + sig * sqrt(T_OPC) * Z), 0) +
         pmax(K - S0 * exp((r - q - sig^2 / 2) * T_OPC - sig * sqrt(T_OPC) * Z), 0)) / 2
  M5$MC_PUT <- exp(-r * T_OPC) * mean(pp); M5$MC_SE <- exp(-r * T_OPC) * sd(pp) / sqrt(N_MC %/% 2)
  M5$PUT_DELTA <- -exp(-q * T_OPC) * pnorm(-d1)
  M5$PUT_GAMMA <- exp(-q * T_OPC) * dnorm(d1) / (S0 * sig * sqrt(T_OPC))
  M5$PUT_VEGA  <- S0 * exp(-q * T_OPC) * dnorm(d1) * sqrt(T_OPC) / 100
  M5$PROB_EJERCICIO <- pnorm(-d2)
  M5$BS_PUT_SIGMA_HIST <- bs(S0, K, r, q, M5$SIGMA_HIST, T_OPC, "put")
  M5$BS_PUT_SIGMA_EWMA <- bs(S0, K, r, q, M5$SIGMA_EWMA, T_OPC, "put")
  M5$PERDIDA_MAX_CUBIERTA <- (S0 - K + M5$BS_PUT * exp(r * T_OPC)) / S0
  f_collar <- function(Kc) bs(S0, Kc, r, q, sig, T_OPC, "call") - M5$BS_PUT
  M5$COLLAR_K_CALL <- if (f_collar(S0) <= 0) {
    alerta("la call en S0 vale menos que la put: no existe collar de costo cero con Kc > S0")
    uniroot(f_collar, c(S0 * 0.5, S0), extendInt = "downX", tol = 1e-12)$root
  } else uniroot(f_collar, c(S0, S0 * 1.5), extendInt = "downX", tol = 1e-12)$root
  R$BS_PUT <- M5$BS_PUT; R$PUT_DELTA <- M5$PUT_DELTA; R$COLLAR_K_CALL <- M5$COLLAR_K_CALL
  # chequeos de opciones
  mu <- log(S0) + (r - q - sig^2 / 2) * T_OPC; s_ <- sig * sqrt(T_OPC)
  put_int <- exp(-r * T_OPC) * integrate(function(x) (K - x) * dlnorm(x, mu, s_), 0, K, rel.tol = 1e-12)$value
  revisar(abs(put_int - M5$BS_PUT) < 1e-7, "put BS = integral numérica del pago (densidad lognormal)")
  revisar(abs(M5$PARIDAD) < 1e-8, "paridad put-call con dividendos")
  revisar(abs(M5$BIN_PUT - M5$BS_PUT) < 0.02, "binomial cerca de Black-Scholes")
  revisar(abs(M5$MC_PUT - M5$BS_PUT) < 4 * M5$MC_SE, "Monte Carlo a menos de 4 errores estándar de BS")
  eps <- 1e-4
  revisar(abs((bs(S0 + eps, K, r, q, sig, T_OPC) - bs(S0 - eps, K, r, q, sig, T_OPC)) / (2 * eps) - M5$PUT_DELTA) < 1e-6, "delta = derivada numérica")
  revisar(M5$COLLAR_K_CALL > S0 && abs(bs(S0, M5$COLLAR_K_CALL, r, q, sig, T_OPC, "call") - M5$BS_PUT) < 1e-8, "collar: Kc > S0 y call(Kc) = put")
  anota(sprintf("r=%.6f q=%.6f sigma=%.6f | put BS=%.6f binomial=%.6f MC=%.6f (SE %.6f) | call=%.6f | delta=%.6f | prob ejercicio=%.4f | pérdida máx cubierta=%.6f | collar Kc=%.6f",
                r, q, sig, M5$BS_PUT, M5$BIN_PUT, M5$MC_PUT, M5$MC_SE, M5$BS_CALL, M5$PUT_DELTA, M5$PROB_EJERCICIO, M5$PERDIDA_MAX_CUBIERTA, M5$COLLAR_K_CALL))
  MEMO$D5_S0 <- S0; MEMO$D5_K <- K; MEMO$D5_T <- T_OPC; MEMO$D5_fecha_valoracion <- format(FV)
  MEMO$D5_prima_pct_S0 <- M5$BS_PUT / S0; MEMO$D5_collar_tope_ganancia <- M5$COLLAR_K_CALL / S0 - 1
  MEMO$D5_collar_perdida_max <- (S0 - K) / S0; MEMO$D5_PERDIDA_MAX_CUBIERTA <- M5$PERDIDA_MAX_CUBIERTA
  MEMO$D5_SIGMA_GARCH_T <- sig; MEMO$D5_SIGMA_EWMA <- M5$SIGMA_EWMA; MEMO$D5_BS_PUT_SIGMA_HIST <- M5$BS_PUT_SIGMA_HIST
  MEMO$D5_BS_PUT_SIGMA_EWMA <- M5$BS_PUT_SIGMA_EWMA; MEMO$D5_PUT_VEGA <- M5$PUT_VEGA; MEMO$D5_PROB_EJERCICIO <- M5$PROB_EJERCICIO
  MEMO$D5_BIN_PUT <- M5$BIN_PUT; MEMO$D5_MC_PUT <- M5$MC_PUT; MEMO$D5_MC_SE <- M5$MC_SE
})


# ==== [B6] PIEZA D5 (parte 3): BONOS ====
anota("\n=== [B6] D5: BONOS ===")
suma_meses <- function(d, k) {        # si el día no existe en el mes (31 de febrero) se usa el último día del mes
  lt <- as.POSIXlt(d); mo <- lt$year * 12 + lt$mon + k
  y <- mo %/% 12 + 1900; mm <- mo %% 12 + 1
  primero <- as.Date(sprintf("%04d-%02d-01", y, mm))
  sig <- as.Date(sprintf("%04d-%02d-01", y + (mm == 12), ifelse(mm == 12, 1, mm + 1)))
  primero + pmin(lt$mday, as.integer(sig - primero)) - 1
}
ok_bonos <- pieza("D5 bonos", {
  if (is.null(P5)) stop("sin parámetros D5")
  if (is.null(curva)) stop("sin curva no se pueden valorar los bonos")
  FV <- p_fecha(P5, "fecha_valoracion", "parametros_D5"); SHOCK <- p_num(P5, "shock_pb", "parametros_D5")
  bon <- leer_chico(arch("bonos_fondo.csv"))$df
  bon$bono <- make.unique(trimws(col(bon, "bono", "bonos", 1)))
  bon$nominal <- a_numero(col(bon, c("nominal_usd_mm", "nominal"), "bonos", 2))
  cup_raw <- a_numero(col(bon, c("cupon_anual_pct", "cupon"), "bonos", 3))
  cup_pos <- cup_raw[!is.na(cup_raw) & cup_raw > 0]
  en_frac <- length(cup_pos) > 0 && all(cup_pos <= TOPE_PCT)
  if (en_frac) alerta("cupon_anual_pct viene en fracción (todos <= 0,20): no se divide por 100")
  bon$cupon <- if (en_frac) cup_raw else cup_raw / 100
  frec_raw <- col(bon, c("frecuencia", "freq"), "bonos", 4); frec_txt <- normaliza_nombre(frec_raw)
  bon$freq <- suppressWarnings(as.integer(a_numero(frec_raw)))
  bon$freq[is.na(bon$freq) & grepl("^(anual|annual|year)", frec_txt)] <- 1L
  bon$freq[is.na(bon$freq) & grepl("^(semest|semian|semi|half)", frec_txt)] <- 2L
  bon$freq[is.na(bon$freq) & grepl("^(trimest|quarter)", frec_txt)] <- 4L
  bon$freq[is.na(bon$freq) & grepl("^(mensual|month)", frec_txt)] <- 12L
  bon$freq[is.na(bon$freq) & grepl("^(cero|zero|bullet)", frec_txt)] <- 0L
  bon$venc <- leer_fecha(col(bon, "vencimiento", "bonos", 5), "dmy", "bonos vencimiento")
  legible <- !is.na(bon$nominal) & !is.na(bon$cupon) & !is.na(bon$freq) & !is.na(bon$venc) &
    (bon$freq == 0 | (bon$freq > 0 & 12 %% pmax(bon$freq, 1) == 0))
  vencido <- !is.na(bon$venc) & bon$venc <= FV
  vig <- legible & !vencido; malo <- !legible & !vencido
  if (any(malo)) alerta("bonos ilegibles (excluidos): ", paste(bon$bono[malo], collapse = ", "))
  Q5$BONOS_VENCIDOS <- sum(vencido); M5$N_BONOS_VIGENTES <- sum(vig)
  anota("Bonos vencidos (excluidos): ", if (any(vencido)) paste(bon$bono[vencido], format(bon$venc[vencido]), collapse = "; ") else "ninguno",
        " | vigentes: ", sum(vig))
  flujos_bono <- function(b) {
    if (b$freq == 0) return(data.frame(bono = b$bono, fecha = b$venc, cf = b$nominal, t = as.numeric(b$venc - FV) / DIAS_BONO))
    paso <- 12 / b$freq; fechas <- as.Date(character(0)); k <- 0
    repeat { f <- suma_meses(b$venc, -k * paso); if (f <= FV) break; fechas <- c(f, fechas); k <- k + 1 }
    cf <- rep(b$nominal * b$cupon / b$freq, length(fechas)); cf[length(cf)] <- cf[length(cf)] + b$nominal
    data.frame(bono = b$bono, fecha = fechas, cf = cf, t = as.numeric(fechas - FV) / DIAS_BONO)
  }
  flujos <- do.call(rbind, lapply(which(vig), function(i) flujos_bono(bon[i, ])))
  if (is.null(flujos) || !nrow(flujos)) stop("no hay bonos vigentes")
  flujos <- flujos[order(flujos$bono, flujos$fecha), ]
  valor <- function(h = 0) sum(flujos$cf * exp(-(curva$z(flujos$t) + h) * flujos$t))
  V0 <- valor(); Vmas <- valor(H_DURACION); Vmen <- valor(-H_DURACION); dy <- SHOCK / 1e4
  M5$VALOR_BONOS <- V0
  M5$DURACION_MOD <- (Vmen - Vmas) / (2 * V0 * H_DURACION)
  M5$CONVEXIDAD <- (Vmas + Vmen - 2 * V0) / (V0 * H_DURACION^2)
  M5$DV01 <- (Vmen - Vmas) / 2
  M5$CAMBIO_SHOCK_REAL <- valor(dy) / V0 - 1
  M5$CAMBIO_SHOCK_DURACION <- -M5$DURACION_MOD * dy
  M5$CAMBIO_SHOCK_DUR_CONV <- -M5$DURACION_MOD * dy + 0.5 * M5$CONVEXIDAD * dy^2
  for (k in c("VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL")) R[[k]] <- M5[[k]]
  # chequeos
  pv <- flujos$cf * exp(-curva$z(flujos$t) * flujos$t)
  revisar(abs(M5$DURACION_MOD - sum(flujos$t * pv) / V0) < 1e-4, "duración: diferencias finitas = sum(t*VP)/V (fórmula analítica)")
  revisar(abs(M5$CONVEXIDAD - sum(flujos$t^2 * pv) / V0) / M5$CONVEXIDAD < 1e-4, "convexidad: diferencias finitas = sum(t^2*VP)/V")
  revisar(all(flujos$t > 0), "todos los flujos son futuros")
  revisar(M5$CAMBIO_SHOCK_DURACION <= M5$CAMBIO_SHOCK_REAL && M5$CAMBIO_SHOCK_REAL <= M5$CAMBIO_SHOCK_DUR_CONV + 1e-4, "con alza: la duración sola exagera la caída; la convexidad corrige")
  val_b <- tapply(pv, flujos$bono, sum); dur_b <- tapply(flujos$t * pv, flujos$bono, sum) / val_b
  anota(sprintf("Valor %.6f MM USD | D %.6f | C %.6f | DV01 %.6f MM USD | shock +%g pb: real %.6f, D %.6f, D+C %.6f",
                V0, M5$DURACION_MOD, M5$CONVEXIDAD, M5$DV01, SHOCK, M5$CAMBIO_SHOCK_REAL, M5$CAMBIO_SHOCK_DURACION, M5$CAMBIO_SHOCK_DUR_CONV))
  anota("Valor por bono: ", paste(names(val_b), round(val_b, 4), collapse = " | "))
  anota("Duración por bono: ", paste(names(dur_b), round(dur_b, 4), collapse = " | "))
  MEMO$D5_shock_pb <- SHOCK; MEMO$D5_perdida_shock_MM <- -M5$CAMBIO_SHOCK_REAL * V0; MEMO$D5_DV01_USD <- M5$DV01 * 1e6
  MEMO$D5_error_duracion_pb <- (M5$CAMBIO_SHOCK_DURACION - M5$CAMBIO_SHOCK_REAL) * 1e4
  MEMO$D5_bono_mayor_duracion <- names(dur_b)[which.max(dur_b)]; MEMO$D5_mayor_duracion <- max(dur_b)
  MEMO$D5_peso_bono_mayor_duracion <- (val_b / sum(val_b))[which.max(dur_b)]
})

# Escribir las salidas completas del D5
ORDEN_M5 <- c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3", "NSS_TAU1", "NSS_TAU2", "NSS_RMSE_PB", "R_T",
              "N_DIAS_HIST", "Q_DIVIDENDOS", "SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T",
              "BS_PUT", "BS_CALL", "PARIDAD", "BIN_PUT", "MC_PUT", "MC_SE", "PUT_DELTA", "PUT_GAMMA", "PUT_VEGA", "PROB_EJERCICIO",
              "BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA", "PERDIDA_MAX_CUBIERTA", "COLLAR_K_CALL",
              "N_BONOS_VIGENTES", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "DV01",
              "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV")
ORDEN_Q5 <- c("FILAS_TASAS", "FILAS_VERSION_ANTIGUA", "FILAS_STALE", "TASAS_USADAS", "TASAS_EN_PORCENTAJE",
              "PLAZOS_EN_DIAS", "PLAZOS_EN_MESES", "TASAS_CONTINUAS", "TASAS_EFECTIVAS", "TASAS_NOMINAL_SEMESTRAL", "BONOS_VENCIDOS")
val_o_na <- function(L, k) if (is.null(L[[k]])) NA_real_ else as.numeric(L[[k]])
write.csv(data.frame(metrica = ORDEN_M5, valor = sapply(ORDEN_M5, function(k) val_o_na(M5, k)), row.names = NULL),
          out("resultados_D5.csv"), row.names = FALSE, quote = FALSE, na = "NA")
write.csv(data.frame(indicador = ORDEN_Q5, valor = sapply(ORDEN_Q5, function(k) val_o_na(Q5, k)), row.names = NULL),
          out("calidad_tasas_D5.csv"), row.names = FALSE, quote = FALSE, na = "NA")
anota("Tiempo hasta aquí: ", mins(), " min")


# ==== [B7] PIEZA D6: ¿HABILIDAD O SUERTE? Y VALIDACIÓN FUERA DE MUESTRA ====
anota("\n=== [B7] D6: HABILIDAD O SUERTE ===")
lags_regla <- function(n) floor(4 * (n / 100)^(2 / 9))
nw_media <- function(x, L) {
  n <- length(x); m <- mean(x); d <- x - m
  g <- sapply(0:L, function(j) sum(d[(j + 1):n] * d[1:(n - j)]) / n)
  V <- g[1] + if (L > 0) 2 * sum((1 - (1:L) / (L + 1)) * g[-1]) else 0
  list(media = m, t_clasico = m / (sd(x) / sqrt(n)), V = V, se_nw = sqrt(V / n), t_nw = m / sqrt(V / n))
}
ols_hac <- function(y, x, L) {
  n <- length(y); X <- cbind(1, x); XtXi <- solve(crossprod(X))
  coef <- unname(drop(XtXi %*% crossprod(X, y))); u <- drop(y - X %*% coef)
  V_cl <- sum(u^2) / (n - 2) * XtXi
  Xu <- X * u; S <- crossprod(Xu)
  if (L > 0) for (j in 1:L) {
    G <- crossprod(Xu[(j + 1):n, , drop = FALSE], Xu[1:(n - j), , drop = FALSE])
    S <- S + (1 - j / (L + 1)) * (G + t(G))
  }
  V_nw <- XtXi %*% S %*% XtXi
  se_cl <- unname(sqrt(diag(V_cl))); se_nw <- unname(sqrt(diag(V_nw)))
  list(a = coef[1], b = coef[2], se_cl = se_cl, se_nw = se_nw, t_cl = coef / se_cl, t_nw = coef / se_nw, u = u)
}
garch_s2 <- function(r, a, b, s0, omega = (1 - a - b) * s0) {
  m <- length(r); if (m == 1) return(s0)
  c(s0, as.numeric(stats::filter(omega + a * r[-m]^2, b, method = "recursive", init = s0)))
}
logver <- function(r, s2) -0.5 * sum(log(2 * pi) + log(s2) + r^2 / s2)

M6 <- list(); C6 <- list()
ok_D6 <- pieza("D6", {
  P6 <- leer_param("parametros_D6.csv")
  I6 <- p_fecha(P6, "inicio", "parametros_D6"); FE6 <- p_fecha(P6, "fin_estimacion", "parametros_D6")
  A6 <- p_nivel(p_num(P6, "alfa", "parametros_D6"), "parametros_D6")
  V6 <- as.integer(round(p_num(P6, "ventana", "parametros_D6"))); LAM6 <- p_num(P6, "lambda", "parametros_D6")
  GA_D4 <- p_num(P6, "garch_alfa_d4", "parametros_D6"); GB_D4 <- p_num(P6, "garch_beta_d4", "parametros_D6")
  anota("Parámetros D6: inicio ", format(I6), " | fin estimación ", format(FE6), " | alfa ", A6, " | ventana ", V6,
        " | lambda ", LAM6, " | GARCH D4 ", GA_D4, ", ", GB_D4)
  if (!(FE6 > I6)) stop("fin_estimacion no es posterior a inicio")

  # ---- Tasa libre de riesgo (tbill_3m.csv tal como la publica el proveedor) ----
  lb <- leer_chico(arch("tbill_3m.csv")); tbr <- lb$df
  C6$FILAS_TBILL <- lb$n_lineas_datos
  cf <- c(grep("date|fecha", names(tbr)), 1)[1]
  ct <- c(grep("dtb3|tasa|rate|valor|value", names(tbr)), setdiff(seq_along(tbr), cf)[1])[1]
  tb <- data.table(fila = seq_len(nrow(tbr)), fecha = leer_fecha(tbr[[cf]], "mdy", "tbill_3m (formato EE.UU.)"),
                   dtb3 = a_numero(tbr[[ct]]))
  C6$TBILL_FALTANTES <- sum(is.na(tb$dtb3))
  tb[, valida := !is.na(fecha) & !is.na(dtb3) & dtb3 >= -5 & dtb3 <= 30]
  revisar(sum(!is.na(tb$dtb3) & !tb$valida & !is.na(tb$fecha)) == 0, "tbill: tasas plausibles en % anual (entre -5 y 30)")
  anota("tbill_3m.csv: ", C6$FILAS_TBILL, " filas | sin dato ('.', vacío): ", C6$TBILL_FALTANTES,
        " | en orden de fecha: ", !is.unsorted(tb$fecha[!is.na(tb$fecha)]), " (se ordena siempre)")
  tbv <- tb[valida == TRUE][order(fecha, fila)][, .SD[.N], by = fecha]   # fecha repetida: vale la última fila válida
  setkey(tbv, fecha)
  if (!nrow(tbv)) stop("tbill sin cotizaciones válidas")
  # Regla B: cada día del fondo usa la última cotización válida en o antes de esa fecha; rf = DTB3/100/252.
  rf_dia <- tbv[J(base$fecha), dtb3, roll = TRUE]
  if (any(is.na(rf_dia) & base$fecha >= I6)) {
    alerta(sum(is.na(rf_dia) & base$fecha >= I6), " días de la muestra sin cotización previa: se usa la primera disponible")
    rf_dia[is.na(rf_dia)] <- tbv$dtb3[1]
  }
  b6 <- copy(base)[, `:=`(dtb3 = rf_dia, rf = rf_dia / 100 / 252, cot_mismo_dia = fecha %in% tbv$fecha)]

  # ---- Muestras ----
  serie <- b6[fecha >= I6]; N <- nrow(serie); r <- serie$rp
  es_is <- serie$fecha <= FE6; n <- sum(es_is); idx_oos <- which(!es_is)
  C6$DIAS_FONDO_SIN_TBILL <- sum(!serie$cot_mismo_dia); C6$RF_PROMEDIO_PCT <- mean(serie$dtb3[es_is])
  e <- (serie$rp - serie$rf)[es_is]; em <- (serie$rm - serie$rf)[es_is]
  revisar(n > 2 && !anyNA(e) && !anyNA(em), "muestra dentro de muestra con datos (sin NA)")
  anota("Muestra: ", N, " días | DM: ", n, " (", format(serie$fecha[1]), " a ", format(max(serie$fecha[es_is])), ") | FM: ", length(idx_oos))

  # ---- Habilidad o suerte (Newey-West escrito a mano) ----
  L <- lags_regla(n); hm <- nw_media(e, L); hr <- ols_hac(e, em, L)
  M6$N_IS <- n; M6$MEDIA_EXCESO <- hm$media; M6$T_CLASICO <- hm$t_clasico; M6$NW_LAGS <- L; M6$T_NW <- hm$t_nw
  M6$ALFA_ANUAL <- 252 * hr$a; M6$BETA <- hr$b; M6$T_ALFA_CLASICO <- hr$t_cl[1]; M6$T_ALFA_NW <- hr$t_nw[1]; M6$T_BETA_NW <- hr$t_nw[2]

  # ---- GARCH(1,1) estimado por grilla (dentro de muestra, sobre r_t, media cero) ----
  r_is <- r[es_is]; s0 <- var(r_is)
  grilla <- CJ(ai = 1:30, bi = 50:98)[ai + bi < 99.5]           # en centésimas: sin errores de punto flotante
  setorder(grilla, ai, bi); grilla[, `:=`(a = ai / 100, b = bi / 100)]
  grilla[, ll := mapply(function(a, b) logver(r_is, garch_s2(r_is, a, b, s0)), a, b)]
  k_max <- which.max(grilla$ll)                                 # empate: el primero (alfa y luego beta crecientes)
  M6$GARCH_ALFA <- grilla$a[k_max]; M6$GARCH_BETA <- grilla$b[k_max]
  M6$GARCH_PERSISTENCIA <- M6$GARCH_ALFA + M6$GARCH_BETA; M6$GARCH_VIDA_MEDIA <- log(0.5) / log(M6$GARCH_PERSISTENCIA)
  M6$GARCH_LOGVER <- grilla$ll[k_max]
  M6$LOGVER_D4 <- logver(r_is, garch_s2(r_is, GA_D4, GB_D4, s0))
  rm_s2 <- function(r, lambda, s0) garch_s2(r, 1 - lambda, lambda, s0, omega = 0)
  M6$LOGVER_RM <- logver(r_is, rm_s2(r_is, LAM6, s0))

  # ---- Validación fuera de muestra (h_t solo usa r_1..r_{t-1}) ----
  z <- qnorm(A6)
  s2_g <- garch_s2(r, M6$GARCH_ALFA, M6$GARCH_BETA, s0); s2_rm <- rm_s2(r, LAM6, s0)
  h_hist <- rep(NA_real_, N); for (t in idx_oos) h_hist[t] <- var(r[max(1, t - V6):(t - 1)])
  revisar(sum(idx_oos - V6 < 1) == 0, "ventana histórica completa en todos los días fuera de muestra")
  qlike <- function(h, rr) mean(log(h) + rr^2 / h)
  M6$N_OOS <- length(idx_oos); r_oos <- r[idx_oos]
  if (!M6$N_OOS) stop("no hay días fuera de muestra")
  M6$QLIKE_HIST <- qlike(h_hist[idx_oos], r_oos); M6$QLIKE_EWMA <- qlike(s2_rm[idx_oos], r_oos); M6$QLIKE_GARCH <- qlike(s2_g[idx_oos], r_oos)
  M6$MEJOR_MODELO <- which.min(c(M6$QLIKE_HIST, M6$QLIKE_EWMA, M6$QLIKE_GARCH))
  inc_g <- as.integer(-r_oos > z * sqrt(s2_g[idx_oos]))
  M6$INCUMPL_GARCH_OOS <- sum(inc_g); M6$KUPIEC_PVALOR_GARCH_OOS <- kupiec(inc_g, 1 - A6)[["p"]]
  s2_sig <- (1 - M6$GARCH_PERSISTENCIA) * s0 + M6$GARCH_ALFA * r[N]^2 + M6$GARCH_BETA * s2_g[N]
  M6$VOL_GARCH_SIGUIENTE <- sqrt(252 * s2_sig)
  for (k in c("T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA",
              "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")) R[[k]] <- M6[[k]]

  # ---- Chequeos D6 (dos caminos) ----
  ej <- nw_media(c(2, 3, 4, 3, 1, -1), 1)
  revisar(abs(ej$se_nw - 0.782) < 5e-4 && abs(ej$t_nw - 2.56) < 5e-3, "Newey-West: ejemplo de clase (se 0,782; t NW 2,56)")
  revisar(abs(nw_media(e, 0)$t_nw / M6$T_CLASICO - sqrt(n / (n - 1))) < 1e-10, "Newey-West con L = 0 = t clásico x raíz(n/(n-1))")
  fit <- lm(e ~ em); sm <- summary(fit)$coefficients
  revisar(max(abs(coef(fit) - c(hr$a, hr$b))) < 1e-12 && max(abs(sm[, 3] - hr$t_cl)) < 1e-8, "MCO y t clásicos = lm()")
  if (requireNamespace("sandwich", quietly = TRUE)) {
    nwp <- sandwich::NeweyWest(fit, lag = L, prewhite = FALSE, adjust = FALSE)
    revisar(max(abs(sqrt(diag(nwp)) / hr$se_nw - 1)) < 1e-8, "errores NW de la regresión = sandwich::NeweyWest(prewhite=FALSE, adjust=FALSE)")
  } else anota("  (paquete sandwich no instalado: se omite esa comparación; no afecta las cifras)")
  g_ej <- garch_s2(c(2, -1, 0), 0.10, 0.85, 1)
  revisar(abs(g_ej[2] - 1.30) < 1e-12 && abs(g_ej[3] - 1.255) < 1e-12, "GARCH: ejemplo de clase (1,30 y 1,255)")
  loop <- numeric(length(r_is)); loop[1] <- s0
  for (t in 2:length(r_is)) loop[t] <- (1 - M6$GARCH_PERSISTENCIA) * s0 + M6$GARCH_ALFA * r_is[t - 1]^2 + M6$GARCH_BETA * loop[t - 1]
  revisar(abs(M6$GARCH_LOGVER - sum(dnorm(r_is, 0, sqrt(loop), log = TRUE))) < 1e-6, "log-verosimilitud GARCH = suma de dnorm(log=TRUE) con loop")
  r2 <- r; r2[idx_oos] <- r2[idx_oos] * 5
  revisar(garch_s2(r2, M6$GARCH_ALFA, M6$GARCH_BETA, s0)[idx_oos[1]] == s2_g[idx_oos[1]] &&
            rm_s2(r2, LAM6, s0)[idx_oos[1]] == s2_rm[idx_oos[1]], "primer día FM: ningún pronóstico usa r_t del mismo día")
  revisar(M6$MEJOR_MODELO == which.min(c(M6$QLIKE_HIST, M6$QLIKE_EWMA, M6$QLIKE_GARCH)), "MEJOR_MODELO = el de menor QLIKE")
  anota(sprintf("media exceso %.6f | t clásico %.4f | L %d | t NW %.4f | alfa anual %.6f | beta %.4f | t alfa clásico %.4f | t alfa NW %.4f",
                M6$MEDIA_EXCESO, M6$T_CLASICO, L, M6$T_NW, M6$ALFA_ANUAL, M6$BETA, M6$T_ALFA_CLASICO, M6$T_ALFA_NW))
  anota(sprintf("GARCH alfa %.2f beta %.2f | vida media %.2f días | ll %.3f | ll D4 %.3f | ll RM %.3f",
                M6$GARCH_ALFA, M6$GARCH_BETA, M6$GARCH_VIDA_MEDIA, M6$GARCH_LOGVER, M6$LOGVER_D4, M6$LOGVER_RM))
  anota(sprintf("FM %d días | QLIKE hist %.6f EWMA %.6f GARCH %.6f | mejor %d | incumpl GARCH %d | Kupiec p %.4f | vol GARCH siguiente %.4f",
                M6$N_OOS, M6$QLIKE_HIST, M6$QLIKE_EWMA, M6$QLIKE_GARCH, M6$MEJOR_MODELO, M6$INCUMPL_GARCH_OOS, M6$KUPIEC_PVALOR_GARCH_OOS, M6$VOL_GARCH_SIGUIENTE))
  # cifras para el memo
  inc_h <- as.integer(-r_oos > z * sqrt(h_hist[idx_oos])); inc_rm <- as.integer(-r_oos > z * sqrt(s2_rm[idx_oos]))
  MEMO$D6_fecha_inicio_DM <- format(serie$fecha[1]); MEMO$D6_fecha_fin_DM <- format(max(serie$fecha[es_is]))
  MEMO$D6_fecha_fin_FM <- format(serie$fecha[N]); MEMO$D6_exceso_anual_x252 <- 252 * M6$MEDIA_EXCESO
  MEMO$D6_p_valor_alfa_NW <- 2 * pnorm(-abs(M6$T_ALFA_NW)); MEMO$D6_p_valor_media_NW <- 2 * pnorm(-abs(M6$T_NW))
  MEMO$D6_IC95_alfa_inf <- M6$ALFA_ANUAL - 1.96 * 252 * hr$se_nw[1]; MEMO$D6_IC95_alfa_sup <- M6$ALFA_ANUAL + 1.96 * 252 * hr$se_nw[1]
  MEMO$D6_R2 <- summary(fit)$r.squared; MEMO$D6_t_beta_igual_1_NW <- (M6$BETA - 1) / hr$se_nw[2]
  MEMO$D6_LOGVER_CONSTANTE <- logver(r_is, rep(s0, n))
  MEMO$D6_incumpl_esperados_FM <- M6$N_OOS * (1 - A6)
  MEMO$D6_incumpl_HIST <- sum(inc_h); MEMO$D6_kupiec_p_HIST <- kupiec(inc_h, 1 - A6)[["p"]]
  MEMO$D6_incumpl_RM <- sum(inc_rm); MEMO$D6_kupiec_p_RM <- kupiec(inc_rm, 1 - A6)[["p"]]
  MEMO$D6_vol_realizada_FM <- sqrt(252 * mean(r_oos^2))
  MEMO$D6_vol_HIST_siguiente <- sqrt(252 * var(r[max(1, N - V6 + 1):N]))
  MEMO$D6_borde_grilla <- as.integer(M6$GARCH_ALFA %in% c(0.01, 0.30) || M6$GARCH_BETA %in% c(0.50, 0.98) || round(100 * M6$GARCH_PERSISTENCIA) == 99)
  MEMO$D6_RF_PROMEDIO_PCT_DM <- C6$RF_PROMEDIO_PCT; MEMO$D6_RF_PROMEDIO_PCT_FM <- mean(serie$dtb3[!es_is])
  for (k in names(M6)) MEMO[[paste0("D6_", k)]] <- M6[[k]]
})
ORDEN_M6 <- c("N_IS", "MEDIA_EXCESO", "T_CLASICO", "NW_LAGS", "T_NW", "ALFA_ANUAL", "BETA", "T_ALFA_CLASICO", "T_ALFA_NW", "T_BETA_NW",
              "GARCH_ALFA", "GARCH_BETA", "GARCH_PERSISTENCIA", "GARCH_VIDA_MEDIA", "GARCH_LOGVER", "LOGVER_D4", "LOGVER_RM",
              "N_OOS", "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO", "INCUMPL_GARCH_OOS", "KUPIEC_PVALOR_GARCH_OOS", "VOL_GARCH_SIGUIENTE")
write.csv(data.frame(metrica = ORDEN_M6, valor = sapply(ORDEN_M6, function(k) val_o_na(M6, k)), row.names = NULL),
          out("resultados_D6.csv"), row.names = FALSE, quote = FALSE, na = "NA")
write.csv(data.frame(indicador = c("FILAS_TBILL", "TBILL_FALTANTES", "DIAS_FONDO_SIN_TBILL", "RF_PROMEDIO_PCT"),
                     valor = sapply(c("FILAS_TBILL", "TBILL_FALTANTES", "DIAS_FONDO_SIN_TBILL", "RF_PROMEDIO_PCT"), function(k) val_o_na(C6, k)), row.names = NULL),
          out("calidad_D6.csv"), row.names = FALSE, quote = FALSE, na = "NA")


# ==== [B8] ESCRIBIR resultados_E3.csv (contrato), cifras del memo y bitácora ====
anota("\n=== [B8] SALIDA DEL CONTRATO ===")
res <- data.frame(metrica = ORDEN_E3, valor = sapply(ORDEN_E3, function(k) val_o_na(R, k)), row.names = NULL)
f_res <- out("resultados_E3.csv")
write.csv(res, f_res, row.names = FALSE, quote = FALSE, na = "NA", fileEncoding = "UTF-8")
# Se vuelve a leer el archivo escrito (como lo hará el profesor) y se compara con lo calculado.
chk <- read.csv(f_res, stringsAsFactors = FALSE)
revisar(identical(names(chk), c("metrica", "valor")) && identical(chk$metrica, ORDEN_E3), "resultados_E3.csv: columnas metrica,valor y las 30 métricas en orden")
revisar(is.numeric(chk$valor) && max(abs(chk$valor - res$valor) / pmax(1, abs(res$valor)), na.rm = TRUE) < 1e-13, "resultados_E3.csv releído = lo calculado (sin pérdida de decimales)")
faltan <- res$metrica[is.na(res$valor)]
revisar(!length(faltan), paste0("las 30 métricas tienen valor", if (length(faltan)) paste0(" (faltan: ", paste(faltan, collapse = ", "), ")") else ""))
v <- setNames(res$valor, res$metrica)
revisar(isTRUE(v["ES_HIST"] >= v["VAR_HIST"] && v["VAR_HIST"] > 0 && v["VAR_HIST"] < 0.2), "VaR histórico en fracción y ES >= VaR")
revisar(isTRUE(v["PUT_DELTA"] < 0 && v["PUT_DELTA"] > -1 && v["BS_PUT"] > 0), "put positiva con delta entre -1 y 0")
revisar(isTRUE(v["GARCH_ALFA"] + v["GARCH_BETA"] < 1), "GARCH estacionario")
o <- capture.output(print(res, row.names = FALSE, digits = 12)); LOG <- c(LOG, o); cat(o, sep = "\n")

MEMO$RUT <- RUT_IN
memo_df <- data.frame(cifra = names(MEMO), valor = vapply(MEMO, function(x) if (is.numeric(x)) format(x, digits = 12) else as.character(x), ""), row.names = NULL)
write.csv(memo_df, out("cifras_memo_E3.csv"), row.names = FALSE, fileEncoding = "UTF-8")

anota(sprintf("\nALERTAS: %d | Tiempo total: %.2f minutos (límite 30)", N_ALERTAS, mins()))
writeLines(c(LOG, "", "--- sessionInfo() ---", capture.output(sessionInfo())), out("bitacora_E3.txt"), useBytes = TRUE)
cat("Listo. Archivos en:", SALIDA, "\n")
