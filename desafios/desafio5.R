# =============================================================================
# Desafío 5 - Pieza 4 de la maqueta: ¿cubrimos el fondo? Opciones, curva y riesgo de tasas
# Nombre: Lucia Fisicaro   RUT: 21869561-2
# Uso: Rscript desafio5.R   (en la carpeta con las 6 bases del D4, SU cartera.csv y los 3 archivos nuevos)
# Salidas (contrato): resultados_D5.csv (35 filas) y calidad_tasas.csv (11 filas)
# Salidas de apoyo (no son del contrato): bitacora_D5.txt y numeros_informe.csv
# No use setwd() ni rutas de su computador: lee y escribe en la carpeta actual.
# Robustez (versión final): ninguna trampa de los archivos del proveedor detiene el programa. Una fila de tasas con
# unidad o convención desconocida, o un bono ilegible, se descarta con ALERTA y el resto se calcula igual.
# Acepta: separador , ; o tab, coma o punto decimal, BOM, líneas de comentario (#), fechas aaaa-mm-dd o dd/mm/aaaa,
# plazos en días/meses/semanas/semestres/años, frecuencia en número o texto (semestral, anual...), bono cero cupón
# (frecuencia 0), cupones en % o (si todo el archivo viene así) en fracción, y k_put en fracción o en %.
# =============================================================================

# ==== [B0] PREPARACIÓN: opciones, parámetros y funciones de apoyo ====
t_inicio <- Sys.time()
options(scipen = 999, stringsAsFactors = FALSE)
invisible(Sys.setlocale("LC_TIME", "C"))
if (!requireNamespace("data.table", quietly = TRUE))
  stop("Falta el paquete data.table (se usa para leer las bases grandes del D4). Instálelo con install.packages('data.table').")
suppressPackageStartupMessages(library(data.table))

# ---- Constantes fijadas por el enunciado (no vienen en parametros_D5.csv) ----
GRILLA_TAU1 <- seq(0.25, 5, by = 0.25)   # Regla A: grilla de tau1
GRILLA_TAU2 <- seq(5.5, 20, by = 0.5)    # Regla A: grilla de tau2
DIAS_ANIO   <- 252                       # anualización de varianzas
DIAS_Q      <- 252                       # Regla B: q usa los últimos 252 días
DIAS_BONO   <- 365                       # Regla D: t = días / 365
H_DURACION  <- 1e-4                      # Regla D: desplazamiento de 1 pb para D, C y DV01
TOPE_PCT    <- 0.20                      # Regla A3: una tasa mayor que 0,20 no es creíble como fracción (20%): viene en %

# ---- Bitácora: todo lo que se imprime también queda en bitacora_D5.txt ----
LOG <- character(0)
anota <- function(...) { txt <- paste0(...); cat(txt, "\n"); LOG <<- c(LOG, txt) }
# revisar(): imprime OK o ALERTA. No detiene el programa (con datos ocultos debe seguir corriendo).
revisar <- function(cond, txt) anota(if (isTRUE(cond)) "  OK      " else "  ALERTA  ", txt)
# valida(): igual que revisar(), pero además deja registrado QUÉ métricas del contrato valida ese chequeo.
# Al final ([B7]) se exige que cada una de las 35 métricas y los 11 indicadores tenga al menos un chequeo y que todos den OK.
VAL <- data.frame(id = character(0), chequeo = character(0), ok = logical(0))
valida <- function(ids, cond, txt) {
  revisar(cond, paste0(txt, "  [", paste(ids, collapse = ", "), "]"))
  VAL <<- rbind(VAL, data.frame(id = ids, chequeo = txt, ok = isTRUE(cond)))
}

# a_numero(): texto a número, acepta "1.176,37" (chileno), "1176.37", espacios, "%" y "$".
a_numero <- function(x) {
  x <- gsub("[[:space:]%$]", "", as.character(x))
  chileno <- grepl(",", x)
  x[chileno] <- gsub(",", ".", gsub(".", "", x[chileno], fixed = TRUE), fixed = TRUE)
  suppressWarnings(as.numeric(x))
}
# a_fecha(): convierte solo las fechas distintas (rápido con millones de filas). Formato explícito.
a_fecha <- function(x, formato) { u <- unique(x); d <- as.Date(u, formato); d[match(x, u)] }
# leer_fecha(): decide el formato mirando dónde está el año de 4 dígitos (al inicio o al final).
# Año al inicio: aaaa-mm-dd o aaaa/mm/dd. Año al final: dd-mm-aaaa, dd/mm/aaaa o dd.mm.aaaa (Chile: día antes que mes).
# Acepta días y meses sin cero ("1/3/2022"). Una fecha que no calza con ningún patrón queda NA (no se inventa).
leer_fecha <- function(x) {
  x <- trimws(as.character(x)); out <- as.Date(rep(NA_character_, length(x)))
  ini <- grepl("^[0-9]{4}[-/.][0-9]{1,2}[-/.][0-9]{1,2}$", x)
  fin <- grepl("^[0-9]{1,2}[-/.][0-9]{1,2}[-/.][0-9]{4}$", x)
  p <- strsplit(gsub("[/.]", "-", x), "-")
  a <- function(i) sapply(p, function(v) if (length(v) == 3) v[i] else NA)
  out[ini] <- as.Date(sprintf("%s-%s-%s", a(1), a(2), a(3))[ini], "%Y-%m-%d")
  out[fin] <- as.Date(sprintf("%s-%s-%s", a(3), a(2), a(1))[fin], "%Y-%m-%d")
  out
}
# normaliza_nombre(): minúsculas, sin tildes, sin espacios ni símbolos (para nombres de columnas y categorías).
normaliza_nombre <- function(x) {
  x <- enc2utf8(trimws(as.character(x)))
  x <- chartr("\u00e1\u00e9\u00ed\u00f3\u00fa\u00f1\u00fc\u00c1\u00c9\u00cd\u00d3\u00da\u00d1\u00dc", "aeiounuAEIOUNU", x)
  gsub("[^a-z0-9_]", "", tolower(x))
}
# leer_chico(): lee un archivo chico del proveedor: quita BOM, líneas de comentario (#) y vacías,
# detecta el separador mirando el encabezado y lee todo como texto (se convierte después, columna por columna).
leer_chico <- function(archivo) {
  lin <- readLines(archivo, warn = FALSE)
  b1 <- charToRaw(lin[1])                                                  # quita el BOM (bytes EF BB BF) si viene
  if (length(b1) >= 3 && all(b1[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))) lin[1] <- rawToChar(b1[-(1:3)])
  if (any(!validUTF8(lin))) lin <- iconv(lin, from = "latin1", to = "UTF-8") # archivo en latin1 -> UTF-8
  Encoding(lin) <- "UTF-8"
  coment <- lin[grepl("^[[:space:]]*#", lin)]
  datos  <- lin[!grepl("^[[:space:]]*#", lin) & nzchar(trimws(lin))]
  cuenta <- c(";" = lengths(regmatches(datos[1], gregexpr(";", datos[1]))),
              "," = lengths(regmatches(datos[1], gregexpr(",", datos[1]))),
              "\t" = lengths(regmatches(datos[1], gregexpr("\t", datos[1]))))
  sep <- names(which.max(cuenta))
  df <- read.csv(text = datos, sep = sep, colClasses = "character", strip.white = TRUE, check.names = FALSE)
  names(df) <- normaliza_nombre(names(df))
  list(df = df, comentarios = coment, sep = sep)
}
exige_columnas <- function(df, cols, archivo) {
  falta <- setdiff(cols, names(df))
  if (length(falta)) stop("En ", archivo, " faltan las columnas: ", paste(falta, collapse = ", "))
}

# ---- Parámetros (se LEEN del archivo, no se copian) ----
pp <- leer_chico("parametros_D5.csv")$df
exige_columnas(pp, c("fecha_valoracion", "inicio", "ventana", "lambda", "garch_alfa", "garch_beta", "s0", "k_put",
                     "t", "horizonte_dias", "n_binomial", "n_mc", "semilla_mc", "shock_pb"), "parametros_D5.csv")
FV        <- leer_fecha(pp$fecha_valoracion[1])     # fecha de valoración
INICIO    <- leer_fecha(pp$inicio[1])
VENTANA   <- as.integer(a_numero(pp$ventana[1]))
LAMBDA    <- a_numero(pp$lambda[1])
GA        <- a_numero(pp$garch_alfa[1])
GB        <- a_numero(pp$garch_beta[1])
S0        <- a_numero(pp$s0[1])
K_PUT     <- a_numero(pp$k_put[1])
T_OPC     <- a_numero(pp$t[1])
HORIZONTE <- as.integer(a_numero(pp$horizonte_dias[1]))
N_BIN     <- as.integer(a_numero(pp$n_binomial[1]))
N_MC      <- as.integer(a_numero(pp$n_mc[1]))
SEMILLA   <- as.integer(a_numero(pp$semilla_mc[1]))
SHOCK_PB  <- a_numero(pp$shock_pb[1])
if (anyNA(c(FV, INICIO, VENTANA, LAMBDA, GA, GB, S0, K_PUT, T_OPC, HORIZONTE, N_BIN, N_MC, SEMILLA, SHOCK_PB)))
  stop("parametros_D5.csv: algún parámetro no se pudo leer (revise formato de fecha o decimal).")
if (K_PUT >= 2 && K_PUT < 200) {                     # vino en % de S0 (95 en vez de 0,95): se pasa a fracción
  cat("  ALERTA   k_put venía en % (", K_PUT, "): se usa ", K_PUT / 100, "\n"); K_PUT <- K_PUT / 100
}
if (!(K_PUT > 0 && K_PUT < 2)) stop("k_put debe ser una fracción de S0 (ej. 0,95); vino ", K_PUT)
K <- K_PUT * S0                                       # precio de ejercicio de la put

cart <- read.csv("cartera.csv", colClasses = c("character", "numeric"))
names(cart) <- normaliza_nombre(names(cart))
cart$id <- toupper(trimws(cart$id))

anota("=== DESAFÍO 5 ===")
anota("Fecha de valoración: ", format(FV), " | inicio: ", format(INICIO), " | ventana: ", VENTANA,
      " | lambda: ", LAMBDA, " | GARCH a, b: ", GA, ", ", GB)
anota("S0: ", S0, " | K: ", K, " | T: ", T_OPC, " | horizonte: ", HORIZONTE, " | N binomial: ", N_BIN,
      " | n MC: ", N_MC, " | semilla: ", SEMILLA, " | shock: ", SHOCK_PB, " pb")
revisar(nrow(cart) == 20 && abs(sum(cart$peso) - 1) < 1e-6, "cartera.csv: 20 emisores y pesos suman 1")
M <- list()   # las 35 métricas de resultados_D5.csv
Q <- list()   # los 11 indicadores de calidad_tasas.csv
B <- list()   # números de la bitácora para el memo (no son del contrato)


# ==== [B1] CURVA: tasas válidas, plazos en años, tasas cero continuas, NSS con grilla y MCO, r = z(T) ====
anota("\n=== PARTE 1: CURVA DE TASAS ===")
lt <- leer_chico("tasas_mercado.csv")
tasas_raw <- lt$df
exige_columnas(tasas_raw, c("instrumento", "plazo", "unidad", "tasa", "convencion", "estado", "version"), "tasas_mercado.csv")
anota("tasas_mercado.csv: separador '", lt$sep, "', ", nrow(tasas_raw), " filas de datos, ", length(lt$comentarios),
      " líneas de comentario del proveedor:")
for (cm in lt$comentarios) anota("    ", cm)
anota("  (OJO: la nota del proveedor NO se usa; manda la columna 'convencion' de cada fila)")

# detectar_pct(): TRUE si la tasa viene en %. Compara cada tasa (como fracción y como %) con la mediana de sus
# 2 vecinas de plazo a cada lado y se queda con la escala más cercana; repite hasta que no cambie nada.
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

# preparar_tasas(): aplica las reglas a la tabla cruda. Cada regla tiene interruptor para medir qué pasa si se ignora.
preparar_tasas <- function(raw, r_version = TRUE, r_estado = TRUE, r_pct = TRUE, r_plazo = TRUE, r_conv = TRUE) {
  x <- data.frame(fila = seq_len(nrow(raw)),
                  instrumento = gsub("_", "-", toupper(gsub("[[:space:]]", "", raw$instrumento))),
                  plazo = a_numero(raw$plazo), unidad = normaliza_nombre(raw$unidad),
                  tasa = a_numero(raw$tasa), convencion = normaliza_nombre(raw$convencion),
                  estado = normaliza_nombre(raw$estado), version = a_numero(raw$version))
  cnt <- list(FILAS_TASAS = nrow(x))
  # Regla A1: si un instrumento aparece más de una vez, vale la versión más alta (si empatan, la primera fila).
  # Orden de las reglas: primero A1 (versión) y después A2 (estado), en el mismo orden del enunciado. Por eso, si la
  # versión más alta viene stale, el instrumento queda fuera aunque una versión antigua esté ok (la antigua ya fue
  # reemplazada por el proveedor: no se "revive"). Cada fila descartada se cuenta en una sola regla.
  x <- x[order(x$instrumento, -x$version, x$fila), ]
  antigua <- duplicated(x$instrumento)
  cnt$FILAS_VERSION_ANTIGUA <- sum(antigua)
  if (r_version) x <- x[!antigua, ]
  # Regla A2: solo cotizaciones en estado "ok" (stale, vacío u otro estado se descartan).
  no_ok <- is.na(x$estado) | x$estado != "ok"
  cnt$FILAS_STALE <- sum(no_ok)
  if (r_estado) x <- x[!no_ok, ]
  x <- x[order(x$fila), ]
  # Filas que no se pueden interpretar: se avisa (no se inventa un valor).
  malas <- is.na(x$tasa) | is.na(x$plazo) | x$plazo <= 0
  if (any(malas)) { anota("  ALERTA  filas de tasas ilegibles (se descartan): ", paste(x$fila[malas], collapse = ", ")); x <- x[!malas, ] }
  # Regla A4 (se calcula antes porque la regla A3 usa el plazo): plazo en años (días/365, meses/12, semanas/52,
  # semestres/2). "semestres" se revisa antes que "semanas" porque ambas empiezan con "se".
  x$tipo_plazo <- ifelse(grepl("^(a|y)", x$unidad), "anos",
                         ifelse(grepl("^d", x$unidad), "dias",
                                ifelse(grepl("^m", x$unidad), "meses",
                                       ifelse(grepl("^seme|^semi|^half", x$unidad), "semestres",
                                              ifelse(grepl("^(s|w)", x$unidad), "semanas", NA)))))
  # Unidad desconocida: no se inventa un plazo; la fila se descarta con aviso (el programa sigue corriendo).
  if (anyNA(x$tipo_plazo)) {
    anota("  ALERTA  unidad de plazo desconocida (fila descartada): ",
          paste0("fila ", x$fila[is.na(x$tipo_plazo)], " '", x$unidad[is.na(x$tipo_plazo)], "'", collapse = "; "))
    x <- x[!is.na(x$tipo_plazo), ]
  }
  div <- unname(c(anos = 1, dias = 365, meses = 12, semanas = 52, semestres = 2)[x$tipo_plazo])
  x$m <- if (r_plazo) x$plazo / div else x$plazo
  # Regla A3: escala. Cada tasa puede venir en fracción (v) o en % (v/100). Se elige la escala que la deja más
  # cerca (en log) de la mediana de sus vecinas de plazo. Así funciona también con tasas muy bajas (ej. 2021,
  # donde 0,05 puede ser 0,05% y no 5%). Una tasa > TOPE_PCT (0,20) siempre se lee como %.
  pct <- detectar_pct(x$tasa, x$plazo / div)
  x$en_pct <- pct
  x$y <- if (r_pct) ifelse(pct, x$tasa / 100, x$tasa) else x$tasa
  # Regla A5: convención -> tasa cero continua z.  z = y (continua), ln(1 + y) (efectiva), 2 ln(1 + y/2) (nominal semestral).
  x$tipo_conv <- ifelse(grepl("cont", x$convencion), "continua", ifelse(grepl("sem", x$convencion), "nominal_semestral",
                                                                        ifelse(grepl("efec|anual|annual", x$convencion), "efectiva_anual", NA)))
  # Convención desconocida: no se adivina; la fila se descarta con aviso (el programa sigue corriendo).
  if (anyNA(x$tipo_conv)) {
    anota("  ALERTA  convención desconocida (fila descartada): ",
          paste0("fila ", x$fila[is.na(x$tipo_conv)], " '", x$convencion[is.na(x$tipo_conv)], "'", collapse = "; "))
    keep <- !is.na(x$tipo_conv); x <- x[keep, ]; pct <- pct[keep]
  }
  x$z <- if (!r_conv) x$y else ifelse(x$tipo_conv == "continua", x$y,
                                      ifelse(x$tipo_conv == "efectiva_anual", log(1 + x$y), 2 * log(1 + x$y / 2)))
  x <- x[order(x$m, x$instrumento), ]
  list(tab = x, cnt = cnt)
}

# ---- Curva Nelson-Siegel-Svensson ----
# f1(m, tau) = (1 - e^(-m/tau)) / (m/tau). En m = 0 divide por cero: el límite es 1 (serie de Taylor 1 - x/2).
f1 <- function(m, tau) { x <- m / tau; ifelse(x < 1e-8, 1 - x / 2, (1 - exp(-x)) / x) }
nss_X <- function(m, t1, t2) cbind(1, f1(m, t1), f1(m, t1) - exp(-m / t1), f1(m, t2) - exp(-m / t2))
z_nss <- function(m, b, t1, t2) drop(nss_X(m, t1, t2) %*% b)

# ajustar_nss(): recorre la grilla (tau1 por fuera, tau2 por dentro, ambos crecientes). Para cada par, las beta
# salen por MCO (la curva es lineal en las beta). Se queda con la menor suma de cuadrados; con "<" estricto,
# si empatan queda el primero de la grilla.
ajustar_nss <- function(m, z) {
  if (length(m) < 4) stop("Hay menos de 4 tasas válidas: no se puede ajustar NSS (4 beta).")
  mejor <- list(ssr = Inf)
  for (t1 in GRILLA_TAU1) for (t2 in GRILLA_TAU2) {
    fit <- lm.fit(nss_X(m, t1, t2), z)
    if (anyNA(fit$coefficients)) next
    ssr <- sum(fit$residuals^2)
    if (ssr < mejor$ssr) mejor <- list(ssr = ssr, b = unname(fit$coefficients), t1 = t1, t2 = t2)
  }
  if (!is.finite(mejor$ssr)) stop("NSS: ningún par de la grilla dio una regresión con solución única.")
  mejor$rmse_pb <- sqrt(mejor$ssr / length(m)) * 1e4
  mejor$z <- function(mm) z_nss(mm, mejor$b, mejor$t1, mejor$t2)
  mejor
}

prep <- preparar_tasas(tasas_raw)
tas  <- prep$tab
tas  <- tas[order(tas$m, tas$instrumento), ]   # orden fijo: el resultado no depende del orden de las filas del archivo
curva <- ajustar_nss(tas$m, tas$z)

Q$FILAS_TASAS             <- prep$cnt$FILAS_TASAS             # filas de datos del archivo
Q$FILAS_VERSION_ANTIGUA   <- prep$cnt$FILAS_VERSION_ANTIGUA   # descartadas: versión antigua del mismo instrumento
Q$FILAS_STALE             <- prep$cnt$FILAS_STALE             # descartadas: estado distinto de ok
Q$TASAS_USADAS            <- nrow(tas)                        # cotizaciones usadas en la curva
Q$TASAS_EN_PORCENTAJE     <- sum(tas$en_pct)                  # usadas que venían en % (4,5 en vez de 0,045)
Q$PLAZOS_EN_DIAS          <- sum(tas$tipo_plazo == "dias")    # usadas con plazo en días
Q$PLAZOS_EN_MESES         <- sum(tas$tipo_plazo == "meses")   # usadas con plazo en meses
Q$TASAS_CONTINUAS         <- sum(tas$tipo_conv == "continua")           # usadas en capitalización continua
Q$TASAS_EFECTIVAS         <- sum(tas$tipo_conv == "efectiva_anual")     # usadas en efectiva anual
Q$TASAS_NOMINAL_SEMESTRAL <- sum(tas$tipo_conv == "nominal_semestral")  # usadas en nominal semestral

M$NSS_B0      <- curva$b[1]        # nivel de largo plazo (z cuando m -> infinito)
M$NSS_B1      <- curva$b[2]        # pendiente (z(0) = B0 + B1)
M$NSS_B2      <- curva$b[3]        # primera joroba
M$NSS_B3      <- curva$b[4]        # segunda joroba
M$NSS_TAU1    <- curva$t1          # tau1 elegido en la grilla
M$NSS_TAU2    <- curva$t2          # tau2 elegido en la grilla
M$NSS_RMSE_PB <- curva$rmse_pb     # error de ajuste en puntos base
M$R_T         <- curva$z(T_OPC)    # tasa libre de riesgo continua al plazo de la opción

anota("\nTasas usadas (antes -> después de convertir):")
tas_imp <- tas[order(tas$m), c("instrumento", "plazo", "tipo_plazo", "tasa", "en_pct", "tipo_conv", "m", "z")]
tas_imp$z_nss <- curva$z(tas_imp$m); tas_imp$error_pb <- (tas_imp$z - tas_imp$z_nss) * 1e4
LOG <- c(LOG, capture.output(print(tas_imp, row.names = FALSE, digits = 6))); print(tas_imp, row.names = FALSE, digits = 6)
anota(sprintf("NSS: B0=%.6f B1=%.6f B2=%.6f B3=%.6f tau1=%.2f tau2=%.2f RMSE=%.3f pb | r = z(%.2f) = %.6f",
              M$NSS_B0, M$NSS_B1, M$NSS_B2, M$NSS_B3, M$NSS_TAU1, M$NSS_TAU2, M$NSS_RMSE_PB, T_OPC, M$R_T))

# ---- Chequeos de la curva ----
# Conteos recalculados por otro camino: directamente desde el archivo crudo, con reglas escritas de nuevo.
crudo <- data.frame(ins = gsub("_", "-", toupper(gsub("[[:space:]]", "", tasas_raw$instrumento))),
                    ver = a_numero(tasas_raw$version), est = normaliza_nombre(tasas_raw$estado))
vmax  <- ave(crudo$ver, crudo$ins, FUN = max)
n_ant <- sum(crudo$ver < vmax) + sum(duplicated(crudo[, c("ins", "ver")]) & crudo$ver == vmax)   # versión menor o empate repetido
lin_t <- sub("^\xef\xbb\xbf", "", readLines("tasas_mercado.csv", warn = FALSE, encoding = "bytes"), useBytes = TRUE)
valida("FILAS_TASAS", Q$FILAS_TASAS == length(grep("^[[:space:]]*[^#[:space:]]", lin_t, useBytes = TRUE)) - 1,
       "FILAS_TASAS = líneas no comentadas del archivo - 1 (encabezado)")
valida("FILAS_VERSION_ANTIGUA", Q$FILAS_VERSION_ANTIGUA == n_ant, "versiones antiguas: conteo con ave(max) por instrumento")
valida("FILAS_STALE", Q$FILAS_STALE == sum(crudo$est != "ok" & !duplicated(crudo$ins[order(crudo$ins, -crudo$ver)])[order(order(crudo$ins, -crudo$ver))]),
       "stale: filas no ok entre las versiones vigentes (conteo por otro camino)")
valida("TASAS_USADAS", Q$TASAS_USADAS == Q$FILAS_TASAS - Q$FILAS_VERSION_ANTIGUA - Q$FILAS_STALE, "TASAS_USADAS = FILAS - descartadas")
valida(c("TASAS_CONTINUAS", "TASAS_EFECTIVAS", "TASAS_NOMINAL_SEMESTRAL"),
       Q$TASAS_CONTINUAS + Q$TASAS_EFECTIVAS + Q$TASAS_NOMINAL_SEMESTRAL == Q$TASAS_USADAS &&
         all(table(factor(tas$tipo_conv, c("continua", "efectiva_anual", "nominal_semestral"))) ==
               c(Q$TASAS_CONTINUAS, Q$TASAS_EFECTIVAS, Q$TASAS_NOMINAL_SEMESTRAL)),
       "convenciones: suman TASAS_USADAS y coinciden con table()")
valida(c("PLAZOS_EN_DIAS", "PLAZOS_EN_MESES"),
       all(abs(tas$m[tas$tipo_plazo == "dias"] * 365 - tas$plazo[tas$tipo_plazo == "dias"]) < 1e-9) &&
         all(abs(tas$m[tas$tipo_plazo == "meses"] * 12 - tas$plazo[tas$tipo_plazo == "meses"]) < 1e-9) &&
         all(tas$m > 0 & tas$m <= 50), "plazos: días/365 y meses/12 se devuelven al plazo original; todos entre 0 y 50 años")
valida("TASAS_EN_PORCENTAJE", all(tas$z > -0.01 & tas$z < 0.20) && all(tas$en_pct[tas$tasa > TOPE_PCT]),
       "escala: después de convertir todas las tasas cero quedan en [-1%, 20%]; toda tasa > 0,20 se contó como %")
valida(c("NSS_B0", "NSS_B1"), abs(curva$z(1e-6) - (M$NSS_B0 + M$NSS_B1)) < 1e-6 && abs(curva$z(1e4) - M$NSS_B0) < 1e-3,
       "límites de la curva: z(m->0) = B0 + B1 y z(m->inf) = B0")
valida(c("NSS_TAU1", "NSS_TAU2"), any(abs(GRILLA_TAU1 - M$NSS_TAU1) < 1e-12) && any(abs(GRILLA_TAU2 - M$NSS_TAU2) < 1e-12),
       "tau1 y tau2 pertenecen a la grilla")
# Búsqueda por otro camino: todas las sumas de cuadrados en una matriz; el mínimo (primero en orden tau1, tau2) debe ser el elegido.
SSR <- outer(GRILLA_TAU1, GRILLA_TAU2, Vectorize(function(a, b) {
  X <- nss_X(tas$m, a, b); bb <- tryCatch(solve(crossprod(X), crossprod(X, tas$z)), error = function(e) NA)
  if (anyNA(bb)) Inf else sum((tas$z - X %*% bb)^2) }))
pos <- which(t(SSR) == min(SSR))[1]   # t(): recorre tau2 dentro de tau1 (orden del enunciado)
valida(c("NSS_TAU1", "NSS_TAU2"), abs(GRILLA_TAU1[(pos - 1) %/% length(GRILLA_TAU2) + 1] - M$NSS_TAU1) < 1e-12 &&
         abs(GRILLA_TAU2[(pos - 1) %% length(GRILLA_TAU2) + 1] - M$NSS_TAU2) < 1e-12,
       "grilla recorrida por otro camino (matriz de SSR con ecuaciones normales): mismo par de tau")
valida("NSS_RMSE_PB", abs(sqrt(mean((tas$z - curva$z(tas$m))^2)) * 1e4 - M$NSS_RMSE_PB) < 1e-9,
       "RMSE recalculado con los residuos de la curva final")
zT_mano <- with(list(m = T_OPC, a = M$NSS_TAU1, b = M$NSS_TAU2),
                M$NSS_B0 + M$NSS_B1 * (1 - exp(-m / a)) / (m / a) + M$NSS_B2 * ((1 - exp(-m / a)) / (m / a) - exp(-m / a)) +
                  M$NSS_B3 * ((1 - exp(-m / b)) / (m / b) - exp(-m / b)))
valida("R_T", abs(zT_mano - M$R_T) < 1e-14 && M$R_T > -0.01 && M$R_T < 0.15, "r = z(T) con la fórmula NSS escrita a mano")
X_ <- nss_X(tas$m, curva$t1, curva$t2)
valida(c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3"), max(abs(solve(crossprod(X_), crossprod(X_, tas$z)) - curva$b)) < 1e-8,
       "beta: lm.fit y ecuaciones normales (X'X)^-1 X'z coinciden (dos caminos)")
anota(sprintf("  A mano: 5%% efectiva -> continua = %.5f (clase: 0,04879); 5%% nominal semestral -> %.5f (clase: 0,04939)",
              log(1.05), 2 * log(1.025)))


# ==== [B2] SUBYACENTE: lector del D4 (reglas 1 a 7) solo hasta la fecha de valoración; cuota SIN dividendos ====
anota("\n=== PARTE 2: SUBYACENTE (lector del D4) ===")
# Santiago: separador ; y coma decimal, fecha dd/mm/aaaa. Nueva York: separador , y punto, fecha aaaa-mm-dd.
scl <- fread("precios_SCL.csv", sep = ";", dec = ",", select = c("fecha", "ticker", "cierre", "version"),
             colClasses = list(character = c("fecha", "ticker")))
nyc <- fread("precios_NYC.csv", sep = ",", dec = ".", select = c("date", "ticker", "close", "version"),
             colClasses = list(character = c("date", "ticker")))
if (!is.numeric(scl$cierre)) scl[, cierre := a_numero(cierre)]
if (!is.numeric(nyc$close))  nyc[, close  := a_numero(close)]
pr <- rbindlist(list(
  scl[, .(fecha = a_fecha(fecha, "%d/%m/%Y"), ticker, precio = cierre, version)],
  nyc[, .(fecha = a_fecha(date,  "%Y-%m-%d"), ticker, precio = close,  version)]))
rm(scl, nyc); invisible(gc())
revisar(!anyNA(pr$fecha), "todas las fechas de precios se leyeron")
revisar(!anyNA(pr$precio), "todos los precios se leyeron como número")
pr <- pr[!is.na(fecha) & !is.na(precio)]

# Regla 1: días hábiles del fondo = fechas que aparecen en cualquiera de las dos bolsas. Solo hasta la fecha de valoración.
dias <- sort(unique(pr$fecha))
dias <- dias[dias <= FV]
revisar(max(dias) <= FV, "ningún día del fondo es posterior a la fecha de valoración")

# Para ahorrar tiempo se dejan solo los tickers que alguna vez fueron de mis emisores, y solo hasta la fecha de valoración
# (nada posterior se usa: no hay "mirar el futuro"). Las reglas 2 a 7 se aplican fila por fila, así que filtrar no las cambia.
ma <- fread("maestro_emisores.csv", colClasses = "character")
ma[, `:=`(desde = as.Date(desde), hasta = as.Date(hasta))]
revisar(all(cart$id %in% ma$id), "todos mis emisores están en el maestro")
pr <- pr[ticker %in% ma[id %in% cart$id, ticker] & fecha <= FV]

# Regla 2: si un par fecha-ticker aparece más de una vez, vale la versión más alta.
setorder(pr, ticker, fecha, -version)
pr <- unique(pr, by = c("ticker", "fecha"))
# Regla 3: ticker -> id vigente ese día (desde <= fecha <= hasta).
pr[ma, on = .(ticker, fecha >= desde, fecha <= hasta), `:=`(id = i.id, bolsa = i.bolsa)]
pr <- pr[!is.na(id) & id %in% cart$id]
revisar(!anyDuplicated(pr, by = c("id", "fecha")), "cada emisor tiene a lo más un precio por día")
revisar(all(pr$precio > 0), "precios positivos")

# Regla 4: salidas de bolsa. Las filas posteriores a ultimo_dia no cuentan.
sal <- fread("salidas_de_bolsa.csv", colClasses = "character")
sal[, `:=`(ultimo_dia = as.Date(ultimo_dia), retorno_final = a_numero(retorno_final))]
revisar(!anyNA(sal$ultimo_dia) && !anyNA(sal$retorno_final), "salidas de bolsa leídas (fecha y retorno_final)")
pr[sal, on = "id", ultimo_dia := i.ultimo_dia]
pr <- pr[is.na(ultimo_dia) | fecha <= ultimo_dia]
pr[, ultimo_dia := NULL]

# Regla 5: tipo de cambio. Día sin dato -> último valor disponible anterior (nunca uno futuro).
tc <- fread("tipo_cambio.csv", sep = ";", colClasses = "character")
setnames(tc, c("fecha", "clp_usd"))
tc[, `:=`(fecha = as.Date(fecha, "%d-%m-%Y"), clp_usd = a_numero(clp_usd))]
tc <- tc[!is.na(fecha) & !is.na(clp_usd)]
revisar(all(tc$clp_usd > 300 & tc$clp_usd < 2000), "tipo de cambio en CLP por USD (cientos)")
setkey(tc, fecha)
tc_dia <- tc[J(dias), roll = TRUE]
revisar(!anyNA(tc_dia$clp_usd), "todos los días del fondo tienen tipo de cambio")

# Eventos corporativos: al id con el ticker vigente en la fecha del evento.
ev <- fread("eventos_corporativos.csv", colClasses = list(character = c("ticker", "fecha", "tipo")))
ev[, fecha := as.Date(fecha)]
if (!is.numeric(ev$valor)) ev[, valor := a_numero(valor)]
ev[ma, on = .(ticker, fecha >= desde, fecha <= hasta), id := i.id]
ev <- ev[!is.na(id) & id %in% cart$id & fecha <= FV]

# Regla 6 (separada en dos partes): r_t = [(P_t k_t + D_t)/X_t] / [P_t'/X_t'] - 1 = parte precio + parte dividendo
#   parte precio    rp_t = (P_t k_t / X_t) / (P_t'/X_t') - 1    -> la cuota (sin dividendos): para las sigmas
#   parte dividendo d_t  = (D_t / X_t)     / (P_t'/X_t')        -> solo entra en q
setorder(pr, id, fecha)
evd <- ev[, .(k = prod(valor[tipo == "SPLIT"]), D = sum(valor[tipo == "DIVIDENDO"])), by = .(id, fecha)]
pr[evd, on = .(id, fecha), `:=`(k = i.k, D = i.D)]
pr[is.na(k), k := 1]; pr[is.na(D), D := 0]
pr[tc_dia, on = "fecha", X := i.clp_usd]
pr[bolsa == "NYC", X := 1]
pr[, base_ant := shift(precio) / shift(X)]                # valor en USD de la fila anterior
pr[rowid(id) == 1L, base_ant := NA_real_]                 # la primera fila de cada emisor no tiene anterior
pr[, ret_p := (precio * k / X) / base_ant - 1]
pr[, ret_d := (D / X) / base_ant]
pr[, ret_tot := ((precio * k + D) / X) / base_ant - 1]   # fórmula del D4 (para el chequeo de dos caminos)
revisar(max(abs(pr$ret_tot - pr$ret_p - pr$ret_d), na.rm = TRUE) < 1e-12, "retorno total del D4 = parte precio + parte dividendo")

# Regla 4 (retorno final): el emisor que sale entrega su retorno_final el primer día hábil del fondo después de ultimo_dia.
# Ese retorno es de precio (no es dividendo). Si ese día cae después de la fecha de valoración, no se usa (NA).
sal <- sal[id %in% cart$id]
sal[, dia_final := dias[findInterval(ultimo_dia, dias) + 1]]
rets <- rbind(pr[!is.na(ret_p), .(fecha, id, ret_p, ret_d)],
              sal[!is.na(dia_final), .(fecha = dia_final, id, ret_p = retorno_final, ret_d = 0)])

# Regla 7: cartera con pesos fijos. Emisor sin retorno ese día aporta 0. Día sin ningún retorno: 0.
rets[cart, on = "id", w := i.peso]
port <- rets[, .(rp = sum(w * ret_p), rd = sum(w * ret_d)), by = fecha]
base <- data.table(fecha = dias)
base[port, on = "fecha", `:=`(rp = i.rp, rd = i.rd)]
base[is.na(rp), `:=`(rp = 0, rd = 0)]
serie <- base[fecha >= INICIO & fecha <= FV]
r_cuota <- serie$rp          # retornos de precio de la cartera (la cuota)
d_div   <- serie$rd          # parte del retorno que viene de dividendos
n <- length(r_cuota)

anota("Muestra: ", format(min(serie$fecha)), " a ", format(max(serie$fecha)), " (", n, " días)")
revisar(max(serie$fecha) <= FV, "el último día usado no es posterior a la fecha de valoración")
revisar(n > VENTANA && n >= DIAS_Q, "hay más días que la ventana y que los 252 días de q")
valida("N_DIAS_HIST", n == sum(dias >= INICIO & dias <= FV) && max(serie$fecha) <= FV && min(serie$fecha) >= INICIO,
       "n = días del fondo entre inicio y la fecha de valoración (contados por otro camino)")
revisar(!anyNA(r_cuota) && all(is.finite(r_cuota)), "la cuota tiene retorno todos los días y es finito")
anota(sprintf("Retorno diario de la cuota: media %.6f, desv. %.6f, mín %.4f, máx %.4f",
              mean(r_cuota), sd(r_cuota), min(r_cuota), max(r_cuota)))

# ---- [B2] (continuación) q, sigma histórica, EWMA y GARCH del horizonte ----
M$N_DIAS_HIST  <- n                                                     # días de la muestra (inicio a fecha de valoración)
M$Q_DIVIDENDOS <- log(1 + sum(tail(d_div, DIAS_Q)))                     # q = ln(1 + suma d_t de los últimos 252 días)
M$SIGMA_HIST   <- sd(tail(r_cuota, VENTANA)) * sqrt(DIAS_ANIO)          # desv. estándar de los últimos 'ventana' x raíz(252)

# RiskMetrics del D4: s2[v+1] = var(r[1:v]); s2[t] = lambda s2[t-1] + (1-lambda) r[t-1]^2; s2[n+1] = día siguiente.
s2 <- rep(NA_real_, n + 1); s2[VENTANA + 1] <- var(r_cuota[1:VENTANA])
for (t in (VENTANA + 2):(n + 1)) s2[t] <- LAMBDA * s2[t - 1] + (1 - LAMBDA) * r_cuota[t - 1]^2
M$SIGMA_EWMA <- sqrt(s2[n + 1] * DIAS_ANIO)                             # EWMA del día siguiente, anualizada

# GARCH(1,1) del D4: mismo arranque; omega = (1-a-b) * varianza inicial (varianza de largo plazo VL = esa varianza).
g2 <- rep(NA_real_, n + 1); g2[VENTANA + 1] <- var(r_cuota[1:VENTANA])
omega <- (1 - GA - GB) * g2[VENTANA + 1]
for (t in (VENTANA + 2):(n + 1)) g2[t] <- omega + GA * r_cuota[t - 1]^2 + GB * g2[t - 1]
VL <- omega / (1 - GA - GB)
# Pronóstico de la varianza diaria h días adelante (h = 1 es el día siguiente): VL + (a+b)^(h-1) (g2[n+1] - VL)
pron <- VL + (GA + GB)^(0:(HORIZONTE - 1)) * (g2[n + 1] - VL)
M$SIGMA_GARCH_T <- sqrt(mean(pron) * DIAS_ANIO)                         # sigma del horizonte (la de la valoración)

# ---- Chequeos (dos caminos) ----
x_rm <- stats::filter((1 - LAMBDA) * r_cuota[(VENTANA + 1):n]^2, LAMBDA, method = "recursive", init = s2[VENTANA + 1])
valida("SIGMA_EWMA", max(abs(s2[(VENTANA + 2):(n + 1)] - x_rm)) < 1e-14 && abs(sqrt(x_rm[length(x_rm)] * DIAS_ANIO) - M$SIGMA_EWMA) < 1e-14,
       "RiskMetrics: loop y stats::filter coinciden")
x_g <- stats::filter(omega + GA * r_cuota[(VENTANA + 1):n]^2, GB, method = "recursive", init = g2[VENTANA + 1])
valida("SIGMA_GARCH_T", max(abs(g2[(VENTANA + 2):(n + 1)] - x_g)) < 1e-14, "GARCH: loop y stats::filter coinciden")
pron2 <- numeric(HORIZONTE); pron2[1] <- g2[n + 1]
if (HORIZONTE > 1) for (h in 2:HORIZONTE) pron2[h] <- omega + (GA + GB) * pron2[h - 1]   # E[s2(t+1)] = omega + (a+b) E[s2(t)]
valida("SIGMA_GARCH_T", max(abs(pron - pron2)) < 1e-15 && abs(sqrt(mean(pron2) * DIAS_ANIO) - M$SIGMA_GARCH_T) < 1e-14,
       "pronóstico GARCH: fórmula cerrada y recursión coinciden")
valida("SIGMA_HIST", abs(M$SIGMA_HIST - sqrt(sum((tail(r_cuota, VENTANA) - mean(tail(r_cuota, VENTANA)))^2) / (VENTANA - 1)) * sqrt(DIAS_ANIO)) < 1e-14,
       "sigma histórica: sd() y fórmula a mano coinciden")
# q por otro camino: parte dividendo = retorno total de la cartera (fórmula del D4) - retorno de la cuota.
rets[, ret_tot := ret_p + ret_d]
tot <- rets[, .(rt = sum(w * ifelse(is.na(ret_tot), 0, ret_tot))), by = fecha]
bt <- data.table(fecha = serie$fecha); bt[tot, on = "fecha", rt := i.rt]; bt[is.na(rt), rt := 0]
q_otro <- log(1 + sum(tail(bt$rt - r_cuota, DIAS_Q)))
valida("Q_DIVIDENDOS", abs(q_otro - M$Q_DIVIDENDOS) < 1e-12 && M$Q_DIVIDENDOS >= 0 && M$Q_DIVIDENDOS < 0.15,
       "q: suma de d_t = (retorno total - retorno de la cuota); en fracción y rango razonable")
valida(c("SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T"), all(c(M$SIGMA_HIST, M$SIGMA_EWMA, M$SIGMA_GARCH_T) > 0.01 & c(M$SIGMA_HIST, M$SIGMA_EWMA, M$SIGMA_GARCH_T) < 1),
       "las tres sigmas anuales en fracción")
anota(sprintf("n=%d | q=%.6f | sigma hist=%.6f | EWMA=%.6f | GARCH horizonte=%.6f (VL anual %.4f, día siguiente anual %.4f)",
              n, M$Q_DIVIDENDOS, M$SIGMA_HIST, M$SIGMA_EWMA, M$SIGMA_GARCH_T, sqrt(VL * DIAS_ANIO), sqrt(g2[n + 1] * DIAS_ANIO)))
anota("Días con dividendo de mi cartera en los últimos 252: ", sum(tail(d_div, DIAS_Q) > 0),
      " | suma d_t: ", round(sum(tail(d_div, DIAS_Q)), 6))
anota("Un día con dividendo y uno con split de mi cartera (para revisar a mano en Excel):")
cols <- c("id", "fecha", "bolsa", "precio", "k", "D", "X", "base_ant", "ret_p", "ret_d")
for (cond in list(quote(D > 0 & bolsa == "SCL"), quote(k != 1))) {
  ii <- which(pr[, eval(cond)])
  ii <- ii[pr$fecha[ii] >= INICIO]
  if (length(ii)) { ii <- ii[length(ii)]; o <- capture.output(print(pr[(ii - 1):ii, ..cols])); LOG <- c(LOG, o); cat(o, sep = "\n") }
}


# ==== [B3] OPCIONES: Black-Scholes con q, paridad, griegas, binomial CRR, Monte Carlo antitético, collar ====
anota("\n=== PARTE 3: OPCIONES ===")
r <- M$R_T; q <- M$Q_DIVIDENDOS; sig <- M$SIGMA_GARCH_T
bs <- function(S, K, r, q, sig, T, tipo = "put") {
  d1 <- (log(S / K) + (r - q + sig^2 / 2) * T) / (sig * sqrt(T)); d2 <- d1 - sig * sqrt(T)
  if (tipo == "put") K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1)
  else               S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2)
}
d1 <- (log(S0 / K) + (r - q + sig^2 / 2) * T_OPC) / (sig * sqrt(T_OPC)); d2 <- d1 - sig * sqrt(T_OPC)
M$BS_PUT  <- bs(S0, K, r, q, sig, T_OPC, "put")                                 # Black-Scholes-Merton con q
M$BS_CALL <- bs(S0, K, r, q, sig, T_OPC, "call")
M$PARIDAD <- M$BS_CALL - M$BS_PUT - (S0 * exp(-q * T_OPC) - K * exp(-r * T_OPC))  # debe ser ~0

# Binomial CRR europeo (inducción hacia atrás)
binomial_put <- function(S, K, r, q, sig, T, N) {
  dt <- T / N; u <- exp(sig * sqrt(dt)); d <- 1 / u; p <- (exp((r - q) * dt) - d) / (u - d); desc <- exp(-r * dt)
  v <- pmax(K - S * u^(0:N) * d^(N:0), 0)                    # pagos al vencimiento (j subidas)
  for (i in N:1) v <- desc * (p * v[2:(i + 1)] + (1 - p) * v[1:i])
  v
}
M$BIN_PUT <- binomial_put(S0, K, r, q, sig, T_OPC, N_BIN)                       # binomial CRR de N pasos

# Monte Carlo con variables antitéticas: n_mc/2 normales con la semilla; cada par promedia +Z y -Z.
RNGkind("Mersenne-Twister", "Inversion", "Rejection"); set.seed(SEMILLA)
Z <- rnorm(N_MC %/% 2)
ST_mas <- S0 * exp((r - q - sig^2 / 2) * T_OPC + sig * sqrt(T_OPC) * Z)
ST_men <- S0 * exp((r - q - sig^2 / 2) * T_OPC - sig * sqrt(T_OPC) * Z)
par_prom <- (pmax(K - ST_mas, 0) + pmax(K - ST_men, 0)) / 2
M$MC_PUT <- exp(-r * T_OPC) * mean(par_prom)                                    # Monte Carlo antitético
M$MC_SE  <- exp(-r * T_OPC) * sd(par_prom) / sqrt(N_MC %/% 2)                   # error estándar

M$PUT_DELTA      <- -exp(-q * T_OPC) * pnorm(-d1)                                      # delta de la put
M$PUT_GAMMA      <- exp(-q * T_OPC) * dnorm(d1) / (S0 * sig * sqrt(T_OPC))              # gamma
M$PUT_VEGA       <- S0 * exp(-q * T_OPC) * dnorm(d1) * sqrt(T_OPC) / 100               # vega por 1 punto porcentual de sigma
M$PROB_EJERCICIO <- pnorm(-d2)                                                         # prob. neutral al riesgo de ejercer
M$BS_PUT_SIGMA_HIST <- bs(S0, K, r, q, M$SIGMA_HIST, T_OPC, "put")                     # put con sigma histórica
M$BS_PUT_SIGMA_EWMA <- bs(S0, K, r, q, M$SIGMA_EWMA, T_OPC, "put")                     # put con sigma EWMA
M$PERDIDA_MAX_CUBIERTA <- (S0 - K + M$BS_PUT * exp(r * T_OPC)) / S0                    # deducible + prima financiada

# Collar de costo cero: Kc > S0 tal que call(Kc) = put. La call baja con K, así que hay una sola raíz.
f_collar <- function(Kc) bs(S0, Kc, r, q, sig, T_OPC, "call") - M$BS_PUT
if (f_collar(S0) <= 0) {
  # Caso raro (q mucho mayor que r): no hay Kc > S0. Se avisa y se reporta el Kc < S0 que iguala los precios.
  anota("  ALERTA  la call en S0 vale menos que la put: no existe collar de costo cero con Kc > S0")
  M$COLLAR_K_CALL <- uniroot(f_collar, c(S0 * 0.5, S0), extendInt = "downX", tol = 1e-12)$root
} else {
  M$COLLAR_K_CALL <- uniroot(f_collar, c(S0, S0 * 1.5), extendInt = "downX", tol = 1e-12)$root  # strike de la call vendida
}

anota(sprintf("r=%.6f q=%.6f sigma=%.6f | BS put=%.6f call=%.6f paridad=%.2e | binomial=%.6f | MC=%.6f (SE %.6f)",
              r, q, sig, M$BS_PUT, M$BS_CALL, M$PARIDAD, M$BIN_PUT, M$MC_PUT, M$MC_SE))
anota(sprintf("delta=%.6f gamma=%.6f vega=%.6f prob=%.6f | put sigma hist=%.6f EWMA=%.6f | pérdida máx=%.6f | collar Kc=%.6f",
              M$PUT_DELTA, M$PUT_GAMMA, M$PUT_VEGA, M$PROB_EJERCICIO, M$BS_PUT_SIGMA_HIST, M$BS_PUT_SIGMA_EWMA,
              M$PERDIDA_MAX_CUBIERTA, M$COLLAR_K_CALL))
# ---- Chequeos de opciones (relaciones, cotas, métodos distintos, casos límite) ----
# Precio por otro camino: integral numérica del pago contra la densidad lognormal neutral al riesgo.
put_int <- function(sg) { mu <- log(S0) + (r - q - sg^2 / 2) * T_OPC; s <- sg * sqrt(T_OPC)
exp(-r * T_OPC) * integrate(function(x) (K - x) * dlnorm(x, mu, s), 0, K, rel.tol = 1e-12)$value }
call_int <- function(sg) { mu <- log(S0) + (r - q - sg^2 / 2) * T_OPC; s <- sg * sqrt(T_OPC)
exp(-r * T_OPC) * integrate(function(x) (x - K) * dlnorm(x, mu, s), K, Inf, rel.tol = 1e-12)$value }
valida("BS_PUT", abs(put_int(sig) - M$BS_PUT) < 1e-7, "put BS = integral numérica del pago (densidad lognormal)")
valida("BS_CALL", abs(call_int(sig) - M$BS_CALL) < 1e-7, "call BS = integral numérica del pago")
valida("PARIDAD", abs(M$PARIDAD) < 1e-8, "paridad put-call con dividendos")
valida("BIN_PUT", abs(M$BIN_PUT - M$BS_PUT) < 0.02, "binomial cerca de Black-Scholes")
valida(c("MC_PUT", "MC_SE"), abs(M$MC_PUT - M$BS_PUT) < 4 * M$MC_SE && M$MC_SE > 0, "Monte Carlo a menos de 4 errores estándar de BS")
# Monte Carlo por otro camino: reconstruir con la misma semilla en un loop por bloques (no vectorizado de una vez).
set.seed(SEMILLA); acum <- 0; acum2 <- 0; nb <- N_MC %/% 2; bloque <- 10000; hechos <- 0
while (hechos < nb) { k <- min(bloque, nb - hechos); zz <- rnorm(k)
pp_ <- (pmax(K - S0 * exp((r - q - sig^2 / 2) * T_OPC + sig * sqrt(T_OPC) * zz), 0) +
          pmax(K - S0 * exp((r - q - sig^2 / 2) * T_OPC - sig * sqrt(T_OPC) * zz), 0)) / 2
acum <- acum + sum(pp_); acum2 <- acum2 + sum(pp_^2); hechos <- hechos + k }
mc2 <- exp(-r * T_OPC) * acum / nb; se2 <- exp(-r * T_OPC) * sqrt((acum2 - nb * (acum / nb)^2) / (nb - 1)) / sqrt(nb)
valida(c("MC_PUT", "MC_SE"), abs(mc2 - M$MC_PUT) < 1e-10 && abs(se2 - M$MC_SE) < 1e-10,
       "Monte Carlo: vectorizado = loop por bloques con sumas acumuladas (misma semilla)")
dtb <- T_OPC / N_BIN; ub <- exp(sig * sqrt(dtb)); pb_ <- (exp((r - q) * dtb) - 1 / ub) / (ub - 1 / ub)
valida("BIN_PUT", abs(exp(-r * T_OPC) * sum(dbinom(0:N_BIN, N_BIN, pb_) * pmax(K - S0 * ub^(2 * (0:N_BIN) - N_BIN), 0)) - M$BIN_PUT) < 1e-10,
       "binomial: árbol hacia atrás = suma con dbinom (dos caminos)")
eps <- 1e-4
valida("PUT_DELTA", abs((bs(S0 + eps, K, r, q, sig, T_OPC) - bs(S0 - eps, K, r, q, sig, T_OPC)) / (2 * eps) - M$PUT_DELTA) < 1e-6, "delta = derivada numérica")
valida("PUT_GAMMA", abs((bs(S0 + 1e-2, K, r, q, sig, T_OPC) - 2 * M$BS_PUT + bs(S0 - 1e-2, K, r, q, sig, T_OPC)) / 1e-4 - M$PUT_GAMMA) < 1e-5, "gamma = segunda derivada numérica")
valida("PUT_VEGA", abs((bs(S0, K, r, q, sig + eps, T_OPC) - bs(S0, K, r, q, sig - eps, T_OPC)) / (2 * eps) / 100 - M$PUT_VEGA) < 1e-6, "vega = derivada numérica / 100")
valida("BS_PUT", M$BS_PUT >= max(K * exp(-r * T_OPC) - S0 * exp(-q * T_OPC), 0) && M$BS_PUT <= K * exp(-r * T_OPC), "cotas de la put")
valida("BS_PUT", abs(bs(S0, K, r, q, 1e-6, T_OPC) - max(K * exp(-r * T_OPC) - S0 * exp(-q * T_OPC), 0)) < 1e-8, "caso límite sigma -> 0")
valida(c("BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA"), identical(order(c(M$SIGMA_HIST, M$SIGMA_EWMA, sig)), order(c(M$BS_PUT_SIGMA_HIST, M$BS_PUT_SIGMA_EWMA, M$BS_PUT))), "la put sube con sigma")
valida("COLLAR_K_CALL", isTRUE(M$COLLAR_K_CALL > S0) && abs(bs(S0, M$COLLAR_K_CALL, r, q, sig, T_OPC, "call") - M$BS_PUT) < 1e-8, "collar: Kc > S0 y call(Kc) = put")
valida(c("BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA"), abs(put_int(M$SIGMA_HIST) - M$BS_PUT_SIGMA_HIST) < 1e-7 &&
         abs(put_int(M$SIGMA_EWMA) - M$BS_PUT_SIGMA_EWMA) < 1e-7, "puts con sigma histórica y EWMA = integral numérica")
# Prob. de ejercicio por otro camino: P(S_T < K) con la lognormal de R (plnorm) y con la fracción de simulaciones.
valida("PROB_EJERCICIO", abs(plnorm(K, log(S0) + (r - q - sig^2 / 2) * T_OPC, sig * sqrt(T_OPC)) - M$PROB_EJERCICIO) < 1e-12 &&
         abs(mean(c(ST_mas, ST_men) < K) - M$PROB_EJERCICIO) < 0.01, "prob. de ejercicio = plnorm(K) y = fracción de escenarios MC con S_T < K")
# Pérdida máxima por otro camino: cartera + put (prima financiada) en una grilla de precios finales; la peor pérdida.
ST_g <- seq(0.01, 2 * S0, length.out = 20001)
perd <- (S0 - (ST_g + pmax(K - ST_g, 0) - M$BS_PUT * exp(r * T_OPC))) / S0
valida("PERDIDA_MAX_CUBIERTA", abs(max(perd) - M$PERDIDA_MAX_CUBIERTA) < 1e-12, "pérdida máxima = peor caso de cartera + put en una grilla de S_T")


# ==== [B4] BONOS: flujos de los bonos vigentes, valor con la curva, duración, convexidad, DV01 y shock ====
anota("\n=== PARTE 4: BONOS ===")
lb <- leer_chico("bonos_fondo.csv"); bon <- lb$df
exige_columnas(bon, c("bono", "nominal_usd_mm", "cupon_anual_pct", "frecuencia", "vencimiento"), "bonos_fondo.csv")
bon$bono    <- make.unique(trimws(bon$bono))              # nombres repetidos no se mezclan (BF01, BF01.1)
bon$nominal <- a_numero(bon$nominal_usd_mm)
# Cupón: el nombre de la columna dice "pct" (4,25 = 4,25%), así que se divide por 100. Excepción: si TODOS los cupones
# distintos de 0 son <= 0,20, el archivo viene en fracción (0,0425), porque una cartera entera con cupones bajo 0,2%
# no es creíble; en ese caso no se divide. Si vienen mezclados, se avisa (no se adivina fila por fila).
cup_raw <- a_numero(bon$cupon_anual_pct)
cup_pos <- cup_raw[!is.na(cup_raw) & cup_raw > 0]
cupon_en_fraccion <- length(cup_pos) > 0 && all(cup_pos <= TOPE_PCT)
if (cupon_en_fraccion) anota("  ALERTA  cupon_anual_pct viene en fracción (todos <= 0,20): no se divide por 100")
if (!cupon_en_fraccion && any(cup_pos <= TOPE_PCT) && any(cup_pos > 1))
  anota("  ALERTA  cupon_anual_pct parece mezclar % y fracción en: ", paste(bon$bono[!is.na(cup_raw) & cup_raw > 0 & cup_raw <= TOPE_PCT], collapse = ", "),
        " (se leen como %; revisar)")
bon$cupon <- if (cupon_en_fraccion) cup_raw else cup_raw / 100
# Frecuencia: número de pagos por año. Acepta texto (anual, semestral, trimestral, mensual; cero cupón = 0).
frec_txt <- normaliza_nombre(bon$frecuencia)
bon$freq <- suppressWarnings(as.integer(a_numero(bon$frecuencia)))
bon$freq[is.na(bon$freq) & grepl("^(anual|annual|year|1x)", frec_txt)]            <- 1L
bon$freq[is.na(bon$freq) & grepl("^(semest|semian|semi|half)", frec_txt)]         <- 2L
bon$freq[is.na(bon$freq) & grepl("^(trimest|quarter)", frec_txt)]                 <- 4L
bon$freq[is.na(bon$freq) & grepl("^(mensual|month)", frec_txt)]                   <- 12L
bon$freq[is.na(bon$freq) & grepl("^(cero|zero|bullet|0)", frec_txt)]              <- 0L
bon$venc <- leer_fecha(bon$vencimiento)
# Un bono con vencimiento legible y ya vencido se cuenta como vencido aunque otro campo venga malo (igual se excluye).
# Un bono vigente con algún campo ilegible o una frecuencia imposible se excluye con aviso (no se inventa un flujo).
legible <- !is.na(bon$nominal) & !is.na(bon$cupon) & !is.na(bon$freq) & !is.na(bon$venc) &
  (bon$freq == 0 | (bon$freq > 0 & 12 %% pmax(bon$freq, 1) == 0))
vencido <- !is.na(bon$venc) & bon$venc <= FV                # Regla D: vigente = vence DESPUÉS de la fecha de valoración
vig     <- legible & !vencido
malo    <- !legible & !vencido
if (any(malo)) anota("  ALERTA  bonos con datos ilegibles o frecuencia imposible (excluidos): ", paste(bon$bono[malo], collapse = ", "))
revisar(all(bon$cupon[legible] >= 0 & bon$cupon[legible] < 0.25), "cupones en rango 0%-25% anual")
Q$BONOS_VENCIDOS   <- sum(vencido)                         # bonos ya vencidos a la fecha de valoración (se excluyen)
M$N_BONOS_VIGENTES <- sum(vig)                             # bonos vigentes
anota("Bonos vencidos (excluidos): ", if (any(vencido)) paste(bon$bono[vencido], format(bon$venc[vencido]), collapse = "; ") else "ninguno")

# suma_meses(): resta/suma meses; si el día no existe en el mes (31 de febrero) se usa el último día del mes.
suma_meses <- function(d, k) {
  lt <- as.POSIXlt(d); mo <- lt$year * 12 + lt$mon + k
  y <- mo %/% 12 + 1900; mm <- mo %% 12 + 1
  primero <- as.Date(sprintf("%04d-%02d-01", y, mm))
  sig <- as.Date(sprintf("%04d-%02d-01", y + (mm == 12), ifelse(mm == 12, 1, mm + 1)))
  primero + pmin(lt$mday, as.integer(sig - primero)) - 1
}
# flujos_bono(): fechas de cupón hacia atrás desde el vencimiento cada 12/frecuencia meses, solo las > fecha de valoración.
# Frecuencia 0 = bono cero cupón: un solo pago (el nominal) al vencimiento.
flujos_bono <- function(b, fv) {
  if (b$freq == 0) return(data.frame(bono = b$bono, fecha = b$venc, cf = b$nominal, t = as.numeric(b$venc - fv) / DIAS_BONO))
  paso <- 12 / b$freq; fechas <- as.Date(character(0)); k <- 0
  repeat { f <- suma_meses(b$venc, -k * paso); if (f <= fv) break; fechas <- c(f, fechas); k <- k + 1 }
  cf <- rep(b$nominal * b$cupon / b$freq, length(fechas))
  cf[length(cf)] <- cf[length(cf)] + b$nominal               # al vencimiento se paga además el nominal
  data.frame(bono = b$bono, fecha = fechas, cf = cf, t = as.numeric(fechas - fv) / DIAS_BONO)
}
flujos <- do.call(rbind, c(list(data.frame(bono = character(0), fecha = as.Date(character(0)), cf = numeric(0), t = numeric(0))),
                           lapply(which(vig), function(i) flujos_bono(bon[i, ], FV))))
if (!nrow(flujos)) anota("  ALERTA  no hay bonos vigentes: valor, duración, convexidad y DV01 quedan NA")
flujos <- flujos[order(flujos$bono, flujos$fecha), ]   # orden fijo (no depende del orden del archivo)
valor_bonos <- function(zfun, h = 0) if (!nrow(flujos)) NA_real_ else sum(flujos$cf * exp(-(zfun(flujos$t) + h) * flujos$t))

V0 <- valor_bonos(curva$z); Vmas <- valor_bonos(curva$z, H_DURACION); Vmen <- valor_bonos(curva$z, -H_DURACION)
dy <- SHOCK_PB / 1e4
M$VALOR_BONOS           <- V0                                               # millones de USD
M$DURACION_MOD          <- (Vmen - Vmas) / (2 * V0 * H_DURACION)            # duración modificada efectiva
M$CONVEXIDAD            <- (Vmas + Vmen - 2 * V0) / (V0 * H_DURACION^2)     # convexidad efectiva
M$DV01                  <- (Vmen - Vmas) / 2                                # millones de USD por 1 pb
M$CAMBIO_SHOCK_REAL     <- valor_bonos(curva$z, dy) / V0 - 1                # revalorizando con la curva + shock
M$CAMBIO_SHOCK_DURACION <- -M$DURACION_MOD * dy                             # aproximación con duración
M$CAMBIO_SHOCK_DUR_CONV <- -M$DURACION_MOD * dy + 0.5 * M$CONVEXIDAD * dy^2 # duración + convexidad

anota(sprintf("Valor: %.6f MM USD | D: %.6f | C: %.6f | DV01: %.6f MM USD | shock +%g pb: real %.6f, D %.6f, D+C %.6f",
              M$VALOR_BONOS, M$DURACION_MOD, M$CONVEXIDAD, M$DV01, SHOCK_PB, M$CAMBIO_SHOCK_REAL,
              M$CAMBIO_SHOCK_DURACION, M$CAMBIO_SHOCK_DUR_CONV))
# ---- Chequeos de los bonos (dos caminos: diferencias finitas vs fórmula analítica con la curva continua) ----
pv <- flujos$cf * exp(-curva$z(flujos$t) * flujos$t)
valida("DURACION_MOD", abs(M$DURACION_MOD - sum(flujos$t * pv) / V0) < 1e-4, "duración: diferencias finitas = sum(t*VP)/V (fórmula analítica)")
valida("CONVEXIDAD", abs(M$CONVEXIDAD - sum(flujos$t^2 * pv) / V0) / M$CONVEXIDAD < 1e-4, "convexidad: diferencias finitas = sum(t^2*VP)/V")
valida("DV01", abs(M$DV01 - M$DURACION_MOD * V0 * 1e-4) / M$DV01 < 0.01, "DV01 = D x V x 0,0001")
valida(c("CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV"), M$CAMBIO_SHOCK_DURACION <= M$CAMBIO_SHOCK_REAL && M$CAMBIO_SHOCK_REAL <= M$CAMBIO_SHOCK_DUR_CONV + 1e-4,
       "con alza de tasas: la duración sola exagera la caída; la convexidad corrige")
t_max <- tapply(flujos$t, flujos$bono, max)
valida(c("N_BONOS_VIGENTES", "BONOS_VENCIDOS", "VALOR_BONOS"), all(flujos$t > 0) && all(abs(t_max - as.numeric(bon$venc[match(names(t_max), bon$bono)] - FV) / DIAS_BONO) < 1e-12),
       "todos los flujos son futuros y el último cae justo en el vencimiento")
if (nrow(flujos)) {
  anota("Flujos del primer bono vigente (para revisar a mano en Excel: VP = CF * exp(-z(t) * t)):")
  f1b <- flujos[flujos$bono == flujos$bono[1], ]; f1b$z <- curva$z(f1b$t); f1b$vp <- f1b$cf * exp(-f1b$z * f1b$t)
  LOG <- c(LOG, capture.output(print(f1b, row.names = FALSE, digits = 8))); print(f1b, row.names = FALSE, digits = 8)
}
val_bono <- tapply(pv, flujos$bono, sum)
valida(c("N_BONOS_VIGENTES", "BONOS_VENCIDOS"), M$N_BONOS_VIGENTES + Q$BONOS_VENCIDOS + sum(malo) == nrow(bon) &&
         M$N_BONOS_VIGENTES == length(unique(flujos$bono)) && all(bon$venc[bon$bono %in% flujos$bono] > FV),
       "vigentes + vencidos (+ ilegibles, si hay) = filas de bonos_fondo.csv; los vigentes vencen después de la fecha de valoración")
# Valor por otro camino: loop bono por bono y flujo por flujo (sin vectorizar) usando la fórmula NSS escrita a mano.
z_mano <- function(m) M$NSS_B0 + M$NSS_B1 * (1 - exp(-m / M$NSS_TAU1)) / (m / M$NSS_TAU1) +
  M$NSS_B2 * ((1 - exp(-m / M$NSS_TAU1)) / (m / M$NSS_TAU1) - exp(-m / M$NSS_TAU1)) +
  M$NSS_B3 * ((1 - exp(-m / M$NSS_TAU2)) / (m / M$NSS_TAU2) - exp(-m / M$NSS_TAU2))
V_loop <- function(h) { tot <- 0
for (i in which(vig)) { ff <- flujos_bono(bon[i, ], FV)
for (j in seq_len(nrow(ff))) tot <- tot + ff$cf[j] * exp(-(z_mano(ff$t[j]) + h) * ff$t[j]) }
tot }
valida("VALOR_BONOS", abs(V_loop(0) - M$VALOR_BONOS) < 1e-10 && abs(sum(val_bono) - M$VALOR_BONOS) < 1e-10,
       "valor: loop bono a bono con NSS a mano = vectorizado = suma por bono")
valida("CAMBIO_SHOCK_REAL", abs(V_loop(dy) / V_loop(0) - 1 - M$CAMBIO_SHOCK_REAL) < 1e-12, "shock real: recalculado con el loop bono a bono")
valida(c("CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV"),
       abs(M$CAMBIO_SHOCK_DURACION + (V_loop(-H_DURACION) - V_loop(H_DURACION)) / (2 * V_loop(0) * H_DURACION) * dy) < 1e-10 &&
         abs(M$CAMBIO_SHOCK_DUR_CONV - M$CAMBIO_SHOCK_REAL) < abs(M$CAMBIO_SHOCK_DURACION - M$CAMBIO_SHOCK_REAL),
       "aproximaciones: -D*dy con D del loop; con convexidad queda más cerca del cambio real")
anota("Valor por bono (MM USD): ", paste(names(val_bono), round(val_bono, 4), collapse = " | "))
# Duración por bono (años) = sum(t * VP) / sum(VP) de cada bono; con tasas continuas es también su duración modificada.
# Sirve para el memo: muestra qué bonos aportan más riesgo de tasas (para decidir si acortar la duración).
dur_bono  <- tapply(flujos$t * pv, flujos$bono, sum) / val_bono
peso_bono <- val_bono / sum(val_bono)
anota("Duración por bono (años): ", paste(names(dur_bono), round(dur_bono, 4), collapse = " | "))
anota("Peso de cada bono en el valor: ", paste(names(peso_bono), sprintf("%.4f", peso_bono), collapse = " | "))
if (nrow(flujos)) valida("DURACION_MOD", abs(sum(peso_bono * dur_bono) - M$DURACION_MOD) < 1e-4,
                         "duración de la cartera = promedio de las duraciones por bono ponderado por valor (clase 5)")


# ==== [B5] ESCRIBIR resultados_D5.csv y calidad_tasas.csv (punto decimal, fracciones) ====
ORDEN_M <- c("NSS_B0", "NSS_B1", "NSS_B2", "NSS_B3", "NSS_TAU1", "NSS_TAU2", "NSS_RMSE_PB", "R_T",
             "N_DIAS_HIST", "Q_DIVIDENDOS", "SIGMA_HIST", "SIGMA_EWMA", "SIGMA_GARCH_T",
             "BS_PUT", "BS_CALL", "PARIDAD", "BIN_PUT", "MC_PUT", "MC_SE", "PUT_DELTA", "PUT_GAMMA", "PUT_VEGA", "PROB_EJERCICIO",
             "BS_PUT_SIGMA_HIST", "BS_PUT_SIGMA_EWMA", "PERDIDA_MAX_CUBIERTA", "COLLAR_K_CALL",
             "N_BONOS_VIGENTES", "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "DV01",
             "CAMBIO_SHOCK_REAL", "CAMBIO_SHOCK_DURACION", "CAMBIO_SHOCK_DUR_CONV")
ORDEN_Q <- c("FILAS_TASAS", "FILAS_VERSION_ANTIGUA", "FILAS_STALE", "TASAS_USADAS", "TASAS_EN_PORCENTAJE",
             "PLAZOS_EN_DIAS", "PLAZOS_EN_MESES", "TASAS_CONTINUAS", "TASAS_EFECTIVAS", "TASAS_NOMINAL_SEMESTRAL", "BONOS_VENCIDOS")
resultados <- data.frame(metrica = ORDEN_M, valor = sapply(ORDEN_M, function(k) as.numeric(M[[k]])), row.names = NULL)
calidad    <- data.frame(indicador = ORDEN_Q, valor = sapply(ORDEN_Q, function(k) as.numeric(Q[[k]])), row.names = NULL)
write.csv(resultados, "resultados_D5.csv", row.names = FALSE, quote = FALSE, fileEncoding = "UTF-8")
write.csv(calidad,    "calidad_tasas.csv", row.names = FALSE, quote = FALSE, fileEncoding = "UTF-8")
# Se vuelven a leer los archivos escritos (como lo hará el profe) y se comparan con lo calculado.
rel <- read.csv("resultados_D5.csv"); cal <- read.csv("calidad_tasas.csv")
revisar(identical(names(rel), c("metrica", "valor")) && identical(rel$metrica, ORDEN_M) && is.numeric(rel$valor) &&
          !anyNA(rel$valor) && max(abs(rel$valor - resultados$valor) / pmax(1, abs(resultados$valor))) < 1e-13,
        "resultados_D5.csv releído: 35 métricas en orden, numéricas, iguales a lo calculado")
revisar(identical(names(cal), c("indicador", "valor")) && identical(cal$indicador, ORDEN_Q) && !anyNA(cal$valor) &&
          all(cal$valor == calidad$valor), "calidad_tasas.csv releído: 11 indicadores en orden")
anota("\n--- resultados_D5.csv ---"); o <- capture.output(print(resultados, row.names = FALSE, digits = 10)); LOG <- c(LOG, o); cat(o, sep = "\n")
anota("\n--- calidad_tasas.csv ---"); o <- capture.output(print(calidad, row.names = FALSE)); LOG <- c(LOG, o); cat(o, sep = "\n")


# ==== [B6] BITÁCORA PARA EL MEMO: ¿cuánto cambian las cifras si se ignora cada problema de los datos? ====
# (Prueba de "apagar" cada regla. No toca las salidas del contrato, que se escribieron con todas las reglas encendidas.)
anota("\n=== BITÁCORA: efecto de ignorar cada problema de tasas_mercado.csv y bonos_fondo.csv ===")
escenario <- function(nombre, ...) {
  p <- tryCatch(preparar_tasas(tasas_raw, ...), error = function(e) NULL)
  if (is.null(p)) { anota(sprintf("  %-44s no se puede ajustar", nombre)); return(invisible(NULL)) }
  cv <- tryCatch(ajustar_nss(p$tab$m, p$tab$z), error = function(e) NULL)
  if (is.null(cv)) { anota(sprintf("  %-44s no se puede ajustar", nombre)); return(invisible(NULL)) }
  rr <- cv$z(T_OPC); vv <- valor_bonos(cv$z)
  anota(sprintf("  %-44s tasas=%2d  RMSE=%10.3f pb  r=%9.6f (%+9.2f pb)  valor bonos=%9.4f (%+8.4f MM USD, %+7.3f%%)",
                nombre, nrow(p$tab), cv$rmse_pb, rr, (rr - M$R_T) * 1e4, vv, vv - M$VALOR_BONOS, (vv / M$VALOR_BONOS - 1) * 100))
  invisible(list(r = rr, v = vv, rmse = cv$rmse_pb))
}
e0 <- escenario("Todas las reglas (lo entregado)")
e1 <- escenario("Ignorar versiones (usar todas)", r_version = FALSE)
e2 <- escenario("Ignorar estado (usar stale)", r_estado = FALSE)
e3 <- escenario("Ignorar escala (no dividir las % por 100)", r_pct = FALSE)
e4 <- escenario("Ignorar unidad de plazo (todo en años)", r_plazo = FALSE)
e5 <- escenario("Creer la nota: todo es continua", r_conv = FALSE)
B$BIT_R_SIN_VERSION   <- if (!is.null(e1)) e1$r else NA_real_   # r si se ignoran las versiones
B$BIT_R_SIN_ESTADO    <- if (!is.null(e2)) e2$r else NA_real_   # r si se usan las cotizaciones stale
B$BIT_R_SIN_ESCALA    <- if (!is.null(e3)) e3$r else NA_real_   # r si no se corrigen las tasas en %
B$BIT_R_SIN_PLAZO     <- if (!is.null(e4)) e4$r else NA_real_   # r si todos los plazos se leen como años
B$BIT_R_TODO_CONTINUA <- if (!is.null(e5)) e5$r else NA_real_   # r si se cree la nota del proveedor
B$BIT_VALOR_TODO_CONTINUA <- if (!is.null(e5)) e5$v else NA_real_   # valor de los bonos si se cree la nota del proveedor
# Bonos vencidos: un código que no los excluye y descuenta su último pago con t < 0 lo sumaría al valor.
if (any(!vig)) {
  venc_flujos <- do.call(rbind, lapply(which(!vig), function(i) {
    b <- bon[i, ]; tt <- as.numeric(b$venc - FV) / DIAS_BONO
    data.frame(cf = b$nominal * (1 + b$cupon / b$freq), t = tt) }))
  extra <- sum(venc_flujos$cf * exp(-curva$z(pmax(abs(venc_flujos$t), 1e-8)) * venc_flujos$t))
  B$BIT_VALOR_CON_VENCIDOS <- M$VALOR_BONOS + extra   # valor si se suma el pago final de los bonos vencidos (t < 0)
  anota(sprintf("  %-44s valor bonos=%9.4f (%+8.4f MM USD)", "Incluir bonos vencidos (pago final con t<0)",
                B$BIT_VALOR_CON_VENCIDOS, extra))
}
B$BIT_PUT_SIGMA_HIST_MENOS_GARCH <- M$BS_PUT_SIGMA_HIST - M$BS_PUT   # sensibilidad: put(sigma hist) - put(sigma GARCH)
B$BIT_PUT_SIGMA_EWMA_MENOS_GARCH <- M$BS_PUT_SIGMA_EWMA - M$BS_PUT   # sensibilidad: put(sigma EWMA) - put(sigma GARCH)
B$BIT_PRIMA_PCT_S0 <- M$BS_PUT / S0                                  # costo de la put como fracción de S0
B$BIT_PERDIDA_SHOCK_MM <- M$CAMBIO_SHOCK_REAL * M$VALOR_BONOS        # pérdida en MM USD con el shock
B$BIT_ERROR_DURACION_PB <- (M$CAMBIO_SHOCK_DURACION - M$CAMBIO_SHOCK_REAL) * 1e4   # error de la duración sola (pb del valor)
# Valor de los bonos en cada escenario de la bitácora (el de "creer la nota" ya está arriba: BIT_VALOR_TODO_CONTINUA)
B$BIT_VALOR_SIN_VERSION <- if (!is.null(e1)) e1$v else NA_real_   # valor de los bonos si se ignoran las versiones
B$BIT_VALOR_SIN_ESTADO  <- if (!is.null(e2)) e2$v else NA_real_   # valor de los bonos si se usan las cotizaciones stale
B$BIT_VALOR_SIN_ESCALA  <- if (!is.null(e3)) e3$v else NA_real_   # valor de los bonos si no se corrigen las tasas en %
B$BIT_VALOR_SIN_PLAZO   <- if (!is.null(e4)) e4$v else NA_real_   # valor de los bonos si todos los plazos se leen como años
B$BIT_RMSE_TODO_CONTINUA <- if (!is.null(e5)) e5$rmse else NA_real_   # RMSE (pb) de la curva si se cree la nota del proveedor
# Collar, aproximaciones de tasas y convergencia de los tres métodos (para el memo)
B$BIT_COLLAR_TOPE_GANANCIA <- M$COLLAR_K_CALL / S0 - 1                                  # ganancia máxima con el collar (fracción)
B$BIT_COLLAR_PERDIDA_MAX   <- (S0 - K) / S0                                             # pérdida máxima con el collar (sin prima)
B$BIT_ERROR_DUR_CONV_PB    <- (M$CAMBIO_SHOCK_DUR_CONV - M$CAMBIO_SHOCK_REAL) * 1e4     # error de duración + convexidad (pb del valor)
B$BIT_PERDIDA_SHOCK_DUR_MM <- M$CAMBIO_SHOCK_DURACION * M$VALOR_BONOS                   # pérdida según la duración sola (MM USD)
B$BIT_DV01_USD             <- M$DV01 * 1e6                                              # DV01 en USD por 1 pb
B$BIT_BIN_MENOS_BS         <- M$BIN_PUT - M$BS_PUT                                      # binomial - Black-Scholes
B$BIT_MC_MENOS_BS_EN_SE    <- (M$MC_PUT - M$BS_PUT) / M$MC_SE                           # Monte Carlo - BS, en errores estándar
anota(sprintf("Prima %.4f%% de S0 | put con sigma hist %+.4f y con EWMA %+.4f frente a GARCH | shock: pierde %.4f MM USD; la duración sola se equivoca en %.2f pb",
              100 * B$BIT_PRIMA_PCT_S0, B$BIT_PUT_SIGMA_HIST_MENOS_GARCH, B$BIT_PUT_SIGMA_EWMA_MENOS_GARCH,
              -B$BIT_PERDIDA_SHOCK_MM, B$BIT_ERROR_DURACION_PB))


# ==== [B7] VALIDACIÓN POR NÚMERO, TRAZABILIDAD (numeros_informe.csv), bitácora y tiempo ====
# Cada número sale de una línea "M$..., Q$... o B$... <-" de este script; la línea se busca leyendo el propio script.
ruta_script <- local({ a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grep("^--file=", a)])
if (length(f)) f[1] else "desafio5.R" })
codigo <- if (file.exists(ruta_script)) readLines(ruta_script, warn = FALSE, encoding = "UTF-8") else character(0)
bloques <- grep("^# ==== \\[B[0-9]+\\]", codigo)
traza <- function(lista, pref) {
  if (!length(lista)) return(NULL)
  do.call(rbind, lapply(names(lista), function(k) {
    ln <- grep(paste0("^\\s*", pref, "\\$", k, "\\s*<-"), codigo)[1]
    bl <- if (!is.na(ln) && length(bloques)) sub("^# ==== (\\[B[0-9]+\\]).*", "\\1", codigo[max(bloques[bloques <= ln])]) else NA
    de <- if (!is.na(ln) && grepl("#", codigo[ln])) trimws(sub(".*#\\s*", "", codigo[ln])) else ""
    data.frame(id = k, descripcion = de, valor = as.numeric(lista[[k]]), bloque = bl, linea = ln)
  }))
}
num <- rbind(traza(M[ORDEN_M], "M"), traza(Q[ORDEN_Q], "Q"), traza(B, "B"))
# Validación por número: cuántos chequeos independientes tiene cada métrica y si todos dieron OK.
todos <- c(ORDEN_M, ORDEN_Q)
tabla_val <- data.frame(id = todos,
                        n_chequeos = sapply(todos, function(k) sum(VAL$id == k)),
                        todos_ok   = sapply(todos, function(k) any(VAL$id == k) && all(VAL$ok[VAL$id == k])), row.names = NULL)
num$n_chequeos <- tabla_val$n_chequeos[match(num$id, tabla_val$id)]
num$validado   <- tabla_val$todos_ok[match(num$id, tabla_val$id)]
anota("\n=== VALIDACIÓN POR NÚMERO (cada métrica del contrato con sus chequeos independientes) ===")
o <- capture.output(print(tabla_val, row.names = FALSE)); LOG <- c(LOG, o); cat(o, sep = "\n")
sin_val <- tabla_val$id[tabla_val$n_chequeos == 0]; con_falla <- tabla_val$id[tabla_val$n_chequeos > 0 & !tabla_val$todos_ok]
anota(if (!length(sin_val) && !length(con_falla)) "  OK      las 46 cifras del contrato tienen chequeo y todos dieron OK"
      else paste0("  ALERTA  sin chequeo: ", paste(sin_val, collapse = ", "), " | con chequeo en ALERTA: ", paste(con_falla, collapse = ", ")))
anota("Detalle de cada chequeo:"); o <- capture.output(print(VAL, row.names = FALSE)); LOG <- c(LOG, o)
write.csv(num, "numeros_informe.csv", row.names = FALSE, fileEncoding = "UTF-8")

t_total <- as.numeric(difftime(Sys.time(), t_inicio, units = "mins"))
anota(sprintf("\nTiempo total: %.2f minutos (límite 30)", t_total))
writeLines(c(LOG, "", "--- sessionInfo() ---", capture.output(sessionInfo())), "bitacora_D5.txt", useBytes = TRUE)
cat("Listo: resultados_D5.csv, calidad_tasas.csv, bitacora_D5.txt y numeros_informe.csv\n")