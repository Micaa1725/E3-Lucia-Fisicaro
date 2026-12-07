# =============================================================================
# Verificación por dos caminos: herramienta_E3.R vs mis programas originales del D4, D5 y D6
# Uso: Rscript verificacion/comparar_con_desafios.R <carpeta_datos> <RUT>
#   (desde la carpeta del repositorio; los originales están en desafios/)
# Qué hace:
#   1) copia los datos a una carpeta temporal (la carpeta de datos NO se toca) y escribe ahí cartera.csv
#      con las 20 filas del RUT (el formato que esperaban los desafíos);
#   2) corre desafio4.R, desafio5.R y desafio6.R en esa carpeta (cada uno con su propia lógica);
#   3) corre herramienta_E3.R en otra carpeta temporal;
#   4) compara las 31 + 35 + 25 métricas y los indicadores de calidad, fila por fila.
# Resultado esperado: diferencia relativa máxima 0 (o < 1e-10) en todas las filas.
# =============================================================================
a <- commandArgs(TRUE)
if (length(a) < 2) stop("Uso: Rscript verificacion/comparar_con_desafios.R <carpeta_datos> <RUT>")
datos <- normalizePath(a[1]); rut <- a[2]
tmp_orig <- file.path(tempdir(), "orig"); tmp_herr <- file.path(tempdir(), "herr")
dir.create(tmp_orig, showWarnings = FALSE)
invisible(file.copy(list.files(datos, full.names = TRUE), tmp_orig, overwrite = TRUE))
ca <- read.csv(file.path(datos, "carteras_E3.csv"), colClasses = "character")
norm <- function(x) toupper(gsub("[^0-9kK]", "", x))
mi <- ca[norm(ca$rut) == norm(rut), c("id", "peso")]
if (nrow(mi) == 0) stop("RUT no encontrado en carteras_E3.csv")
write.csv(mi, file.path(tmp_orig, "cartera.csv"), row.names = FALSE, quote = FALSE)

rs <- file.path(R.home("bin"), "Rscript")
dir_repo <- getwd()
# los desafíos leen y escriben en la carpeta actual: se corren dentro de la carpeta temporal
old <- setwd(tmp_orig)
for (s in 4:6) { cat("Corriendo desafio", s, "...\n"); system2(rs, normalizePath(file.path(dir_repo, "desafios", paste0("desafio", s, ".R"))),
                       stdout = paste0("log", s, ".txt"), stderr = paste0("log", s, ".txt")) }
setwd(old)
cat("Corriendo herramienta_E3.R ...\n")
system2(rs, c("herramienta_E3.R", shQuote(datos), shQuote(rut), shQuote(tmp_herr)), stdout = FALSE, stderr = FALSE)

cmp <- function(f_orig, f_herr) {
  x <- read.csv(file.path(tmp_orig, f_orig)); y <- read.csv(file.path(tmp_herr, f_herr))
  names(x)[1] <- names(y)[1] <- "k"
  m <- merge(x, y, by = "k", suffixes = c("_desafio", "_herramienta"), sort = FALSE)
  d <- ifelse(m$valor_desafio == m$valor_herramienta, 0, abs(m$valor_desafio - m$valor_herramienta) / pmax(abs(m$valor_desafio), 1e-300))
  cat(sprintf("  %-20s vs %-22s %2d filas | dif. relativa máxima %.2e | %s\n", f_orig, f_herr, nrow(m), max(d),
              if (max(d) < 1e-10 && nrow(m) == nrow(x)) "OK" else paste("REVISAR:", paste(m$k[d >= 1e-10], collapse = ", "))))
}
cat("\nComparación (desafío original vs herramienta):\n")
cmp("riesgo.csv", "riesgo_D4.csv"); cmp("calidad_datos.csv", "calidad_datos_D4.csv")
cmp("resultados_D5.csv", "resultados_D5.csv"); cmp("calidad_tasas.csv", "calidad_tasas_D5.csv")
cmp("resultados_D6.csv", "resultados_D6.csv"); cmp("calidad_D6.csv", "calidad_D6.csv")
