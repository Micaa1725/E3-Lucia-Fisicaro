# prompts_E3.md: uso de IA en el E3, Parte B

- **Herramienta:** Claude (Anthropic).
- **Fecha:** 7 de diciembre de 2026.
- **Autora:** Lucía Fisicaro.
- **Datos que entregué a la IA:** mi RUT (necesario para elegir la cartera) y la base del examen. No entregué datos personales de otras personas.

Regla que usé: la IA propone y yo decido, verifico y respondo por lo que entrego.

---

## Prompt 1: entender el enunciado
**Prompt:** "Explícame en fácil qué hay que hacer [enunciado E3 adjunto] y qué info debería entregarle a la IA." Después pedí la lista de lo que hay que entregar.

**Respuesta de la IA:** un resumen de la herramienta (un comando, cualquier RUT, 30 métricas), de los 5 archivos a subir más el repositorio y el video, y de los insumos que necesitaba (enunciados del D4 al D6, mis códigos, `metricas_E3.csv`, la base y los parámetros).

**Qué verifiqué:**
- la lista de entregables, contra la sección 4 del enunciado;
- la lista de métricas, contra `metricas_E3.csv`.

## Prompt 2: construir la herramienta
**Prompt (resumen):** "Entrega número 3 [adjunté: enunciado E3; enunciados y memos del D4, D5 y D6; mis `desafio4.R`, `desafio5.R` y `desafio6.R`; `base_E3.zip`; `metricas_E3.csv`; `probar_mi_E3.R`; mis instrucciones generales para la IA]. Que esté en R y a prueba de errores de fechas, comas, puntos, splits, dividendos, quiebras y texto. Que copie lo que está bien de mis códigos, con tests internos, y que yo pueda correrlo y llegar exactamente al mismo resultado."

**Respuesta de la IA:**
- `herramienta_E3.R`, que reutiliza las fórmulas de mis tres desafíos con un solo lector de datos y argumentos por línea de comandos;
- lectura tolerante (separador, decimal, fechas decididas por columna, BOM, mayúsculas y espacios);
- si una pieza falla, las demás igual se escriben;
- chequeos por dos caminos en cada pieza;
- los scripts de verificación y el `LEEME.md`.

**Qué verifiqué:**
1. **En mi PC.** Corrí el comando desde la consola de RStudio con la base del examen y mi RUT. Terminó en 0,26 minutos con `ALERTAS: 0`, y mi `resultados_E3.csv` es idéntico, dígito por dígito, al que generó la IA en su entorno (por ejemplo N_DIAS = 2616, VAR_HIST = 0,016620, BS_PUT = 2,190796, ALFA_ANUAL = −0,003610).
2. **Dos caminos.** `verificacion/comparar_con_desafios.R` corre mis `desafio4/5/6.R` originales sobre la base del examen: las 91 métricas y los 24 indicadores son iguales (diferencia 0) a los de la herramienta.
3. **Formato.** `probar_mi_E3.R` del profesor da todas las pruebas en `[OK]`.
4. **Otras carteras.** La herramienta corre con los 60 RUT del archivo, sin error y sin NA. Con otro RUT cambian las cifras de la cartera, pero no las de la curva ni las de los bonos, que no dependen de la cartera.
5. **Robustez.** Corrí una copia de la base "ensuciada" a propósito (filas desordenadas, `;` en vez de `,`, coma decimal, otros formatos de fecha, tickers en minúscula, RUT con puntos). Dio las mismas 30 cifras.

## Prompt 3: cómo correrlo y si es autosuficiente
**Prompt:** "¿El código debe llamarse herramienta_E3? ¿Abro eso y lo corro? ¿El código es autosuficiente, no usa más de lo que el profe tendrá?"

**Respuesta de la IA:**
- el nombre exacto que exige el contrato;
- que no se corre con "Source" porque necesita 3 argumentos, sino con `Rscript` (o con `system2` desde la consola de RStudio);
- que solo usa R, `data.table` y los 13 archivos de la base, sin internet ni rutas fijas, y sin llamar a los desafíos.

**Qué verifiqué:** que la carpeta de datos no cambia después de correr, y que el comando del LEEME funciona tal como está escrito: `probar_mi_E3.R` lo ejecutó en una carpeta nueva y dio todas las pruebas en `[OK]` en 14 segundos.

## Prompt 4: el memo
**Prompt:** "Haz el memo, que sea fiel a lo obtenido y no malinterpretes nada."

**Respuesta de la IA:** `memo_E3.pdf` de una página, con cifras tomadas de `resultados_E3.csv`, `riesgo_D4.csv`, `resultados_D5.csv`, `resultados_D6.csv` y `cifras_memo_E3.csv`.

**Qué verifiqué:**
- que cada número del memo esté en esos archivos;
- que las decisiones estén justificadas con mis cifras.

**Las decisiones son mías:**
- VaR histórico, porque ningún modelo se rechaza y es el más estable;
- comprar la put, porque el tope del collar es parecido al exceso de retorno de un semestre;
- volatilidad histórica, porque tiene la menor QLIKE.

---

## Errores de la IA que detecté y corregí
1. **Coma decimal confundida con miles.** El primer lector de números convertía `0,975` (el alfa de un archivo de parámetros con coma decimal) en **975**, porque lo tomaba como separador de miles en inglés (`1,234`). Lo detectó la prueba de datos ensuciados: la pieza D4 se cayó con "alfa fuera de rango: 975". Se corrigió con una regla por columna: la coma es de miles solo si la columna es claramente internacional. Lo probé con una lista de casos (`0,975`, `1.176,37`, `1,176.37`, `3073497,77`, `-0,853050`, `5%`, `.`).
2. **Tildes y configuración regional.** La primera versión quitaba tildes con `chartr()` y se caía en una configuración regional distinta de UTF-8. Se reemplazó por sustituciones una a una con `gsub(fixed = TRUE)`.
3. **Resultados que no se guardaban.** En la primera versión, las asignaciones `<<-` dentro de los bloques protegidos no guardaban los resultados y 20 métricas quedaban en NA. Lo detectó el chequeo final "las 30 métricas tienen valor". Se corrigió y volví a comparar con mis desafíos.
