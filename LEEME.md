# Herramienta de riesgo E3 (FIN443, UAI 2026)

Autora: Lucía Fisicaro

Con un solo comando, la herramienta lee los archivos crudos de un mercado (precios de Santiago y Nueva York, tipo de cambio, eventos corporativos, salidas de bolsa, curva de tasas, bonos y T-bill). Luego toma la cartera de un RUT desde `carteras_E3.csv` y calcula 30 métricas de riesgo, cobertura y desempeño.

## 1. Qué preguntas responde

| Pieza | Pregunta del comité | Métricas |
|---|---|---|
| D4 – Riesgo | ¿Cuánto puede perder la cartera en un día? ¿Qué modelo de VaR pasa el backtest? | `N_DIAS`, `RET_ACUM`, `VAR_HIST`, `ES_HIST`, `VAR_NORMAL`, `ES_NORMAL`, `BT_INCUMPL_HIST`, `KUPIEC_PVALOR`, `CHRIST_PVALOR_CC`, `BETA_MERCADO` |
| D5 – Cobertura y tasas | ¿Cuánto cuesta proteger las acciones con una put o un collar? ¿Cuánto riesgo de tasas tienen los bonos? | `R_T`, `Q_DIVIDENDOS`, `SIGMA_HIST`, `BS_PUT`, `PUT_DELTA`, `COLLAR_K_CALL`, `VALOR_BONOS`, `DURACION_MOD`, `CONVEXIDAD`, `CAMBIO_SHOCK_REAL` |
| D6 – Habilidad o suerte | ¿El retorno sobre la tasa libre de riesgo y el alfa son significativos (Newey–West)? ¿Qué modelo de volatilidad pronostica mejor fuera de muestra? | `T_CLASICO`, `T_NW`, `ALFA_ANUAL`, `T_ALFA_NW`, `GARCH_ALFA`, `GARCH_BETA`, `QLIKE_HIST`, `QLIKE_EWMA`, `QLIKE_GARCH`, `MEJOR_MODELO` |

Cada métrica se define igual que en el enunciado de su desafío y usa los parámetros de `parametros_riesgo.csv`, `parametros_D5.csv` y `parametros_D6.csv`.

## 2. Instalación

- R 4.1 o más nuevo (probado con R 4.3.3).
- El paquete `data.table`, que se instala una sola vez con:
  ```
  Rscript -e "install.packages('data.table', repos = 'https://cloud.r-project.org')"
  ```
- Opcional: `sandwich`. Solo se usa en un chequeo de Newey–West y no cambia ninguna cifra. Si no está instalado, ese chequeo se omite.

El script no instala paquetes, no usa `setwd()` y no tiene rutas fijas.

## 3. Comando exacto

Desde la carpeta del repositorio:

```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Ejemplo, con la base del examen descomprimida en `../base_E3`:

```
Rscript herramienta_E3.R ../base_E3 21869561-2 salida
```

- El RUT se puede escribir con o sin puntos (`21.869.561-2` también funciona).
- Si la carpeta de salida no existe, se crea.
- Tarda unos 10 segundos (el límite es 30 minutos).

## 4. Dónde poner los datos y qué produce

**Datos.** Descomprima `base_E3.zip` en cualquier carpeta y pase esa carpeta como primer argumento. Debe contener: `maestro_emisores.csv`, `precios_SCL.csv`, `precios_NYC.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`, `salidas_de_bolsa.csv`, `parametros_riesgo.csv`, `tasas_mercado.csv`, `bonos_fondo.csv`, `parametros_D5.csv`, `tbill_3m.csv`, `parametros_D6.csv` y `carteras_E3.csv`. La herramienta **solo lee** esa carpeta y nunca escribe en ella.

**Salidas** (en `<carpeta_salida>`):

| Archivo | Contenido |
|---|---|
| `resultados_E3.csv` | El contrato: 30 filas `metrica,valor` en el orden de `metricas_E3.csv`, con punto decimal y en fracciones (no en %). |
| `riesgo_D4.csv`, `backtest_D4.csv`, `calidad_datos_D4.csv` | Las salidas completas del D4: 31 métricas, el backtest día a día de los 5 modelos y 9 indicadores de calidad. |
| `resultados_D5.csv`, `calidad_tasas_D5.csv` | Las salidas completas del D5: 35 métricas y 11 indicadores. |
| `resultados_D6.csv`, `calidad_D6.csv` | Las salidas completas del D6: 25 métricas y 4 indicadores. |
| `cifras_memo_E3.csv` | Todas las cifras que usa el memo, cada una calculada por el script. |
| `bitacora_E3.txt` | Lo que hizo el script: formatos detectados, cuántas filas afectó cada regla, cada chequeo con OK o ALERTA, el tiempo y `sessionInfo()`. |

## 5. El recorrido

**Datos crudos → retornos → riesgo → cobertura y tasas → habilidad**

1. **[B2] Lector (reglas 1 a 8 del D4).** Se hace una sola vez para todo el mercado:
   - fechas de ambas bolsas;
   - versión más alta de las filas corregidas;
   - ticker → id vigente en esa fecha;
   - salidas de bolsa (con su `retorno_final` el día hábil siguiente);
   - tipo de cambio del último día disponible;
   - splits y dividendos;
   - retorno total en USD, separado en parte precio y parte dividendo;
   - cartera con pesos fijos e índice de mercado equiponderado.
2. **[B3] D4.** VaR y ES (histórico y normal), backtest de 5 modelos (histórico, normal, RiskMetrics, GARCH y FHS), Kupiec, Christoffersen y beta.
3. **[B4–B6] D5.**
   - Curva NSS: grilla de τ y β por MCO, después de limpiar versiones, `stale`, tasas en %, unidades de plazo y convenciones.
   - Cuota sin dividendos hasta la fecha de valoración: q y las tres σ.
   - Opciones: Black–Scholes con q, binomial, Monte Carlo antitético, delta y collar.
   - Bonos: duración, convexidad y shock de +100 pb.
4. **[B7] D6.**
   - T-bill: fechas mm/dd/aaaa, "." = sin dato, % anual → `/100/252`, y la última cotización válida.
   - Newey–West escrito a mano.
   - GARCH por grilla.
   - QLIKE fuera de muestra sin mirar el futuro.
5. **[B8]** Escribe el contrato, lo vuelve a leer y lo compara con lo calculado.

Si una pieza falla, las otras igual se escriben: sus métricas quedan `NA` y queda una ALERTA en la bitácora.

## 6. Cómo la verifiqué

1. **Dos caminos con mis desafíos.** `verificacion/comparar_con_desafios.R` corre mis `desafio4.R`, `desafio5.R` y `desafio6.R` originales (carpeta `desafios/`) sobre la base del examen y compara las 91 métricas y los 24 indicadores con la herramienta:
   ```
   Rscript verificacion/comparar_con_desafios.R ../base_E3 21869561-2
   ```
   Resultado: diferencia relativa **0** en todas las filas, con mi RUT y con otros dos RUT.
2. **Las 60 carteras.** Corrí la herramienta con los 60 RUT de `carteras_E3.csv`. Todas terminan sin error, con 30 métricas numéricas y sin ALERTAS. También probé una carpeta de salida con espacios en el nombre.
3. **Datos "ensuciados" a propósito** (`verificacion/ensuciar_datos.py`). Hice una copia de la base con:
   - filas desordenadas en todos los archivos;
   - BOM y fin de línea de Windows;
   - tickers en minúscula y con espacios;
   - separador `;` en lugar de `,` (y al revés);
   - coma decimal en tasas, parámetros y eventos;
   - fechas en otro formato (dd/mm/aaaa en eventos y bonos, ISO en el T-bill, dd-mm-aaaa en parámetros);
   - RUT escrito con puntos.

   Las 30 métricas dieron **exactamente iguales** a las de la base original.
4. **`probar_mi_E3.R` del profesor.** Todas las pruebas dan `[OK]`.
5. **Chequeos internos en cada corrida** (en `bitacora_E3.txt`):
   - VaR con `quantile()` = interpolación escrita a mano;
   - beta = `lm()`;
   - Kupiec = cociente binomial;
   - RiskMetrics: loop = `stats::filter`;
   - NSS: `lm.fit` = ecuaciones normales;
   - put Black–Scholes = integral numérica;
   - paridad put–call;
   - binomial y Monte Carlo coinciden con Black–Scholes;
   - delta = derivada numérica;
   - duración y convexidad = fórmulas analíticas;
   - Newey–West = ejemplo de clase y `sandwich`;
   - GARCH = ejemplo de clase y `dnorm`;
   - ningún pronóstico fuera de muestra usa el retorno del mismo día.

## 7. Limitaciones

- **Reglas fijas.** Aplica las reglas de los enunciados tal cual. Por ejemplo, un split que no aparece en `eventos_corporativos.csv` no se corrige: la bitácora solo avisa de las caídas mayores a 40% sin split registrado.
- **Modelos con supuestos fuertes.**
  - VaR normal y GARCH suponen errores normales, pero las colas de las carteras son más pesadas.
  - Black–Scholes supone σ constante. La prima es de modelo, no de mercado.
  - Los bonos solo se estresan con desplazamientos paralelos de la curva.
  - El alfa usa un solo factor (el índice equiponderado).
- **GARCH en el borde de la grilla.** El GARCH se estima en una grilla. Si el óptimo cae en un borde (por ejemplo, α = 0,01), el verdadero óptimo puede estar fuera de la grilla.
- **QLIKE sin test de significancia.** Las diferencias de QLIKE no se prueban estadísticamente.
- **Detección de escala.** Que una tasa venga en % o en fracción se decide comparándola con sus vecinas de plazo. Con un archivo muy distinto, hay que revisar las ALERTAS.
- **Monte Carlo** depende del generador de R. Python da otros números con la misma semilla, aunque Monte Carlo no es parte del contrato.

## 8. Qué hice con IA

- **Mis desafíos.** El código base es el de mis `desafio4.R`, `desafio5.R` y `desafio6.R`. Los escribí con ayuda de IA y los verifiqué en cada desafío.
- **Con IA (Claude) en el E3:**
  - unir las tres piezas en un solo script con argumentos por línea de comandos y un solo lector;
  - hacer más tolerante la lectura de números y fechas;
  - el aislamiento de errores por pieza;
  - los scripts de verificación;
  - este LEEME.
- **Lo que verifiqué yo:**
  - que las cifras sean idénticas a las de mis desafíos (comparación automática);
  - las 60 carteras;
  - la prueba con datos ensuciados;
  - `probar_mi_E3.R`.
- **Errores que encontré en lo que propuso la IA:**
  - El primer lector de números convertía `0,975` en 975, porque lo confundía con separador de miles en inglés. La prueba de datos ensuciados lo detectó y se corrigió con una regla por columna.
  - La primera versión fallaba al quitar tildes con `chartr` en una configuración regional distinta de UTF-8.

El detalle está en `prompts_E3.md`.

## 9. Estructura del repositorio

```
herramienta_E3.R                      # la herramienta (único script necesario)
LEEME.md
prompts_E3.md
desafios/desafio4.R, desafio5.R, desafio6.R   # mis programas originales (para la verificación)
verificacion/comparar_con_desafios.R          # dos caminos: herramienta vs desafíos
verificacion/ensuciar_datos.py                # genera una copia "sucia" de la base para la prueba de robustez
```

Los datos del curso **no** están en el repositorio (ver `.gitignore`).
