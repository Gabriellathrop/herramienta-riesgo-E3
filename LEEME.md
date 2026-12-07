# Herramienta de riesgo E3 · FIN443 Programación en Finanzas (UAI 2026)

Gabriel Lathrop · RUT 21572201-5

Un solo comando lee las bases crudas de un mercado (precios de Santiago y Nueva York, tipo de cambio, eventos, salidas de bolsa, tasas, bonos y T-bill), arma la cartera de un RUT y entrega 30 cifras de riesgo. Junta en un programa las piezas que hice en los desafíos 4, 5 y 6.

## 1. Qué preguntas responde

| Pieza | Pregunta del comité | Métricas |
|---|---|---|
| D4 | ¿Cuánto puede perder la cartera en un día? ¿El VaR pasa el backtest? | N_DIAS, RET_ACUM, VAR_HIST, ES_HIST, VAR_NORMAL, ES_NORMAL, BT_INCUMPL_HIST, KUPIEC_PVALOR, CHRIST_PVALOR_CC, BETA_MERCADO |
| D5 | ¿Cuánto cuesta proteger las acciones con una put o un collar? ¿Cuánto riesgo de tasas tienen los bonos? | R_T, Q_DIVIDENDOS, SIGMA_HIST, BS_PUT, PUT_DELTA, COLLAR_K_CALL, VALOR_BONOS, DURACION_MOD, CONVEXIDAD, CAMBIO_SHOCK_REAL |
| D6 | ¿El retorno es habilidad o suerte? ¿Qué modelo de volatilidad pronostica mejor? | T_CLASICO, T_NW, ALFA_ANUAL, T_ALFA_NW, GARCH_ALFA, GARCH_BETA, QLIKE_HIST, QLIKE_EWMA, QLIKE_GARCH, MEJOR_MODELO |

Cada métrica se calcula como en el enunciado de su desafío, con los parámetros de `parametros_riesgo.csv` (D4), `parametros_D5.csv` y `parametros_D6.csv`. Todo va en fracción (0.0155 es 1,55 %).

## 2. Qué hay que instalar

- **R 4.x** (https://cran.r-project.org). La herramienta usa **solo R base**: no hay que instalar paquetes.
- Opcional, solo para repetir la verificación en Python: Python 3 con `pip install pandas numpy scipy statsmodels python-dateutil`.

## 3. Comando exacto

Desde la carpeta del repositorio:

```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Por ejemplo, con la base del examen descomprimida en una carpeta `base_E3` al lado del repositorio:

```
Rscript herramienta_E3.R ../base_E3 21572201-5 salida
```

- `<carpeta_datos>`: la carpeta con los 13 archivos de `base_E3.zip`. También sirve si el zip se descomprimió dentro de una subcarpeta, o si se pasa el `.zip` mismo (`../base_E3.zip`).
- `<RUT>`: cualquier RUT de `carteras_E3.csv`. Da lo mismo cómo se escriba: `21572201-5`, `21.572.201-5`, `215722015`, o con `k` minúscula.
- `<carpeta_salida>`: si no existe, se crea. La carpeta de datos no se toca.

Corre en unos 5 segundos.

## 4. Dónde van los datos y qué archivos produce

Los datos **no están en el repositorio** (regla del curso). Descomprima `base_E3.zip` donde quiera y pase esa ruta como primer argumento. Si prefiere dejarlos dentro del repositorio, use la carpeta `datos/`: el `.gitignore` la deja fuera de git.

Archivos que la herramienta deja en `<carpeta_salida>`:

| Archivo | Contenido |
|---|---|
| `resultados_E3.csv` | **La entrega:** `metrica,valor`, las 30 métricas de `metricas_E3.csv`, en ese orden, con punto decimal |
| `resultados_D4.csv`, `calidad_datos.csv`, `backtest.csv` | La salida completa del D4: las 31 métricas, los 9 indicadores de calidad y el backtest día a día |
| `resultados_D5.csv`, `calidad_tasas.csv` | La salida completa del D5: las 35 métricas y los 11 indicadores de la curva y los bonos |
| `resultados_D6.csv`, `calidad_D6.csv` | La salida completa del D6: las 25 métricas y los 4 indicadores de la T-bill |
| `cartera_usada.csv` | Los 20 emisores y pesos del RUT |
| `retornos_diarios.csv` | Retorno diario de la cartera (total, precio y dividendo) y del índice de mercado |
| `registro.txt` | Lo que hizo la herramienta, paso a paso, y cualquier aviso sobre los datos |

## 5. Cómo funciona (de datos crudos a habilidad)

1. **Datos crudos → retornos** (reglas del D4). Cada archivo trae su formato: Santiago con `;`, coma decimal y `dd/mm/aaaa`, y Nueva York con `,`, punto y `aaaa-mm-dd`. El tipo de cambio viene en `dd-mm-aaaa`, las salidas de bolsa con coma decimal y la T-bill en `mm/dd/aaaa`. La herramienta detecta el separador, el decimal y el formato de fecha de cada archivo por separado. Después:
   - si un par fecha–ticker se repite, vale la versión más alta (en esta base, la versión 2 a veces viene **antes** que la 1 en el archivo);
   - cada fila y cada evento se asignan al emisor según el ticker vigente ese día (24 emisores cambiaron de ticker);
   - las filas posteriores al último día de un emisor que salió de bolsa no cuentan, y su retorno final se paga el día hábil siguiente;
   - el tipo de cambio que falta (162 días del fondo) se rellena con el último disponible;
   - el retorno total en USD lleva el split (k) y el dividendo (D): r = [(P·k + D)/X] / [P′/X′] − 1. Se separa en una parte de precio y otra de dividendo, porque el D5 usa solo la de precio (la cuota) y el dividendo va a q.
2. **Riesgo (D4):** VaR y ES histórico y normal en toda la muestra, backtest con ventana móvil, Kupiec y Christoffersen, y beta contra el índice equiponderado de todo el mercado.
3. **Cobertura y tasas (D5):** curva Nelson–Siegel–Svensson ajustada con las tasas válidas (versión más alta, solo `ok`, en % si la tasa es mayor que 0,3, días/meses/años y tres convenciones a tasa continua), put de Black–Scholes–Merton sobre la cuota con σ GARCH del horizonte y q de los dividendos, collar de costo cero, y valor, duración, convexidad y shock de +100 pb de los bonos vigentes.
4. **Habilidad (D6):** exceso sobre la T-bill (el "." es un día sin dato y la tasa viene en % anual), t clásico y de Newey–West, alfa y beta por MCO con errores de Newey–West, GARCH estimado en grilla y validación fuera de muestra con QLIKE.

## 6. Cómo la verifiqué

- **Contra las pautas comentadas del profesor (D4 y D5):** corrí `pauta_desafio4_comentada.R` y `pauta_desafio5_comentada.R` sobre la base del examen con mi cartera. Las **31 métricas y 9 indicadores del D4, las 35 métricas y 11 indicadores del D5 y el backtest día a día son iguales** (diferencia relativa máxima de 10⁻⁹, por redondeo de la máquina; el profesor tolera 10⁻⁴). Lo repetí con los 60 RUT del archivo. Para repetirlo (las pautas no van en el repositorio; se bajan de Webcursos):
  ```
  Rscript verificacion/comparar_con_pautas.R ../base_E3 21572201-5 <carpeta_con_las_pautas>
  ```
  El D6 no tiene pauta publicada. Lo verifiqué con el paquete `sandwich` de R (`NeweyWest(lag = L, prewhite = FALSE, adjust = FALSE)` da los mismos t), con statsmodels en Python y con el caso L = 0.
- **`probar_mi_E3.R` del profesor:** 15 de 15 OK con mi RUT, y sin ninguna falla con **los 60 RUT** de `carteras_E3.csv`.
- **Recálculo independiente en Python** (`verificacion/verificar_python.py`). Está escrito de otra forma: pandas, `merge_asof` para el dólar y la T-bill, `groupby().shift()` para los retornos, `numpy.lstsq` para la curva, `statsmodels` para Newey–West y `dateutil` para las fechas de cupón. Las **30 de 30** cifras coinciden con diferencia relativa menor a 10⁻¹² con mi RUT y con otros 9 RUT al azar, entre ellos uno terminado en K. Para repetirlo:
  ```
  Rscript herramienta_E3.R ../base_E3 21572201-5 salida
  python verificacion/verificar_python.py ../base_E3 21572201-5 salida/resultados_E3.csv
  ```
- **Chequeos de sentido:** la paridad put-call da 0 (−7·10⁻¹⁵); la binomial (1,9951) y Monte Carlo (2,0045, a 1,05 errores estándar) convergen a Black–Scholes (1,9935); la aproximación con duración y convexidad (−5,85 %) queda cerca del cambio real (−5,87 %); con L = 0 el t de Newey–West queda casi igual al clásico; y N_IS + N_OOS = días del D6.
- **La carpeta de datos no cambia:** comparé el md5 de los 13 archivos antes y después de correr. También probé rutas con espacios, una carpeta de salida que no existía y un RUT que no está (la herramienta se detiene con un mensaje claro).

## 7. Limitaciones

- **Splits que no están en `eventos_corporativos.csv`.** Hay 23 caídas de precio de exactamente 1/2 o 1/3 sin evento registrado. Una de ellas está en mi cartera: EMI4463 (GBNO), el 16-09-2022, que por regla cuenta como −67,6 % y le resta 2,9 % a la cartera ese día. La herramienta sigue la regla 6 del D4 al pie de la letra (k solo sale de los eventos), porque así se definen las cifras. `verificacion/sensibilidad_splits.R` mide cuánto cambian si se registraran: RET_ACUM +3,9 %, SIGMA_HIST −1,9 %, T_ALFA_NW de 1,27 a 1,32. Ninguna conclusión cambia.
- **Parámetros dados.** RiskMetrics y el GARCH del D4 y el D5 usan parámetros fijos, que no se estiman. En el D6, el GARCH estimado cae en la esquina de la grilla (α = 0,01, β = 0,50): con estos datos la volatilidad casi no se agrupa, y la grilla no permite bajar más.
- **Modelo simple de la cuota.** La opción es europea, con σ y r constantes. El collar y la put se valoran con modelo y no con precios de mercado.
- **Un solo factor.** El alfa se mide solo contra el índice equiponderado del mercado, sin otros factores.
- Si una base nueva trae un formato que no está previsto (por ejemplo, una unidad de plazo o una convención de tasa desconocida), la herramienta se detiene con un mensaje y no calcula con datos malos.

## 8. Qué partes hice con IA

Usé Claude (Anthropic) durante todo el curso, y los prompts principales con lo que revisé de cada respuesta están en `prompts_E3.md`.
- **Con IA:** el borrador del código de cada desafío (lector del D4, curva y opciones del D5, Newey–West y GARCH del D6), cómo unirlos en esta herramienta, el recálculo en Python y la redacción de este LEEME.
- **Revisado por mí:** cada regla contra su enunciado, con ejemplos de mi cartera; las trampas de los datos, que revisé abriendo los archivos; y las cifras, contra el recálculo independiente y la prueba del profesor.
- **No partí de ninguna pauta:** la herramienta usa mis programas del D4, D5 y D6. Las pautas del D4 y el D5 las usé **solo para verificar**. Con ellas alineé tres detalles que no cambian ninguna cifra de esta base: el p-valor como `1 - pchisq()`, el corte de 0,3 para decidir si una tasa viene en % y las fechas de cupón con `seq()`.

## Estructura del repositorio

```
herramienta_E3.R                  la herramienta (un solo archivo, R base)
LEEME.md                          este archivo
prompts_E3.md                     prompts principales y qué verifiqué
verificacion/verificar_python.py  recálculo independiente de las 30 métricas
verificacion/sensibilidad_splits.R  efecto de los splits sin registrar
verificacion/comparar_con_pautas.R  compara con las pautas del D4 y D5 (si las tiene)
verificacion/probar_mi_E3.R       prueba del contrato entregada por el profesor
datos/                            (vacía: aquí se pueden dejar los datos; git no los sube)
```
