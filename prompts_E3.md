# Prompts principales y qué verifiqué de cada respuesta (E3 – Parte B)

Gabriel Lathrop · RUT 21572201-5 · IA usada: Claude (Anthropic), en un proyecto con todos los enunciados, bases y programas del curso.

Los prompts van textuales. La herramienta reutiliza el código en R de mis desafíos 4, 5 y 6, que también hice con IA y verifiqué en su momento.

---

## 1. Examen E3 (7-dic-2026): unir las piezas en una herramienta

**Prompt (textual):**
> Te he adjuntado el examen de programación en base a lo que hemos trabajado todo el curso durante todo el semestre en este proyecto. Quiero que tomes en cuenta todos los archivos que te he ido adjuntando en el contexto, todos lo desafios que hemos realizado y todo lo que ha subido el profesor para poder realizar esta entrega. […] Tal como en los desafios, revisa las bases, establece cuales son los errores, corrige los errores, y haz el desafio final del examen. […] Quiero que trabajes de la forma más estructurada y metodica posible. Comentame si te falta algún dato, archivo, etc

**Qué hizo la IA:** revisó los 13 archivos y armó `herramienta_E3.R` a partir de mis `desafio4.R`, `desafio5.R` y `desafio6.R`, con un lector común que lee los precios una sola vez. También escribió un recálculo en Python y un script de sensibilidad.

**Qué verifiqué:**
- **Las trampas de la base nueva, abriendo los archivos.** Encontré 20.298 pares fecha–ticker repetidos, a veces con la versión 2 antes que la 1. También 24 emisores con cambio de ticker (uno es mío: EMI0353, que antes se llamaba GOBD), 162 días sin tipo de cambio y 1.799 filas posteriores a una salida de bolsa (en mi cartera salen EMI4758 por OPA y EMI2631 por quiebra). En las tasas hay 3 versiones viejas, 3 stale, 9 tasas en % y una nota del proveedor que dice "todo continua", aunque hay tres convenciones. El bono BF01 ya había vencido. La T-bill viene en `mm/dd/aaaa` y desordenada, con 148 puntos. Los parámetros también cambiaron respecto de los desafíos: α = 0,975, ventana 300 e inicio 2015-06-01.
- **Que cada pieza use SUS parámetros.** El D4 usa `parametros_riesgo.csv`; el D5 tiene su propio inicio, ventana y GARCH (0,10/0,85); el D6 usa α = 0,95 y λ = 0,90.
- **`probar_mi_E3.R`:** 15/15 OK con mi RUT y sin fallas con los 60 RUT.
- **El recálculo en Python** da 30/30 cifras iguales (diferencia < 10⁻¹²) con mi RUT y con otros 9.
- **Error que encontré en lo que venía de la IA:** el lector de la T-bill del D6 tenía un criterio de respaldo para decidir entre mes/día y día/mes que premiaba las "fechas más ordenadas". Eso suponía que el archivo venía en orden. En el examen la T-bill viene **desordenada**, así que ese criterio no sirve: lo saqué y dejé solo el de los fines de semana. Acá no cambia la cifra, porque 2.231 fechas tienen el segundo número > 12 y eso ya decide que es `mm/dd`. Pero con otro archivo sí podría haber leído mal las fechas.
- **Un error de la IA que venía de los desafíos:** en la clase 5 la IA había calculado el rendimiento por dividendo q con una fórmula distinta a la del enunciado del D5 (diferencia de logaritmos en vez de ln(1 + Σ dₜ) de los últimos 252 días). Lo corregí comparando el código con la definición, y la herramienta usa la fórmula del enunciado, igual que la pauta del D5.
- **Los splits sin evento.** Le pedí medir qué pasa si se registraran. Son 23 en el mercado y uno en mi cartera (EMI4463, 16-09-2022). Decidí seguir la regla 6 del D4 al pie de la letra y documentarlo como limitación.

## 1b. Examen E3: verificación contra las pautas del profesor

**Prompt (textual):**
> La pauta comentada del desafio 6 nunca la subio. Quiero que vuelvas a revisar todo y que hagas el memo más completo de todos. Y que todo lo que sea en r tiene que correr y estar completamente alineado con lo que pide el profesor para obtener los 35 puntos de la entrega

(Le adjunté `pauta_desafio4_comentada.R` y `pauta_desafio5_comentada.R`).

**Qué verifiqué:**
- Corrí las dos pautas sobre la base del examen con mi cartera y comparé cifra por cifra. Las 31 + 9 cifras del D4, las 35 + 11 del D5 y el backtest día a día salieron iguales (diferencia relativa máxima de 10⁻⁹; el profesor tolera 10⁻⁴), y lo repetí con los 60 RUT. Quedó en `verificacion/comparar_con_pautas.R`.
- La pauta del D4 confirma que el split solo sale de `eventos_corporativos.csv`, así que los 23 splits sin registrar quedan como limitación y no se corrigen.
- Alineé con la pauta tres detalles que en esta base no cambian nada, pero que en casos extremos sí podrían: el p-valor `1 - pchisq()` (la IA había usado `lower.tail = FALSE`, que difiere cuando el p-valor es casi cero), el corte de escala de las tasas (la pauta usa > 0,3; la IA había propuesto ≥ 0,25 más una comparación con los plazos vecinos) y las fechas de cupón con `seq()`.
- Al correr la comparación en mi Mac, la convexidad difería de la pauta en la novena cifra decimal (10⁻⁹, muy bajo la tolerancia de 10⁻⁴). La causa: la IA había escrito un término de la curva NSS como `-expm1(-x)/x` y la pauta como `(1-exp(-x))/x`. Son iguales en matemática, pero el procesador del Mac los redondea distinto. Lo cambié a la forma de la pauta. En mi Mac queda una diferencia de 10⁻⁹, que es redondeo de la máquina y está 100.000 veces bajo la tolerancia; ninguna cifra de `resultados_E3.csv` cambió.
- Para el D6, que no tiene pauta, comparé los t de Newey–West con el paquete `sandwich` (`prewhite = FALSE, adjust = FALSE`): iguales al último decimal.

---

**Resumen:** la IA escribió los borradores del código en R y los recálculos. Yo verifiqué cada regla contra el enunciado con ejemplos de mi cartera, abrí los archivos para buscar las trampas y comparé las cifras con un cálculo independiente antes de aceptar cualquier número.
