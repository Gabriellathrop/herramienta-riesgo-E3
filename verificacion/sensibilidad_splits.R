# =============================================================================
# Sensibilidad: ¿qué pasa con las 30 cifras si se registran los splits que faltan en eventos_corporativos.csv?
# Uso: Rscript verificacion/sensibilidad_splits.R <carpeta_datos> <RUT>
# No toca la carpeta de datos: copia la base a una carpeta temporal, agrega los splits detectados y corre
# herramienta_E3.R dos veces (base original y base con los splits). Escribe sensibilidad_splits.csv en la
# carpeta actual.
# Regla para detectar un split no registrado: entre dos filas seguidas del mismo emisor (ya con las reglas del
# D4) el precio cae a menos de 0,55 veces y ese día no hay evento. k = round(1 / razón). En los datos del
# examen las 23 caídas así quedan en 0,32-0,34 (k = 3) o 0,49-0,51 (k = 2); entre 0,36 y 0,48 no hay ninguna.
# =============================================================================
a <- commandArgs(TRUE)
if (length(a) < 2) stop("Uso: Rscript verificacion/sensibilidad_splits.R <carpeta_datos> <RUT>")
datos <- normalizePath(a[1]); rut <- a[2]
yo <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
herr <- normalizePath(file.path(dirname(yo), "..", "herramienta_E3.R"))

leer <- function(f, sep = ",", dec = ".") read.table(file.path(datos, f), sep = sep, dec = dec, header = TRUE,
                                                     colClasses = "character", quote = "\"", comment.char = "")
scl <- leer("precios_SCL.csv", ";"); nyc <- leer("precios_NYC.csv")
P <- rbind(data.frame(f = as.Date(scl$fecha, "%d/%m/%Y"), t = scl$ticker, p = as.numeric(sub(",", ".", scl$cierre)), v = as.numeric(scl$version)),
           data.frame(f = as.Date(nyc$date), t = nyc$ticker, p = as.numeric(nyc$close), v = as.numeric(nyc$version)))
P <- P[order(P$t, P$f, -P$v), ]; P <- P[!duplicated(P[, c("t", "f")]), ]
m <- leer("maestro_emisores.csv"); m$desde <- as.Date(m$desde); m$hasta <- as.Date(sub("9999", "2999", m$hasta))
P$id <- NA_character_
for (j in seq_len(nrow(m))) { s <- P$t == m$ticker[j] & P$f >= m$desde[j] & P$f <= m$hasta[j]; P$id[s] <- m$id[j] }
sal <- leer("salidas_de_bolsa.csv", ";"); P$ult <- as.Date(sal$ultimo_dia[match(P$id, sal$id)])
P <- P[!is.na(P$id) & (is.na(P$ult) | P$f <= P$ult), ]
P <- P[order(P$id, P$f), ]
ev <- leer("eventos_corporativos.csv")
mismo <- c(FALSE, P$id[-1] == P$id[-nrow(P)])
razon <- c(NA, P$p[-1] / P$p[-nrow(P)]); razon[!mismo] <- NA
sin_ev <- !(paste(P$t, P$f) %in% paste(ev$ticker, ev$fecha))
s <- which(razon < 0.55 & sin_ev)
nuevos <- data.frame(ticker = P$t[s], fecha = format(P$f[s]), tipo = "SPLIT", valor = round(1 / razon[s]))
cat("Splits sin registrar detectados:", nrow(nuevos), "\n")
print(data.frame(id = P$id[s], nuevos[, c("ticker", "fecha", "valor")], razon = round(razon[s], 4)), row.names = FALSE)

tmp <- file.path(tempdir(), "base_con_splits"); dir.create(tmp, showWarnings = FALSE)
invisible(file.copy(list.files(datos, full.names = TRUE), tmp, overwrite = TRUE))
write.table(rbind(ev, nuevos), file.path(tmp, "eventos_corporativos.csv"), sep = ",", row.names = FALSE, quote = FALSE)
correr <- function(d, s) {
  st <- system2("Rscript", c(shQuote(herr), shQuote(d), shQuote(rut), shQuote(s)), stdout = FALSE)
  if (st != 0) stop("Falló herramienta_E3.R con ", d)
  read.csv(file.path(s, "resultados_E3.csv"))
}
r0 <- correr(datos, file.path(tempdir(), "s0")); r1 <- correr(tmp, file.path(tempdir(), "s1"))
out <- data.frame(metrica = r0$metrica, original = r0$valor, con_splits = r1$valor,
                  cambio_pct = ifelse(r0$valor != 0, 100 * (r1$valor / r0$valor - 1), NA))
write.csv(out, "sensibilidad_splits.csv", row.names = FALSE)
print(transform(out, original = signif(original, 6), con_splits = signif(con_splits, 6), cambio_pct = round(cambio_pct, 2)), row.names = FALSE)
