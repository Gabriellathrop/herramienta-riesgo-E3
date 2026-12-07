# =============================================================================
# Compara herramienta_E3.R con las pautas comentadas del profesor (D4 y D5) sobre la misma base y el mismo RUT.
# Uso: Rscript verificacion/comparar_con_pautas.R <carpeta_datos> <RUT> <carpeta_con_las_pautas>
#   <carpeta_con_las_pautas> debe tener pauta_desafio4_comentada.R y pauta_desafio5_comentada.R (Webcursos;
#   no se suben al repositorio). No toca la carpeta de datos: trabaja en una copia temporal.
# Compara las 31 métricas y 9 indicadores del D4, las 35 métricas y 11 indicadores del D5 y el backtest día a día.
# =============================================================================
a <- commandArgs(TRUE)
if (length(a) < 3) stop("Uso: Rscript verificacion/comparar_con_pautas.R <carpeta_datos> <RUT> <carpeta_con_las_pautas>")
datos <- normalizePath(a[1]); rut <- a[2]; pautas <- normalizePath(a[3])
yo <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
herr <- normalizePath(file.path(dirname(yo), "..", "herramienta_E3.R"))
p4 <- file.path(pautas, "pauta_desafio4_comentada.R"); p5 <- file.path(pautas, "pauta_desafio5_comentada.R")
stopifnot(file.exists(p4), file.exists(p5))

tmp <- file.path(tempdir(), "con_pautas"); dir.create(tmp, showWarnings = FALSE)
invisible(file.copy(list.files(datos, full.names = TRUE), tmp, overwrite = TRUE))
ca <- read.csv(file.path(datos, "carteras_E3.csv"), colClasses = "character")
nr <- function(x) toupper(gsub("[^0-9Kk]", "", x))
ca <- ca[nr(ca$rut) == nr(rut), ]
if (!nrow(ca)) stop("El RUT no está en carteras_E3.csv")
write.csv(data.frame(id = ca$id, peso = as.numeric(ca$peso)), file.path(tmp, "cartera.csv"), row.names = FALSE)
run <- function(args) if (system2("Rscript", shQuote(args), stdout = FALSE) != 0) stop("Falló: ", paste(args, collapse = " "))
run(c(p4, tmp)); run(c(p5, tmp))
sal <- file.path(tmp, "salida_herramienta"); run(c(herr, datos, rut, sal))

comparar <- function(archivo_pauta, archivo_mio, nombre) {
  A <- read.csv(file.path(tmp, archivo_pauta)); B <- read.csv(file.path(sal, archivo_mio))
  stopifnot(identical(A[[1]], B[[1]]))
  d <- abs(A[[2]] - B[[2]]) / pmax(abs(A[[2]]), 1e-6)       # relativa (absoluta si la cifra es casi cero). El profesor tolera 1e-4; aquí se exige 1e-6
  cat(sprintf("%-14s %3d cifras | iguales: %3d | máx. diferencia relativa %.1e\n", nombre, nrow(A), sum(d < 1e-6), max(d)))
  if (any(d >= 1e-6)) print(data.frame(A[d >= 1e-6, ], mia = B[[2]][d >= 1e-6]))
  all(d < 1e-6)
}
ok <- c(comparar("riesgo.csv", "resultados_D4.csv", "D4 métricas"),
        comparar("calidad_datos.csv", "calidad_datos.csv", "D4 calidad"),
        comparar("resultados_D5.csv", "resultados_D5.csv", "D5 métricas"),
        comparar("calidad_tasas.csv", "calidad_tasas.csv", "D5 calidad"))
b1 <- read.csv(file.path(tmp, "backtest.csv")); b2 <- read.csv(file.path(sal, "backtest.csv"))
db <- max(abs(as.matrix(b1[, -1]) - as.matrix(b2[, -1])), na.rm = TRUE)
cat(sprintf("Backtest       %d días | máx. diferencia %.1e | mismos vacíos: %s\n", nrow(b1), db, identical(is.na(b1), is.na(b2))))
cat(if (all(ok) && db < 1e-12) "\nTODO IGUAL A LAS PAUTAS\n" else "\nHAY DIFERENCIAS\n")
