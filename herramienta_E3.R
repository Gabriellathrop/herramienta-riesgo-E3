# =============================================================================
# FIN443 Programación en Finanzas (UAI 2026) · Examen E3, Parte B
# Herramienta de riesgo: une los desafíos 4, 5 y 6 en un solo comando.
# Autor: Gabriel Lathrop
# -----------------------------------------------------------------------------
# Uso:
#   Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
#   Ejemplo: Rscript herramienta_E3.R ../base_E3 21572201-5 salida
#
# Lee las bases crudas de <carpeta_datos> (no las modifica), toma la cartera del
# <RUT> en carteras_E3.csv y escribe en <carpeta_salida>:
#   resultados_E3.csv  (metrica,valor: las 30 métricas del examen, en orden)
#   resultados_D4.csv, calidad_datos.csv, backtest.csv     (pieza D4 completa)
#   resultados_D5.csv, calidad_tasas.csv                    (pieza D5 completa)
#   resultados_D6.csv, calidad_D6.csv                       (pieza D6 completa)
#   cartera_usada.csv, retornos_diarios.csv, registro.txt
# Solo R base (sin paquetes). No usa rutas fijas.
# =============================================================================

t_inicio <- Sys.time()

# =============================================================================
# 0. ARGUMENTOS
# =============================================================================
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3) {
  stop("Uso: Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>", call. = FALSE)
}
CARPETA_DATOS <- normalizePath(args[1], mustWork = FALSE)
RUT           <- args[2]
CARPETA_SAL   <- args[3]
# También acepta el zip tal como se descarga (base_E3.zip): se descomprime en una carpeta temporal
if (!dir.exists(CARPETA_DATOS) && file.exists(CARPETA_DATOS) && grepl("\\.zip$", CARPETA_DATOS, ignore.case = TRUE)) {
  tmp_zip <- file.path(tempdir(), "datos_E3"); unzip(CARPETA_DATOS, exdir = tmp_zip); CARPETA_DATOS <- tmp_zip
}
if (!dir.exists(CARPETA_DATOS)) stop("No existe la carpeta de datos: ", args[1], call. = FALSE)

ARCHIVOS <- c("maestro_emisores.csv", "precios_SCL.csv", "precios_NYC.csv", "tipo_cambio.csv",
              "eventos_corporativos.csv", "salidas_de_bolsa.csv", "parametros_riesgo.csv",
              "tasas_mercado.csv", "bonos_fondo.csv", "parametros_D5.csv",
              "tbill_3m.csv", "parametros_D6.csv", "carteras_E3.csv")
# Si los archivos no están directo en la carpeta (p. ej. el zip se descomprimió dentro de una subcarpeta),
# se busca la subcarpeta que tenga maestro_emisores.csv.
if (!file.exists(file.path(CARPETA_DATOS, "maestro_emisores.csv"))) {
  cand <- list.files(CARPETA_DATOS, pattern = "^maestro_emisores\\.csv$", recursive = TRUE, full.names = TRUE)
  if (length(cand)) CARPETA_DATOS <- dirname(cand[1])
}
faltan <- ARCHIVOS[!file.exists(file.path(CARPETA_DATOS, ARCHIVOS))]
if (length(faltan)) stop("Faltan en la carpeta de datos: ", paste(faltan, collapse = ", "), call. = FALSE)
ruta <- function(f) file.path(CARPETA_DATOS, f)

dir.create(CARPETA_SAL, recursive = TRUE, showWarnings = FALSE)
if (!dir.exists(CARPETA_SAL)) stop("No pude crear la carpeta de salida: ", CARPETA_SAL, call. = FALSE)
if (normalizePath(CARPETA_SAL) == CARPETA_DATOS) stop("La carpeta de salida no puede ser la de datos.", call. = FALSE)
salida <- function(f) file.path(CARPETA_SAL, f)

LOG <- character(0)
msg <- function(...) { s <- paste0(...); LOG <<- c(LOG, s); cat(s, "\n", sep = "") }

# =============================================================================
# 1. HERRAMIENTAS DE LECTURA (cada archivo trae su formato: separador, decimal, fecha)
# =============================================================================
limpiar_txt <- function(x) toupper(trimws(gsub("\"", "", x)))
sin_tildes <- function(x) {
  de <- c("\xc3\xa1", "\xc3\xa9", "\xc3\xad", "\xc3\xb3", "\xc3\xba", "\xc3\xb1", "\xc3\x81", "\xc3\x89", "\xc3\x8d",
          "\xc3\x93", "\xc3\x9a", "\xc3\x91", "\xe1", "\xe9", "\xed", "\xf3", "\xfa", "\xf1", "\xc1", "\xc9", "\xcd", "\xd3", "\xda", "\xd1")
  a  <- c("a", "e", "i", "o", "u", "n", "A", "E", "I", "O", "U", "N", "a", "e", "i", "o", "u", "n", "A", "E", "I", "O", "U", "N")
  x <- as.character(x)
  for (j in seq_along(de)) x <- gsub(de[j], a[j], x, fixed = TRUE, useBytes = TRUE)
  x
}
clave_txt <- function(x) tolower(gsub("[^A-Za-z0-9]", "", sin_tildes(x), useBytes = TRUE))

detectar_sep <- function(linea) {
  n <- sapply(c(";", ",", "\t"), function(s) lengths(regmatches(linea, gregexpr(s, linea, fixed = TRUE))))
  names(which.max(n))
}
# ¿Decimal con coma? Si algún valor tiene coma, sí (y los puntos son de miles).
# Sin comas: los puntos son de miles solo si TODOS tienen forma 1.234.567 y el archivo usa ";".
decimal_es_coma <- function(x, sep) {
  x <- trimws(gsub("\"", "", x[!is.na(x)]))
  if (any(grepl(",", x, fixed = TRUE))) return(TRUE)
  con_punto <- x[grepl(".", x, fixed = TRUE)]
  sep == ";" && length(con_punto) > 0 && all(grepl("^-?\\d{1,3}(\\.\\d{3})+$", con_punto))
}
a_numero <- function(x, coma) {
  x <- trimws(gsub("\"", "", x))
  x[x %in% c("", "NA", "NaN", "nan", "-", "#N/A", "null", "NULL")] <- NA
  if (coma) { x <- gsub(".", "", x, fixed = TRUE); x <- sub(",", ".", x, fixed = TRUE) }
  else x <- gsub(",", "", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}
# Fecha -> número de días. Acepta aaaa-mm-dd, aaaa/mm/dd, dd/mm/aaaa, dd-mm-aaaa, dd.mm.aaaa.
a_dia <- function(x) {
  u <- unique(x)
  s <- sub("[ T].*$", "", trimws(gsub("\"", "", u)))
  s <- gsub("[/.]", "-", s)
  f <- rep(NA_real_, length(s))
  ymd <- grepl("^\\d{4}-\\d{1,2}-\\d{1,2}$", s)
  dmy <- grepl("^\\d{1,2}-\\d{1,2}-\\d{4}$", s)
  f[ymd] <- as.numeric(as.Date(s[ymd], format = "%Y-%m-%d"))
  f[dmy] <- as.numeric(as.Date(s[dmy], format = "%d-%m-%Y"))
  f[match(x, u)]
}
dia_a_texto <- function(d) format(as.Date(d, origin = "1970-01-01"))

# Archivo chico -> data.frame de texto. Salta líneas vacías y comentarios (#) y quita el BOM.
leer_chico <- function(archivo) {
  lin <- readLines(archivo, warn = FALSE, encoding = "UTF-8")
  lin <- sub("^\xef\xbb\xbf", "", lin, useBytes = TRUE)
  lin <- lin[trimws(lin) != "" & !grepl("^\\s*#", lin)]
  sep <- detectar_sep(lin[1])
  df <- read.table(text = lin, sep = sep, header = TRUE, quote = "\"", colClasses = "character",
                   strip.white = TRUE, na.strings = character(0), fill = TRUE, comment.char = "", check.names = FALSE)
  names(df) <- tolower(trimws(gsub("\"", "", names(df))))
  attr(df, "sep") <- sep
  df
}
col_num <- function(df, col) a_numero(df[[col]], decimal_es_coma(df[[col]], attr(df, "sep")))
buscar_col <- function(df, opciones) {
  nm <- clave_txt(names(df)); i <- which(nm %in% clave_txt(opciones))[1]
  if (is.na(i)) stop("No encuentro la columna ", opciones[1], call. = FALSE); names(df)[i]
}
# Filas de datos "tal como vienen" (líneas menos el encabezado)
contar_filas <- function(archivo) {
  con <- file(archivo, "rb"); on.exit(close(con))
  n <- 0; ultimo <- as.raw(10)
  repeat {
    b <- readBin(con, "raw", 64 * 1024^2)
    if (!length(b)) break
    n <- n + sum(b == as.raw(10)); ultimo <- b[length(b)]
  }
  n + (ultimo != as.raw(10)) - 1
}
# Archivo de precios: scan() con solo fecha, ticker, cierre y versión
leer_precios <- function(archivo) {
  enc <- sub("^\xef\xbb\xbf", "", readLines(archivo, n = 1, warn = FALSE), useBytes = TRUE)
  sep <- detectar_sep(enc)
  nm <- tolower(trimws(gsub("\"", "", strsplit(enc, sep, fixed = TRUE)[[1]])))
  buscar <- function(opc) { i <- which(nm %in% opc)[1]; if (is.na(i)) stop("En ", archivo, " no encuentro la columna ", opc[1], call. = FALSE); i }
  i_f <- buscar(c("fecha", "date")); i_t <- buscar(c("ticker", "nemo", "symbol"))
  i_c <- buscar(c("cierre", "close", "precio", "price")); i_v <- buscar(c("version", "vers"))
  leer <- function(tipo_num, dec) {
    what <- rep(list(NULL), length(nm))
    what[[i_f]] <- ""; what[[i_t]] <- ""; what[[i_c]] <- tipo_num; what[[i_v]] <- tipo_num
    scan(archivo, what = what, sep = sep, dec = dec, skip = 1, quiet = TRUE, quote = "\"",
         fill = TRUE, blank.lines.skip = TRUE, strip.white = TRUE, na.strings = c("NA", ""), multi.line = FALSE)
  }
  dec <- if (sep == ";") "," else "."
  x <- tryCatch(leer(0, dec), error = function(e) NULL)
  if (is.null(x)) {                                   # separador de miles u otra rareza: se lee como texto
    x <- leer("", ".")
    coma <- decimal_es_coma(head(x[[i_c]], 200000), sep)
    x[[i_c]] <- a_numero(x[[i_c]], coma); x[[i_v]] <- a_numero(x[[i_v]], coma)
  }
  cierre <- x[[i_c]]; ver <- x[[i_v]]; fe <- x[[i_f]]; ti <- x[[i_t]]; rm(x)
  ut <- unique(ti); cod <- match(ti, ut); rm(ti)
  dia <- as.integer(a_dia(fe)); rm(fe)
  list(dia = dia, cod = cod, dicc = ut, cierre = cierre, version = ver)
}

# =============================================================================
# 2. CARTERA DEL RUT (carteras_E3.csv: rut,id,peso)
# =============================================================================
normalizar_rut <- function(x) toupper(gsub("[^0-9Kk]", "", x))      # 21.572.201-5 = 21572201-5 = 215722015
leer_cartera <- function(rut) {
  ca <- leer_chico(ruta("carteras_E3.csv"))
  cr <- buscar_col(ca, "rut")
  todos <- normalizar_rut(ca[[cr]])
  sel <- todos == normalizar_rut(rut)
  if (!any(sel)) {                                                  # RUT escrito sin dígito verificador
    cuerpo <- sub(".$", "", todos)
    if (length(unique(todos[cuerpo == normalizar_rut(rut)])) == 1) sel <- cuerpo == normalizar_rut(rut)
  }
  if (!any(sel)) stop("El RUT ", rut, " no está en carteras_E3.csv", call. = FALSE)
  cart <- data.frame(id = limpiar_txt(ca[[buscar_col(ca, "id")]][sel]),
                     peso = col_num(ca, buscar_col(ca, "peso"))[sel], stringsAsFactors = FALSE)
  if (anyDuplicated(cart$id)) cart <- aggregate(peso ~ id, cart, sum)          # (por si un id se repite)
  cart
}

# =============================================================================
# 3. LECTOR DEL D4: las seis bases + la cartera (reglas 1 a 8 del D4)
# =============================================================================
leer_bases <- function(cart) {
  m <- leer_chico(ruta("maestro_emisores.csv"))
  maestro <- data.frame(id = limpiar_txt(m$id), ticker = limpiar_txt(m$ticker), bolsa = limpiar_txt(m$bolsa),
                        moneda = if (!is.null(m$moneda)) limpiar_txt(m$moneda) else NA,
                        desde = a_dia(m$desde), hasta = a_dia(m$hasta), stringsAsFactors = FALSE)
  maestro$hasta[is.na(maestro$hasta)] <- Inf
  maestro$desde[is.na(maestro$desde)] <- -Inf
  e <- leer_chico(ruta("eventos_corporativos.csv"))
  eventos <- data.frame(ticker = limpiar_txt(e$ticker), dia = a_dia(e$fecha), tipo = limpiar_txt(e$tipo),
                        valor = col_num(e, "valor"), stringsAsFactors = FALSE)
  s <- leer_chico(ruta("salidas_de_bolsa.csv"))
  salidas <- data.frame(id = limpiar_txt(s$id), ultimo = a_dia(s$ultimo_dia), rfin = col_num(s, "retorno_final"),
                        stringsAsFactors = FALSE)
  tcx <- leer_chico(ruta("tipo_cambio.csv"))
  tc <- data.frame(dia = a_dia(tcx[[1]]), x = col_num(tcx, names(tcx)[2]))
  tc <- tc[!is.na(tc$dia) & is.finite(tc$x) & tc$x > 0, ]
  tc <- tc[order(tc$dia), ]; tc <- tc[!duplicated(tc$dia, fromLast = TRUE), ]
  scl <- leer_precios(ruta("precios_SCL.csv")); invisible(gc())
  nyc <- leer_precios(ruta("precios_NYC.csv")); invisible(gc())
  filas <- c(SCL = contar_filas(ruta("precios_SCL.csv")), NYC = contar_filas(ruta("precios_NYC.csv")))
  dicc <- unique(c(scl$dicc, nyc$dicc))
  prec <- list(dia = c(scl$dia, nyc$dia), cod = c(match(scl$dicc, dicc)[scl$cod], match(nyc$dicc, dicc)[nyc$cod]),
               dicc = dicc, p = c(scl$cierre, nyc$cierre), v = c(scl$version, nyc$version))
  rm(scl, nyc); invisible(gc())
  list(cart = cart, maestro = maestro, eventos = eventos, salidas = salidas, tc = tc, prec = prec, filas = filas)
}

# Retorno diario de la cartera (separado en precio y dividendo) y del índice de mercado.
#   Regla 6 del D4: r_t = [(P_t k_t + D_t)/X_t] / [P_t'/X_t'] - 1  =  r_precio + d_t
#   r_precio = (P_t k_t / X_t)/(P_t'/X_t') - 1   (la cuota del D5: con splits y tipo de cambio, sin dividendo)
#   d_t      = (D_t / X_t)/(P_t'/X_t')           (la parte que viene del dividendo)
construir <- function(D) {
  pr <- D$prec; mae <- D$maestro
  # Regla 1: días del fondo = todas las fechas de ambos archivos
  u_l <- limpiar_txt(pr$dicc); dicc <- unique(c(u_l, mae$ticker, D$eventos$ticker))
  tk <- match(u_l, dicc)[pr$cod]
  tk[is.na(pr$cod) | !nzchar(u_l)[pr$cod]] <- NA
  ok <- !is.na(pr$dia) & !is.na(tk)
  dias <- sort(unique(pr$dia[ok])); nd <- length(dias)
  # Regla 2: filas corregidas -> la versión más alta por par fecha-ticker (empate: la última del archivo)
  idx <- which(ok); rm(ok)
  clave <- tk[idx] * (nd + 1) + match(pr$dia[idx], dias)
  vv <- -as.numeric(pr$v[idx]); vv[is.na(vv)] <- Inf
  o <- order(clave, vv, -idx, method = "radix"); rm(vv)
  dup <- duplicated(clave[o]); rm(clave)
  pares_dup <- sum(dup)
  q <- idx[o][!dup]; rm(o, dup, idx); invisible(gc())
  tkq <- tk[q]; diaq <- pr$dia[q]; pq <- pr$p[q]; rm(q, tk); invisible(gc())
  # Regla 3: ticker -> id según vigencia (desde <= fecha <= hasta)
  ids <- unique(mae$id); nid <- length(ids)
  mae$tk <- match(mae$ticker, dicc); mae$ii <- match(mae$id, ids)
  mapear <- function(tkx, dia, M) {
    M <- M[!is.na(M$tk), ]
    BIG <- 4e6; ini <- M$tk * BIG + pmax(M$desde, -1e6); o2 <- order(ini); M <- M[o2, ]; ini <- ini[o2]
    pos <- findInterval(tkx * BIG + dia, ini)
    res <- rep(NA_integer_, length(tkx)); okp <- which(pos > 0 & !is.na(tkx))
    pp <- pos[okp]
    bien <- M$tk[pp] == tkx[okp] & dia[okp] <= M$hasta[pp]
    res[okp[bien]] <- M$ii[pp[bien]]
    res
  }
  iiq <- mapear(tkq, diaq, mae)
  sin_id <- sum(is.na(iiq))
  # Regla 4: salidas de bolsa. Las filas posteriores a ultimo_dia no cuentan
  sal <- D$salidas; sal$ii <- match(sal$id, ids)
  ult <- rep(NA_real_, nid); ult[sal$ii[!is.na(sal$ii)]] <- sal$ultimo[!is.na(sal$ii)]
  post <- !is.na(iiq) & !is.na(ult[iiq]) & diaq > ult[iiq]
  filas_post <- sum(post)
  malos <- !is.na(iiq) & !post & (!is.finite(pq) | pq <= 0)          # precios vacíos, 0 o negativos
  keep <- which(!is.na(iiq) & !post & !malos); n_malos <- sum(malos); rm(post, malos)
  keep <- keep[order(iiq[keep], diaq[keep], method = "radix")]       # por emisor y fecha (los archivos vienen desordenados)
  F <- list(ii = iiq[keep], dia = diaq[keep], p = pq[keep])
  rm(keep, iiq, diaq, pq, tkq); invisible(gc())
  F$di <- match(F$dia, dias); n <- length(F$p)
  # Regla 5: tipo de cambio de cada día = último disponible en o antes de ese día
  tc <- D$tc; pos <- findInterval(dias, tc$dia)
  if (any(pos == 0)) msg("AVISO: hay días del fondo antes del primer tipo de cambio; se usa el primero disponible")
  Xd <- tc$x[pmax(pos, 1)]
  dias_sin_tc <- sum(!(dias %in% tc$dia))
  moneda <- mae$moneda[match(ids, mae$id)]; bolsa <- mae$bolsa[match(ids, mae$id)]
  en_clp <- if (all(is.na(moneda))) bolsa == "SCL" else (!is.na(moneda) & moneda == "CLP")
  X <- rep(1, n); X[en_clp[F$ii]] <- Xd[F$di[en_clp[F$ii]]]
  # Eventos: al id vigente en su fecha y a la fila de ese emisor ese día (si no tiene fila, a la siguiente)
  ev <- D$eventos
  ev$ii <- mapear(match(ev$ticker, dicc), ev$dia, mae)
  BIG <- 4e6; k2 <- F$ii * BIG + F$dia
  ev$pos <- NA_integer_
  e_ok <- !is.na(ev$ii) & !is.na(ev$dia) & is.finite(ev$valor)
  pp <- findInterval(ev$ii[e_ok] * BIG + ev$dia[e_ok] - 0.5, k2) + 1
  pp[pp > n] <- NA; pp[!is.na(pp) & F$ii[pmin(pp, n)] != ev$ii[e_ok]] <- NA
  ev$pos[e_ok] <- pp
  k <- rep(1, n); Dv <- rep(0, n)
  es_split <- ev$tipo == "SPLIT" & !is.na(ev$pos); es_div <- grepl("^DIVIDEND", ev$tipo) & !is.na(ev$pos)
  for (j in which(es_split)) k[ev$pos[j]] <- k[ev$pos[j]] * ev$valor[j]
  if (any(es_div)) { a <- rowsum(ev$valor[es_div], ev$pos[es_div]); Dv[as.integer(rownames(a))] <- Dv[as.integer(rownames(a))] + a[, 1] }
  # Regla 6: retorno en USD entre filas consecutivas del mismo emisor, asignado al día t
  abajo <- F$p / X
  r_p <- r_d <- rep(NA_real_, n)
  i <- which(F$ii[-1] == F$ii[-n]) + 1L
  r_p[i] <- (F$p[i] * k[i] / X[i]) / abajo[i - 1L] - 1
  r_d[i] <- (Dv[i] / X[i]) / abajo[i - 1L]
  r_t <- r_p + r_d
  conr <- !is.na(r_t)
  # Retorno final de las salidas: el primer día hábil del fondo después de ultimo_dia (es parte del precio)
  sal$dentrega <- findInterval(sal$ultimo, dias) + 1
  sal <- sal[!is.na(sal$ultimo) & sal$dentrega <= nd, ]
  # Regla 7: cartera con pesos fijos (rebalanceo diario); sin fila ese día -> retorno 0
  cart <- D$cart; cart$ii <- match(cart$id, ids)
  if (anyNA(cart$ii)) msg("AVISO: emisores de la cartera que no están en el maestro: ", paste(cart$id[is.na(cart$ii)], collapse = ", "))
  w <- rep(0, nid); w[cart$ii[!is.na(cart$ii)]] <- cart$peso[!is.na(cart$ii)]
  rp <- numeric(nd); rd <- numeric(nd)
  sel <- conr & w[F$ii] != 0
  if (any(sel)) {
    a <- rowsum(cbind(w[F$ii[sel]] * r_p[sel], w[F$ii[sel]] * r_d[sel]), F$di[sel])
    rp[as.integer(rownames(a))] <- a[, 1]; rd[as.integer(rownames(a))] <- a[, 2]
  }
  sc <- sal[!is.na(sal$ii), ]; sc <- sc[w[sc$ii] != 0, ]
  for (j in seq_len(nrow(sc))) rp[sc$dentrega[j]] <- rp[sc$dentrega[j]] + w[sc$ii[j]] * sc$rfin[j]
  # Regla 8: índice = promedio simple de todos los emisores con retorno ese día + las salidas de ese día
  suma <- numeric(nd)
  a <- rowsum(r_t[conr], F$di[conr]); suma[as.integer(rownames(a))] <- a[, 1]
  cuenta <- tabulate(F$di[conr], nd)
  for (j in seq_len(nrow(sal))) { suma[sal$dentrega[j]] <- suma[sal$dentrega[j]] + sal$rfin[j]; cuenta[sal$dentrega[j]] <- cuenta[sal$dentrega[j]] + 1 }
  rmk <- ifelse(cuenta > 0, suma / pmax(cuenta, 1), 0)
  # Indicadores de calidad (los del D4)
  en_cart <- !is.na(ev$ii) & w[pmax(1, ifelse(is.na(ev$ii), 1, ev$ii))] != 0
  calidad <- c(FILAS_SCL = D$filas[["SCL"]], FILAS_NYC = D$filas[["NYC"]], DIAS_FONDO = nd,
               PARES_DUPLICADOS = pares_dup,
               EMISORES_CON_CAMBIO_TICKER = sum(tapply(mae$ticker, mae$id, function(x) length(unique(x))) > 1),
               DIAS_FONDO_SIN_TC = dias_sin_tc, FILAS_POST_SALIDA = filas_post,
               SPLITS_CARTERA = sum(en_cart & ev$tipo == "SPLIT"), DIVIDENDOS_CARTERA = sum(en_cart & grepl("^DIVIDEND", ev$tipo)))
  info <- list(filas_sin_id = sin_id, precios_invalidos = n_malos, eventos_sin_fila = sum(!is.na(ev$ii) & is.na(ev$pos)),
               eventos_sin_id = sum(is.na(ev$ii)),
               salidas_cartera = sc[, c("id", "ultimo", "rfin", "dentrega")],
               cart_bolsa = table(bolsa[cart$ii[!is.na(cart$ii)]]))
  list(dias = dias, rp_precio = rp, rp_div = rd, rp = rp + rd, rm = rmk, calidad = calidad, info = info)
}

# =============================================================================
# 4. PIEZA D4: riesgo y backtest del VaR (parametros_riesgo.csv)
# =============================================================================
leer_par_D4 <- function() {
  p <- leer_chico(ruta("parametros_riesgo.csv"))
  list(alfa = col_num(p, "alfa")[1], ventana = as.integer(round(col_num(p, "ventana")[1])),
       inicio = a_dia(p$inicio[1]), lambda = col_num(p, "lambda")[1],
       ga = col_num(p, "garch_alfa")[1], gb = col_num(p, "garch_beta")[1])
}
xlogy <- function(x, y) ifelse(x == 0, 0, x * log(y))            # 0 · ln 0 = 0
kupiec <- function(I, p) {
  T <- length(I); x <- sum(I); ph <- x / T
  LR <- -2 * ((xlogy(T - x, 1 - p) + xlogy(x, p)) - (xlogy(T - x, 1 - ph) + xlogy(x, ph)))
  c(LR = LR, p = 1 - pchisq(LR, 1))            # como la pauta del D4
}
christoffersen <- function(I, p) {
  a <- I[-length(I)]; b <- I[-1]
  n00 <- sum(a == 0 & b == 0); n01 <- sum(a == 0 & b == 1); n10 <- sum(a == 1 & b == 0); n11 <- sum(a == 1 & b == 1)
  p01 <- if (n00 + n01 > 0) n01 / (n00 + n01) else 0
  p11 <- if (n10 + n11 > 0) n11 / (n10 + n11) else 0
  p1 <- (n01 + n11) / (n00 + n01 + n10 + n11)
  l0 <- xlogy(n00 + n10, 1 - p1) + xlogy(n01 + n11, p1)
  l1 <- xlogy(n00, 1 - p01) + xlogy(n01, p01) + xlogy(n10, 1 - p11) + xlogy(n11, p11)
  LRi <- -2 * (l0 - l1); K <- kupiec(I, p)
  LRcc <- K[["LR"]] + LRi
  c(LR_ind = LRi, p_ind = 1 - pchisq(LRi, 1), LR_cc = LRcc, p_cc = 1 - pchisq(LRcc, 2))
}

calcular_D4 <- function(rp, rm_, dias, par) {
  a <- par$alfa; v <- par$ventana; lam <- par$lambda; ga <- par$ga; gb <- par$gb
  m <- dias >= par$inicio
  r <- rp[m]; rmk <- rm_[m]; f <- dias[m]; L <- -r; n <- length(L); z <- qnorm(a); pv <- 1 - a
  # Toda la muestra
  VH <- quantile(L, a, type = 7, names = FALSE); EH <- mean(L[L >= VH])
  VN <- -mean(r) + sd(r) * z; EN <- -mean(r) + sd(r) * dnorm(z) / (1 - a)
  # Backtest t = v+1..n con las v pérdidas anteriores
  t_bt <- if (n > v) (v + 1):n else integer(0)
  vh <- eh <- vn <- rep(NA_real_, n)
  for (t in t_bt) { Lw <- L[(t - v):(t - 1)]
    vh[t] <- quantile(Lw, a, type = 7, names = FALSE); eh[t] <- mean(Lw[Lw >= vh[t]])
    vn[t] <- mean(Lw) + sd(Lw) * z }
  # RiskMetrics y GARCH(1,1) con parámetros dados, desde la varianza muestral de r_1..r_v
  s2 <- g2 <- rep(NA_real_, n); om <- NA
  if (n > v) { s2[v + 1] <- var(r[1:v]); g2[v + 1] <- s2[v + 1]; om <- (1 - ga - gb) * s2[v + 1]
    if (n >= v + 2) for (t in (v + 2):n) { s2[t] <- lam * s2[t - 1] + (1 - lam) * r[t - 1]^2
                                            g2[t] <- om + ga * r[t - 1]^2 + gb * g2[t - 1] } }
  vrm <- z * sqrt(s2); vg <- z * sqrt(g2)
  # FHS: pérdidas estandarizadas con el sigma de RiskMetrics, desde t = 2v+1
  e <- L / sqrt(s2); vf <- rep(NA_real_, n)
  if (n >= 2 * v + 1) for (t in (2 * v + 1):n) vf[t] <- sqrt(s2[t]) * quantile(e[(t - v):(t - 1)], a, type = 7, names = FALSE)
  s2n <- lam * s2[n] + (1 - lam) * r[n]^2
  VRM1 <- z * sqrt(s2n); VG1 <- z * sqrt(om + ga * r[n]^2 + gb * g2[n])
  VF1 <- if (n >= 2 * v) sqrt(s2n) * quantile(e[(n - v + 1):n], a, type = 7, names = FALSE) else NA
  # Incumplimientos: L_t > VaR_t
  Ih <- as.integer(L[t_bt] > vh[t_bt]); In <- as.integer(L[t_bt] > vn[t_bt])
  Ir <- as.integer(L[t_bt] > vrm[t_bt]); Ig <- as.integer(L[t_bt] > vg[t_bt])
  t_f <- if (n >= 2 * v + 1) (2 * v + 1):n else integer(0)
  If <- as.integer(L[t_f] > vf[t_f])
  T <- length(t_bt)
  K <- kupiec(Ih, pv); C <- christoffersen(Ih, pv)
  Z2 <- sum(L[t_bt] * Ih / eh[t_bt]) / (T * (1 - a)) - 1
  met <- c(VAR_HIST = VH, ES_HIST = EH, VAR_NORMAL = VN, ES_NORMAL = EN,
           VAR_RM_SIGUIENTE = VRM1, VAR_GARCH_SIGUIENTE = VG1, VAR_FHS_SIGUIENTE = VF1,
           N_DIAS = n, RET_ACUM = prod(1 + r) - 1, BT_N_OBS = T,
           BT_INCUMPL_HIST = sum(Ih), BT_INCUMPL_NORMAL = sum(In), BT_INCUMPL_RM = sum(Ir), BT_INCUMPL_GARCH = sum(Ig),
           KUPIEC_LR = K[["LR"]], KUPIEC_PVALOR = K[["p"]],
           CHRIST_LR_IND = C[["LR_ind"]], CHRIST_PVALOR_IND = C[["p_ind"]], CHRIST_LR_CC = C[["LR_cc"]], CHRIST_PVALOR_CC = C[["p_cc"]],
           KUPIEC_PVALOR_RM = kupiec(Ir, pv)[["p"]], CHRIST_PVALOR_CC_RM = christoffersen(Ir, pv)[["p_cc"]],
           KUPIEC_PVALOR_GARCH = kupiec(Ig, pv)[["p"]], CHRIST_PVALOR_CC_GARCH = christoffersen(Ig, pv)[["p_cc"]],
           BT_N_OBS_FHS = length(t_f), BT_INCUMPL_FHS = sum(If), KUPIEC_PVALOR_FHS = if (length(t_f)) kupiec(If, pv)[["p"]] else NA,
           ES_BT_Z2 = Z2,
           RET_ACUM_MERCADO = prod(1 + rmk) - 1, BETA_MERCADO = cov(r, rmk) / var(rmk),
           VAR_HIST_ACTIVO = quantile(rmk - r, a, type = 7, names = FALSE))
  fhs <- rep(NA_real_, n); fhs[t_f] <- vf[t_f]; ifh <- rep(NA_integer_, n); ifh[t_f] <- If
  bt <- data.frame(fecha = dia_a_texto(f[t_bt]), perdida = L[t_bt], var_hist = vh[t_bt], es_hist = eh[t_bt],
                   var_normal = vn[t_bt], var_rm = vrm[t_bt], var_garch = vg[t_bt], var_fhs = fhs[t_bt],
                   incumpl_hist = Ih, incumpl_normal = In, incumpl_rm = Ir, incumpl_garch = Ig, incumpl_fhs = ifh[t_bt])
  list(met = met, bt = bt, primer = f[1], ultimo = f[n])
}

# =============================================================================
# 5. PIEZA D5: curva NSS, opciones sobre la cuota y riesgo de tasas (parametros_D5.csv)
# =============================================================================
leer_par_D5 <- function() {
  p <- leer_chico(ruta("parametros_D5.csv"))
  g <- function(c) col_num(p, buscar_col(p, c))[1]
  list(fval = a_dia(p[[buscar_col(p, "fecha_valoracion")]][1]), inicio = a_dia(p[[buscar_col(p, "inicio")]][1]),
       ventana = as.integer(round(g("ventana"))), lambda = g("lambda"), ga = g("garch_alfa"), gb = g("garch_beta"),
       S0 = g("s0"), k_put = g("k_put"), T = g("t"), H = as.integer(round(g("horizonte_dias"))),
       N = as.integer(round(g("n_binomial"))), n_mc = as.integer(round(g("n_mc"))),
       semilla = as.integer(round(g("semilla_mc"))), shock_pb = g("shock_pb"))
}
plazo_en_anos <- function(plazo, unidad) {
  u <- clave_txt(unidad)
  f <- rep(NA_real_, length(u))
  f[u %in% c("anos", "ano", "anio", "anios", "a", "y", "yr", "yrs", "year", "years", "anual")] <- 1
  f[u %in% c("meses", "mes", "m", "mo", "month", "months")] <- 1 / 12
  f[u %in% c("dias", "dia", "d", "day", "days")] <- 1 / 365
  f[u %in% c("semanas", "semana", "w", "wk", "week", "weeks")] <- 7 / 365
  if (anyNA(f)) stop("Unidad de plazo desconocida: ", paste(unique(unidad[is.na(f)]), collapse = ", "), call. = FALSE)
  list(m = plazo * f, tipo = ifelse(f == 1, "anos", ifelse(f == 1 / 12, "meses", ifelse(f == 1 / 365, "dias", "otra"))))
}
# Escala: la tasa viene en % si es mayor que 0,3 (una tasa del Tesoro de 30 % no existe), como en la pauta del D5.
detectar_porcentaje <- function(x, m) x > 0.3
a_continua <- function(y, conv) {
  k <- clave_txt(conv)
  z <- rep(NA_real_, length(y)); tipo <- rep(NA_character_, length(y))
  cont <- k %in% c("continua", "continuo", "continuous", "cont", "cc")
  efec <- k %in% c("efectivaanual", "efectiva", "anualefectiva", "effectiveannual", "effective", "anual", "compuestaanual", "nominalanual")
  sem  <- k %in% c("nominalsemestral", "semestral", "semiannual", "nominalsemiannual", "bondequivalent", "semestralnominal")
  z[cont] <- y[cont]; tipo[cont] <- "continua"
  z[efec] <- log(1 + y[efec]); tipo[efec] <- "efectiva"
  z[sem] <- 2 * log(1 + y[sem] / 2); tipo[sem] <- "nominal_semestral"
  otras <- is.na(tipo)
  fr <- ifelse(grepl("trimestral|quarter", k), 4, ifelse(grepl("mensual|month", k), 12, NA))
  ok <- otras & !is.na(fr); z[ok] <- fr[ok] * log(1 + y[ok] / fr[ok]); tipo[ok] <- "otra"
  if (anyNA(z)) stop("Convención de tasa desconocida: ", paste(unique(conv[is.na(z)]), collapse = ", "), call. = FALSE)
  list(z = z, tipo = tipo)
}
leer_tasas <- function() {
  t <- leer_chico(ruta("tasas_mercado.csv"))
  d <- data.frame(fila = seq_len(nrow(t)), instr = limpiar_txt(t[[buscar_col(t, "instrumento")]]),
                  plazo = col_num(t, buscar_col(t, "plazo")), unidad = t[[buscar_col(t, "unidad")]],
                  tasa = col_num(t, buscar_col(t, "tasa")), conv = t[[buscar_col(t, "convencion")]],
                  estado = clave_txt(t[[buscar_col(t, "estado")]]), version = col_num(t, buscar_col(t, "version")),
                  stringsAsFactors = FALSE)
  n_filas <- nrow(d)
  # Si un instrumento se repite vale la versión más alta (empate: la última fila); después, solo estado ok
  v <- ifelse(is.na(d$version), -Inf, d$version)
  o <- order(d$instr, -v, -d$fila)
  vieja <- rep(FALSE, n_filas); vieja[o[duplicated(d$instr[o])]] <- TRUE
  stale <- !vieja & d$estado != "ok"
  u <- d[!vieja & !stale, ]
  u <- u[!is.na(u$plazo) & !is.na(u$tasa), ]
  pz <- plazo_en_anos(u$plazo, u$unidad); u$m <- pz$m; u$tipo_plazo <- pz$tipo
  u$pct <- detectar_porcentaje(u$tasa, u$m)
  u$y <- ifelse(u$pct, u$tasa / 100, u$tasa)
  cv2 <- a_continua(u$y, u$conv); u$z <- cv2$z; u$tipo_conv <- cv2$tipo
  u <- u[order(u$m), ]
  cal <- c(FILAS_TASAS = n_filas, FILAS_VERSION_ANTIGUA = sum(vieja), FILAS_STALE = sum(stale),
           TASAS_USADAS = nrow(u), TASAS_EN_PORCENTAJE = sum(u$pct),
           PLAZOS_EN_DIAS = sum(u$tipo_plazo == "dias"), PLAZOS_EN_MESES = sum(u$tipo_plazo == "meses"),
           TASAS_CONTINUAS = sum(u$tipo_conv == "continua"), TASAS_EFECTIVAS = sum(u$tipo_conv == "efectiva"),
           TASAS_NOMINAL_SEMESTRAL = sum(u$tipo_conv == "nominal_semestral"))
  list(usadas = u, cal = cal)
}
# Nelson-Siegel-Svensson. f1(m, tau) = (1 - e^(-m/tau)) / (m/tau); en m = 0 vale 1
f1 <- function(m, tau) { x <- m / tau; ifelse(x < 1e-10, 1 - x / 2, (1 - exp(-x)) / x) }   # misma forma que la pauta del D5
regresores <- function(m, t1, t2) cbind(1, f1(m, t1), f1(m, t1) - exp(-m / t1), f1(m, t2) - exp(-m / t2))
z_nss <- function(m, c) as.vector(regresores(m, c$tau1, c$tau2) %*% c$beta)
ajustar_nss <- function(m, z) {
  mejor <- list(sse = Inf)
  for (t1 in seq(0.25, 5, by = 0.25)) for (t2 in seq(5.5, 20, by = 0.5)) {
    X <- regresores(m, t1, t2)
    b <- qr.coef(qr(X), z)
    if (anyNA(b)) next
    sse <- sum((z - X %*% b)^2)
    if (sse < mejor$sse) mejor <- list(sse = sse, beta = as.vector(b), tau1 = t1, tau2 = t2)   # empate: el primero
  }
  mejor$rmse_pb <- sqrt(mejor$sse / length(z)) * 1e4
  mejor
}
# q y las tres sigmas, solo con retornos desde inicio hasta la fecha de valoración
volatilidades <- function(B, par) {
  m <- B$dias >= par$inicio & B$dias <= par$fval
  r <- B$rp_precio[m]; d <- B$rp_div[m]; n <- length(r); v <- par$ventana
  lam <- par$lambda; ga <- par$ga; gb <- par$gb
  q <- log(1 + sum(tail(d, 252)))
  s_hist <- sd(tail(r, v)) * sqrt(252)
  v0 <- var(r[1:v]); om <- (1 - ga - gb) * v0
  s2 <- v0; g2 <- v0                                   # día v+1
  for (t in (v + 2):n) { s2 <- lam * s2 + (1 - lam) * r[t - 1]^2; g2 <- om + ga * r[t - 1]^2 + gb * g2 }
  s2_sig <- lam * s2 + (1 - lam) * r[n]^2              # día n+1
  g2_sig <- om + ga * r[n]^2 + gb * g2
  VL <- om / (1 - ga - gb)                             # E[s2_{n+h}] = VL + (a+b)^(h-1) (s2_{n+1} - VL)
  g2_h <- VL + (ga + gb)^(0:(par$H - 1)) * (g2_sig - VL)
  list(n = n, q = q, s_hist = s_hist, s_ewma = sqrt(252 * s2_sig), s_garch = sqrt(252 * mean(g2_h)),
       primer_dia = B$dias[m][1], ultimo_dia = B$dias[m][n])
}
bs <- function(S, K, T, r, q, s) {
  d1 <- (log(S / K) + (r - q + s^2 / 2) * T) / (s * sqrt(T)); d2 <- d1 - s * sqrt(T)
  list(put = K * exp(-r * T) * pnorm(-d2) - S * exp(-q * T) * pnorm(-d1),
       call = S * exp(-q * T) * pnorm(d1) - K * exp(-r * T) * pnorm(d2),
       delta_put = -exp(-q * T) * pnorm(-d1),
       gamma = exp(-q * T) * dnorm(d1) / (S * s * sqrt(T)),
       vega = S * exp(-q * T) * dnorm(d1) * sqrt(T) / 100,
       prob_ej = pnorm(-d2))
}
binomial_put <- function(S, K, T, r, q, s, N) {
  dt <- T / N; u <- exp(s * sqrt(dt)); d <- 1 / u; p <- (exp((r - q) * dt) - d) / (u - d)
  V <- pmax(K - S * u^(0:N) * d^(N:0), 0)
  for (i in N:1) V <- exp(-r * dt) * (p * V[2:(i + 1)] + (1 - p) * V[1:i])
  V
}
mc_put <- function(S, K, T, r, q, s, n_mc, semilla) {
  set.seed(semilla); Z <- rnorm(n_mc / 2)
  pago <- function(z) pmax(K - S * exp((r - q - s^2 / 2) * T + s * sqrt(T) * z), 0)
  par_prom <- (pago(Z) + pago(-Z)) / 2
  list(precio = exp(-r * T) * mean(par_prom), se = exp(-r * T) * sd(par_prom) / sqrt(n_mc / 2))
}
leer_bonos <- function(fval) {
  b <- leer_chico(ruta("bonos_fondo.csv"))
  d <- data.frame(bono = limpiar_txt(b[[buscar_col(b, "bono")]]),
                  nominal = col_num(b, buscar_col(b, c("nominal_usd_mm", "nominal"))),
                  cupon = col_num(b, buscar_col(b, c("cupon_anual_pct", "cupon"))),
                  frec = col_num(b, buscar_col(b, c("frecuencia"))),
                  venc = a_dia(b[[buscar_col(b, c("vencimiento"))]]), stringsAsFactors = FALSE)
  vig <- !is.na(d$venc) & d$venc > fval
  cf <- do.call(rbind, lapply(which(vig), function(i) {
    x <- d[i, ]
    if (is.na(x$frec) || x$frec <= 0 || is.na(x$cupon) || x$cupon == 0)
      return(data.frame(bono = x$bono, dia = x$venc, flujo = x$nominal))
    # hacia atrás desde el vencimiento cada 12/frecuencia meses (seq() de R, como la pauta del D5)
    fe <- seq(as.Date(x$venc, origin = "1970-01-01"), by = paste0("-", 12 / x$frec, " months"), length.out = 400)
    fe <- as.numeric(fe[as.numeric(fe) > fval])
    fl <- rep(x$nominal * x$cupon / 100 / x$frec, length(fe)); fl[fe == x$venc] <- fl[fe == x$venc] + x$nominal
    data.frame(bono = x$bono, dia = rev(fe), flujo = rev(fl))
  }))
  cf$t <- (cf$dia - fval) / 365
  list(bonos = d, vig = vig, cf = cf)
}
valor_bonos <- function(cf, curva, h = 0) sum(cf$flujo * exp(-(z_nss(cf$t, curva) + h) * cf$t))

calcular_D5 <- function(par, TS, B, BO) {
  curva <- ajustar_nss(TS$usadas$m, TS$usadas$z)
  r <- z_nss(par$T, curva)
  V <- volatilidades(B, par)
  S <- par$S0; K <- par$k_put * S; T <- par$T; q <- V$q; s <- V$s_garch
  o <- bs(S, K, T, r, q, s)
  paridad <- o$call - o$put - (S * exp(-q * T) - K * exp(-r * T))
  bin <- binomial_put(S, K, T, r, q, s, par$N)
  mc <- mc_put(S, K, T, r, q, s, par$n_mc, par$semilla)
  p_hist <- bs(S, K, T, r, q, V$s_hist)$put; p_ewma <- bs(S, K, T, r, q, V$s_ewma)$put
  perd <- (S - K + o$put * exp(r * T)) / S
  f_c <- function(Kc) bs(S, Kc, T, r, q, s)$call - o$put          # collar de costo cero: call(Kc) = put
  kc <- if (f_c(S) > 0) uniroot(f_c, c(S, S * 50), tol = 1e-12)$root else uniroot(f_c, c(1e-6 * S, S), tol = 1e-12)$root
  h <- 1e-4; cf <- BO$cf
  V0 <- valor_bonos(cf, curva); Vp <- valor_bonos(cf, curva, h); Vm <- valor_bonos(cf, curva, -h)
  Dm <- (Vm - Vp) / (2 * V0 * h); Cx <- (Vp + Vm - 2 * V0) / (V0 * h^2); dv01 <- (Vm - Vp) / 2
  dy <- par$shock_pb / 1e4; Vs <- valor_bonos(cf, curva, dy)
  res <- c(NSS_B0 = curva$beta[1], NSS_B1 = curva$beta[2], NSS_B2 = curva$beta[3], NSS_B3 = curva$beta[4],
           NSS_TAU1 = curva$tau1, NSS_TAU2 = curva$tau2, NSS_RMSE_PB = curva$rmse_pb, R_T = r,
           N_DIAS_HIST = V$n, Q_DIVIDENDOS = q, SIGMA_HIST = V$s_hist, SIGMA_EWMA = V$s_ewma, SIGMA_GARCH_T = s,
           BS_PUT = o$put, BS_CALL = o$call, PARIDAD = paridad, BIN_PUT = bin, MC_PUT = mc$precio, MC_SE = mc$se,
           PUT_DELTA = o$delta_put, PUT_GAMMA = o$gamma, PUT_VEGA = o$vega, PROB_EJERCICIO = o$prob_ej,
           BS_PUT_SIGMA_HIST = p_hist, BS_PUT_SIGMA_EWMA = p_ewma, PERDIDA_MAX_CUBIERTA = perd, COLLAR_K_CALL = kc,
           N_BONOS_VIGENTES = sum(BO$vig), VALOR_BONOS = V0, DURACION_MOD = Dm, CONVEXIDAD = Cx, DV01 = dv01,
           CAMBIO_SHOCK_REAL = (Vs - V0) / V0, CAMBIO_SHOCK_DURACION = -Dm * dy,
           CAMBIO_SHOCK_DUR_CONV = -Dm * dy + 0.5 * Cx * dy^2)
  cal <- c(TS$cal, BONOS_VENCIDOS = sum(!BO$vig))
  list(res = res, cal = cal, V = V)
}

# =============================================================================
# 6. PIEZA D6: ¿habilidad o suerte? Newey-West, GARCH estimado y QLIKE (parametros_D6.csv, tbill_3m.csv)
# =============================================================================
leer_par_D6 <- function() {
  p <- leer_chico(ruta("parametros_D6.csv"))
  g <- function(c) col_num(p, buscar_col(p, c))[1]
  list(inicio = a_dia(p[[buscar_col(p, "inicio")]][1]), fin = a_dia(p[[buscar_col(p, c("fin_estimacion", "fin"))]][1]),
       alfa = g("alfa"), ventana = as.integer(round(g("ventana"))), lambda = g("lambda"),
       ga = g(c("garch_alfa_d4", "garch_alfa")), gb = g(c("garch_beta_d4", "garch_beta")))
}
# Fechas de la T-bill: decide el orden mes/día con la evidencia de todo el archivo (FRED usa mm/dd/aaaa)
fechas_tbill <- function(x) {
  s <- trimws(gsub("\"", "", as.character(x)))
  s <- sub("[ T]\\d{1,2}:\\d{2}.*$", "", s)
  f <- rep(NA_real_, length(s))
  i <- grepl("^\\d{4}[-/.]\\d{1,2}[-/.]\\d{1,2}$", s)
  f[i] <- as.numeric(as.Date(gsub("[/.]", "-", s[i]), format = "%Y-%m-%d"))
  i <- grepl("^(19|20)\\d{6}$", s)
  f[i] <- as.numeric(as.Date(s[i], format = "%Y%m%d"))
  i <- grepl("^\\d{5}(\\.0+)?$", s) & is.na(f)
  f[i] <- as.numeric(as.Date("1899-12-30")) + floor(as.numeric(s[i]))
  i <- grepl("^\\d{1,2}[-/.]\\d{1,2}[-/.](\\d{4}|\\d{2})$", s)
  if (any(i)) {
    p <- do.call(rbind, strsplit(s[i], "[-/.]"))
    a <- as.integer(p[, 1]); b <- as.integer(p[, 2]); y <- as.integer(p[, 3]); y[y < 100] <- y[y < 100] + 2000
    como <- function(mes, dia) suppressWarnings(as.numeric(as.Date(sprintf("%04d-%02d-%02d", y, mes, dia), format = "%Y-%m-%d")))
    f_md <- como(a, b); f_dm <- como(b, a)
    ev_md <- sum(b > 12); ev_dm <- sum(a > 12)
    usar_md <- if (ev_md != ev_dm) ev_md > ev_dm else {
      pena <- function(f) { w <- as.POSIXlt(as.Date(f[!is.na(f)], origin = "1970-01-01"))$wday
        sum(w %in% c(0, 6)) + sum(is.na(f)) }
      pena(f_md) <= pena(f_dm)
    }
    f[i] <- if (usar_md) f_md else f_dm
  }
  i <- is.na(f) & grepl("[A-Za-z]{3}", s)
  if (any(i)) {
    old <- Sys.getlocale("LC_TIME"); on.exit(Sys.setlocale("LC_TIME", old)); suppressWarnings(Sys.setlocale("LC_TIME", "C"))
    for (fmt in c("%b %d, %Y", "%b %d %Y", "%d-%b-%Y", "%d %b %Y", "%d-%b-%y", "%B %d, %Y")) {
      j <- i & is.na(f); if (!any(j)) break
      f[j] <- suppressWarnings(as.numeric(as.Date(s[j], format = fmt)))
    }
  }
  f
}
valores_tbill <- function(x, sep) {         # "." y otros marcadores = sin dato
  s <- trimws(gsub("[\"%]", "", as.character(x)))
  s[!grepl("\\d", s)] <- NA
  a_numero(s, decimal_es_coma(s[!is.na(s)], sep))
}
leer_tbill <- function() {
  t <- leer_chico(ruta("tbill_3m.csv"))
  nm <- clave_txt(names(t))
  i_f <- which(nm %in% c("date", "fecha", "observationdate", "dia"))[1]; if (is.na(i_f)) i_f <- 1
  i_v <- which(nm %in% c("dtb3", "tasa", "rate", "value", "valor", "tbill"))[1]
  if (is.na(i_v)) i_v <- setdiff(seq_along(nm), i_f)[1]
  dia <- fechas_tbill(t[[i_f]]); x <- valores_tbill(t[[i_v]], attr(t, "sep"))
  d <- data.frame(fila = seq_len(nrow(t)), dia = dia, x = x)
  filas <- nrow(d); faltantes <- sum(is.na(d$x))
  # Escala: la columna está en % anual. Una fila suelta en fracción (o en pb) respecto de sus vecinas se corrige
  v <- d[!is.na(d$x) & !is.na(d$dia), ]; v <- v[order(v$dia, v$fila), ]
  corr <- 0
  if (nrow(v) >= 5) {
    ref <- sapply(seq_len(nrow(v)), function(k) { j <- setdiff(max(1, k - 10):min(nrow(v), k + 10), k); median(v$x[j]) })
    ok_ref <- is.finite(ref) & ref > 0 & v$x > 0
    frac <- ok_ref & v$x * 20 < ref & abs(log(v$x * 100 / ref)) < log(3)
    pb   <- ok_ref & v$x > ref * 20 & abs(log(v$x / 100 / ref)) < log(3)
    v$x[frac] <- v$x[frac] * 100; v$x[pb] <- v$x[pb] / 100; corr <- sum(frac) + sum(pb)
    d$x[match(v$fila, d$fila)] <- v$x
  }
  ok <- d[!is.na(d$dia) & !is.na(d$x), ]
  ok <- ok[order(ok$dia, ok$fila), ]; ok <- ok[!duplicated(ok$dia, fromLast = TRUE), ]
  list(dia = ok$dia, pct = ok$x, filas = filas, faltantes = faltantes, fechas_malas = sum(is.na(dia)), corregidas = corr)
}
rf_del_fondo <- function(dias, TB) {        # última cotización válida en o antes del día; rf = DTB3/100/252
  pos <- findInterval(dias, TB$dia); pos[pos == 0] <- 1
  pct <- TB$pct[pos]
  list(pct = pct, rf = pct / 100 / 252, sin_dato = !(dias %in% TB$dia))
}
lags_nw <- function(n) floor(4 * (n / 100)^(2 / 9))
t_media <- function(e, L) {
  n <- length(e); m <- mean(e); d <- e - m
  g <- sapply(0:L, function(j) sum(d[(j + 1):n] * d[1:(n - j)]) / n)
  V <- g[1] + if (L > 0) 2 * sum((1 - (1:L) / (L + 1)) * g[-1]) else 0
  c(media = m, t_clasico = m / (sd(e) / sqrt(n)), t_nw = m / sqrt(V / n))
}
mco_hac <- function(y, x, L) {
  n <- length(y); X <- cbind(1, x)
  XtXi <- solve(crossprod(X)); b <- as.vector(XtXi %*% crossprod(X, y))
  u <- as.vector(y - X %*% b)
  se_cl <- sqrt(diag(sum(u^2) / (n - 2) * XtXi))
  Xu <- X * u
  S <- crossprod(Xu)
  if (L > 0) for (j in 1:L) {
    G <- crossprod(Xu[(j + 1):n, , drop = FALSE], Xu[1:(n - j), , drop = FALSE])
    S <- S + (1 - j / (L + 1)) * (G + t(G))
  }
  se_nw <- sqrt(diag(XtXi %*% S %*% XtXi))
  list(a = b[1], b = b[2], se_cl = se_cl, se_nw = se_nw)
}
logver_garch <- function(r, a, b, s0) {
  n <- length(r); w <- (1 - a - b) * s0; h <- numeric(n); h[1] <- s0
  if (n > 1) for (t in 2:n) h[t] <- w + a * r[t - 1]^2 + b * h[t - 1]
  -0.5 * sum(log(2 * pi) + log(h) + r^2 / h)
}
grilla_garch <- function(r, s0) {          # toda la grilla avanza junta, día a día
  G <- expand.grid(b = round(seq(0.50, 0.98, by = 0.01), 2), a = round(seq(0.01, 0.30, by = 0.01), 2))[, c("a", "b")]
  G <- G[order(G$a, G$b), ]; G <- G[G$a + G$b < 0.995 - 1e-12, ]
  a <- G$a; b <- G$b; w <- (1 - a - b) * s0; n <- length(r)
  h <- rep(s0, nrow(G)); ll <- -0.5 * (log(2 * pi) + log(h) + r[1]^2 / h)
  if (n > 1) for (t in 2:n) { h <- w + a * r[t - 1]^2 + b * h; ll <- ll - 0.5 * (log(2 * pi) + log(h) + r[t]^2 / h) }
  k <- which(ll == max(ll))[1]                                    # empate: el primero (alfa y luego beta crecientes)
  list(a = a[k], b = b[k], ll = ll[k])
}
recursion <- function(r, w, a, b, s0) {    # h[t] usa r hasta t-1; h[N+1] = día siguiente al panel
  N <- length(r); h <- numeric(N + 1); h[1] <- s0
  for (t in 2:(N + 1)) h[t] <- w + a * r[t - 1]^2 + b * h[t - 1]
  h
}
var_historica <- function(r, idx, v) sapply(idx, function(t) var(r[max(1, t - v):(t - 1)]))

calcular_D6 <- function(par, dias, rp, rmk, TB) {
  m <- dias >= par$inicio
  d <- dias[m]; r <- rp[m]; rmm <- rmk[m]; N <- length(r)
  RF <- rf_del_fondo(d, TB)
  e <- r - RF$rf; em <- rmm - RF$rf
  is <- d <= par$fin; n <- sum(is); oos <- which(!is)
  L <- lags_nw(n)
  tm <- t_media(e[is], L)
  reg <- mco_hac(e[is], em[is], L)
  rI <- r[is]; s0 <- var(rI)
  G <- grilla_garch(rI, s0)
  ll_d4 <- logver_garch(rI, par$ga, par$gb, s0)
  ll_rm <- logver_garch(rI, 1 - par$lambda, par$lambda, s0)     # RiskMetrics = GARCH con omega 0
  pers <- G$a + G$b
  hG <- recursion(r, (1 - G$a - G$b) * s0, G$a, G$b, s0)
  hR <- recursion(r, 0, 1 - par$lambda, par$lambda, s0)
  hH <- var_historica(r, oos, par$ventana)
  ql <- function(h) mean(log(h) + r[oos]^2 / h)
  Q <- c(ql(hH), ql(hR[oos]), ql(hG[oos]))
  z <- qnorm(par$alfa); I <- as.integer(-r[oos] > z * sqrt(hG[oos]))
  K <- if (length(oos)) kupiec(I, 1 - par$alfa) else c(LR = NA, p = NA)
  res <- c(N_IS = n, MEDIA_EXCESO = tm[["media"]], T_CLASICO = tm[["t_clasico"]], NW_LAGS = L, T_NW = tm[["t_nw"]],
           ALFA_ANUAL = 252 * reg$a, BETA = reg$b, T_ALFA_CLASICO = reg$a / reg$se_cl[[1]],
           T_ALFA_NW = reg$a / reg$se_nw[[1]], T_BETA_NW = reg$b / reg$se_nw[[2]],
           GARCH_ALFA = G$a, GARCH_BETA = G$b, GARCH_PERSISTENCIA = pers, GARCH_VIDA_MEDIA = log(0.5) / log(pers),
           GARCH_LOGVER = G$ll, LOGVER_D4 = ll_d4, LOGVER_RM = ll_rm,
           N_OOS = length(oos), QLIKE_HIST = Q[1], QLIKE_EWMA = Q[2], QLIKE_GARCH = Q[3], MEJOR_MODELO = which.min(Q),
           INCUMPL_GARCH_OOS = sum(I), KUPIEC_PVALOR_GARCH_OOS = K[["p"]],
           VOL_GARCH_SIGUIENTE = sqrt(252 * hG[N + 1]))
  cal <- c(FILAS_TBILL = TB$filas, TBILL_FALTANTES = TB$faltantes, DIAS_FONDO_SIN_TBILL = sum(RF$sin_dato),
           RF_PROMEDIO_PCT = mean(RF$pct[is]))
  list(res = res, cal = cal, d = d)
}

# =============================================================================
# 7. ESCRITURA (punto decimal, sin comillas)
# =============================================================================
num <- function(x) ifelse(is.na(x), "", ifelse(x == round(x) & abs(x) < 1e15, sprintf("%.0f", x), sprintf("%.15g", x)))
escribir <- function(v, archivo, cab = "metrica,valor")
  writeLines(c(cab, paste(names(v), num(v), sep = ",")), salida(archivo), useBytes = TRUE)

METRICAS_E3 <- c("N_DIAS", "RET_ACUM", "VAR_HIST", "ES_HIST", "VAR_NORMAL", "ES_NORMAL", "BT_INCUMPL_HIST",
                 "KUPIEC_PVALOR", "CHRIST_PVALOR_CC", "BETA_MERCADO",
                 "R_T", "Q_DIVIDENDOS", "SIGMA_HIST", "BS_PUT", "PUT_DELTA", "COLLAR_K_CALL",
                 "VALOR_BONOS", "DURACION_MOD", "CONVEXIDAD", "CAMBIO_SHOCK_REAL",
                 "T_CLASICO", "T_NW", "ALFA_ANUAL", "T_ALFA_NW", "GARCH_ALFA", "GARCH_BETA",
                 "QLIKE_HIST", "QLIKE_EWMA", "QLIKE_GARCH", "MEJOR_MODELO")

# =============================================================================
# 8. EJECUCIÓN: datos crudos -> retornos -> riesgo (D4) -> cobertura y tasas (D5) -> habilidad (D6)
# =============================================================================
msg("Herramienta E3 | datos: ", CARPETA_DATOS, " | RUT: ", RUT, " | salida: ", normalizePath(CARPETA_SAL))
cart <- leer_cartera(RUT)
msg(sprintf("Cartera: %d emisores, suma de pesos %.4f", nrow(cart), sum(cart$peso)))
if (abs(sum(cart$peso) - 1) > 1e-6) msg("AVISO: los pesos no suman 1 (se usan tal como vienen, como en el D4)")

D <- leer_bases(cart)
msg(sprintf("Lectura lista (%.0f s): %s filas SCL, %s filas NYC", as.numeric(difftime(Sys.time(), t_inicio, units = "secs")),
            D$filas[["SCL"]], D$filas[["NYC"]]))
B <- construir(D); rm(D); invisible(gc())
msg(sprintf("Retornos: %d días del fondo (%s a %s)", length(B$dias), dia_a_texto(B$dias[1]), dia_a_texto(tail(B$dias, 1))))

P4 <- leer_par_D4()
R4 <- calcular_D4(B$rp, B$rm, B$dias, P4)
msg(sprintf("D4 listo: muestra %s a %s, %d días, backtest %d días", dia_a_texto(R4$primer), dia_a_texto(R4$ultimo),
            R4$met[["N_DIAS"]], nrow(R4$bt)))

P5 <- leer_par_D5()
TS <- leer_tasas()
BO <- leer_bonos(P5$fval)
R5 <- calcular_D5(P5, TS, B, BO)
msg(sprintf("D5 listo: retornos de %s a %s (%d días); último día = fecha de valoración: %s", dia_a_texto(R5$V$primer_dia),
            dia_a_texto(R5$V$ultimo_dia), R5$V$n, R5$V$ultimo_dia == P5$fval))

P6 <- leer_par_D6()
TB <- leer_tbill()
if (TB$fechas_malas > 0) msg("AVISO: ", TB$fechas_malas, " filas de tbill_3m.csv con fecha ilegible (no se usan)")
if (TB$corregidas > 0) msg("AVISO: ", TB$corregidas, " tasas de tbill_3m.csv venían en otra escala y se corrigieron")
R6 <- calcular_D6(P6, B$dias, B$rp, B$rm, TB)
msg(sprintf("D6 listo: dentro de muestra %d días, fuera de muestra %d días", R6$res[["N_IS"]], R6$res[["N_OOS"]]))

todas <- c(R4$met, R5$res, R6$res)
res <- todas[METRICAS_E3]
if (anyNA(res)) stop("Hay métricas sin valor: ", paste(METRICAS_E3[is.na(res)], collapse = ", "), call. = FALSE)
escribir(res, "resultados_E3.csv")

# Salidas completas de cada pieza (para revisar y para el memo)
escribir(R4$met, "resultados_D4.csv"); escribir(B$calidad, "calidad_datos.csv", "indicador,valor")
b <- R4$bt; cols <- lapply(names(b), function(cn) if (cn == "fecha") b[[cn]] else num(b[[cn]]))
writeLines(c(paste(names(b), collapse = ","), do.call(paste, c(cols, sep = ","))), salida("backtest.csv"), useBytes = TRUE)
escribir(R5$res, "resultados_D5.csv"); escribir(R5$cal, "calidad_tasas.csv", "indicador,valor")
escribir(R6$res, "resultados_D6.csv"); escribir(R6$cal, "calidad_D6.csv", "indicador,valor")
write.csv(cart, salida("cartera_usada.csv"), row.names = FALSE)
writeLines(c("fecha,r_cartera,r_precio,r_dividendo,r_mercado",
             paste(dia_a_texto(B$dias), num(B$rp), num(B$rp_precio), num(B$rp_div), num(B$rm), sep = ",")),
           salida("retornos_diarios.csv"), useBytes = TRUE)

msg(sprintf("Listo en %.0f s. Escribí %s", as.numeric(difftime(Sys.time(), t_inicio, units = "secs")),
            normalizePath(salida("resultados_E3.csv"))))
writeLines(LOG, salida("registro.txt"), useBytes = TRUE)
print(data.frame(valor = signif(res, 8)))
