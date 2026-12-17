# Ingesta de tiempos de vuelta -> data.frame normalizada (MVP-BRIEF §3-4).
# Solo R base: el núcleo no depende de tidyverse para poder testearse en
# cualquier máquina.
#
# La ingesta es tolerante con lo que exportan las herramientas reales
# (encabezados en inglés, milisegundos, CSV con ';', BOM/ Latin-1) pero
# estricta con lo que no tiene sentido (vueltas negativas, tiempos <= 0,
# duplicados): mejor un error claro que una tabla silenciosamente mal.

COLUMNAS_REQUERIDAS <- c("carrera_id", "coche", "vuelta", "tiempo_vuelta_s")
COLUMNAS_TEXTO <- c("carrera_id", "coche", "piloto", "tipo_neumatico", "flag", "notas")
COLUMNAS_NUMERICAS <- c("tiempo_vuelta_s", "tiempo_acumulado_s", "combustible_l",
                        "presion_neumatico", "temperatura_pista", "posicion")

# Alias aceptados para cada columna canónica (se comparan normalizados:
# minúsculas, sin acentos y con '_' en lugar de espacios/símbolos).
ALIAS_COLUMNAS <- list(
  carrera_id = c("race", "race_id", "session", "session_id", "carrera"),
  coche = c("car", "car_number", "car_no", "numero_coche"),
  piloto = c("driver", "driver_name", "driver_id"),
  vuelta = c("lap", "lap_number", "lap_no", "lapnumber", "n_lap"),
  tiempo_vuelta_s = c("lap_time", "lap_time_s", "laptime", "time", "tiempo_vuelta"),
  tiempo_acumulado_s = c("elapsed", "elapsed_s", "tiempo_acumulado", "total_time"),
  combustible_l = c("fuel", "fuel_l", "combustible", "fuel_level"),
  tipo_neumatico = c("tyre", "tire", "compound", "tyre_compound", "neumatico"),
  presion_neumatico = c("pressure", "tyre_pressure", "tire_pressure", "presion"),
  temperatura_pista = c("track_temp", "track_temperature", "temp_pista", "temperatura"),
  flag = c("track_flag", "bandera", "status"),
  posicion = c("position", "pos"),
  notas = c("notes", "note", "comment", "comentario")
)

# Banderas que NO son vuelta en verde (se excluyen de la regresión y del
# cálculo de consumo). NA o vocabulario desconocido se tratan como verde.
BANDERAS_NO_VERDES <- c("sc", "vsc", "fcy", "red", "yellow", "safety car",
                        "virtual sc", "full course yellow")

es_vuelta_verde <- function(flag) {
  f <- tolower(trimws(as.character(flag)))
  is.na(f) | !(f %in% BANDERAS_NO_VERDES)
}

.normalizar_nombre <- function(x) {
  x <- tolower(trimws(x))
  x <- iconv(x, to = "ASCII//TRANSLIT")
  x[is.na(x)] <- ""
  gsub("[^a-z0-9]+", "_", x)
}

# Renombra encabezados al nombre canónico en español usando ALIAS_COLUMNAS.
normalizar_columnas <- function(df) {
  nombres <- .normalizar_nombre(names(df))
  for (canonica in names(ALIAS_COLUMNAS)) {
    if (canonica %in% nombres) next
    idx <- which(nombres %in% ALIAS_COLUMNAS[[canonica]])
    if (length(idx) > 0) nombres[idx[1]] <- canonica
  }
  names(df) <- nombres
  df
}

# Convierte a número tolerando la coma decimal del Excel en español
# ("58,25") y los miles con punto ("1.234,5").
.convertir_numero <- function(x) {
  if (is.numeric(x)) return(x)
  x <- trimws(as.character(x))
  con_miles <- grepl("^-?\\d{1,3}(\\.\\d{3})*,\\d+$", x)
  x[con_miles] <- gsub(".", "", x[con_miles], fixed = TRUE)
  con_coma <- grepl("^-?\\d+,\\d+$", x)
  x[con_coma] <- sub(",", ".", x[con_coma], fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

# Si los tiempos parecen milisegundos (mediana > 1 hora por vuelta), se pasan
# a segundos. Una vuelta real nunca dura más de 3600 s.
detectar_unidades <- function(df) {
  if (!"tiempo_vuelta_s" %in% names(df)) return(df)
  t <- .convertir_numero(df$tiempo_vuelta_s)
  t <- t[!is.na(t)]
  if (length(t) >= 1 && stats::median(t) > CFG_UMBRAL_MS_S) {
    message("Tiempos en milisegundos detectados: se convierten a segundos.")
    df$tiempo_vuelta_s <- .convertir_numero(df$tiempo_vuelta_s) / 1000
    if ("tiempo_acumulado_s" %in% names(df)) {
      df$tiempo_acumulado_s <- .convertir_numero(df$tiempo_acumulado_s) / 1000
    }
  }
  df
}

# Stint = tramo entre cambios de neumático o repostajes. Se numera la vuelta
# DENTRO del stint (1, 2, 3...) por coche y carrera.
agregar_vueltas_stint <- function(df) {
  df <- df[order(df$carrera_id, df$coche, df$vuelta), , drop = FALSE]
  df$vueltas_stint <- 1L
  if (nrow(df) == 0) return(df)
  grupos <- split(seq_len(nrow(df)), paste(df$carrera_id, df$coche, sep = "\r"))
  for (idx in grupos) {
    d <- df[idx, , drop = FALSE]
    n <- nrow(d)
    if (n == 0) next
    nuevo <- c(TRUE, rep(FALSE, n - 1L))
    if (n > 1 && "tipo_neumatico" %in% names(d)) {
      cambio <- !is.na(d$tipo_neumatico[-1]) & !is.na(d$tipo_neumatico[-n]) &
        d$tipo_neumatico[-1] != d$tipo_neumatico[-n]
      nuevo[-1] <- nuevo[-1] | cambio
    }
    if (n > 1 && "combustible_l" %in% names(d)) {
      # Una subida del nivel es un repostaje: también abre stint.
      recarga <- !is.na(d$combustible_l[-1]) & !is.na(d$combustible_l[-n]) &
        d$combustible_l[-1] > d$combustible_l[-n] + 0.5
      nuevo[-1] <- nuevo[-1] | recarga
    }
    stint <- cumsum(nuevo)
    df$vueltas_stint[idx] <- ave(seq_len(n), stint, FUN = seq_along)
  }
  df
}

normalizar_vueltas <- function(df) {
  if (!is.data.frame(df)) stop("La entrada debe ser un data.frame.")
  df <- normalizar_columnas(df)
  faltantes <- setdiff(COLUMNAS_REQUERIDAS, names(df))
  if (length(faltantes) > 0) {
    stop(sprintf("Faltan columnas obligatorias: %s", paste(faltantes, collapse = ", ")))
  }

  df <- detectar_unidades(df)

  for (col in intersect(COLUMNAS_TEXTO, names(df))) {
    df[[col]] <- trimws(as.character(df[[col]]))
    df[[col]][df[[col]] %in% c("", "NA")] <- NA_character_
  }
  for (col in intersect(COLUMNAS_NUMERICAS, names(df))) {
    df[[col]] <- .convertir_numero(df[[col]])
  }
  df$vuelta <- suppressWarnings(as.integer(df$vuelta))

  if (any(is.na(df$vuelta)) || any(is.na(df$tiempo_vuelta_s))) {
    stop("Hay filas sin 'vuelta' o sin 'tiempo_vuelta_s' válido.")
  }
  if (any(df$vuelta < 1)) {
    stop("Hay vueltas con número < 1: revisa la columna 'vuelta'.")
  }
  if (any(df$tiempo_vuelta_s <= 0)) {
    stop("Hay tiempos de vuelta <= 0: revisa la columna 'tiempo_vuelta_s'.")
  }
  duplicadas <- duplicated(df[c("carrera_id", "coche", "vuelta")])
  if (any(duplicadas)) {
    ej <- paste(utils::head(unique(df$vuelta[duplicadas]), 5), collapse = ", ")
    stop(sprintf("Hay vueltas duplicadas para el mismo coche en la misma carrera (p. ej. vuelta %s).", ej))
  }

  df <- df[order(df$carrera_id, df$coche, df$vuelta), , drop = FALSE]

  # `tiempo_acumulado_s` se calcula por coche si la columna falta o trae NA.
  if (!"tiempo_acumulado_s" %in% names(df)) df$tiempo_acumulado_s <- NA_real_
  if (any(is.na(df$tiempo_acumulado_s))) {
    acumulado <- ave(df$tiempo_vuelta_s, df$carrera_id, df$coche, FUN = cumsum)
    df$tiempo_acumulado_s[is.na(df$tiempo_acumulado_s)] <- acumulado[is.na(df$tiempo_acumulado_s)]
  }

  rownames(df) <- NULL
  agregar_vueltas_stint(df)
}

# Lee un CSV eligiendo encoding y separador: los Excel en español exportan
# ';' y Latin-1 con frecuencia, y los de Windows pueden traer BOM.
leer_csv_vueltas <- function(ruta) {
  primeras <- readLines(ruta, n = 50, warn = FALSE, encoding = "bytes")
  encoding <- if (any(!validUTF8(primeras))) "Latin-1" else "UTF-8"
  cabecera <- primeras[1]
  sep <- if (grepl(";", cabecera, fixed = TRUE)) ";" else if (grepl("\t", cabecera)) "\t" else ","
  df <- utils::read.csv(ruta, stringsAsFactors = FALSE,
                        na.strings = c("", "NA", "N/A", "null", "NULL", "NaN"),
                        check.names = FALSE, fileEncoding = encoding, sep = sep,
                        # Todo como texto: se normaliza después. Así "07" no se
                        # convierte en 7 (los números de coche no son cantidades)
                        # y las unidades/coma decimal se resuelven en un solo sitio.
                        colClasses = "character")
  names(df) <- sub("^\ufeff", "", names(df))
  df
}

cargar_vueltas_csv <- function(ruta, nombre = ruta) {
  if (!file.exists(ruta)) stop(sprintf("No existe el archivo: %s", ruta))
  # `nombre` = nombre original subido: el datapath de Shiny puede no
  # conservar la extensión.
  extension <- tolower(tools::file_ext(nombre))
  df <- switch(extension,
    csv = ,
    txt = leer_csv_vueltas(ruta),
    xlsx = ,
    xls = {
      if (!requireNamespace("readxl", quietly = TRUE)) {
        stop("Para leer Excel instala el paquete 'readxl' (o exporta el CSV).")
      }
      as.data.frame(readxl::read_excel(ruta))
    },
    stop(sprintf("Formato no soportado: '%s'. Usa .csv, .xlsx o .xls.", extension))
  )
  normalizar_vueltas(df)
}
