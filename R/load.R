# Ingesta de tiempos de vuelta -> data.frame normalizada (MVP-BRIEF §3-4).
# Solo R base: el núcleo no depende de tidyverse para poder testearse en cualquier máquina.

COLUMNAS_REQUERIDAS <- c("carrera_id", "coche", "vuelta", "tiempo_vuelta_s")
COLUMNAS_TEXTO <- c("carrera_id", "coche", "piloto", "tipo_neumatico", "flag", "notas")
COLUMNAS_NUMERICAS <- c("tiempo_vuelta_s", "tiempo_acumulado_s", "combustible_l",
                        "presion_neumatico", "temperatura_pista", "posicion")

# Detecta el número de stint: se reinicia cuando cambia el tipo de neumático.
agregar_vueltas_stint <- function(df) {
  df <- df[order(df$carrera_id, df$coche, df$vuelta), , drop = FALSE]
  stint <- integer(nrow(df))
  for (i in seq_len(nrow(df))) {
    if (i == 1) {
      stint[i] <- 1L
    } else {
      mismo_grupo <- df$carrera_id[i] == df$carrera_id[i - 1] &&
        df$coche[i] == df$coche[i - 1]
      cambio_neumatico <- "tipo_neumatico" %in% names(df) &&
        !is.na(df$tipo_neumatico[i]) && !is.na(df$tipo_neumatico[i - 1]) &&
        df$tipo_neumatico[i] != df$tipo_neumatico[i - 1]
      stint[i] <- if (mismo_grupo && !cambio_neumatico) stint[i - 1] + 1L else 1L
    }
  }
  df$vueltas_stint <- stint
  df
}

normalizar_vueltas <- function(df) {
  if (!is.data.frame(df)) stop("La entrada debe ser un data.frame.")
  faltantes <- setdiff(COLUMNAS_REQUERIDAS, names(df))
  if (length(faltantes) > 0) {
    stop(sprintf("Faltan columnas obligatorias: %s", paste(faltantes, collapse = ", ")))
  }

  for (col in intersect(COLUMNAS_TEXTO, names(df))) df[[col]] <- as.character(df[[col]])
  for (col in intersect(COLUMNAS_NUMERICAS, names(df))) df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
  df$vuelta <- suppressWarnings(as.integer(df$vuelta))

  if (any(is.na(df$vuelta)) || any(is.na(df$tiempo_vuelta_s))) {
    stop("Hay filas sin 'vuelta' o sin 'tiempo_vuelta_s' válido.")
  }
  if (any(duplicated(df[c("carrera_id", "coche", "vuelta")]))) {
    stop("Hay vueltas duplicadas para el mismo coche en la misma carrera.")
  }

  df <- df[order(df$carrera_id, df$coche, df$vuelta), , drop = FALSE]

  # `tiempo_acumulado_s` se calcula por coche si la columna falta o trae NA.
  if (!"tiempo_acumulado_s" %in% names(df)) df$tiempo_acumulado_s <- NA_real_
  if (any(is.na(df$tiempo_acumulado_s))) {
    acumulado <- ave(df$tiempo_vuelta_s, df$carrera_id, df$coche, FUN = cumsum)
    df$tiempo_acumulado_s[is.na(df$tiempo_acumulado_s)] <- acumulado[is.na(df$tiempo_acumulado_s)]
  }

  agregar_vueltas_stint(df)
}

cargar_vueltas_csv <- function(ruta) {
  if (!file.exists(ruta)) stop(sprintf("No existe el archivo: %s", ruta))
  extension <- tolower(tools::file_ext(ruta))
  df <- switch(extension,
    csv = utils::read.csv(ruta, stringsAsFactors = FALSE,
                           na.strings = c("", "NA"), check.names = FALSE,
                           encoding = "UTF-8"),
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
