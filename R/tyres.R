# Degradación de neumáticos por regresión (MVP-BRIEF §5).
# `tiempo_vuelta_s ~ vueltas_stint + temperatura + combustible`, usando solo
# los predictores disponibles. Se excluyen las vueltas que no son verdes
# (SC/VSC/bandera roja) cuando existe la columna `flag`.

preparar_datos_neumaticos <- function(df) {
  if (!"vueltas_stint" %in% names(df)) df <- agregar_vueltas_stint(df)
  datos <- df[!is.na(df$tiempo_vuelta_s) & !is.na(df$vueltas_stint) &
                df$tiempo_vuelta_s > 0, , drop = FALSE]
  if ("flag" %in% names(datos)) {
    # Excluye solo lo que NO es verde: un vocabulario desconocido en `flag`
    # no debe borrar todas las vueltas (antes, si no había ninguna "green",
    # se colaban las de SC).
    datos <- datos[es_vuelta_verde(datos$flag), , drop = FALSE]
  }
  datos
}

ajustar_degradacion <- function(df, min_obs = CFG$min_obs_regresion) {
  datos <- preparar_datos_neumaticos(df)
  predictoras <- "vueltas_stint"
  for (col in c("temperatura_pista", "combustible_l")) {
    if (col %in% names(datos) &&
        sum(!is.na(datos[[col]])) >= min_obs &&
        stats::sd(datos[[col]], na.rm = TRUE) > 0) {
      predictoras <- c(predictoras, col)
    }
  }
  datos <- stats::na.omit(datos[, c("tiempo_vuelta_s", predictoras), drop = FALSE])

  if (nrow(datos) < max(min_obs, length(predictoras) + 2)) {
    return(list(modelo = NULL, predictoras = predictoras, n_obs = nrow(datos),
                coef_degradacion_s_vuelta = NA_real_, valores_referencia = list(),
                mensaje = sprintf(
                  "Datos insuficientes para la regresión (n=%d, mínimo %d).",
                  nrow(datos), max(min_obs, length(predictoras) + 2))))
  }

  formula <- stats::as.formula(paste("tiempo_vuelta_s ~",
                                     paste(predictoras, collapse = " + ")))
  modelo <- stats::lm(formula, data = datos)
  referencias <- lapply(setdiff(predictoras, "vueltas_stint"),
                        function(col) stats::median(datos[[col]]))
  names(referencias) <- setdiff(predictoras, "vueltas_stint")

  list(modelo = modelo, predictoras = predictoras, n_obs = nrow(datos),
       coef_degradacion_s_vuelta = unname(stats::coef(modelo)["vueltas_stint"]),
       valores_referencia = referencias,
       mensaje = "Modelo ajustado.")
}

predecir_curva_degradacion <- function(ajuste, vueltas_stint = 1:40) {
  nuevo <- data.frame(vueltas_stint = vueltas_stint)
  for (nm in names(ajuste$valores_referencia)) {
    nuevo[[nm]] <- ajuste$valores_referencia[[nm]]
  }
  tiempo <- if (is.null(ajuste$modelo)) {
    rep(NA_real_, length(vueltas_stint))
  } else {
    as.numeric(stats::predict(ajuste$modelo, newdata = nuevo))
  }
  data.frame(vueltas_stint = vueltas_stint, tiempo_predicho_s = tiempo)
}

# Primera vuelta del stint en la que el tiempo predicho supera al de la
# vuelta 1 en `umbral_s` segundos. NA_integer_ si no ocurre en el rango.
vuelta_caida_rendimiento <- function(ajuste, umbral_s = 1, max_vueltas = CFG$max_vueltas_curva) {
  curva <- predecir_curva_degradacion(ajuste, seq_len(max_vueltas))
  if (all(is.na(curva$tiempo_predicho_s))) return(NA_integer_)
  sobre <- which(curva$tiempo_predicho_s - curva$tiempo_predicho_s[1] >= umbral_s)
  if (length(sobre) == 0) NA_integer_ else curva$vueltas_stint[sobre[1]]
}

# Resumen de consistencia del piloto sobre las vueltas en verde.
resumen_consistencia <- function(df) {
  datos <- preparar_datos_neumaticos(df)
  t <- datos$tiempo_vuelta_s
  if (length(t) == 0) {
    return(list(n = 0L, mejor_s = NA_real_, mediana_s = NA_real_,
                p90_s = NA_real_, desvio_s = NA_real_, dentro_1s = NA_real_))
  }
  mejor <- min(t)
  list(
    n = length(t),
    mejor_s = mejor,
    mediana_s = stats::median(t),
    p90_s = unname(stats::quantile(t, 0.90)),
    desvio_s = stats::sd(t),
    dentro_1s = mean(t <= mejor + 1)
  )
}

# Resumen de ritmo/consistencia por coche (o coche+carrera) para comparar
# participantes: una fila por coche ordenada por mejor vuelta.
resumen_por_coche <- function(df) {
  vacio <- data.frame(
    carrera_id = character(0), coche = character(0), pilotos = character(0),
    vueltas = integer(0), mejor_s = numeric(0), mediana_s = numeric(0),
    p90_s = numeric(0), desvio_s = numeric(0), dentro_1s = numeric(0),
    delta_mejor_s = numeric(0), stringsAsFactors = FALSE
  )
  if (nrow(df) == 0) return(vacio)
  datos <- preparar_datos_neumaticos(df)
  if (nrow(datos) == 0) return(vacio)
  filas <- lapply(split(datos, list(datos$carrera_id, datos$coche), drop = TRUE),
                  function(g) {
                    t <- g$tiempo_vuelta_s
                    mejor <- min(t)
                    pilotos <- if ("piloto" %in% names(g)) {
                      v <- unique(stats::na.omit(g$piloto))
                      if (length(v) == 0) "s/d" else paste(v, collapse = " / ")
                    } else {
                      "s/d"
                    }
                    data.frame(
                      carrera_id = g$carrera_id[1], coche = g$coche[1],
                      pilotos = pilotos, vueltas = length(t), mejor_s = mejor,
                      mediana_s = stats::median(t),
                      p90_s = unname(stats::quantile(t, 0.90)),
                      desvio_s = stats::sd(t),
                      dentro_1s = mean(t <= mejor + 1),
                      stringsAsFactors = FALSE
                    )
                  })
  res <- do.call(rbind, filas)
  res$delta_mejor_s <- res$mejor_s - min(res$mejor_s)
  rownames(res) <- NULL
  res[order(res$mejor_s), , drop = FALSE]
}

# Resumen por stint: vueltas, compuesto, mejor/media/desvío y delta contra la
# mejor vuelta de toda la carrera. Los stints se numeran con `vueltas_stint`
# sobre TODOS los datos (antes de filtrar verdes) para no partir un stint en
# dos cuando hay vueltas de SC en medio.
resumen_stints <- function(df) {
  vacio <- data.frame(
    stint = integer(0), coche = character(0), compuesto = character(0),
    vueltas = integer(0), mejor_s = numeric(0), media_s = numeric(0),
    desvio_s = numeric(0), delta_mejor_s = numeric(0), stringsAsFactors = FALSE
  )
  if (nrow(df) == 0) return(vacio)
  todo <- df[order(df$carrera_id, df$coche, df$vuelta), , drop = FALSE]
  todo$stint <- pmax(1L, as.integer(
    ave(ifelse(todo$vueltas_stint == 1, 1L, 0L),
        todo$carrera_id, todo$coche, FUN = cumsum)
  ))
  datos <- preparar_datos_neumaticos(todo)
  if (nrow(datos) == 0) return(vacio)
  mejor_global <- min(datos$tiempo_vuelta_s)
  claves <- interaction(datos$carrera_id, datos$coche, datos$stint,
                        drop = TRUE, sep = "\r")
  filas <- lapply(split(datos, claves), function(d) {
    compuesto <- if ("tipo_neumatico" %in% names(d)) {
      v <- unique(stats::na.omit(d$tipo_neumatico))
      if (length(v) == 0) "s/d" else paste(v, collapse = "/")
    } else {
      "s/d"
    }
    data.frame(
      stint = d$stint[1], coche = d$coche[1], compuesto = compuesto,
      vueltas = nrow(d), mejor_s = min(d$tiempo_vuelta_s),
      media_s = mean(d$tiempo_vuelta_s),
      desvio_s = if (nrow(d) > 1) stats::sd(d$tiempo_vuelta_s) else NA_real_,
      delta_mejor_s = min(d$tiempo_vuelta_s) - mejor_global,
      stringsAsFactors = FALSE
    )
  })
  res <- do.call(rbind, filas)
  rownames(res) <- NULL
  res[order(res$stint), , drop = FALSE]
}
