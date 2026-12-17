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
