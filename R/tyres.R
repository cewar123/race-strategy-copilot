# Degradación de neumáticos por regresión (MVP-BRIEF §5).
#
# Mejoras sobre el MVP original:
# 1. Excluye vueltas no verdes (SC/VSC/red) y vueltas de entrada/salida de boxes
#    (`es_pit_lap`), evitando que una parada contamine la pendiente.
# 2. Descuenta físicamente el efecto del peso del combustible antes de ajustar
#    `lm()` cuando existe `combustible_l`, eliminando la multicolinealidad
#    severa (`vueltas_stint` vs `combustible_l`) que invertía o anulaba la
#    pendiente en stints que parten llenos.
# 3. Estratifica/ajusta por `tipo_neumatico` cuando hay varios compuestos en
#    el dataset y ofrece `ajustar_degradacion_por_compuesto()`.

preparar_datos_neumaticos <- function(df) {
  if (!"vueltas_stint" %in% names(df)) df <- agregar_vueltas_stint(df)
  datos <- df[!is.na(df$tiempo_vuelta_s) & !is.na(df$vueltas_stint) &
                df$tiempo_vuelta_s > 0, , drop = FALSE]
  if ("flag" %in% names(datos)) {
    datos <- datos[es_vuelta_verde(datos$flag), , drop = FALSE]
  }
  if ("es_pit_lap" %in% names(datos)) {
    datos <- datos[is.na(datos$es_pit_lap) | !datos$es_pit_lap, , drop = FALSE]
  }
  datos
}

# Elimina el efecto estimado del peso de la gasolina sobre cada vuelta para
# aislar el desgaste puro del neumático sin multicolinealidad con `vueltas_stint`.
.descontar_peso_combustible <- function(datos,
                                        peso_auto_piloto_kg = CFG$peso_auto_piloto_kg,
                                        densidad_gasolina_kg_l = CFG$densidad_gasolina_kg_l,
                                        exponente_peso = CFG$exponente_peso,
                                        combustible_referencia_l = CFG$combustible_referencia_l) {
  if (!"combustible_l" %in% names(datos) || all(is.na(datos$combustible_l))) {
    return(list(tiempo = datos$tiempo_vuelta_s, corregido = FALSE))
  }
  comb <- pmax(datos$combustible_l, 0)
  ok <- is.finite(comb)
  if (!any(ok)) return(list(tiempo = datos$tiempo_vuelta_s, corregido = FALSE))
  masa_ref <- peso_auto_piloto_kg + combustible_referencia_l * densidad_gasolina_kg_l
  masa_tot <- peso_auto_piloto_kg + comb * densidad_gasolina_kg_l
  factor_masa <- (masa_tot / masa_ref)^exponente_peso
  tiempo_corr <- datos$tiempo_vuelta_s
  tiempo_corr[ok] <- datos$tiempo_vuelta_s[ok] / factor_masa[ok]
  list(tiempo = tiempo_corr, corregido = TRUE)
}

ajustar_degradacion <- function(df, min_obs = CFG$min_obs_regresion,
                                peso_auto_piloto_kg = CFG$peso_auto_piloto_kg,
                                densidad_gasolina_kg_l = CFG$densidad_gasolina_kg_l,
                                exponente_peso = CFG$exponente_peso) {
  datos <- preparar_datos_neumaticos(df)
  if (nrow(datos) == 0) {
    return(list(modelo = NULL, predictoras = "vueltas_stint", n_obs = 0L,
                coef_degradacion_s_vuelta = NA_real_, valores_referencia = list(),
                combustible_corregido = FALSE, por_compuesto = NULL,
                mensaje = sprintf("Datos insuficientes para la regresi\u00f3n (n=0, m\u00ednimo %d).", min_obs)))
  }

  corr <- .descontar_peso_combustible(
    datos, peso_auto_piloto_kg = peso_auto_piloto_kg,
    densidad_gasolina_kg_l = densidad_gasolina_kg_l,
    exponente_peso = exponente_peso
  )
  datos$.tiempo_objetivo <- corr$tiempo

  predictoras <- "vueltas_stint"
  if ("temperatura_pista" %in% names(datos) &&
      sum(!is.na(datos$temperatura_pista)) >= min_obs &&
      stats::sd(datos$temperatura_pista, na.rm = TRUE) > 0) {
    predictoras <- c(predictoras, "temperatura_pista")
  }

  tiene_comp <- "tipo_neumatico" %in% names(datos) &&
    sum(!is.na(datos$tipo_neumatico)) >= min_obs
  comp_niveles <- if (tiene_comp) {
    tab <- table(datos$tipo_neumatico[!is.na(datos$tipo_neumatico)])
    names(tab[tab >= 3])
  } else {
    character(0)
  }
  multi_compuesto <- length(comp_niveles) >= 2L
  if (multi_compuesto) {
    datos <- datos[datos$tipo_neumatico %in% comp_niveles, , drop = FALSE]
    datos$tipo_neumatico <- factor(datos$tipo_neumatico)
  }

  cols_req <- unique(c(".tiempo_objetivo", predictoras,
                       if (multi_compuesto) "tipo_neumatico"))
  datos <- stats::na.omit(datos[, cols_req, drop = FALSE])

  min_req <- max(min_obs, length(predictoras) + if (multi_compuesto) length(comp_niveles) + 2L else 2L)
  if (nrow(datos) < min_req || stats::sd(datos$vueltas_stint) == 0) {
    return(list(modelo = NULL, predictoras = predictoras, n_obs = nrow(datos),
                coef_degradacion_s_vuelta = NA_real_, valores_referencia = list(),
                combustible_corregido = corr$corregido, por_compuesto = NULL,
                mensaje = sprintf(
                  "Datos insuficientes para la regresi\u00f3n (n=%d, m\u00ednimo %d).",
                  nrow(datos), min_req)))
  }

  rhs <- if (multi_compuesto) {
    c(paste0("vueltas_stint * tipo_neumatico"),
      setdiff(predictoras, "vueltas_stint"))
  } else {
    predictoras
  }
  formula <- stats::as.formula(paste(".tiempo_objetivo ~", paste(rhs, collapse = " + ")))
  modelo <- stats::lm(formula, data = datos)

  referencias <- lapply(setdiff(predictoras, "vueltas_stint"),
                        function(col) stats::median(datos[[col]]))
  names(referencias) <- setdiff(predictoras, "vueltas_stint")
  if (multi_compuesto) {
    # Referencia: compuesto más frecuente (o "medio" si existe)
    niv <- levels(datos$tipo_neumatico)
    comp_ref <- if ("medio" %in% niv) "medio" else names(which.max(table(datos$tipo_neumatico)))
    referencias$tipo_neumatico <- factor(comp_ref, levels = niv)
  }

  por_comp <- ajustar_degradacion_por_compuesto(
    df, min_obs = max(5L, as.integer(min_obs / 2L)),
    peso_auto_piloto_kg = peso_auto_piloto_kg,
    densidad_gasolina_kg_l = densidad_gasolina_kg_l,
    exponente_peso = exponente_peso
  )

  # Pendiente principal: si es multi-compuesto, pendiente del compuesto de
  # referencia (evaluada por diferencia finita para incluir interacción).
  deg_ref <- {
    n1 <- data.frame(vueltas_stint = 1)
    n2 <- data.frame(vueltas_stint = 2)
    for (nm in names(referencias)) {
      n1[[nm]] <- referencias[[nm]]
      n2[[nm]] <- referencias[[nm]]
    }
    as.numeric(stats::predict(modelo, newdata = n2) -
                 stats::predict(modelo, newdata = n1))
  }

  msg <- paste0(
    "Modelo ajustado",
    if (corr$corregido) " (corregido por peso de combustible)" else "",
    if (multi_compuesto) sprintf(" \u00b7 %d compuestos", length(comp_niveles)) else "",
    "."
  )
  predictoras_out <- c(predictoras, if (multi_compuesto) "tipo_neumatico")
  list(modelo = modelo, predictoras = predictoras_out, n_obs = nrow(datos),
       coef_degradacion_s_vuelta = deg_ref,
       valores_referencia = referencias,
       combustible_corregido = corr$corregido,
       por_compuesto = por_comp,
       mensaje = msg)
}

# Ajusta degradación independiente por cada compuesto presente en `df`.
ajustar_degradacion_por_compuesto <- function(df, min_obs = 5L,
                                              peso_auto_piloto_kg = CFG$peso_auto_piloto_kg,
                                              densidad_gasolina_kg_l = CFG$densidad_gasolina_kg_l,
                                              exponente_peso = CFG$exponente_peso) {
  vacio <- data.frame(
    compuesto = character(0), n_obs = integer(0),
    degradacion_s_vuelta = numeric(0), intercepto_s = numeric(0),
    r2 = numeric(0), stringsAsFactors = FALSE
  )
  datos <- preparar_datos_neumaticos(df)
  if (nrow(datos) == 0 || !"tipo_neumatico" %in% names(datos)) return(vacio)
  datos <- datos[!is.na(datos$tipo_neumatico), , drop = FALSE]
  if (nrow(datos) == 0) return(vacio)
  corr <- .descontar_peso_combustible(
    datos, peso_auto_piloto_kg = peso_auto_piloto_kg,
    densidad_gasolina_kg_l = densidad_gasolina_kg_l,
    exponente_peso = exponente_peso
  )
  datos$.tiempo_objetivo <- corr$tiempo
  grupos <- split(datos, datos$tipo_neumatico, drop = TRUE)
  filas <- lapply(names(grupos), function(comp) {
    g <- grupos[[comp]]
    if (nrow(g) < min_obs || stats::sd(g$vueltas_stint) == 0) return(NULL)
    m <- stats::lm(.tiempo_objetivo ~ vueltas_stint, data = g)
    sm <- summary(m)
    data.frame(
      compuesto = comp,
      n_obs = nrow(g),
      degradacion_s_vuelta = unname(stats::coef(m)["vueltas_stint"]),
      intercepto_s = unname(stats::coef(m)["(Intercept)"]),
      r2 = unname(sm$r.squared),
      stringsAsFactors = FALSE
    )
  })
  filas <- Filter(Negate(is.null), filas)
  if (length(filas) == 0) return(vacio)
  res <- do.call(rbind, filas)
  rownames(res) <- NULL
  res
}

predecir_curva_degradacion <- function(ajuste, vueltas_stint = 1:40,
                                       compuesto = NULL) {
  nuevo <- data.frame(vueltas_stint = vueltas_stint)
  for (nm in names(ajuste$valores_referencia)) {
    if (nm == "tipo_neumatico" && !is.null(compuesto) &&
        compuesto %in% levels(ajuste$valores_referencia[[nm]])) {
      nuevo[[nm]] <- factor(compuesto, levels = levels(ajuste$valores_referencia[[nm]]))
    } else {
      nuevo[[nm]] <- ajuste$valores_referencia[[nm]]
    }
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

# Resumen de consistencia del piloto sobre las vueltas en verde (sin pit-laps).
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
# sobre TODOS los datos (antes de filtrar verdes/boxes) para no partir un
# stint en dos cuando hay vueltas de SC en medio.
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
