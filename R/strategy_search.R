# Buscador determinista de estrategias y presets de compuesto.
#
# No es un optimizador matemático: evalúa una rejilla de candidatos
# (n.º de paradas × patrón de vueltas × modo de repostaje × compuesto por
# stint) y devuelve los mejores según el modelo de tiempo. El nombre
# "óptima" se refiere a lo mejor de esa rejilla, no a un óptimo global.

# Presets de compuesto (supuestos editables, no datos de ningún fabricante):
# el blando es más rápido en fresco pero cae antes; el duro dura más.
# Los deltas son la diferencia de vuelta en fresco entre compuestos con el
# medio como referencia (offset 0).
compuestos_predefinidos <- function(delta_blando_medio_s = CFG$delta_blando_medio_s,
                                    delta_blando_duro_s = CFG$delta_blando_duro_s,
                                    factor_degradacion_blando = CFG$factor_degradacion_blando,
                                    factor_degradacion_duro = CFG$factor_degradacion_duro,
                                    cliff_blando_vueltas = CFG$cliff_blando_vueltas,
                                    cliff_medio_vueltas = CFG$cliff_medio_vueltas,
                                    cliff_duro_vueltas = CFG$cliff_duro_vueltas) {
  data.frame(
    nombre = c("blando", "medio", "duro"),
    offset_s = c(-delta_blando_medio_s, 0,
                 delta_blando_duro_s - delta_blando_medio_s),
    factor_degradacion = c(factor_degradacion_blando, 1.0, factor_degradacion_duro),
    vuelta_cliff = c(cliff_blando_vueltas, cliff_medio_vueltas, cliff_duro_vueltas),
    salto_cliff_s = c(CFG$salto_cliff_blando_s, CFG$salto_cliff_medio_s,
                      CFG$salto_cliff_duro_s),
    degradacion_cliff_s_vuelta = c(CFG$degradacion_cliff_blando_s_vuelta,
                                   CFG$degradacion_cliff_medio_s_vuelta,
                                   CFG$degradacion_cliff_duro_s_vuelta),
    stringsAsFactors = FALSE
  )
}

# Filas de compuesto por stint con la degradación ya escalada a la base dada.
compuestos_para_plan <- function(nombres, degradacion_base_s_vuelta,
                                 delta_blando_medio_s = CFG$delta_blando_medio_s,
                                 delta_blando_duro_s = CFG$delta_blando_duro_s,
                                 factor_degradacion_blando = CFG$factor_degradacion_blando,
                                 factor_degradacion_duro = CFG$factor_degradacion_duro,
                                 cliff_blando_vueltas = CFG$cliff_blando_vueltas,
                                 cliff_medio_vueltas = CFG$cliff_medio_vueltas,
                                 cliff_duro_vueltas = CFG$cliff_duro_vueltas) {
  predef <- compuestos_predefinidos(
    delta_blando_medio_s, delta_blando_duro_s,
    factor_degradacion_blando, factor_degradacion_duro,
    cliff_blando_vueltas, cliff_medio_vueltas, cliff_duro_vueltas
  )
  idx <- match(nombres, predef$nombre)
  if (any(is.na(idx))) {
    stop("Compuesto no reconocido: ",
         paste(setdiff(nombres, predef$nombre), collapse = ", "))
  }
  filas <- predef[idx, , drop = FALSE]
  data.frame(
    nombre = filas$nombre,
    offset_s = filas$offset_s,
    degradacion_s_vuelta = degradacion_base_s_vuelta * filas$factor_degradacion,
    vuelta_cliff = filas$vuelta_cliff,
    salto_cliff_s = filas$salto_cliff_s,
    degradacion_cliff_s_vuelta = filas$degradacion_cliff_s_vuelta,
    stringsAsFactors = FALSE
  )
}

buscar_estrategia_optima <- function(vueltas_totales, capacidad_l,
                                     consumo_l_vuelta, reserva_l = CFG$reserva_l,
                                     perdida_parada_s = CFG$perdida_parada_s,
                                     tiempo_extra_parada_s = CFG$tiempo_extra_parada_s,
                                     tiempo_optimo_s = NA_real_,
                                     tiempo_base_s = NA_real_,
                                     peso_auto_piloto_kg = NA_real_,
                                     densidad_gasolina_kg_l = CFG$densidad_gasolina_kg_l,
                                     exponente_peso = CFG$exponente_peso,
                                     degradacion_base_s_vuelta = 0,
                                     compuestos_disponibles = "medio",
                                     delta_blando_medio_s = CFG$delta_blando_medio_s,
                                     delta_blando_duro_s = CFG$delta_blando_duro_s,
                                     factor_degradacion_blando = CFG$factor_degradacion_blando,
                                     factor_degradacion_duro = CFG$factor_degradacion_duro,
                                     cliff_blando_vueltas = CFG$cliff_blando_vueltas,
                                     cliff_medio_vueltas = CFG$cliff_medio_vueltas,
                                     cliff_duro_vueltas = CFG$cliff_duro_vueltas,
                                     max_paradas = CFG$max_paradas_busqueda,
                                     top_n = 5) {
  predef <- compuestos_predefinidos(
    delta_blando_medio_s, delta_blando_duro_s,
    factor_degradacion_blando, factor_degradacion_duro,
    cliff_blando_vueltas, cliff_medio_vueltas, cliff_duro_vueltas
  )
  if (length(compuestos_disponibles) == 0) {
    stop("Elige al menos un compuesto disponible.")
  }
  if (!all(compuestos_disponibles %in% predef$nombre)) {
    stop("Compuestos no reconocidos: ",
         paste(setdiff(compuestos_disponibles, predef$nombre), collapse = ", "))
  }

  asignaciones <- function(n_stints) {
    candidatas <- lapply(compuestos_disponibles, function(nm) rep(nm, n_stints))
    if (length(compuestos_disponibles) > 1) {
      idx <- round(seq(1, length(compuestos_disponibles), length.out = n_stints))
      candidatas[[length(candidatas) + 1]] <- compuestos_disponibles[idx]
      candidatas[[length(candidatas) + 1]] <- rev(compuestos_disponibles[idx])
    }
    candidatas[!duplicated(lapply(candidatas, paste, collapse = "|"))]
  }

  patrones <- function(n) {
    if (n == 0) return(list(integer(0)))
    fracciones <- seq_len(n) / (n + 1)
    vueltas_patron <- list(
      round(fracciones * vueltas_totales),
      round(fracciones^1.3 * vueltas_totales),
      round(fracciones^0.75 * vueltas_totales)
    )
    unicos <- list()
    for (v in vueltas_patron) {
      llave <- paste(v, collapse = ",")
      if (!llave %in% unicos) unicos[[llave]] <- v
    }
    unicos
  }

  columnas <- c("n_paradas", "paradas_en_vuelta", "modo_repostaje", "compuestos",
                "total_s", "tiempo_vueltas_s", "tiempo_paradas_s",
                "combustible_minimo_l")
  filas <- list()
  vistas <- character(0)
  for (n in 0:max_paradas) {
    for (laps in patrones(n)) {
      laps <- tryCatch(validar_paradas(laps, vueltas_totales),
                       error = function(e) NULL)
      if (is.null(laps)) next
      for (modo in c("lleno", "justo")) {
        detalle <- tryCatch(
          resumir_plan(vueltas_totales, capacidad_l, consumo_l_vuelta,
                       paradas = laps, modo_repostaje = modo,
                       reserva_l = reserva_l),
          error = function(e) NULL
        )
        if (is.null(detalle) || !detalle$resumen$factible) next
        for (asignacion in asignaciones(n + 1)) {
          llave <- paste(paste(laps, collapse = ","), modo,
                         paste(asignacion, collapse = "|"), sep = ";")
          if (llave %in% vistas) next
          vistas <- c(vistas, llave)
          compuestos <- compuestos_para_plan(
            asignacion, degradacion_base_s_vuelta,
            delta_blando_medio_s, delta_blando_duro_s,
            factor_degradacion_blando, factor_degradacion_duro,
            cliff_blando_vueltas, cliff_medio_vueltas, cliff_duro_vueltas
          )
          # Se reutiliza la trayectoria ya calculada: antes se recalculaba
          # dos veces por candidato.
          tt <- tiempo_total_plan(
            vueltas_totales, capacidad_l, consumo_l_vuelta,
            paradas = laps, compuestos = compuestos,
            trayectoria = detalle$trayectoria,
            reserva_l = reserva_l, perdida_parada_s = perdida_parada_s,
            tiempo_extra_parada_s = tiempo_extra_parada_s,
            tiempo_optimo_s = tiempo_optimo_s, tiempo_base_s = tiempo_base_s,
            peso_auto_piloto_kg = peso_auto_piloto_kg,
            densidad_gasolina_kg_l = densidad_gasolina_kg_l,
            exponente_peso = exponente_peso
          )
          filas[[length(filas) + 1]] <- data.frame(
            n_paradas = n,
            paradas_en_vuelta = paste(laps, collapse = ", "),
            modo_repostaje = modo,
            compuestos = paste(asignacion, collapse = " → "),
            total_s = tt$total_s,
            tiempo_vueltas_s = tt$tiempo_vueltas_s,
            tiempo_paradas_s = tt$tiempo_paradas_s,
            combustible_minimo_l = detalle$resumen$combustible_minimo_l,
            stringsAsFactors = FALSE
          )
        }
      }
    }
  }

  if (length(filas) == 0) {
    vacio <- data.frame(n_paradas = integer(0), paradas_en_vuelta = character(0),
                        modo_repostaje = character(0), compuestos = character(0),
                        total_s = numeric(0), tiempo_vueltas_s = numeric(0),
                        tiempo_paradas_s = numeric(0), combustible_minimo_l = numeric(0),
                        stringsAsFactors = FALSE)
    return(vacio[, columnas])
  }
  resultado <- do.call(rbind, filas)
  resultado <- resultado[order(resultado$total_s), , drop = FALSE]
  rownames(resultado) <- NULL
  utils::head(resultado, top_n)
}
