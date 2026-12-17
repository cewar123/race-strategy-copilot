# Monte Carlo de carrera (MVP-BRIEF §6).
#
# Safety Car: el parámetro primitivo es la FRECUENCIA por vuelta
# (`sc_tasa_por_vuelta` = neutralizaciones esperadas por vuelta; p. ej.
# 0.01 ≈ 1 cada 100 vueltas). Cada vuelta puede iniciar un SC (Bernoulli),
# así que en carreras largas puede haber varias neutralizaciones y la
# probabilidad de al menos una se DERIVA: P(≥1) = 1 - (1 - h)^N.
# Cada SC dura ~Poisson(media en vueltas); las vueltas activas son la
# unión de los eventos. Bajo SC baja el consumo, cada vuelta suma una
# penalización de tiempo, y parar durante un SC pierde menos tiempo
# que en verde (`perdida_parada_sc_s`) — esa es la ventana estratégica.

# Probabilidad de ≥1 neutralización en una carrera de `vueltas` vueltas.
prob_al_menos_un_sc <- function(tasa_por_vuelta, vueltas) {
  1 - (1 - tasa_por_vuelta)^vueltas
}

# Tasa por vuelta equivalente a una probabilidad de carrera dada
# (inversa exacta de `prob_al_menos_un_sc`).
tasa_desde_prob_carrera <- function(prob_carrera, vueltas) {
  1 - (1 - prob_carrera)^(1 / vueltas)
}

.validar_mc <- function(vueltas_totales, capacidad_l, consumo_medio,
                        consumo_sd, perdida_parada_s, tasa) {
  if (vueltas_totales < 1 || capacidad_l <= 0 || consumo_medio <= 0 || consumo_sd < 0) {
    stop("Parámetros de carrera/consumo inválidos (positivos; desvío >= 0).")
  }
  if (perdida_parada_s < 0) stop("`perdida_parada_s` debe ser >= 0.")
  if (is.na(tasa) || tasa < 0 || tasa > 1) {
    stop("`sc_tasa_por_vuelta` debe estar en [0, 1] (p. ej. 0.01 = 1 SC cada 100 vueltas).")
  }
}

simular_escenario_mc <- function(n_paradas = 1, vueltas_totales, capacidad_l,
                                 consumo_medio_l_vuelta, consumo_sd_l_vuelta,
                                 perdida_parada_s = 25,
                                 sc_tasa_por_vuelta = 0.01,
                                 sc_duracion_media_vueltas = 3,
                                 sc_penalizacion_s_por_vuelta = 15,
                                 sc_factor_consumo = 0.6,
                                 perdida_parada_sc_s = NA_real_,
                                 paradas = NULL, repostajes_l = NULL,
                                 modo_repostaje = NULL,
                                 reserva_l = 0, tiempo_extra_parada_s = 0,
                                 peso_auto_piloto_kg = NA_real_,
                                 densidad_gasolina_kg_l = 0.74,
                                 exponente_peso = 0.30,
                                 tiempo_optimo_s = NA_real_,
                                 degradacion_s_vuelta = 0,
                                 compuestos = NULL,
                                 tiempo_vuelta_base_s = NA_real_,
                                 n_sim = 1000, semilla = 42) {
  .validar_mc(vueltas_totales, capacidad_l, consumo_medio_l_vuelta,
              consumo_sd_l_vuelta, perdida_parada_s, sc_tasa_por_vuelta)
  if (sc_duracion_media_vueltas <= 0 || sc_penalizacion_s_por_vuelta < 0 ||
      sc_factor_consumo <= 0 || sc_factor_consumo > 1) {
    stop("Parámetros de SC inválidos: duración > 0, penalización >= 0 y factor de consumo en (0, 1].")
  }
  if (!is.na(semilla)) set.seed(semilla)  # reproducible; semilla = NA desactiva
  if (is.na(perdida_parada_sc_s)) perdida_parada_sc_s <- perdida_parada_s

  if (reserva_l < 0) stop("`reserva_l` debe ser >= 0.")
  paradas <- if (is.null(paradas)) {
    paradas_equilibradas(vueltas_totales, n_paradas)
  } else {
    validar_paradas(paradas, vueltas_totales)
  }
  if (is.null(modo_repostaje)) {
    modo_repostaje <- if (!is.null(repostajes_l)) "manual" else "lleno"
  }
  modo_repostaje <- match.arg(modo_repostaje, c("lleno", "justo", "manual"))
  if (modo_repostaje == "manual" &&
      (is.null(repostajes_l) || length(repostajes_l) != length(paradas) ||
       any(repostajes_l < 0))) {
    stop("`repostajes_l` debe traer un valor >= 0 por parada.")
  }
  cargas <- if (modo_repostaje == "manual") {
    repostajes_l
  } else if (modo_repostaje == "justo") {
    repostajes_para_plan(paradas, vueltas_totales, capacidad_l,
                         consumo_medio_l_vuelta, reserva_l, "justo")
  } else {
    NULL  # "lleno": se rellena hasta arriba en cada parada (según consumo simulado)
  }
  if (!is.na(tiempo_optimo_s) &&
      (is.na(peso_auto_piloto_kg) || peso_auto_piloto_kg <= 0 ||
       densidad_gasolina_kg_l <= 0 || tiempo_optimo_s <= 0)) {
    stop("Con `tiempo_optimo_s` hacen falta peso del auto+piloto > 0, densidad > 0 y tiempo óptimo > 0.")
  }
  # Vuelta dentro del stint en cada vuelta de carrera (para degradación).
  ultimo_corte <- c(0L, paradas)
  vueltas_stint_plan <- seq_len(vueltas_totales) - vapply(
    seq_len(vueltas_totales),
    function(v) as.integer(max(ultimo_corte[ultimo_corte < v])), integer(1)
  )
  base_s <- if (is.na(tiempo_vuelta_base_s)) 0 else vueltas_totales * tiempo_vuelta_base_s

  sin_combustible <- logical(n_sim)
  tiempo_total_s <- numeric(n_sim)
  eventos_sc <- integer(n_sim)
  vueltas_sc_total <- integer(n_sim)

  for (sim in seq_len(n_sim)) {
    consumo <- pmax(stats::rnorm(vueltas_totales, consumo_medio_l_vuelta,
                                 consumo_sd_l_vuelta), 0.01)

    # Neutralizaciones: inicios Bernoulli por vuelta, duración Poisson.
    inicios <- which(stats::runif(vueltas_totales) < sc_tasa_por_vuelta)
    activa <- rep(FALSE, vueltas_totales)
    for (inicio in inicios) {
      duracion <- max(1L, stats::rpois(1, sc_duracion_media_vueltas))
      activa[inicio:min(vueltas_totales, inicio + duracion - 1L)] <- TRUE
    }
    eventos_sc[sim] <- length(inicios)
    vueltas_sc_total[sim] <- sum(activa)

    # Tiempo perdido en paradas: menor si la parada cae bajo SC
    # (la vuelta de la parada o la siguiente es de SC).
    perdida_paradas <- sum(vapply(paradas, function(p) {
      if (activa[p] || (p < vueltas_totales && activa[p + 1L])) {
        perdida_parada_sc_s
      } else {
        perdida_parada_s
      }
    }, numeric(1))) + length(paradas) * tiempo_extra_parada_s

    # Combustible al inicio de cada vuelta (se sigue calculando aunque la
    # simulación ya haya violado la reserva, para el tiempo de vuelta).
    combustible_inicio <- numeric(vueltas_totales)
    combustible <- capacidad_l
    seco <- FALSE
    for (v in seq_len(vueltas_totales)) {
      combustible_inicio[v] <- combustible
      factor <- if (activa[v]) sc_factor_consumo else 1
      combustible <- combustible - consumo[v] * factor
      if (combustible < reserva_l) seco <- TRUE
      if (v %in% paradas && v < vueltas_totales) {
        combustible <- if (is.null(cargas)) {
          capacidad_l
        } else {
          min(capacidad_l, combustible + cargas[match(v, paradas)])
        }
      }
    }
    sin_combustible[sim] <- seco
    # Parámetros de compuesto por stint (vectores por vuelta).
    stint_id_plan <- cumsum(c(TRUE, vueltas_stint_plan[-1] == 1))
    if (!is.null(compuestos)) {
      if (nrow(compuestos) != length(paradas) + 1) {
        stop("`compuestos` debe traer una fila por stint (paradas + 1).")
      }
      offset_v <- compuestos$offset_s[stint_id_plan]
      deg_v <- compuestos$degradacion_s_vuelta[stint_id_plan]
      cliff_v <- compuestos$vuelta_cliff[stint_id_plan]
      salto_v <- compuestos$salto_cliff_s[stint_id_plan]
      deg_cliff_v <- compuestos$degradacion_cliff_s_vuelta[stint_id_plan]
    } else {
      offset_v <- 0; deg_v <- degradacion_s_vuelta; cliff_v <- Inf
      salto_v <- 0; deg_cliff_v <- 0
    }
    t_opt_eff <- if (!is.na(tiempo_optimo_s)) {
      tiempo_optimo_s
    } else if (!is.na(tiempo_vuelta_base_s)) {
      tiempo_vuelta_base_s
    } else {
      0
    }
    exp_eff <- if (!is.na(tiempo_optimo_s)) exponente_peso else 0
    peso_eff <- if (is.na(peso_auto_piloto_kg)) 1200 else peso_auto_piloto_kg
    tiempo_vueltas_sim <- sum(tiempo_vuelta_modelo(
      pmax(combustible_inicio, 0), vueltas_stint_plan, peso_eff,
      densidad_gasolina_kg_l, exp_eff, reserva_l,
      t_opt_eff, deg_v, offset_v, cliff_v, salto_v, deg_cliff_v
    ))
    tiempo_total_s[sim] <- tiempo_vueltas_sim + perdida_paradas +
      vueltas_sc_total[sim] * sc_penalizacion_s_por_vuelta
  }

  data.frame(
    n_paradas = length(paradas),
    prob_acabar = mean(!sin_combustible),
    riesgo_sin_combustible = mean(sin_combustible),
    sc_eventos_esperados = mean(eventos_sc),
    sc_vueltas_esperadas = mean(vueltas_sc_total),
    tiempo_total_mediana_s = stats::median(tiempo_total_s),
    tiempo_total_p10_s = unname(stats::quantile(tiempo_total_s, 0.10)),
    tiempo_total_p90_s = unname(stats::quantile(tiempo_total_s, 0.90)),
    stringsAsFactors = FALSE
  )
}

# Compara escenarios 1-3 paradas con la misma `semilla` inicial en cada uno,
# para que las diferencias vengan del plan y no del azar.
monte_carlo_escenarios <- function(vueltas_totales, capacidad_l,
                                   consumo_medio_l_vuelta, consumo_sd_l_vuelta,
                                   perdida_parada_s = 25,
                                   sc_tasa_por_vuelta = 0.01,
                                   sc_duracion_media_vueltas = 3,
                                   sc_penalizacion_s_por_vuelta = 15,
                                   sc_factor_consumo = 0.6,
                                   perdida_parada_sc_s = NA_real_,
                                   modo_repostaje = "lleno",
                                   reserva_l = 0, tiempo_extra_parada_s = 0,
                                   peso_auto_piloto_kg = NA_real_,
                                   densidad_gasolina_kg_l = 0.74,
                                   exponente_peso = 0.30,
                                   tiempo_optimo_s = NA_real_,
                                   degradacion_s_vuelta = 0,
                                   compuestos = NULL,
                                   tiempo_vuelta_base_s = NA_real_,
                                   n_sim = 1000, semilla = 42,
                                   n_paradas = 1:3) {
  do.call(rbind, lapply(n_paradas, function(np) {
    simular_escenario_mc(
      n_paradas = np, vueltas_totales = vueltas_totales, capacidad_l = capacidad_l,
      consumo_medio_l_vuelta = consumo_medio_l_vuelta,
      consumo_sd_l_vuelta = consumo_sd_l_vuelta,
      perdida_parada_s = perdida_parada_s,
      sc_tasa_por_vuelta = sc_tasa_por_vuelta,
      sc_duracion_media_vueltas = sc_duracion_media_vueltas,
      sc_penalizacion_s_por_vuelta = sc_penalizacion_s_por_vuelta,
      sc_factor_consumo = sc_factor_consumo,
      perdida_parada_sc_s = perdida_parada_sc_s,
      modo_repostaje = modo_repostaje,
      reserva_l = reserva_l, tiempo_extra_parada_s = tiempo_extra_parada_s,
      peso_auto_piloto_kg = peso_auto_piloto_kg,
      densidad_gasolina_kg_l = densidad_gasolina_kg_l,
      exponente_peso = exponente_peso,
      tiempo_optimo_s = tiempo_optimo_s,
      degradacion_s_vuelta = degradacion_s_vuelta,
      compuestos = compuestos,
      tiempo_vuelta_base_s = tiempo_vuelta_base_s,
      n_sim = n_sim, semilla = semilla
    )
  }))
}

# --- Buscador automático de estrategias -------------------------------------
# Presets de compuesto (supuestos editables, no datos de ningún fabricante):
# el blando es más rápido en fresco pero cae antes; el duro dura más.
# Los deltas son la diferencia de vuelta en fresco entre compuestos
# (p. ej. blando→medio ≈ 0.1-0.4 s, blando→duro ≈ 1-1.5 s según circuito),
# con el medio como referencia (offset 0).
compuestos_predefinidos <- function(delta_blando_medio_s = 0.4,
                                    delta_blando_duro_s = 0.9,
                                    factor_degradacion_blando = 1.4,
                                    factor_degradacion_duro = 0.65,
                                    cliff_blando_vueltas = 18,
                                    cliff_medio_vueltas = 28,
                                    cliff_duro_vueltas = 40) {
  data.frame(
    nombre = c("blando", "medio", "duro"),
    offset_s = c(-delta_blando_medio_s, 0,
                 delta_blando_duro_s - delta_blando_medio_s),
    factor_degradacion = c(factor_degradacion_blando, 1.0, factor_degradacion_duro),
    vuelta_cliff = c(cliff_blando_vueltas, cliff_medio_vueltas, cliff_duro_vueltas),
    salto_cliff_s = c(1.2, 1.0, 0.8),
    degradacion_cliff_s_vuelta = c(0.35, 0.25, 0.15),
    stringsAsFactors = FALSE
  )
}

# Filas de compuesto por stint con la degradación ya escalada a la base dada.
compuestos_para_plan <- function(nombres, degradacion_base_s_vuelta,
                                 delta_blando_medio_s = 0.4,
                                 delta_blando_duro_s = 0.9,
                                 factor_degradacion_blando = 1.4,
                                 factor_degradacion_duro = 0.65,
                                 cliff_blando_vueltas = 18,
                                 cliff_medio_vueltas = 28,
                                 cliff_duro_vueltas = 40) {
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

# Busca (deterministamente, sin azar) la combinación más rápida según el
# modelo peso+neumáticos: n.º de paradas × patrón de vueltas × modo de
# repostaje × compuesto por stint. Solo planes factibles de combustible
# (con la reserva) y devuelve el top ordenado por tiempo total predicho.
buscar_estrategia_optima <- function(vueltas_totales, capacidad_l,
                                     consumo_l_vuelta, reserva_l = 0,
                                     perdida_parada_s = 25,
                                     tiempo_extra_parada_s = 0,
                                     tiempo_optimo_s = NA_real_,
                                     tiempo_base_s = NA_real_,
                                     peso_auto_piloto_kg = NA_real_,
                                     densidad_gasolina_kg_l = 0.74,
                                     exponente_peso = 0.30,
                                     degradacion_base_s_vuelta = 0,
                                     compuestos_disponibles = "medio",
                                     delta_blando_medio_s = 0.4,
                                     delta_blando_duro_s = 0.9,
                                     factor_degradacion_blando = 1.4,
                                     factor_degradacion_duro = 0.65,
                                     cliff_blando_vueltas = 18,
                                     cliff_medio_vueltas = 28,
                                     cliff_duro_vueltas = 40,
                                     max_paradas = 4, top_n = 5) {
  predef <- compuestos_predefinidos(
    delta_blando_medio_s, delta_blando_duro_s,
    factor_degradacion_blando, factor_degradacion_duro,
    cliff_blando_vueltas, cliff_medio_vueltas, cliff_duro_vueltas
  )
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

  filas <- list()
  vistas <- character(0)
  for (n in 0:max_paradas) {
    for (laps in patrones(n)) {
      laps <- tryCatch(validar_paradas(laps, vueltas_totales),
                       error = function(e) NULL)
      if (is.null(laps)) next
      for (modo in c("lleno", "justo")) {
        resumen <- tryCatch(
          resumir_plan(vueltas_totales, capacidad_l, consumo_l_vuelta,
                       paradas = laps, modo_repostaje = modo,
                       reserva_l = reserva_l),
          error = function(e) NULL
        )
        if (is.null(resumen) || !resumen$resumen$factible) next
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
          tt <- tiempo_total_plan(
            vueltas_totales, capacidad_l, consumo_l_vuelta,
            paradas = laps, modo_repostaje = modo, compuestos = compuestos,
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
            combustible_minimo_l = resumen$resumen$combustible_minimo_l,
            stringsAsFactors = FALSE
          )
        }
      }
    }
  }

  columnas <- c("n_paradas", "paradas_en_vuelta", "modo_repostaje", "compuestos",
                "total_s", "tiempo_vueltas_s", "tiempo_paradas_s",
                "combustible_minimo_l")
  if (length(filas) == 0) return(data.frame(matrix(ncol = length(columnas),
                                                   nrow = 0))[ , columnas])
  resultado <- do.call(rbind, filas)
  resultado <- resultado[order(resultado$total_s), , drop = FALSE]
  rownames(resultado) <- NULL
  utils::head(resultado, top_n)
}
