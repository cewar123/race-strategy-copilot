# Duelo con el coche de delante y solver de ritmo necesario.
#
# Modelo: por vuelta se actualiza el gap en tiempo entre nuestro coche y los
# rivales que tenemos delante. Si el gap al coche inmediato baja del umbral,
# se intenta adelantar con probabilidad que depende del delta de ritmo
# efectivo (delta libre menos lo que cuesta el aire sucio) y de la
# dificultad de la pista. Adelantar por boxes (undercut/overcut) emerge de
# la propia dinámica: si el rival para y nosotros no, o al contrario, el gap
# cambia y el pase se acredita sin intento en pista.
#
# `n_rivales = 1` es el duelo; `n_rivales > 1` encadena varios coches delante
# (lo usa `delta_necesario()` para responder «¿cuánto ritmo necesito para
# ganar k posiciones?»). Es una aproximación: no modela interacciones entre
# rivales ni el SC (fase siguiente), y se documenta como tal en el informe.

# P(adelantar en una vuelta) dado el delta efectivo, el umbral de delta y la
# dificultad de pista. `umbral` = delta para un 50 % de pase por vuelta.
prob_pase <- function(delta_efectivo_s,
                      delta_umbral_s = CFG$delta_umbral_adelantamiento_s,
                      escala_s = CFG$escala_adelantamiento_s,
                      dificultad_pista = CFG$dificultad_pista) {
  stats::plogis((delta_efectivo_s - delta_umbral_s) / pmax(escala_s, 1e-6)) *
    dificultad_pista
}

# Resumen por vuelta del gap al coche de delante (mediana y banda P10-P90).
.resumir_gaps <- function(gap_hist) {
  fila <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0) return(c(mediana = NA_real_, p10 = NA_real_, p90 = NA_real_))
    c(mediana = stats::median(x),
      p10 = unname(stats::quantile(x, 0.10)),
      p90 = unname(stats::quantile(x, 0.90)))
  }
  resumen <- do.call(rbind, lapply(seq_len(ncol(gap_hist)), function(v) fila(gap_hist[, v])))
  data.frame(vuelta = seq_len(ncol(gap_hist)), resumen, row.names = NULL)
}

simular_duelo <- function(vueltas_totales, capacidad_l, consumo_medio_l_vuelta,
                          consumo_sd_l_vuelta, paradas, repostajes_l = NULL,
                          modo_repostaje = "lleno", reserva_l = CFG$reserva_l,
                          perdida_parada_s = CFG$perdida_parada_s,
                          tiempo_extra_parada_s = CFG$tiempo_extra_parada_s,
                          peso_auto_piloto_kg = NA_real_,
                          densidad_gasolina_kg_l = CFG$densidad_gasolina_kg_l,
                          exponente_peso = CFG$exponente_peso,
                          tiempo_optimo_s = NA_real_, degradacion_s_vuelta = 0,
                          compuestos = NULL, tiempo_vuelta_base_s = NA_real_,
                          rival = list(),
                          n_rivales = 1L,
                          delta_umbral_s = CFG$delta_umbral_adelantamiento_s,
                          escala_s = CFG$escala_adelantamiento_s,
                          coste_aire_sucio_s = CFG$coste_aire_sucio_s,
                          dificultad_pista = CFG$dificultad_pista,
                          umbral_pegado_s = CFG$umbral_pegado_s,
                          sc_tasa_por_vuelta = 0,
                          sc_duracion_media_vueltas = CFG$sc_duracion_media_vueltas,
                          sc_factor_consumo = CFG$sc_factor_consumo,
                          perdida_parada_sc_s = CFG$perdida_parada_sc_s,
                          sc_agrupa_s_por_vuelta = CFG$sc_agrupa_s_por_vuelta,
                          sc_gap_objetivo_s = CFG$sc_gap_objetivo_s,
                          ritmo_extra_s_vuelta = 0,
                          n_sim = CFG$n_sim_duelo, semilla = CFG$semilla,
                          devolver_muestras = FALSE) {
  if (vueltas_totales < 2) stop("Hacen falta al menos 2 vueltas para un duelo.")
  if (capacidad_l <= 0 || consumo_medio_l_vuelta <= 0 || consumo_sd_l_vuelta < 0) {
    stop("Parámetros de carrera/consumo inválidos (positivos; desvío >= 0).")
  }
  if (reserva_l < 0 || coste_aire_sucio_s < 0 || ritmo_extra_s_vuelta < 0) {
    stop("Reserva, coste de aire sucio y ritmo extra deben ser >= 0.")
  }
  if (escala_s <= 0 || dificultad_pista <= 0 || dificultad_pista > 1 ||
      umbral_pegado_s <= 0) {
    stop("Parámetros de adelantamiento inválidos (escala > 0, dificultad en (0,1], umbral > 0).")
  }
  if (is.na(sc_tasa_por_vuelta) || sc_tasa_por_vuelta < 0 || sc_tasa_por_vuelta > 1) {
    stop("`sc_tasa_por_vuelta` debe estar en [0, 1].")
  }
  if (sc_duracion_media_vueltas <= 0 || sc_factor_consumo <= 0 || sc_factor_consumo > 1 ||
      perdida_parada_sc_s < 0 || sc_agrupa_s_por_vuelta < 0 || sc_gap_objetivo_s < 0) {
    stop("Parámetros de SC inválidos: duración > 0, factor en (0,1], pérdidas y agrupamiento >= 0.")
  }
  n_rivales <- max(1L, as.integer(n_rivales))
  paradas <- validar_paradas(paradas, vueltas_totales)
  modo_repostaje <- match.arg(modo_repostaje, c("lleno", "justo", "manual"))
  cargas <- resolver_cargas(paradas, vueltas_totales, capacidad_l,
                            consumo_medio_l_vuelta, reserva_l, modo_repostaje,
                            repostajes_l)

  gap_inicial <- if (is.null(rival$gap_inicial_s) || is.na(rival$gap_inicial_s)) {
    1
  } else {
    max(0, rival$gap_inicial_s)
  }
  desvio_rival <- if (is.null(rival$desvio_s) || is.na(rival$desvio_s)) {
    CFG$rival_desvio_s
  } else {
    max(0, rival$desvio_s)
  }
  n_paradas_rival <- if (is.null(rival$n_paradas) || is.na(rival$n_paradas)) {
    CFG$rival_paradas
  } else {
    max(0L, as.integer(rival$n_paradas))
  }
  deg_rival <- if (is.null(rival$degradacion_s_vuelta) || is.na(rival$degradacion_s_vuelta)) {
    0
  } else {
    rival$degradacion_s_vuelta
  }
  referencia <- if (!is.na(tiempo_optimo_s)) {
    tiempo_optimo_s
  } else if (!is.na(tiempo_vuelta_base_s)) {
    tiempo_vuelta_base_s
  } else {
    90
  }
  ritmo_rival <- if (is.null(rival$ritmo_s) || is.na(rival$ritmo_s)) {
    referencia + 0.3
  } else {
    rival$ritmo_s
  }
  if (!is.na(tiempo_optimo_s) &&
      (is.na(peso_auto_piloto_kg) || peso_auto_piloto_kg <= 0 ||
       densidad_gasolina_kg_l <= 0 || tiempo_optimo_s <= 0)) {
    stop("Con `tiempo_optimo_s` hacen falta peso del auto+piloto > 0, densidad > 0 y tiempo óptimo > 0.")
  }

  # Semilla local: se restaura el RNG al salir (ayuda a comparar escenarios).
  if (!is.na(semilla)) {
    semilla_previa <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      get(".Random.seed", envir = .GlobalEnv)
    } else {
      NULL
    }
    set.seed(semilla)
    on.exit({
      if (is.null(semilla_previa)) {
        if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
          rm(".Random.seed", envir = .GlobalEnv)
        }
      } else {
        assign(".Random.seed", semilla_previa, envir = .GlobalEnv)
      }
    }, add = TRUE)
  }

  modelo <- preparar_modelo_tiempo(vueltas_totales, paradas, compuestos,
                                   degradacion_s_vuelta)
  t_opt_eff <- if (!is.na(tiempo_optimo_s)) {
    tiempo_optimo_s
  } else if (!is.na(tiempo_vuelta_base_s)) {
    tiempo_vuelta_base_s
  } else {
    0
  }
  exp_eff <- if (!is.na(tiempo_optimo_s)) exponente_peso else 0
  peso_eff <- if (is.na(peso_auto_piloto_kg)) CFG$peso_auto_piloto_kg else peso_auto_piloto_kg

  paradas_rival <- paradas_equilibradas(vueltas_totales, n_paradas_rival)
  vueltas_stint_rival <- vueltas_por_stint(vueltas_totales, paradas_rival)
  gaps_iniciales <- gap_inicial + (seq_len(n_rivales) - 1L) * CFG$gap_por_posicion_s

  prob_objetivo <- logical(n_sim)
  posiciones_ganadas <- integer(n_sim)
  pases_pista <- integer(n_sim)
  vueltas_detras <- integer(n_sim)
  tiempo_perdido <- numeric(n_sim)
  gap_final <- numeric(n_sim)
  vueltas_sc <- integer(n_sim)
  gap_hist <- if (isTRUE(devolver_muestras)) {
    matrix(NA_real_, nrow = n_sim, ncol = vueltas_totales)
  } else {
    NULL
  }

  for (sim in seq_len(n_sim)) {
    sc <- if (sc_tasa_por_vuelta > 0) {
      .vueltas_sc(vueltas_totales, sc_tasa_por_vuelta, sc_duracion_media_vueltas)
    } else {
      list(activa = rep(FALSE, vueltas_totales), eventos = 0L)
    }
    activa <- sc$activa
    vueltas_sc[sim] <- sum(activa)
    factor_consumo <- ifelse(activa, sc_factor_consumo, 1)

    consumo <- pmax(stats::rnorm(vueltas_totales, consumo_medio_l_vuelta,
                                 consumo_sd_l_vuelta), 0.01)
    niveles <- niveles_combustible(vueltas_totales, capacidad_l, consumo,
                                   paradas, cargas, factor_consumo)
    tiempos_nos <- tiempo_vuelta_modelo(
      pmax(niveles[seq_len(vueltas_totales)], 0), modelo$vueltas_stint, peso_eff,
      densidad_gasolina_kg_l, exp_eff,
      tiempo_optimo_s = t_opt_eff,
      degradacion_s_vuelta = modelo$degradacion,
      offset_compuesto_s = modelo$offset,
      vuelta_cliff = modelo$cliff,
      salto_cliff_s = modelo$salto,
      degradacion_cliff_s_vuelta = modelo$deg_cliff
    )
    tiempos_nos <- pmax(1, tiempos_nos - ritmo_extra_s_vuelta)
    if (length(paradas) > 0) {
      bajo_sc_nos <- activa[paradas] | activa[pmin(paradas + 1L, vueltas_totales)]
      tiempos_nos[paradas] <- tiempos_nos[paradas] +
        ifelse(bajo_sc_nos, perdida_parada_sc_s, perdida_parada_s) +
        tiempo_extra_parada_s
    }

    # Rivales: ritmo incierto por coche (una realización por simulación) y
    # las mismas reglas de parada. La degradación es opcional y propia.
    tiempos_rival <- matrix(0, nrow = n_rivales, ncol = vueltas_totales)
    for (j in seq_len(n_rivales)) {
      ritmo_j <- stats::rnorm(1, ritmo_rival, desvio_rival)
      t_j <- ritmo_j + deg_rival * (vueltas_stint_rival - 1)
      if (length(paradas_rival) > 0) {
        bajo_sc_rival <- activa[paradas_rival] |
          activa[pmin(paradas_rival + 1L, vueltas_totales)]
        t_j[paradas_rival] <- t_j[paradas_rival] +
          ifelse(bajo_sc_rival, perdida_parada_sc_s, perdida_parada_s)
      }
      tiempos_rival[j, ] <- pmax(1, t_j)
    }
    # Tiempo acumulado de cada rival al completar cada vuelta. El rival va
    # DELANTE, así que su acumulado es menor: se desplaza por -gap inicial.
    cum_rival <- matrix(t(apply(tiempos_rival, 1L, cumsum)), nrow = n_rivales) -
      gaps_iniciales

    delante <- rep(TRUE, n_rivales)
    # Bajo SC el pelotón se junta: este offset mantiene esa compresión.
    offset_rival <- numeric(n_rivales)
    cum_nos <- 0
    for (v in seq_len(vueltas_totales)) {
      # gap > 0 = el rival sigue delante (llegó antes a la vuelta v).
      cum_rival_previo <- (if (v == 1) -gaps_iniciales else cum_rival[, v - 1]) +
        offset_rival
      gaps <- ifelse(delante, cum_nos - cum_rival_previo, Inf)
      cerca <- min(gaps)
      en_aire_sucio <- is.finite(cerca) && cerca > 0 && cerca < 1 && !activa[v]
      t_efectiva <- tiempos_nos[v] + if (en_aire_sucio) coste_aire_sucio_s else 0
      if (en_aire_sucio) tiempo_perdido[sim] <- tiempo_perdido[sim] + coste_aire_sucio_s
      cum_nos <- cum_nos + t_efectiva

      cum_rival_v <- cum_rival[, v] + offset_rival

      # Agrupamiento bajo SC: acerca a todos los que están delante sin
      # cambiar su orden relativo.
      if (activa[v] && any(delante)) {
        min_gap <- min(ifelse(delante, cum_nos - cum_rival_v, Inf))
        compresion <- min(sc_agrupa_s_por_vuelta,
                          max(0, min_gap - sc_gap_objetivo_s))
        if (compresion > 0) {
          offset_rival[delante] <- offset_rival[delante] + compresion
          cum_rival_v <- cum_rival[, v] + offset_rival
        }
      }

      # Pase por boxes (undercut/overcut): si nuestro acumulado ya es menor
      # que el del rival, estamos por delante.
      delante[delante & cum_rival_v >= cum_nos] <- FALSE

      if (any(delante)) {
        gaps_ahora <- ifelse(delante, cum_nos - cum_rival_v, Inf)
        j <- which.min(gaps_ahora)
        # Bajo SC no se adelanta en pista; sí se puede ganar la posición en boxes.
        if (gaps_ahora[j] <= umbral_pegado_s && !activa[v]) {
          vueltas_detras[sim] <- vueltas_detras[sim] + 1L
          delta_efectivo <- tiempos_rival[j, v] - t_efectiva
          if (stats::runif(1) < prob_pase(delta_efectivo, delta_umbral_s,
                                         escala_s, dificultad_pista)) {
            delante[j] <- FALSE
            pases_pista[sim] <- pases_pista[sim] + 1L
          }
        }
      }
      if (!is.null(gap_hist)) {
        gap_hist[sim, v] <- if (is.finite(cerca)) cerca else NA_real_
      }
    }
    posiciones_ganadas[sim] <- sum(!delante)
    prob_objetivo[sim] <- !any(delante)
    gap_final[sim] <- if (!any(delante)) {
      0
    } else {
      min(ifelse(delante, cum_nos - (cum_rival[, vueltas_totales] + offset_rival), Inf))
    }
  }

  ic <- .ic_wilson(sum(prob_objetivo), n_sim)
  resumen <- data.frame(
    n_rivales = n_rivales,
    prob_objetivo = mean(prob_objetivo),
    prob_objetivo_ic_inf = ic[1],
    prob_objetivo_ic_sup = ic[2],
    prob_pasar_en_pista = mean(pases_pista >= 1),
    posiciones_ganadas_media = mean(posiciones_ganadas),
    vueltas_detras_mediana = stats::median(vueltas_detras),
    tiempo_perdido_medio_s = mean(tiempo_perdido),
    gap_final_mediano_s = stats::median(gap_final),
    sc_vueltas_esperadas = mean(vueltas_sc),
    n_sim = n_sim,
    stringsAsFactors = FALSE
  )
  if (!isTRUE(devolver_muestras)) return(resumen)
  list(
    resumen = resumen,
    muestras = data.frame(
      sim = seq_len(n_sim),
      objetivo = prob_objetivo,
      posiciones_ganadas = posiciones_ganadas,
      pases_pista = pases_pista,
      vueltas_detras = vueltas_detras,
      tiempo_perdido_s = tiempo_perdido,
      gap_final_s = gap_final
    ),
    trayectoria = if (is.null(gap_hist)) NULL else .resumir_gaps(gap_hist)
  )
}

# Ritmo extra (s/vuelta) necesario para alcanzar `objetivo_prob` de ganar
# `posicion_inicial - posicion_objetivo` posiciones. Bisección sobre
# `ritmo_extra_s_vuelta`; cada evaluación encadena k duelos con
# `simular_duelo()`. Devuelve también la probabilidad actual (sin extra).
delta_necesario <- function(objetivo_prob = 0.8, posicion_inicial = 5,
                            posicion_objetivo = 1, ...,
                            n_sim = 150, n_sim_verificacion = 500,
                            max_extra_s = 3, tolerancia_s = 0.02,
                            semilla = CFG$semilla) {
  k <- max(0L, as.integer(posicion_inicial) - as.integer(posicion_objetivo))
  if (k == 0L) {
    return(list(extra_s = 0, prob_alcanzada = 1, prob_actual = 1,
                k_posiciones = 0L, n_sim = 0L))
  }
  args <- list(...)
  evaluar <- function(extra, n, sem) {
    do.call(simular_duelo, c(args, list(
      n_rivales = k, ritmo_extra_s_vuelta = extra,
      n_sim = n, semilla = sem
    )))$prob_objetivo
  }
  prob_actual <- evaluar(0, n_sim, semilla)
  if (prob_actual >= objetivo_prob) {
    return(list(extra_s = 0, prob_alcanzada = prob_actual,
                prob_actual = prob_actual, k_posiciones = k, n_sim = n_sim))
  }
  prob_max <- evaluar(max_extra_s, n_sim, semilla)
  if (prob_max < objetivo_prob) {
    return(list(extra_s = NA_real_, prob_alcanzada = prob_max,
                prob_actual = prob_actual, k_posiciones = k, n_sim = n_sim))
  }
  bajo <- 0
  alto <- max_extra_s
  for (i in seq_len(14)) {
    medio <- (bajo + alto) / 2
    if (evaluar(medio, n_sim, semilla) >= objetivo_prob) {
      alto <- medio
    } else {
      bajo <- medio
    }
    if (alto - bajo <= tolerancia_s) break
  }
  list(
    extra_s = alto,
    prob_alcanzada = evaluar(alto, n_sim_verificacion, semilla),
    prob_actual = prob_actual,
    k_posiciones = k,
    n_sim_verificacion = n_sim_verificacion
  )
}
