# Duelo con el coche de delante y solver de ritmo necesario.
#
# Modelo físico en tiempo:
# - Mientras un rival esté delante y NO entre a boxes en la vuelta actual, nuestro
#   coche no puede atravesarlo ("coche fantasma"): si el ritmo neto nos pega a él,
#   pagamos el aire sucio y solo podemos avanzar por delante si `prob_pase()` tiene
#   éxito; si falla, nuestro tiempo acumulado queda retenido detrás del rival.
# - Si el rival para en boxes en la vuelta v, no bloquea la pista (overcut/undercut).
# - Las posiciones son bidireccionales: si paramos más tarde que el rival, podemos
#   volver a quedar detrás de él y tener que pasarlo de nuevo.

prob_pase <- function(delta_efectivo_s,
                      delta_umbral_s = CFG$delta_umbral_adelantamiento_s,
                      escala_s = CFG$escala_adelantamiento_s,
                      dificultad_pista = CFG$dificultad_pista) {
  stats::plogis((delta_efectivo_s - delta_umbral_s) / pmax(escala_s, 1e-6)) *
    dificultad_pista
}

# Resumen por vuelta del gap al coche de delante más cercano (mediana y banda P10-P90).
.resumir_gaps <- function(gap_hist) {
  mediana <- apply(gap_hist, 2L, function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0L) NA_real_ else stats::median(x)
  })
  p10 <- apply(gap_hist, 2L, function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0L) NA_real_ else unname(stats::quantile(x, 0.10))
  })
  p90 <- apply(gap_hist, 2L, function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0L) NA_real_ else unname(stats::quantile(x, 0.90))
  })
  data.frame(vuelta = seq_len(ncol(gap_hist)),
             mediana = mediana, p10 = p10, p90 = p90,
             row.names = NULL)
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
                          combustible_inicial_l = capacidad_l,
                          rival = list(),
                          n_rivales = 1L,
                          delta_umbral_s = CFG$delta_umbral_adelantamiento_s,
                          escala_s = CFG$escala_adelantamiento_s,
                          coste_aire_sucio_s = CFG$coste_aire_sucio_s,
                          umbral_aire_sucio_s = CFG$umbral_aire_sucio_s,
                          dificultad_pista = CFG$dificultad_pista,
                          umbral_pegado_s = CFG$umbral_pegado_s,
                          sc_tasa_por_vuelta = 0,
                          sc_duracion_media_vueltas = CFG$sc_duracion_media_vueltas,
                          sc_factor_consumo = CFG$sc_factor_consumo,
                          sc_factor_degradacion = CFG$sc_factor_degradacion,
                          perdida_parada_sc_s = CFG$perdida_parada_sc_s,
                          sc_agrupa_s_por_vuelta = CFG$sc_agrupa_s_por_vuelta,
                          sc_gap_objetivo_s = CFG$sc_gap_objetivo_s,
                          ritmo_extra_s_vuelta = 0,
                          n_sim = CFG$n_sim_duelo, semilla = CFG$semilla,
                          devolver_muestras = FALSE) {
  if (vueltas_totales < 2) stop("Hacen falta al menos 2 vueltas para un duelo.")
  if (capacidad_l <= 0 || consumo_medio_l_vuelta <= 0 || consumo_sd_l_vuelta < 0) {
    stop("Par\u00e1metros de carrera/consumo inv\u00e1lidos (positivos; desv\u00edo >= 0).")
  }
  if (is.null(combustible_inicial_l) || is.na(combustible_inicial_l)) {
    combustible_inicial_l <- capacidad_l
  }
  if (reserva_l < 0 || coste_aire_sucio_s < 0 || ritmo_extra_s_vuelta < 0 ||
      umbral_aire_sucio_s <= 0) {
    stop("Reserva, aire sucio y ritmo extra inv\u00e1lidos.")
  }
  if (escala_s <= 0 || dificultad_pista <= 0 || dificultad_pista > 1 ||
      umbral_pegado_s <= 0) {
    stop("Par\u00e1metros de adelantamiento inv\u00e1lidos (escala > 0, dificultad en (0,1], umbral > 0).")
  }
  if (is.na(sc_tasa_por_vuelta) || sc_tasa_por_vuelta < 0 || sc_tasa_por_vuelta > 1) {
    stop("`sc_tasa_por_vuelta` debe estar en [0, 1].")
  }
  if (sc_duracion_media_vueltas <= 0 || sc_factor_consumo <= 0 || sc_factor_consumo > 1 ||
      sc_factor_degradacion < 0 || sc_factor_degradacion > 1 ||
      perdida_parada_sc_s < 0 || sc_agrupa_s_por_vuelta < 0 || sc_gap_objetivo_s < 0) {
    stop("Par\u00e1metros de SC inv\u00e1lidos.")
  }
  n_rivales <- max(1L, as.integer(n_rivales))
  paradas <- validar_paradas(paradas, vueltas_totales)
  modo_repostaje <- match.arg(modo_repostaje, c("lleno", "justo", "manual"))
  cargas <- resolver_cargas(paradas, vueltas_totales, capacidad_l,
                            consumo_medio_l_vuelta, reserva_l, modo_repostaje,
                            repostajes_l,
                            combustible_inicial_l = combustible_inicial_l)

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
  desvio_vuelta_rival <- if (is.null(rival$desvio_vuelta_s) || is.na(rival$desvio_vuelta_s)) {
    min(desvio_rival, CFG$rival_desvio_vuelta_s)
  } else {
    max(0, rival$desvio_vuelta_s)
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
    stop("Con `tiempo_optimo_s` hacen falta peso del auto+piloto > 0, densidad > 0 y tiempo \u00f3ptimo > 0.")
  }

  # Semilla local: se restaura el RNG al salir.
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
  es_parada_rival <- seq_len(vueltas_totales) %in% paradas_rival
  vueltas_stint_rival <- vueltas_por_stint(vueltas_totales, paradas_rival)
  gaps_iniciales <- gap_inicial + (seq_len(n_rivales) - 1L) * CFG$gap_por_posicion_s

  # Precalculamos SC y consumos de nuestro coche vectorizados
  sc <- .simular_sc_matriz(n_sim, vueltas_totales, sc_tasa_por_vuelta,
                           sc_duracion_media_vueltas)
  activa_mat <- sc$activa
  vueltas_sc <- rowSums(activa_mat)

  consumo_mat <- matrix(
    pmax(stats::rnorm(n_sim * vueltas_totales, consumo_medio_l_vuelta,
                      consumo_sd_l_vuelta), 0.01),
    nrow = n_sim, ncol = vueltas_totales
  )
  factor_consumo_mat <- ifelse(activa_mat, sc_factor_consumo, 1)
  tray <- .niveles_combustible_matriz(
    consumo_mat * factor_consumo_mat, capacidad_l, combustible_inicial_l,
    paradas, modo_repostaje, cargas
  )

  # Edad efectiva del neumático bajo SC para nosotros
  cortes <- c(0L, paradas, vueltas_totales)
  edad_eff_mat <- matrix(1, nrow = n_sim, ncol = vueltas_totales)
  paso_deg <- ifelse(activa_mat, sc_factor_degradacion, 1)
  for (st in seq_len(length(cortes) - 1L)) {
    idx <- (cortes[st] + 1L):cortes[st + 1L]
    if (length(idx) > 1L) {
      pasos <- paso_deg[, idx[-length(idx)], drop = FALSE]
      acum_pasos <- if (ncol(pasos) == 1L) pasos else t(apply(pasos, 1L, cumsum))
      edad_eff_mat[, idx[-1L]] <- 1 + acum_pasos
    }
  }

  masa_ref <- peso_eff + CFG$combustible_referencia_l * densidad_gasolina_kg_l
  masa_total <- peso_eff + pmax(tray$inicio, 0) * densidad_gasolina_kg_l
  offset_mat <- matrix(modelo$offset, nrow = n_sim, ncol = vueltas_totales, byrow = TRUE)
  deg_mat <- matrix(modelo$degradacion, nrow = n_sim, ncol = vueltas_totales, byrow = TRUE)
  cliff_mat <- matrix(modelo$cliff, nrow = n_sim, ncol = vueltas_totales, byrow = TRUE)
  salto_mat <- matrix(modelo$salto, nrow = n_sim, ncol = vueltas_totales, byrow = TRUE)
  deg_cliff_mat <- matrix(modelo$deg_cliff, nrow = n_sim, ncol = vueltas_totales, byrow = TRUE)
  sobre_cliff <- pmax(0, edad_eff_mat - cliff_mat)
  tiempos_brutos <- t_opt_eff * (masa_total / masa_ref)^exp_eff + offset_mat +
    deg_mat * (edad_eff_mat - 1) +
    ifelse(edad_eff_mat > cliff_mat, salto_mat, 0) +
    deg_cliff_mat * sobre_cliff - ritmo_extra_s_vuelta
  tiempos_nos_mat <- pmax(tiempos_brutos, 1)
  dim(tiempos_nos_mat) <- c(n_sim, vueltas_totales)
  if (length(paradas) > 0L) {
    siguiente_parada <- pmin(paradas + 1L, vueltas_totales)
    bajo_sc_nos <- activa_mat[, paradas, drop = FALSE] |
      activa_mat[, siguiente_parada, drop = FALSE]
    tiempos_nos_mat[, paradas] <- tiempos_nos_mat[, paradas] +
      ifelse(bajo_sc_nos, perdida_parada_sc_s, perdida_parada_s) +
      tiempo_extra_parada_s
  }

  prob_objetivo <- logical(n_sim)
  posiciones_ganadas <- integer(n_sim)
  pases_pista <- integer(n_sim)
  vueltas_detras <- integer(n_sim)
  tiempo_perdido <- numeric(n_sim)
  gap_final <- numeric(n_sim)
  gap_hist <- if (isTRUE(devolver_muestras)) {
    matrix(NA_real_, nrow = n_sim, ncol = vueltas_totales)
  } else {
    NULL
  }

  for (sim in seq_len(n_sim)) {
    activa <- activa_mat[sim, ]
    tiempos_nos <- tiempos_nos_mat[sim, ]

    # Rivales: ritmo base incierto por coche + variabilidad vuelta a vuelta
    ritmos_j <- stats::rnorm(n_rivales, ritmo_rival, desvio_rival)
    ruido_j <- matrix(stats::rnorm(n_rivales * vueltas_totales, 0, desvio_vuelta_rival),
                      nrow = n_rivales, ncol = vueltas_totales)
    tiempos_rival <- sweep(ruido_j, 1L, ritmos_j, "+") +
      matrix(deg_rival * (vueltas_stint_rival - 1),
             nrow = n_rivales, ncol = vueltas_totales, byrow = TRUE)
    if (length(paradas_rival) > 0L) {
      bajo_sc_rival <- activa[paradas_rival] |
        activa[pmin(paradas_rival + 1L, vueltas_totales)]
      pen_rival <- ifelse(bajo_sc_rival, perdida_parada_sc_s, perdida_parada_s)
      tiempos_rival[, paradas_rival] <- sweep(tiempos_rival[, paradas_rival, drop = FALSE],
                                              2L, pen_rival, "+")
    }
    tiempos_rival <- pmax(tiempos_rival, 1)
    dim(tiempos_rival) <- c(n_rivales, vueltas_totales)

    cum_rival <- matrix(t(apply(tiempos_rival, 1L, cumsum)), nrow = n_rivales) -
      gaps_iniciales

    delante <- rep(TRUE, n_rivales)
    offset_rival <- numeric(n_rivales)
    cum_nos <- 0
    for (v in seq_len(vueltas_totales)) {
      cum_rival_previo <- (if (v == 1L) -gaps_iniciales else cum_rival[, v - 1L]) +
        offset_rival
      gaps_prev <- ifelse(delante, cum_nos - cum_rival_previo, Inf)
      cerca <- min(gaps_prev)
      en_aire_sucio <- is.finite(cerca) && cerca > 0 &&
        cerca < umbral_aire_sucio_s && !activa[v]
      t_libre <- tiempos_nos[v]
      t_efectiva <- t_libre + if (en_aire_sucio) coste_aire_sucio_s else 0
      cum_nos_propuesto <- cum_nos + t_efectiva

      cum_rival_v <- cum_rival[, v] + offset_rival

      # Agrupamiento bajo SC solo para rivales que siguen por delante de nosotros
      if (activa[v] && any(delante)) {
        gaps_sc <- ifelse(delante, cum_nos_propuesto - cum_rival_v, Inf)
        min_gap <- min(gaps_sc)
        compresion <- min(sc_agrupa_s_por_vuelta,
                          max(0, min_gap - sc_gap_objetivo_s))
        if (compresion > 0) {
          offset_rival[delante] <- offset_rival[delante] + compresion
          cum_rival_v <- cum_rival[, v] + offset_rival
        }
      }

      # 1) Rivales que estaban detrás (delante == FALSE) pueden volver a pasarnos
      #    si paramos en boxes o somos mucho más lentos en esta vuelta.
      atras <- !delante
      if (any(atras)) {
        rebasados <- atras & (cum_rival_v < cum_nos_propuesto)
        if (any(rebasados)) {
          # Si estamos en boxes o bajo SC/más lentos, recuperan posición
          delante[rebasados] <- TRUE
        }
      }

      # 2) Si el rival entra a boxes en esta vuelta, su tiempo incluye pit loss:
      #    no bloquea la pista (undercut / overcut natural).
      if (es_parada_rival[v] && any(delante)) {
        pase_box <- delante & (cum_rival_v >= cum_nos_propuesto)
        delante[pase_box] <- FALSE
      }

      # 3) En pista sin parada del rival: no hay coche fantasma. Si alcanzamos
      #    al rival más cercano por delante, solo pasamos si `prob_pase()` tiene éxito.
      perdido_vuelta <- if (en_aire_sucio) coste_aire_sucio_s else 0
      if (any(delante) && !es_parada_rival[v]) {
        gaps_ahora <- ifelse(delante, cum_nos_propuesto - cum_rival_v, Inf)
        j <- which.min(gaps_ahora)
        gap_j <- gaps_ahora[j]
        if (!activa[v] && gap_j <= umbral_pegado_s) {
          vueltas_detras[sim] <- vueltas_detras[sim] + 1L
          delta_efectivo <- tiempos_rival[j, v] - t_efectiva
          p_pase <- prob_pase(delta_efectivo, delta_umbral_s, escala_s, dificultad_pista)
          if (stats::runif(1L) < p_pase) {
            delante[j] <- FALSE
            pases_pista[sim] <- pases_pista[sim] + 1L
          } else if (gap_j <= 0) {
            # Bloqueado detrás del rival: se queda justo a su estela (+0.05 s)
            bloqueo <- (cum_rival_v[j] + 0.05) - cum_nos_propuesto
            cum_nos_propuesto <- cum_rival_v[j] + 0.05
            perdido_vuelta <- perdido_vuelta + bloqueo
          }
        } else if (activa[v] && gap_j <= 0) {
          # Bajo SC prohibido adelantar en pista: mantiene gap objetivo detrás
          bloqueo <- (cum_rival_v[j] + sc_gap_objetivo_s) - cum_nos_propuesto
          if (bloqueo > 0) cum_nos_propuesto <- cum_rival_v[j] + sc_gap_objetivo_s
        }
      }

      cum_nos <- cum_nos_propuesto
      tiempo_perdido[sim] <- tiempo_perdido[sim] + perdido_vuelta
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
# `posicion_inicial - posicion_objetivo` posiciones.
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
