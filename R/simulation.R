# Simulación de escenarios de carrera (MVP-BRIEF §6).
#
# Safety Car: cadena de Markov de 2 estados (Verde <-> SC).
# Solo las vueltas en verde pueden iniciar una neutralización con probabilidad
# `sc_tasa_por_vuelta`; una vez activa, dura ~max(1, Poisson(media)) vueltas
# sin encadenar ni solapar inicios falsos durante un SC ya activo.
# Bajo SC baja el consumo (`sc_factor_consumo`), se atenúa la degradación de
# neumáticos (`sc_factor_degradacion`), cada vuelta suma una penalización de
# tiempo y parar bajo SC pierde menos (`perdida_parada_sc_s`).

# Probabilidad de >=1 neutralización en una carrera de `vueltas` vueltas.
prob_al_menos_un_sc <- function(tasa_por_vuelta, vueltas) {
  1 - (1 - tasa_por_vuelta)^vueltas
}

# Tasa por vuelta equivalente a una probabilidad de carrera dada
# (inversa exacta de `prob_al_menos_un_sc`).
tasa_desde_prob_carrera <- function(prob_carrera, vueltas) {
  1 - (1 - prob_carrera)^(1 / vueltas)
}

# Intervalo de confianza 95% de una proporción (Wilson), más honesto que
# el ±1.96·sqrt(p(1-p)/n) cuando p está cerca de 0 o 1 y n es moderado.
.ic_wilson <- function(exitos, n, z = stats::qnorm(0.975)) {
  if (n <= 0) return(c(NA_real_, NA_real_))
  p <- exitos / n
  denominador <- 1 + z^2 / n
  centro <- (p + z^2 / (2 * n)) / denominador
  medio <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / denominador
  c(max(0, centro - medio), min(1, centro + medio))
}

.validar_mc <- function(vueltas_totales, capacidad_l, consumo_medio,
                        consumo_sd, perdida_parada_s, tasa) {
  if (vueltas_totales < 1 || capacidad_l <= 0 || consumo_medio <= 0 || consumo_sd < 0) {
    stop("Par\u00e1metros de carrera/consumo inv\u00e1lidos (positivos; desv\u00edo >= 0).")
  }
  if (perdida_parada_s < 0) stop("`perdida_parada_s` debe ser >= 0.")
  if (is.na(tasa) || tasa < 0 || tasa > 1) {
    stop("`sc_tasa_por_vuelta` debe estar en [0, 1] (p. ej. 0.01 = 1 SC cada 100 vueltas).")
  }
}

# Genera matriz booleana [n_sim x vueltas] de SC activo usando transición
# Verde -> SC sin solapamiento de eventos.
.simular_sc_matriz <- function(n_sim, vueltas, tasa, duracion_media) {
  activa <- matrix(FALSE, nrow = n_sim, ncol = vueltas)
  eventos <- integer(n_sim)
  if (tasa <= 0) return(list(activa = activa, eventos = eventos))
  # Tasa == 1 significa neutralización continua desde la vuelta 1
  if (tasa >= 1) {
    activa[, ] <- TRUE
    eventos[] <- 1L
    return(list(activa = activa, eventos = eventos))
  }
  u_mat <- matrix(stats::runif(n_sim * vueltas), nrow = n_sim, ncol = vueltas)
  for (s in seq_len(n_sim)) {
    v <- 1L
    ev <- 0L
    while (v <= vueltas) {
      if (u_mat[s, v] < tasa) {
        ev <- ev + 1L
        dur <- max(1L, stats::rpois(1L, duracion_media))
        fin <- min(vueltas, v + dur - 1L)
        activa[s, v:fin] <- TRUE
        v <- fin + 1L
      } else {
        v <- v + 1L
      }
    }
    eventos[s] <- ev
  }
  list(activa = activa, eventos = eventos)
}

# Versión de un único vector (usada por tests y helpers unitarios).
.vueltas_sc <- function(vueltas, tasa, duracion_media) {
  m <- .simular_sc_matriz(1L, vueltas, tasa, duracion_media)
  list(activa = m$activa[1L, ], eventos = m$eventos[1L])
}

# Vectoriza el cálculo de niveles de combustible al inicio de cada vuelta para
# toda la matriz [n_sim x vueltas_totales] de consumo efectivo (consumo * factor_sc).
.niveles_combustible_matriz <- function(consumo_eff_mat, capacidad_l,
                                        combustible_inicial_l,
                                        paradas, cargas_modo, cargas_manual) {
  n_sim <- nrow(consumo_eff_mat)
  vueltas_totales <- ncol(consumo_eff_mat)
  niveles <- matrix(0, nrow = n_sim, ncol = vueltas_totales)
  fin_vuelta <- matrix(0, nrow = n_sim, ncol = vueltas_totales)

  cortes <- c(0L, paradas, vueltas_totales)
  n_stints <- length(cortes) - 1L
  nivel_stint <- rep(as.numeric(combustible_inicial_l), n_sim)

  for (st in seq_len(n_stints)) {
    ini <- cortes[st] + 1L
    fin <- cortes[st + 1L]
    idx <- ini:fin
    # Acumulado de consumo dentro del stint
    cons_st <- consumo_eff_mat[, idx, drop = FALSE]
    if (length(idx) == 1L) {
      acum <- cons_st
    } else {
      acum <- t(apply(cons_st, 1L, cumsum))
    }
    # Inicio de cada vuelta del stint: nivel_stint - (acum - cons_st)
    niveles[, idx] <- nivel_stint - acum + cons_st
    fin_vuelta[, idx] <- nivel_stint - acum

    if (st < n_stints) {
      nivel_tras_vuelta <- fin_vuelta[, fin]
      if (is.null(cargas_manual)) {
        # modo "lleno"
        nivel_stint <- rep(as.numeric(capacidad_l), n_sim)
      } else {
        nivel_stint <- pmin(as.numeric(capacidad_l),
                            nivel_tras_vuelta + cargas_manual[st])
      }
    }
  }
  list(inicio = niveles, fin = fin_vuelta)
}

simular_escenario_mc <- function(n_paradas = 1, vueltas_totales, capacidad_l,
                                 consumo_medio_l_vuelta, consumo_sd_l_vuelta,
                                 perdida_parada_s = CFG$perdida_parada_s,
                                 sc_tasa_por_vuelta = 1 / CFG$sc_cada_n_vueltas,
                                 sc_duracion_media_vueltas = CFG$sc_duracion_media_vueltas,
                                 sc_penalizacion_s_por_vuelta = CFG$sc_penalizacion_s_por_vuelta,
                                 sc_factor_consumo = CFG$sc_factor_consumo,
                                 sc_factor_degradacion = CFG$sc_factor_degradacion,
                                 perdida_parada_sc_s = CFG$perdida_parada_sc_s,
                                 paradas = NULL, repostajes_l = NULL,
                                 modo_repostaje = NULL,
                                 reserva_l = CFG$reserva_l,
                                 tiempo_extra_parada_s = 0,
                                 peso_auto_piloto_kg = NA_real_,
                                 densidad_gasolina_kg_l = CFG$densidad_gasolina_kg_l,
                                 exponente_peso = CFG$exponente_peso,
                                 tiempo_optimo_s = NA_real_,
                                 degradacion_s_vuelta = 0,
                                 compuestos = NULL,
                                 tiempo_vuelta_base_s = NA_real_,
                                 combustible_inicial_l = capacidad_l,
                                 coche_spec = NULL, sc_spec = NULL,
                                 n_sim = CFG$n_sim, semilla = CFG$semilla,
                                 devolver_muestras = FALSE) {
  if (!is.null(coche_spec) && inherits(coche_spec, "coche_spec")) {
    capacidad_l <- coche_spec$capacidad_l
    combustible_inicial_l <- coche_spec$combustible_inicial_l
    consumo_medio_l_vuelta <- coche_spec$consumo_l_vuelta
    consumo_sd_l_vuelta <- coche_spec$consumo_sd_l_vuelta
    peso_auto_piloto_kg <- coche_spec$peso_auto_piloto_kg
    densidad_gasolina_kg_l <- coche_spec$densidad_gasolina_kg_l
    exponente_peso <- coche_spec$exponente_peso
  }
  if (!is.null(sc_spec) && inherits(sc_spec, "sc_spec")) {
    sc_tasa_por_vuelta <- sc_spec$tasa_por_vuelta
    sc_duracion_media_vueltas <- sc_spec$duracion_media_vueltas
    sc_penalizacion_s_por_vuelta <- sc_spec$penalizacion_s_por_vuelta
    sc_factor_consumo <- sc_spec$factor_consumo
    sc_factor_degradacion <- sc_spec$factor_degradacion
    perdida_parada_sc_s <- sc_spec$perdida_parada_sc_s
  }
  if (is.null(combustible_inicial_l) || is.na(combustible_inicial_l)) {
    combustible_inicial_l <- capacidad_l
  }

  .validar_mc(vueltas_totales, capacidad_l, consumo_medio_l_vuelta,
              consumo_sd_l_vuelta, perdida_parada_s, sc_tasa_por_vuelta)
  if (combustible_inicial_l <= 0 || combustible_inicial_l > capacidad_l) {
    stop("`combustible_inicial_l` debe estar en (0, capacidad_l].")
  }
  if (sc_duracion_media_vueltas <= 0 || sc_penalizacion_s_por_vuelta < 0 ||
      sc_factor_consumo <= 0 || sc_factor_consumo > 1 ||
      sc_factor_degradacion < 0 || sc_factor_degradacion > 1) {
    stop("Par\u00e1metros de SC inv\u00e1lidos: duraci\u00f3n > 0, penalizaci\u00f3n >= 0, consumo in (0,1] y degradaci\u00f3n in [0,1].")
  }
  if (reserva_l < 0) stop("`reserva_l` debe ser >= 0.")
  if (is.na(perdida_parada_sc_s)) perdida_parada_sc_s <- perdida_parada_s

  # Semilla local: se restaura el estado del RNG al salir.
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

  paradas <- if (is.null(paradas)) {
    paradas_equilibradas(vueltas_totales, n_paradas)
  } else {
    validar_paradas(paradas, vueltas_totales)
  }
  if (is.null(modo_repostaje)) {
    modo_repostaje <- if (!is.null(repostajes_l)) "manual" else "lleno"
  }
  modo_repostaje <- match.arg(modo_repostaje, c("lleno", "justo", "manual"))
  cargas <- resolver_cargas(paradas, vueltas_totales, capacidad_l,
                            consumo_medio_l_vuelta, reserva_l, modo_repostaje,
                            repostajes_l,
                            combustible_inicial_l = combustible_inicial_l)
  if (!is.na(tiempo_optimo_s) &&
      (is.na(peso_auto_piloto_kg) || peso_auto_piloto_kg <= 0 ||
       densidad_gasolina_kg_l <= 0 || tiempo_optimo_s <= 0)) {
    stop("Con `tiempo_optimo_s` hacen falta peso del auto+piloto > 0, densidad > 0 y tiempo \u00f3ptimo > 0.")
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

  # 1) Muestreo vectorizado de consumos y SC en matrices [n_sim x vueltas_totales]
  consumo_mat <- matrix(
    pmax(stats::rnorm(n_sim * vueltas_totales, consumo_medio_l_vuelta,
                      consumo_sd_l_vuelta), 0.01),
    nrow = n_sim, ncol = vueltas_totales
  )
  sc <- .simular_sc_matriz(n_sim, vueltas_totales, sc_tasa_por_vuelta,
                           sc_duracion_media_vueltas)
  activa <- sc$activa
  eventos_sc <- sc$eventos
  vueltas_sc_total <- rowSums(activa)
  factor_consumo_mat <- ifelse(activa, sc_factor_consumo, 1)
  consumo_eff_mat <- consumo_mat * factor_consumo_mat

  # 2) Trayectoria vectorizada de combustible
  tray <- .niveles_combustible_matriz(
    consumo_eff_mat, capacidad_l, combustible_inicial_l,
    paradas, modo_repostaje, cargas
  )
  sin_combustible <- apply(tray$fin < reserva_l, 1L, any)

  # 3) Pérdidas de parada bajo SC (vectorizado)
  siguiente_parada <- pmin(paradas + 1L, vueltas_totales)
  if (length(paradas) > 0L) {
    bajo_sc_mat <- activa[, paradas, drop = FALSE] |
      activa[, siguiente_parada, drop = FALSE]
    n_bajo_sc <- rowSums(bajo_sc_mat)
    n_verde_pit <- length(paradas) - n_bajo_sc
    perdida_paradas <- n_bajo_sc * perdida_parada_sc_s +
      n_verde_pit * perdida_parada_s +
      length(paradas) * tiempo_extra_parada_s
  } else {
    perdida_paradas <- numeric(n_sim)
  }

  # 4) Edad efectiva del neumático: bajo SC el desgaste avanza al factor_degradacion
  cortes <- c(0L, paradas, vueltas_totales)
  n_stints <- length(cortes) - 1L
  edad_eff_mat <- matrix(0, nrow = n_sim, ncol = vueltas_totales)
  paso_deg <- ifelse(activa, sc_factor_degradacion, 1)
  for (st in seq_len(n_stints)) {
    ini <- cortes[st] + 1L
    fin <- cortes[st + 1L]
    idx <- ini:fin
    if (length(idx) == 1L) {
      # Vuelta 1 del stint: edad efectiva 1 (desgaste 0 en la primera vuelta)
      edad_eff_mat[, idx] <- 1
    } else {
      pasos <- paso_deg[, idx[-length(idx)], drop = FALSE]
      acum_pasos <- if (ncol(pasos) == 1L) pasos else t(apply(pasos, 1L, cumsum))
      edad_eff_mat[, idx[1L]] <- 1
      edad_eff_mat[, idx[-1L]] <- 1 + acum_pasos
    }
  }

  # 5) Tiempo por vuelta vectorizado en matriz [n_sim x vueltas_totales]
  masa_ref <- peso_eff + CFG$combustible_referencia_l * densidad_gasolina_kg_l
  comb_pos <- pmax(tray$inicio, 0)
  masa_total <- peso_eff + comb_pos * densidad_gasolina_kg_l
  termino_peso <- t_opt_eff * (masa_total / masa_ref)^exp_eff

  offset_mat <- matrix(modelo$offset, nrow = n_sim, ncol = vueltas_totales, byrow = TRUE)
  deg_mat <- matrix(modelo$degradacion, nrow = n_sim, ncol = vueltas_totales, byrow = TRUE)
  cliff_mat <- matrix(modelo$cliff, nrow = n_sim, ncol = vueltas_totales, byrow = TRUE)
  salto_mat <- matrix(modelo$salto, nrow = n_sim, ncol = vueltas_totales, byrow = TRUE)
  deg_cliff_mat <- matrix(modelo$deg_cliff, nrow = n_sim, ncol = vueltas_totales, byrow = TRUE)

  sobre_cliff <- pmax(0, edad_eff_mat - cliff_mat)
  termino_cliff <- ifelse(edad_eff_mat > cliff_mat, salto_mat, 0) + deg_cliff_mat * sobre_cliff

  tiempo_vueltas_mat <- termino_peso + offset_mat +
    deg_mat * (edad_eff_mat - 1) + termino_cliff
  tiempo_total_s <- rowSums(tiempo_vueltas_mat) + perdida_paradas +
    vueltas_sc_total * sc_penalizacion_s_por_vuelta

  # Los tiempos se resumen SOLO sobre las simulaciones que acaban.
  tiempos_ok <- tiempo_total_s[!sin_combustible]
  resumen_tiempo <- function(f) {
    if (length(tiempos_ok) == 0) return(NA_real_)
    unname(f(tiempos_ok))
  }
  ic <- .ic_wilson(sum(!sin_combustible), n_sim)
  resumen <- data.frame(
    n_paradas = length(paradas),
    prob_acabar = mean(!sin_combustible),
    prob_acabar_ic_inf = ic[1],
    prob_acabar_ic_sup = ic[2],
    riesgo_sin_combustible = mean(sin_combustible),
    sc_eventos_esperados = mean(eventos_sc),
    sc_vueltas_esperadas = mean(vueltas_sc_total),
    tiempo_total_mediana_s = resumen_tiempo(stats::median),
    tiempo_total_p10_s = resumen_tiempo(function(x) stats::quantile(x, 0.10)),
    tiempo_total_p90_s = resumen_tiempo(function(x) stats::quantile(x, 0.90)),
    n_sim = n_sim,
    stringsAsFactors = FALSE
  )
  if (!isTRUE(devolver_muestras)) return(resumen)
  list(
    resumen = resumen,
    muestras = data.frame(
      sim = seq_len(n_sim),
      tiempo_total_s = tiempo_total_s,
      sin_combustible = sin_combustible,
      eventos_sc = eventos_sc,
      vueltas_sc = vueltas_sc_total
    )
  )
}

# Compara escenarios con la misma semilla en cada uno, para que las
# diferencias vengan del plan y no del azar.
monte_carlo_escenarios <- function(..., n_paradas = CFG$escenarios_base) {
  do.call(rbind, lapply(n_paradas, function(np) {
    simular_escenario_mc(n_paradas = np, ...)
  }))
}
