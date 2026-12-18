# Simulación de escenarios de carrera (MVP-BRIEF §6).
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
#
# El diseño separa el núcleo (simular) del resumen: con
# `devolver_muestras = TRUE` se devuelven las simulaciones individuales para
# poder graficarlas o analizarlas; por defecto se devuelve la tabla resumen.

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
    stop("Parámetros de carrera/consumo inválidos (positivos; desvío >= 0).")
  }
  if (perdida_parada_s < 0) stop("`perdida_parada_s` debe ser >= 0.")
  if (is.na(tasa) || tasa < 0 || tasa > 1) {
    stop("`sc_tasa_por_vuelta` debe estar en [0, 1] (p. ej. 0.01 = 1 SC cada 100 vueltas).")
  }
}

# Vueltas activas de SC en una carrera: inicios Bernoulli por vuelta y
# duración Poisson, con la unión de todos los eventos.
.vueltas_sc <- function(vueltas, tasa, duracion_media) {
  inicios <- which(stats::runif(vueltas) < tasa)
  activa <- logical(vueltas)
  for (inicio in inicios) {
    duracion <- max(1L, stats::rpois(1, duracion_media))
    activa[inicio:min(vueltas, inicio + duracion - 1L)] <- TRUE
  }
  list(activa = activa, eventos = length(inicios))
}

simular_escenario_mc <- function(n_paradas = 1, vueltas_totales, capacidad_l,
                                 consumo_medio_l_vuelta, consumo_sd_l_vuelta,
                                 perdida_parada_s = CFG$perdida_parada_s,
                                 sc_tasa_por_vuelta = 1 / CFG$sc_cada_n_vueltas,
                                 sc_duracion_media_vueltas = CFG$sc_duracion_media_vueltas,
                                 sc_penalizacion_s_por_vuelta = CFG$sc_penalizacion_s_por_vuelta,
                                 sc_factor_consumo = CFG$sc_factor_consumo,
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
                                 n_sim = CFG$n_sim, semilla = CFG$semilla,
                                 devolver_muestras = FALSE) {
  .validar_mc(vueltas_totales, capacidad_l, consumo_medio_l_vuelta,
              consumo_sd_l_vuelta, perdida_parada_s, sc_tasa_por_vuelta)
  if (sc_duracion_media_vueltas <= 0 || sc_penalizacion_s_por_vuelta < 0 ||
      sc_factor_consumo <= 0 || sc_factor_consumo > 1) {
    stop("Parámetros de SC inválidos: duración > 0, penalización >= 0 y factor de consumo en (0, 1].")
  }
  if (reserva_l < 0) stop("`reserva_l` debe ser >= 0.")
  if (is.na(perdida_parada_sc_s)) perdida_parada_sc_s <- perdida_parada_s

  # Semilla local: se restaura el estado del RNG al salir (la simulación no
  # debe alterar el azar del resto de la sesión).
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

  # Todo lo dependiente del plan (no del azar) se calcula UNA vez fuera del
  # bucle: sebelum esto se reconstruía en cada simulación.
  vueltas_stint_plan <- vueltas_por_stint(vueltas_totales, paradas)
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
    offset_v <- 0
    deg_v <- degradacion_s_vuelta
    cliff_v <- Inf
    salto_v <- 0
    deg_cliff_v <- 0
  }
  t_opt_eff <- if (!is.na(tiempo_optimo_s)) {
    tiempo_optimo_s
  } else if (!is.na(tiempo_vuelta_base_s)) {
    tiempo_vuelta_base_s
  } else {
    0
  }
  exp_eff <- if (!is.na(tiempo_optimo_s)) exponente_peso else 0
  peso_eff <- if (is.na(peso_auto_piloto_kg)) CFG$peso_auto_piloto_kg else peso_auto_piloto_kg
  siguiente_parada <- pmin(paradas + 1L, vueltas_totales)

  sin_combustible <- logical(n_sim)
  tiempo_total_s <- numeric(n_sim)
  eventos_sc <- integer(n_sim)
  vueltas_sc_total <- integer(n_sim)

  for (sim in seq_len(n_sim)) {
    consumo <- pmax(stats::rnorm(vueltas_totales, consumo_medio_l_vuelta,
                                 consumo_sd_l_vuelta), 0.01)
    sc <- .vueltas_sc(vueltas_totales, sc_tasa_por_vuelta, sc_duracion_media_vueltas)
    activa <- sc$activa
    eventos_sc[sim] <- sc$eventos
    vueltas_sc_total[sim] <- sum(activa)
    factor_consumo <- ifelse(activa, sc_factor_consumo, 1)

    # Menor pérdida si la parada cae bajo SC (la vuelta de la parada o la
    # siguiente es de SC): esa es la ventana estratégica.
    perdida_paradas <- if (length(paradas) > 0) {
      bajo_sc <- activa[paradas] | activa[siguiente_parada]
      sum(ifelse(bajo_sc, perdida_parada_sc_s, perdida_parada_s)) +
        length(paradas) * tiempo_extra_parada_s
    } else {
      0
    }

    niveles <- niveles_combustible(vueltas_totales, capacidad_l, consumo,
                                   paradas, cargas, factor_consumo)
    # Nivel al final de cada vuelta ANTES de repostar: es lo que decide si
    # el plan se queda por debajo de la reserva.
    nivel_fin_vuelta <- niveles[seq_len(vueltas_totales)] - consumo * factor_consumo
    sin_combustible[sim] <- any(nivel_fin_vuelta < reserva_l)

    tiempo_vueltas_sim <- sum(tiempo_vuelta_modelo(
      pmax(niveles[seq_len(vueltas_totales)], 0), vueltas_stint_plan, peso_eff,
      densidad_gasolina_kg_l, exp_eff,
      tiempo_optimo_s = t_opt_eff, degradacion_s_vuelta = deg_v,
      offset_compuesto_s = offset_v, vuelta_cliff = cliff_v,
      salto_cliff_s = salto_v, degradacion_cliff_s_vuelta = deg_cliff_v
    ))
    tiempo_total_s[sim] <- tiempo_vueltas_sim + perdida_paradas +
      vueltas_sc_total[sim] * sc_penalizacion_s_por_vuelta
  }

  # Los tiempos se resumen SOLO sobre las simulaciones que acaban: mezclar
  # abandonos (que siguen sumando vueltas) sesgaba mediana y P90.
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
# diferencias vengan del plan y no del azar. Al delegar en
# `simular_escenario_mc` con `...`, añadir un parámetro nuevo no exige
# tocar esta función.
monte_carlo_escenarios <- function(..., n_paradas = CFG$escenarios_base) {
  do.call(rbind, lapply(n_paradas, function(np) {
    simular_escenario_mc(n_paradas = np, ...)
  }))
}
