# Plan de paradas personalizado: validación, resumen y construcción pura
# desde los valores de la UI (sin depender de Shiny, para poder testearlo).

# Detalle de un plan personalizado (paradas y repostajes a elegir por el
# usuario): segmentos del stint, factibilidad con reserva y trayectoria.
# `modo_repostaje`: "lleno", "justo" o "manual" (con `repostajes_l` =
# litros AÑADIDOS en cada parada).
resumir_plan <- function(vueltas_totales, capacidad_l, consumo_l_vuelta,
                         paradas, repostajes_l = NULL,
                         reserva_l = CFG$reserva_l,
                         perdida_parada_s = CFG$perdida_parada_s,
                         tiempo_extra_parada_s = CFG$tiempo_extra_parada_s,
                         modo_repostaje = NULL,
                         combustible_inicial_l = capacidad_l) {
  if (is.null(combustible_inicial_l) || is.na(combustible_inicial_l)) {
    combustible_inicial_l <- capacidad_l
  }
  if (is.null(modo_repostaje)) {
    modo_repostaje <- if (!is.null(repostajes_l)) "manual" else "lleno"
  }
  modo_repostaje <- match.arg(modo_repostaje, c("lleno", "justo", "manual"))
  paradas <- validar_paradas(paradas, vueltas_totales)
  if (modo_repostaje == "manual") {
    if (is.null(repostajes_l) || length(repostajes_l) != length(paradas) ||
        any(is.na(repostajes_l)) || any(repostajes_l < 0)) {
      stop("`repostajes_l` debe traer un valor >= 0 por parada.")
    }
  } else {
    repostajes_l <- repostajes_para_plan(paradas, vueltas_totales, capacidad_l,
                                         consumo_l_vuelta, reserva_l, modo_repostaje,
                                         combustible_inicial_l = combustible_inicial_l)
  }
  trayectoria <- combustible_restante_por_vuelta(
    vueltas_totales, capacidad_l, consumo_l_vuelta, paradas, repostajes_l,
    combustible_inicial_l = combustible_inicial_l
  )
  cortes <- c(0, paradas, vueltas_totales)
  largos <- diff(cortes)
  consumo_stints <- largos * consumo_l_vuelta

  # Litros realmente cargados en cada parada según la trayectoria.
  cargas <- if (length(paradas) == 0) numeric(0) else vapply(paradas, function(p) {
    trayectoria$combustible_l[trayectoria$vuelta == p + 1L] -
      (trayectoria$combustible_l[trayectoria$vuelta == p] - consumo_l_vuelta)
  }, numeric(1))
  excede_capacidad <- !is.null(repostajes_l) && any(
    (trayectoria$combustible_l[match(paradas, trayectoria$vuelta)] -
       consumo_l_vuelta + repostajes_l) > capacidad_l + 1e-9
  )

  resumen <- data.frame(
    n_paradas = length(paradas),
    vueltas_por_stint_max = max(largos),
    combustible_por_stint_max_l = max(consumo_stints),
    combustible_total_l = vueltas_totales * consumo_l_vuelta,
    # Factible = combustible suficiente con la reserva. Que una carga
    # manual supere el hueco del tanque solo se avisa (se llena hasta
    # arriba), igual que hace la simulación al recortar la carga.
    factible = min(trayectoria$combustible_l) >= reserva_l,
    excede_capacidad = excede_capacidad,
    combustible_minimo_l = min(trayectoria$combustible_l),
    tiempo_perdido_paradas_s = length(paradas) *
      (perdida_parada_s + tiempo_extra_parada_s),
    paradas_en_vuelta = paste(paradas, collapse = ", "),
    escenario = "Personalizado",
    stringsAsFactors = FALSE
  )
  list(
    resumen = resumen,
    segmentos = data.frame(
      stint = seq_along(largos),
      vueltas = largos,
      consumo_l = consumo_stints,
      stringsAsFactors = FALSE
    ),
    trayectoria = trayectoria,
    paradas = paradas,
    repostajes_l = repostajes_l,
    cargas_efectivas_l = cargas,
    modo_repostaje = modo_repostaje
  )
}

# Construye el plan completo a partir de valores YA resueltos (la UI decide
# los defaults). Es el punto de entrada puro que usa el módulo Shiny y que se
# puede testear sin levantar la app.
construir_plan <- function(vueltas_totales, capacidad_l, consumo_l_vuelta,
                           paradas, repostajes_l = NULL, modo_repostaje = "lleno",
                           compuestos_nombres = NULL,
                           degradacion_s_vuelta = 0,
                           params_compuestos = list(),
                           reserva_l = CFG$reserva_l,
                           perdida_parada_s = CFG$perdida_parada_s,
                           tiempo_extra_parada_s = CFG$tiempo_extra_parada_s,
                           combustible_inicial_l = capacidad_l) {
  if (is.null(combustible_inicial_l) || is.na(combustible_inicial_l)) {
    combustible_inicial_l <- capacidad_l
  }
  paradas <- suppressWarnings(as.integer(round(paradas)))
  n_stints <- length(paradas) + 1L
  nombres <- compuestos_nombres
  if (is.null(nombres) || length(nombres) != n_stints) {
    nombres <- rep("medio", n_stints)
  }
  compuestos <- tryCatch(
    do.call(compuestos_para_plan, c(
      list(nombres = nombres, degradacion_base_s_vuelta = degradacion_s_vuelta),
      params_compuestos
    )),
    error = function(e) do.call(compuestos_para_plan, c(
      list(nombres = rep("medio", n_stints), degradacion_base_s_vuelta = degradacion_s_vuelta),
      params_compuestos
    ))
  )
  tryCatch(
    list(
      valido = TRUE,
      modo_repostaje = modo_repostaje,
      combustible_inicial_l = combustible_inicial_l,
      paradas = validar_paradas(paradas, vueltas_totales),
      repostajes_l = repostajes_l,
      compuestos = compuestos,
      nombres_compuestos = nombres,
      detalle = resumir_plan(
        vueltas_totales, capacidad_l, consumo_l_vuelta,
        paradas = paradas, repostajes_l = repostajes_l,
        modo_repostaje = modo_repostaje, reserva_l = reserva_l,
        perdida_parada_s = perdida_parada_s,
        tiempo_extra_parada_s = tiempo_extra_parada_s,
        combustible_inicial_l = combustible_inicial_l
      )
    ),
    error = function(e) {
      list(
        valido = FALSE, mensaje = conditionMessage(e),
        modo_repostaje = modo_repostaje,
        combustible_inicial_l = combustible_inicial_l,
        paradas = paradas,
        repostajes_l = repostajes_l, compuestos = compuestos,
        nombres_compuestos = nombres
      )
    }
  )
}

# Clave estable del plan para invalidar cachés (simulación, informe...).
clave_plan <- function(plan) {
  if (is.null(plan)) return("")
  paste(plan$modo_repostaje,
        plan$combustible_inicial_l,
        paste(plan$paradas, collapse = ","),
        paste(plan$repostajes_l, collapse = ","),
        paste(plan$nombres_compuestos, collapse = ","),
        sep = "|")
}
