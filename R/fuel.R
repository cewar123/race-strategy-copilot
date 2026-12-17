# Consumo, stint planner y cálculo de paradas (MVP-BRIEF §5-6).

# Consumos por vuelta desde `combustible_l` al inicio de cada vuelta.
# Excluye saltos de repostaje (consumo <= 0) y vueltas no consecutivas.
consumos_por_vuelta <- function(df) {
  if (!"combustible_l" %in% names(df)) return(numeric(0))
  consumos <- numeric(0)
  for (idx in split(seq_len(nrow(df)), list(df$carrera_id, df$coche), drop = TRUE)) {
    d <- df[idx, , drop = FALSE]
    d <- d[!is.na(d$combustible_l), , drop = FALSE]
    if (nrow(d) < 2) next
    consecutivas <- diff(d$vuelta) == 1
    consumo <- -diff(d$combustible_l)
    consumos <- c(consumos, consumo[consecutivas])
  }
  consumos <- consumos[consumos > 0 & consumos <= 50]
  consumos
}

# Consumo medio (l/vuelta); NA_real_ si no hay datos suficientes.
estimar_consumo_l_vuelta <- function(df) {
  consumos <- consumos_por_vuelta(df)
  if (length(consumos) < 3) return(NA_real_)
  stats::median(consumos)
}

# Desvío del consumo por vuelta; NA_real_ si no hay datos suficientes.
estimar_desvio_consumo_l_vuelta <- function(df) {
  consumos <- consumos_por_vuelta(df)
  if (length(consumos) < 3) return(NA_real_)
  stats::sd(consumos)
}

# Vueltas tras las que parar para repartir la carrera en stints equilibrados.
paradas_equilibradas <- function(vueltas_totales, n_paradas) {
  if (n_paradas < 1) return(integer(0))
  cortes <- round(seq(0, vueltas_totales, length.out = n_paradas + 2))
  unique(cortes[-c(1, length(cortes))])
}

# Tabla de escenarios 1-3 paradas. `factible` exige que el stint más
# largo quepa en el tanque (con la reserva indicada), escenario medio.
escenarios_paradas <- function(vueltas_totales, capacidad_l, consumo_l_vuelta,
                               perdida_parada_s = 25, reserva_l = 0,
                               tiempo_extra_parada_s = 0,
                               n_paradas = 1:3) {
  if (vueltas_totales < 1 || capacidad_l <= 0 || consumo_l_vuelta <= 0) {
    stop("`vueltas_totales`, `capacidad_l` y `consumo_l_vuelta` deben ser positivos.")
  }
  filas <- lapply(n_paradas, function(np) {
    paradas <- paradas_equilibradas(vueltas_totales, np)
    largos <- diff(c(0, paradas, vueltas_totales))
    combustible_stint <- largos * consumo_l_vuelta
    data.frame(
      n_paradas = np,
      vueltas_por_stint_max = max(largos),
      combustible_por_stint_max_l = max(combustible_stint),
      combustible_total_l = vueltas_totales * consumo_l_vuelta,
      factible = max(combustible_stint) <= (capacidad_l - reserva_l),
      tiempo_perdido_paradas_s = np * (perdida_parada_s + tiempo_extra_parada_s),
      paradas_en_vuelta = paste(paradas, collapse = ", "),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, filas)
}

# Combustible al INICIO de cada vuelta (misma semántica que la columna
# `combustible_l` del CSV), más una fila final `vueltas_totales + 1` con el
# resto al terminar la carrera. No se acota a cero: si el plan es inviable,
# el valor negativo es la señal (criterio MVP-BRIEF §6).
combustible_restante_por_vuelta <- function(vueltas_totales, capacidad_l,
                                            consumo_l_vuelta, paradas,
                                            repostajes_l = NULL) {
  restante <- numeric(vueltas_totales + 1)
  nivel <- capacidad_l
  for (v in seq_len(vueltas_totales)) {
    restante[v] <- nivel
    nivel <- nivel - consumo_l_vuelta
    if (v %in% paradas && v < vueltas_totales) {
      if (is.null(repostajes_l)) {
        nivel <- capacidad_l
      } else {
        nivel <- min(capacidad_l, nivel + repostajes_l[match(v, paradas)])
      }
    }
  }
  restante[vueltas_totales + 1] <- nivel
  data.frame(
    vuelta = seq_len(vueltas_totales + 1),
    combustible_l = restante,
    es_parada = (seq_len(vueltas_totales + 1) - 1L) %in% paradas
  )
}

# Tiempo de vuelta del modelo peso+neumáticos para una masa y un punto del
# stint: `tiempo_optimo_s` es la vuelta con goma nueva y combustible de
# referencia (`reserva_l`); la masa manda vía exponente (0.3 ≈ regla empírica).
tiempo_vuelta_modelo <- function(combustible_l, vueltas_stint, peso_auto_piloto_kg,
                                 densidad_gasolina_kg_l = 0.74, exponente_peso = 0.30,
                                 reserva_l = 0, tiempo_optimo_s,
                                 degradacion_s_vuelta = 0,
                                 offset_compuesto_s = 0,
                                 vuelta_cliff = Inf, salto_cliff_s = 0,
                                 degradacion_cliff_s_vuelta = 0) {
  # El combustible negativo (plan inviable) no puede hacer el coche "más
  # ligero que vacío": la masa de gasolina nunca baja de cero.
  combustible_l <- pmax(combustible_l, 0)
  masa_total <- peso_auto_piloto_kg + combustible_l * densidad_gasolina_kg_l
  masa_ref <- peso_auto_piloto_kg + reserva_l * densidad_gasolina_kg_l
  # Caída abrupta (cliff): tras `vuelta_cliff` del stint hay un salto y la
  # degradación se acelera. Es el paso de "usable" a "roto" sin término medio.
  sobre_cliff <- pmax(0, vueltas_stint - vuelta_cliff)
  termino_cliff <- ifelse(vueltas_stint > vuelta_cliff, salto_cliff_s, 0) +
    degradacion_cliff_s_vuelta * sobre_cliff
  tiempo_optimo_s * (masa_total / masa_ref)^exponente_peso +
    offset_compuesto_s +
    degradacion_s_vuelta * (vueltas_stint - 1) +
    termino_cliff
}

# Tiempo total determinista (sin aleatoriedad ni SC) de un plan, para comparar
# estrategias por cronómetro: suma del modelo por vuelta + pérdidas de parada.
# Si `tiempo_optimo_s` es NA se usa `tiempo_base_s` constante (+ degradación).
tiempo_total_plan <- function(vueltas_totales, capacidad_l, consumo_l_vuelta,
                              paradas, repostajes_l = NULL, modo_repostaje = NULL,
                              reserva_l = 0, perdida_parada_s = 25,
                              tiempo_extra_parada_s = 0,
                              tiempo_optimo_s = NA_real_, tiempo_base_s = NA_real_,
                              peso_auto_piloto_kg = NA_real_,
                              densidad_gasolina_kg_l = 0.74, exponente_peso = 0.30,
                              degradacion_s_vuelta = 0, compuestos = NULL) {
  if (is.null(modo_repostaje)) {
    modo_repostaje <- if (!is.null(repostajes_l)) "manual" else "lleno"
  }
  modo_repostaje <- match.arg(modo_repostaje, c("lleno", "justo", "manual"))
  paradas <- validar_paradas(paradas, vueltas_totales)
  if (modo_repostaje != "manual") {
    repostajes_l <- repostajes_para_plan(paradas, vueltas_totales, capacidad_l,
                                         consumo_l_vuelta, reserva_l, modo_repostaje)
  }
  tray <- combustible_restante_por_vuelta(vueltas_totales, capacidad_l,
                                          consumo_l_vuelta, paradas, repostajes_l)
  tray <- tray[tray$vuelta <= vueltas_totales, , drop = FALSE]
  ultimo_corte <- c(0L, paradas)
  tray$vueltas_stint <- tray$vuelta - vapply(
    tray$vuelta,
    function(v) as.integer(max(ultimo_corte[ultimo_corte < v])), integer(1)
  )
  # Parámetros de compuesto por vuelta (un compuesto por stint si se dan).
  stint_id <- cumsum(c(TRUE, tray$vueltas_stint[-1] == 1))
  if (!is.null(compuestos)) {
    if (nrow(compuestos) != length(paradas) + 1) {
      stop("`compuestos` debe traer una fila por stint (paradas + 1).")
    }
    offset_v <- compuestos$offset_s[stint_id]
    deg_v <- compuestos$degradacion_s_vuelta[stint_id]
    cliff_v <- compuestos$vuelta_cliff[stint_id]
    salto_v <- compuestos$salto_cliff_s[stint_id]
    deg_cliff_v <- compuestos$degradacion_cliff_s_vuelta[stint_id]
  } else {
    offset_v <- 0
    deg_v <- degradacion_s_vuelta
    cliff_v <- Inf
    salto_v <- 0
    deg_cliff_v <- 0
  }

  if (!is.na(tiempo_optimo_s)) {
    if (is.na(peso_auto_piloto_kg) || peso_auto_piloto_kg <= 0) {
      stop("Para el modelo de peso hace falta `peso_auto_piloto_kg` > 0.")
    }
    tray$tiempo_vuelta_s <- tiempo_vuelta_modelo(
      tray$combustible_l, tray$vueltas_stint, peso_auto_piloto_kg,
      densidad_gasolina_kg_l, exponente_peso, reserva_l,
      tiempo_optimo_s, deg_v, offset_v, cliff_v, salto_v, deg_cliff_v
    )
  } else {
    base <- if (is.na(tiempo_base_s)) 0 else tiempo_base_s
    tray$tiempo_vuelta_s <- tiempo_vuelta_modelo(
      tray$combustible_l, tray$vueltas_stint,
      ifelse(is.na(peso_auto_piloto_kg), 1200, peso_auto_piloto_kg),
      densidad_gasolina_kg_l, 0, reserva_l,
      base, deg_v, offset_v, cliff_v, salto_v, deg_cliff_v
    )
  }
  tiempo_vueltas <- sum(tray$tiempo_vuelta_s)
  tiempo_paradas <- length(paradas) * (perdida_parada_s + tiempo_extra_parada_s)
  list(
    total_s = tiempo_vueltas + tiempo_paradas,
    tiempo_vueltas_s = tiempo_vueltas,
    tiempo_paradas_s = tiempo_paradas,
    por_vuelta = tray
  )
}

# Valida un plan de paradas personalizado: vueltas estrictamente crecientes
# dentro de la carrera. Devuelve las paradas como enteros o falla con mensaje.
validar_paradas <- function(paradas, vueltas_totales) {
  if (length(paradas) == 0) return(integer(0))
  paradas <- suppressWarnings(as.integer(round(paradas)))
  if (any(is.na(paradas)) || any(diff(paradas) <= 0) ||
      any(paradas < 1) || any(paradas >= vueltas_totales)) {
    stop("Las paradas deben ser vueltas crecientes entre 1 y ", vueltas_totales - 1, ".")
  }
  paradas
}

# Litros a añadir en cada parada según el modo de repostaje, con el consumo
# medio (determinista): "lleno" = hasta arriba; "justo" = solo lo que
# necesita el siguiente stint (+ reserva), para llegar casi en vacío a la
# siguiente parada/meta y no cargar combustible muerto toda la carrera.
repostajes_para_plan <- function(paradas, vueltas_totales, capacidad_l,
                                 consumo_l_vuelta, reserva_l = 0,
                                 modo = c("lleno", "justo")) {
  modo <- match.arg(modo)
  paradas <- validar_paradas(paradas, vueltas_totales)
  if (length(paradas) == 0) return(numeric(0))
  cortes <- c(0, paradas, vueltas_totales)
  largos <- diff(cortes)
  cargas <- numeric(length(paradas))
  nivel <- capacidad_l  # al inicio de la carrera el tanque va lleno
  for (i in seq_along(paradas)) {
    llegada <- nivel - largos[i] * consumo_l_vuelta
    objetivo <- if (modo == "lleno") {
      capacidad_l
    } else {
      min(capacidad_l, largos[i + 1L] * consumo_l_vuelta + reserva_l)
    }
    cargas[i] <- max(0, objetivo - llegada)
    nivel <- llegada + cargas[i]
  }
  cargas
}

# Detalle de un plan personalizado (paradas y repostajes a elegir por el
# usuario): segmentos del stint, factibilidad con reserva y trayectoria.
# `modo_repostaje`: "lleno", "justo" o "manual" (con `repostajes_l` =
# litros AÑADIDOS en cada parada).
resumir_plan <- function(vueltas_totales, capacidad_l, consumo_l_vuelta,
                         paradas, repostajes_l = NULL, reserva_l = 0,
                         perdida_parada_s = 25, tiempo_extra_parada_s = 0,
                         modo_repostaje = NULL) {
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
                                         consumo_l_vuelta, reserva_l, modo_repostaje)
  }
  trayectoria <- combustible_restante_por_vuelta(
    vueltas_totales, capacidad_l, consumo_l_vuelta, paradas, repostajes_l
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
    repostajes_l = repostajes_l
  )
}
