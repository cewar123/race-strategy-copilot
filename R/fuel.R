# Consumo, trayectoria de combustible y modelo de tiempo de vuelta
# (MVP-BRIEF §5-6). La trayectoria vive en UN solo sitio
# (`niveles_combustible`) y la usan el plan determinista, el resumen del
# plan y la simulación: así las tres no pueden divergir.

# Consumos por vuelta desde `combustible_l` al inicio de cada vuelta.
# Excluye saltos de repostaje (consumo <= 0), vueltas no consecutivas,
# vueltas de box detectadas y, si hay `flag`, las vueltas que no son verdes.
consumos_por_vuelta <- function(df) {
  if (!"combustible_l" %in% names(df)) return(numeric(0))
  consumos <- numeric(0)
  for (idx in split(seq_len(nrow(df)), list(df$carrera_id, df$coche), drop = TRUE)) {
    d <- df[idx, , drop = FALSE]
    d <- d[!is.na(d$combustible_l), , drop = FALSE]
    if ("flag" %in% names(d)) d <- d[es_vuelta_verde(d$flag), , drop = FALSE]
    if ("es_pit_lap" %in% names(d)) d <- d[!isTRUE_vec(d$es_pit_lap), , drop = FALSE]
    if (nrow(d) < 2) next
    d <- d[order(d$vuelta), , drop = FALSE]
    consecutivas <- diff(d$vuelta) == 1
    consumo <- -diff(d$combustible_l)
    consumos <- c(consumos, consumo[consecutivas])
  }
  consumos <- consumos[consumos > 0 & consumos <= CFG$max_consumo_l_vuelta]
  consumos
}

isTRUE_vec <- function(x) !is.na(x) & as.logical(x)

# Estimación de consumo por coche (evita mezclar coches distintos en un CSV
# multi-coche).
estimar_consumo_por_coche <- function(df) {
  vacio <- data.frame(
    carrera_id = character(0), coche = character(0),
    consumo_mediana_l_vuelta = numeric(0), consumo_sd_l_vuelta = numeric(0),
    n_pares = integer(0), stringsAsFactors = FALSE
  )
  if (!"combustible_l" %in% names(df) || nrow(df) == 0) return(vacio)
  grupos <- split(seq_len(nrow(df)), list(df$carrera_id, df$coche), drop = TRUE)
  filas <- lapply(grupos, function(idx) {
    d <- df[idx, , drop = FALSE]
    c_vec <- consumos_por_vuelta(d)
    data.frame(
      carrera_id = d$carrera_id[1],
      coche = d$coche[1],
      consumo_mediana_l_vuelta = if (length(c_vec) >= 3) stats::median(c_vec) else NA_real_,
      consumo_sd_l_vuelta = if (length(c_vec) >= 3) stats::sd(c_vec) else NA_real_,
      n_pares = length(c_vec),
      stringsAsFactors = FALSE
    )
  })
  res <- do.call(rbind, filas)
  rownames(res) <- NULL
  res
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
# Se recorta a `vueltas_totales - 1` paradas: pedir más que eso generaría
# paradas en la vuelta 0 o en la meta (bug que existía con carreras cortas).
paradas_equilibradas <- function(vueltas_totales, n_paradas) {
  vueltas_totales <- as.integer(vueltas_totales)
  n_paradas <- as.integer(n_paradas)
  if (length(vueltas_totales) != 1 || is.na(vueltas_totales) || vueltas_totales < 1 ||
      length(n_paradas) != 1 || is.na(n_paradas) || n_paradas < 1) {
    return(integer(0))
  }
  n_paradas <- min(n_paradas, vueltas_totales - 1L)
  if (n_paradas < 1) return(integer(0))
  cortes <- round(seq(0, vueltas_totales, length.out = n_paradas + 2))
  paradas <- unique(cortes[-c(1, length(cortes))])
  paradas <- paradas[paradas >= 1 & paradas <= vueltas_totales - 1]
  as.integer(paradas)
}

# Núcleo de la trayectoria: nivel de combustible al INICIO de cada vuelta
# (posiciones 1..N) y al cruzar la meta (posición N+1).
#
# - `consumo`: escalar (plan determinista) o vector por vuelta (simulación).
# - `factor_consumo`: multiplicador por vuelta (p. ej. bajo Safety Car).
# - `repostajes_l`: litros añadidos en cada parada; NULL = llenar el tanque.
# - `combustible_inicial_l`: carga al inicio de carrera (por defecto lleno).
# - No se acota a cero: un valor negativo es la señal de plan inviable.
niveles_combustible <- function(vueltas_totales, capacidad_l, consumo,
                                paradas = integer(0), repostajes_l = NULL,
                                factor_consumo = NULL,
                                combustible_inicial_l = capacidad_l) {
  vueltas_totales <- as.integer(vueltas_totales)
  if (is.na(vueltas_totales) || vueltas_totales < 1) {
    stop("`vueltas_totales` debe ser >= 1.")
  }
  if (is.na(capacidad_l) || capacidad_l <= 0) {
    stop("`capacidad_l` debe ser > 0.")
  }
  if (is.null(combustible_inicial_l) || is.na(combustible_inicial_l)) {
    combustible_inicial_l <- capacidad_l
  }
  if (combustible_inicial_l <= 0 || combustible_inicial_l > capacidad_l) {
    stop("`combustible_inicial_l` debe estar en (0, capacidad_l].")
  }
  paradas <- as.integer(paradas)
  if (!is.null(repostajes_l) && length(repostajes_l) != length(paradas)) {
    stop("`repostajes_l` debe traer un valor por parada.")
  }
  consumo <- rep_len(as.numeric(consumo), vueltas_totales)
  if (any(is.na(consumo)) || any(consumo < 0)) {
    stop("`consumo` debe ser num\u00e9rico >= 0.")
  }
  factor_consumo <- if (is.null(factor_consumo)) {
    rep(1, vueltas_totales)
  } else {
    rep_len(as.numeric(factor_consumo), vueltas_totales)
  }
  indice_parada <- match(seq_len(vueltas_totales), paradas)
  niveles <- numeric(vueltas_totales + 1)
  nivel <- as.numeric(combustible_inicial_l)
  for (v in seq_len(vueltas_totales)) {
    niveles[v] <- nivel
    nivel <- nivel - consumo[v] * factor_consumo[v]
    i <- indice_parada[v]
    if (!is.na(i) && v < vueltas_totales) {
      nivel <- if (is.null(repostajes_l)) {
        capacidad_l
      } else {
        min(capacidad_l, nivel + repostajes_l[i])
      }
    }
  }
  niveles[vueltas_totales + 1] <- nivel
  niveles
}

# Tabla de combustible al inicio de cada vuelta (misma semántica que la
# columna `combustible_l` del CSV), más una fila final con el resto.
combustible_restante_por_vuelta <- function(vueltas_totales, capacidad_l,
                                            consumo_l_vuelta, paradas,
                                            repostajes_l = NULL,
                                            factor_consumo = NULL,
                                            combustible_inicial_l = capacidad_l) {
  niveles <- niveles_combustible(vueltas_totales, capacidad_l, consumo_l_vuelta,
                                 paradas, repostajes_l, factor_consumo,
                                 combustible_inicial_l = combustible_inicial_l)
  data.frame(
    vuelta = seq_len(vueltas_totales + 1),
    combustible_l = niveles,
    es_parada = (seq_len(vueltas_totales + 1) - 1L) %in% paradas
  )
}

# Vuelta dentro del stint para cada vuelta de carrera (1, 2, ... y reinicia
# tras cada parada). Una parada «tras la vuelta p» abre el stint en p + 1.
vueltas_por_stint <- function(vueltas_totales, paradas = integer(0)) {
  vueltas_totales <- as.integer(vueltas_totales)
  cortes <- c(0L, sort(unique(as.integer(paradas))))
  v <- seq_len(vueltas_totales)
  idx <- findInterval(v - 1L, cortes)
  v - cortes[idx]
}

# Parámetros del modelo de tiempo por vuelta listos para `tiempo_vuelta_modelo()`:
# vuelta de stint y vectores por vuelta de offset/degradación/cliff. Único sitio
# donde se indexan los compuestos por stint (lo usan plan, simulación y duelo).
preparar_modelo_tiempo <- function(vueltas_totales, paradas = integer(0),
                                   compuestos = NULL, degradacion_s_vuelta = 0) {
  vueltas_stint <- vueltas_por_stint(vueltas_totales, paradas)
  stint_id <- cumsum(c(TRUE, vueltas_stint[-1] == 1))
  if (!is.null(compuestos)) {
    if (nrow(compuestos) != length(paradas) + 1) {
      stop("`compuestos` debe traer una fila por stint (paradas + 1).")
    }
    list(
      vueltas_stint = vueltas_stint,
      offset = compuestos$offset_s[stint_id],
      degradacion = compuestos$degradacion_s_vuelta[stint_id],
      cliff = compuestos$vuelta_cliff[stint_id],
      salto = compuestos$salto_cliff_s[stint_id],
      deg_cliff = compuestos$degradacion_cliff_s_vuelta[stint_id]
    )
  } else {
    list(
      vueltas_stint = vueltas_stint,
      offset = 0,
      degradacion = degradacion_s_vuelta,
      cliff = Inf,
      salto = 0,
      deg_cliff = 0
    )
  }
}

# Tabla de escenarios equilibrados. `factible` exige que el stint más
# largo quepa en el tanque (con la reserva indicada), escenario medio.
escenarios_paradas <- function(vueltas_totales, capacidad_l, consumo_l_vuelta,
                               perdida_parada_s = CFG$perdida_parada_s,
                               reserva_l = CFG$reserva_l,
                               tiempo_extra_parada_s = CFG$tiempo_extra_parada_s,
                               n_paradas = CFG$escenarios_base,
                               combustible_inicial_l = capacidad_l) {
  if (is.na(vueltas_totales) || vueltas_totales < 1 ||
      is.na(capacidad_l) || capacidad_l <= 0 ||
      is.na(consumo_l_vuelta) || consumo_l_vuelta <= 0) {
    stop("`vueltas_totales`, `capacidad_l` y `consumo_l_vuelta` deben ser positivos.")
  }
  if (is.null(combustible_inicial_l) || is.na(combustible_inicial_l)) {
    combustible_inicial_l <- capacidad_l
  }
  filas <- lapply(n_paradas, function(np) {
    paradas <- paradas_equilibradas(vueltas_totales, np)
    largos <- diff(c(0, paradas, vueltas_totales))
    combustible_stint <- largos * consumo_l_vuelta
    limites <- c(combustible_inicial_l, rep(capacidad_l, length(largos) - 1L))
    data.frame(
      n_paradas = length(paradas),
      vueltas_por_stint_max = max(largos),
      combustible_por_stint_max_l = max(combustible_stint),
      combustible_total_l = vueltas_totales * consumo_l_vuelta,
      factible = all(combustible_stint <= (limites - reserva_l)),
      tiempo_perdido_paradas_s = length(paradas) * (perdida_parada_s + tiempo_extra_parada_s),
      paradas_en_vuelta = paste(paradas, collapse = ", "),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, filas)
}

# Tiempo de vuelta del modelo peso+neumáticos para una masa y un punto del
# stint: `tiempo_optimo_s` es la vuelta de referencia con goma nueva y la
# carga `combustible_referencia_l` (tanque vacío por defecto); la masa manda
# vía exponente (0.3 ≈ regla empírica).
tiempo_vuelta_modelo <- function(combustible_l, vueltas_stint, peso_auto_piloto_kg,
                                 densidad_gasolina_kg_l = CFG$densidad_gasolina_kg_l,
                                 exponente_peso = CFG$exponente_peso,
                                 combustible_referencia_l = CFG$combustible_referencia_l,
                                 tiempo_optimo_s,
                                 degradacion_s_vuelta = 0,
                                 offset_compuesto_s = 0,
                                 vuelta_cliff = Inf, salto_cliff_s = 0,
                                 degradacion_cliff_s_vuelta = 0) {
  # El combustible negativo (plan inviable) no puede hacer el coche "más
  # ligero que vacío": la masa de gasolina nunca baja de cero.
  combustible_l <- pmax(combustible_l, 0)
  masa_total <- peso_auto_piloto_kg + combustible_l * densidad_gasolina_kg_l
  masa_ref <- peso_auto_piloto_kg + combustible_referencia_l * densidad_gasolina_kg_l
  if (any(!is.finite(masa_ref)) || any(masa_ref <= 0)) {
    stop("La masa de referencia del coche debe ser > 0.")
  }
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
# `trayectoria` (opcional) evita recalcular el combustible si ya se tiene
# (p. ej. desde `resumir_plan()`).
tiempo_total_plan <- function(vueltas_totales, capacidad_l, consumo_l_vuelta,
                              paradas, repostajes_l = NULL, modo_repostaje = NULL,
                              reserva_l = CFG$reserva_l,
                              perdida_parada_s = CFG$perdida_parada_s,
                              tiempo_extra_parada_s = CFG$tiempo_extra_parada_s,
                              tiempo_optimo_s = NA_real_, tiempo_base_s = NA_real_,
                              peso_auto_piloto_kg = NA_real_,
                              densidad_gasolina_kg_l = CFG$densidad_gasolina_kg_l,
                              exponente_peso = CFG$exponente_peso,
                              degradacion_s_vuelta = 0, compuestos = NULL,
                              trayectoria = NULL,
                              combustible_inicial_l = capacidad_l) {
  paradas <- validar_paradas(paradas, vueltas_totales)
  if (is.null(combustible_inicial_l) || is.na(combustible_inicial_l)) {
    combustible_inicial_l <- capacidad_l
  }
  if (is.null(trayectoria)) {
    if (is.null(modo_repostaje)) {
      modo_repostaje <- if (!is.null(repostajes_l)) "manual" else "lleno"
    }
    modo_repostaje <- match.arg(modo_repostaje, c("lleno", "justo", "manual"))
    if (modo_repostaje != "manual") {
      repostajes_l <- repostajes_para_plan(paradas, vueltas_totales, capacidad_l,
                                           consumo_l_vuelta, reserva_l, modo_repostaje,
                                           combustible_inicial_l = combustible_inicial_l)
    }
    tray <- combustible_restante_por_vuelta(vueltas_totales, capacidad_l,
                                           consumo_l_vuelta, paradas, repostajes_l,
                                           combustible_inicial_l = combustible_inicial_l)
  } else {
    if (!all(c("vuelta", "combustible_l") %in% names(trayectoria))) {
      stop("`trayectoria` debe traer columnas 'vuelta' y 'combustible_l'.")
    }
    tray <- trayectoria[trayectoria$vuelta <= vueltas_totales,
                        c("vuelta", "combustible_l"), drop = FALSE]
    if (nrow(tray) != vueltas_totales) {
      stop("`trayectoria` no cubre todas las vueltas de la carrera.")
    }
  }
  tray <- tray[tray$vuelta <= vueltas_totales, , drop = FALSE]
  modelo <- preparar_modelo_tiempo(vueltas_totales, paradas, compuestos,
                                   degradacion_s_vuelta)
  tray$vueltas_stint <- modelo$vueltas_stint

  if (!is.na(tiempo_optimo_s)) {
    if (is.na(peso_auto_piloto_kg) || peso_auto_piloto_kg <= 0) {
      stop("Para el modelo de peso hace falta `peso_auto_piloto_kg` > 0.")
    }
    tray$tiempo_vuelta_s <- tiempo_vuelta_modelo(
      tray$combustible_l, tray$vueltas_stint, peso_auto_piloto_kg,
      densidad_gasolina_kg_l, exponente_peso,
      tiempo_optimo_s = tiempo_optimo_s,
      degradacion_s_vuelta = modelo$degradacion,
      offset_compuesto_s = modelo$offset,
      vuelta_cliff = modelo$cliff,
      salto_cliff_s = modelo$salto,
      degradacion_cliff_s_vuelta = modelo$deg_cliff
    )
  } else {
    base <- if (is.na(tiempo_base_s)) 0 else tiempo_base_s
    tray$tiempo_vuelta_s <- tiempo_vuelta_modelo(
      tray$combustible_l, tray$vueltas_stint,
      ifelse(is.na(peso_auto_piloto_kg), CFG$peso_auto_piloto_kg, peso_auto_piloto_kg),
      densidad_gasolina_kg_l, 0,
      tiempo_optimo_s = base,
      degradacion_s_vuelta = modelo$degradacion,
      offset_compuesto_s = modelo$offset,
      vuelta_cliff = modelo$cliff,
      salto_cliff_s = modelo$salto,
      degradacion_cliff_s_vuelta = modelo$deg_cliff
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

# Litros a añadir en cada parada según el modo de repostaje. Único sitio
# donde vive esa regla (la usan la simulación y el duelo).
resolver_cargas <- function(paradas, vueltas_totales, capacidad_l, consumo_l_vuelta,
                            reserva_l = CFG$reserva_l,
                            modo_repostaje = c("lleno", "justo", "manual"),
                            repostajes_l = NULL,
                            combustible_inicial_l = capacidad_l) {
  modo_repostaje <- match.arg(modo_repostaje)
  if (modo_repostaje == "manual") {
    if (is.null(repostajes_l) || length(repostajes_l) != length(paradas) ||
        any(is.na(repostajes_l)) || any(repostajes_l < 0)) {
      stop("`repostajes_l` debe traer un valor >= 0 por parada.")
    }
    return(as.numeric(repostajes_l))
  }
  if (modo_repostaje == "justo") {
    return(repostajes_para_plan(paradas, vueltas_totales, capacidad_l,
                                consumo_l_vuelta, reserva_l, "justo",
                                combustible_inicial_l = combustible_inicial_l))
  }
  NULL  # "lleno": se rellena hasta arriba en cada parada
}

# Litros a añadir en cada parada según el modo de repostaje, con el consumo
# medio (determinista): "lleno" = hasta arriba; "justo" = solo lo que
# necesita el siguiente stint (+ reserva), para llegar casi en vacío a la
# siguiente parada/meta y no cargar combustible muerto toda la carrera.
repostajes_para_plan <- function(paradas, vueltas_totales, capacidad_l,
                                 consumo_l_vuelta, reserva_l = CFG$reserva_l,
                                 modo = c("lleno", "justo"),
                                 combustible_inicial_l = capacidad_l) {
  modo <- match.arg(modo)
  paradas <- validar_paradas(paradas, vueltas_totales)
  if (length(paradas) == 0) return(numeric(0))
  if (is.null(combustible_inicial_l) || is.na(combustible_inicial_l)) {
    combustible_inicial_l <- capacidad_l
  }
  cortes <- c(0, paradas, vueltas_totales)
  largos <- diff(cortes)
  cargas <- numeric(length(paradas))
  nivel <- as.numeric(combustible_inicial_l)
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
