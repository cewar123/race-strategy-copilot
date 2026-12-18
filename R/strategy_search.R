# Buscador determinista de estrategias y presets de compuesto.
#
# Eval\u00faa una rejilla rica de candidatos (n.\u00ba de paradas \u00d7 patrones sim\u00e9tricos,
# asim\u00e9tricos y anclados al cliff \u00d7 modo de repostaje \u00d7 combinaciones reales de
# compuestos) y devuelve los mejores seg\u00fan el modelo de tiempo.

compuestos_predefinidos <- function(delta_blando_medio_s = CFG$delta_blando_medio_s,
                                    delta_blando_duro_s = CFG$delta_blando_duro_s,
                                    factor_degradacion_blando = CFG$factor_degradacion_blando,
                                    factor_degradacion_duro = CFG$factor_degradacion_duro,
                                    cliff_blando_vueltas = CFG$cliff_blando_vueltas,
                                    cliff_medio_vueltas = CFG$cliff_medio_vueltas,
                                    cliff_duro_vueltas = CFG$cliff_duro_vueltas,
                                    salto_cliff_blando_s = CFG$salto_cliff_blando_s,
                                    salto_cliff_medio_s = CFG$salto_cliff_medio_s,
                                    salto_cliff_duro_s = CFG$salto_cliff_duro_s,
                                    degradacion_cliff_blando_s_vuelta = CFG$degradacion_cliff_blando_s_vuelta,
                                    degradacion_cliff_medio_s_vuelta = CFG$degradacion_cliff_medio_s_vuelta,
                                    degradacion_cliff_duro_s_vuelta = CFG$degradacion_cliff_duro_s_vuelta) {
  data.frame(
    nombre = c("blando", "medio", "duro"),
    offset_s = c(-delta_blando_medio_s, 0,
                 delta_blando_duro_s - delta_blando_medio_s),
    factor_degradacion = c(factor_degradacion_blando, 1.0, factor_degradacion_duro),
    vuelta_cliff = c(cliff_blando_vueltas, cliff_medio_vueltas, cliff_duro_vueltas),
    salto_cliff_s = c(salto_cliff_blando_s, salto_cliff_medio_s, salto_cliff_duro_s),
    degradacion_cliff_s_vuelta = c(degradacion_cliff_blando_s_vuelta,
                                   degradacion_cliff_medio_s_vuelta,
                                   degradacion_cliff_duro_s_vuelta),
    stringsAsFactors = FALSE
  )
}

# Filas de compuesto por stint con la degradaci\u00f3n ya escalada a la base dada.
compuestos_para_plan <- function(nombres, degradacion_base_s_vuelta,
                                 delta_blando_medio_s = CFG$delta_blando_medio_s,
                                 delta_blando_duro_s = CFG$delta_blando_duro_s,
                                 factor_degradacion_blando = CFG$factor_degradacion_blando,
                                 factor_degradacion_duro = CFG$factor_degradacion_duro,
                                 cliff_blando_vueltas = CFG$cliff_blando_vueltas,
                                 cliff_medio_vueltas = CFG$cliff_medio_vueltas,
                                 cliff_duro_vueltas = CFG$cliff_duro_vueltas,
                                 ...) {
  predef <- compuestos_predefinidos(
    delta_blando_medio_s, delta_blando_duro_s,
    factor_degradacion_blando, factor_degradacion_duro,
    cliff_blando_vueltas, cliff_medio_vueltas, cliff_duro_vueltas, ...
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
                                     combustible_inicial_l = capacidad_l,
                                     max_paradas = CFG$max_paradas_busqueda,
                                     top_n = 5) {
  if (is.null(combustible_inicial_l) || is.na(combustible_inicial_l)) {
    combustible_inicial_l <- capacidad_l
  }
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

  # Tabla precalculada de costo acumulado de neum\u00e1tico (offset + degradaci\u00f3n +
  # cliff) para cada compuesto disponible y longitud de stint 1..vueltas_totales.
  # Permite evaluar cada combinaci\u00f3n de compuestos en microsegundos.
  comp_sel <- predef[match(compuestos_disponibles, predef$nombre), , drop = FALSE]
  n_comp <- nrow(comp_sel)
  v_seq <- seq_len(vueltas_totales)
  costo_stint <- matrix(0, nrow = n_comp, ncol = vueltas_totales)
  for (ic in seq_len(n_comp)) {
    deg_c <- degradacion_base_s_vuelta * comp_sel$factor_degradacion[ic]
    v_cliff <- comp_sel$vuelta_cliff[ic]
    sobre <- pmax(0, v_seq - v_cliff)
    por_vuelta <- comp_sel$offset_s[ic] +
      deg_c * (v_seq - 1) +
      ifelse(v_seq > v_cliff, comp_sel$salto_cliff_s[ic], 0) +
      comp_sel$degradacion_cliff_s_vuelta[ic] * sobre
    costo_stint[ic, ] <- cumsum(por_vuelta)
  }
  comp_nombres <- comp_sel$nombre

  # Par\u00e1metros del t\u00e9rmino de peso (independiente del compuesto)
  t_opt_eff <- if (!is.na(tiempo_optimo_s)) {
    if (is.na(peso_auto_piloto_kg) || peso_auto_piloto_kg <= 0) {
      stop("Para el modelo de peso hace falta `peso_auto_piloto_kg` > 0.")
    }
    tiempo_optimo_s
  } else if (!is.na(tiempo_base_s)) {
    tiempo_base_s
  } else {
    0
  }
  exp_eff <- if (!is.na(tiempo_optimo_s)) exponente_peso else 0
  peso_eff <- if (is.na(peso_auto_piloto_kg)) CFG$peso_auto_piloto_kg else peso_auto_piloto_kg
  masa_ref <- peso_eff + CFG$combustible_referencia_l * densidad_gasolina_kg_l
  coste_pit_u <- perdida_parada_s + tiempo_extra_parada_s

  # Matriz de \u00edndices de compuestos por stint (filas = combinaciones)
  asignaciones_idx <- function(n_stints) {
    if (n_comp == 1L) {
      return(matrix(1L, nrow = 1L, ncol = n_stints))
    }
    if (n_comp^n_stints <= 81L) {
      return(as.matrix(expand.grid(rep(list(seq_len(n_comp)), n_stints))))
    }
    filas_idx <- lapply(seq_len(n_comp), function(k) rep(k, n_stints))
    for (i in seq_len(n_comp)) {
      for (j in seq_len(n_comp)) {
        if (i == j) next
        filas_idx[[length(filas_idx) + 1L]] <- c(i, rep(j, n_stints - 1L))
        filas_idx[[length(filas_idx) + 1L]] <- c(rep(i, n_stints - 1L), j)
      }
    }
    prog <- round(seq(1, n_comp, length.out = n_stints))
    filas_idx[[length(filas_idx) + 1L]] <- prog
    filas_idx[[length(filas_idx) + 1L]] <- rev(prog)
    mat <- do.call(rbind, filas_idx)
    mat[!duplicated(mat), , drop = FALSE]
  }

  # Patrones de parada: equilibrado, temprano, tard\u00edo y anclados al cliff.
  cliffs_activos <- unique(comp_sel$vuelta_cliff)
  cliffs_activos <- cliffs_activos[is.finite(cliffs_activos) & cliffs_activos >= 2 &
                                     cliffs_activos < vueltas_totales]
  patrones <- function(n) {
    if (n == 0) return(list(integer(0)))
    fracciones <- seq_len(n) / (n + 1)
    vueltas_patron <- list(
      round(fracciones * vueltas_totales),
      round(fracciones^1.35 * vueltas_totales),
      round(fracciones^0.70 * vueltas_totales)
    )
    if (n == 1L) {
      for (c_v in cliffs_activos) {
        vueltas_patron[[length(vueltas_patron) + 1L]] <- as.integer(c_v)
        if (vueltas_totales - c_v >= 2L) {
          vueltas_patron[[length(vueltas_patron) + 1L]] <- as.integer(vueltas_totales - c_v)
        }
      }
    } else if (n == 2L) {
      for (c_v in cliffs_activos) {
        if (c_v < vueltas_totales - 2L) {
          mid <- round((c_v + vueltas_totales) / 2)
          vueltas_patron[[length(vueltas_patron) + 1L]] <- as.integer(c(c_v, mid))
        }
        if (2L * c_v < vueltas_totales) {
          vueltas_patron[[length(vueltas_patron) + 1L]] <- as.integer(c(c_v, 2L * c_v))
        }
        if (vueltas_totales - c_v > 2L) {
          vueltas_patron[[length(vueltas_patron) + 1L]] <-
            as.integer(c(round((vueltas_totales - c_v) / 2), vueltas_totales - c_v))
        }
      }
    }
    unicos <- list()
    for (v in vueltas_patron) {
      llave <- paste(v, collapse = ",")
      if (!llave %in% names(unicos)) unicos[[llave]] <- v
    }
    unicos
  }

  # Acumulamos en vectores pre-listados (mucho m\u00e1s r\u00e1pido que rbind de 1 fila)
  bloques <- list()
  for (n in 0:max_paradas) {
    asig_mat <- asignaciones_idx(n + 1L)
    n_asig <- nrow(asig_mat)
    t_paradas <- n * coste_pit_u
    par_pats <- patrones(n)
    for (laps in par_pats) {
      laps <- tryCatch(validar_paradas(laps, vueltas_totales),
                       error = function(e) NULL)
      if (is.null(laps)) next
      largos <- diff(c(0L, laps, as.integer(vueltas_totales)))
      # Costo de neum\u00e1tico vectorizado para TODAS las combinaciones de este patr\u00f3n
      costos_neum <- numeric(n_asig)
      for (st in seq_along(largos)) {
        costos_neum <- costos_neum + costo_stint[asig_mat[, st], largos[st]]
      }
      etiquetas_comp <- apply(asig_mat, 1L, function(r) {
        paste(comp_nombres[r], collapse = " \u2192 ")
      })
      laps_txt <- paste(laps, collapse = ", ")

      for (modo in c("lleno", "justo")) {
        cargas <- if (n == 0L) numeric(0) else {
          repostajes_para_plan(laps, vueltas_totales, capacidad_l,
                               consumo_l_vuelta, reserva_l, modo,
                               combustible_inicial_l = combustible_inicial_l)
        }
        niveles <- niveles_combustible(vueltas_totales, capacidad_l,
                                       consumo_l_vuelta, laps, cargas,
                                       combustible_inicial_l = combustible_inicial_l)
        comb_min <- min(niveles)
        if (comb_min < reserva_l) next

        if (exp_eff == 0) {
          t_peso <- vueltas_totales * t_opt_eff
        } else {
          comb_v <- pmax(niveles[v_seq], 0)
          masa_v <- peso_eff + comb_v * densidad_gasolina_kg_l
          t_peso <- sum(t_opt_eff * (masa_v / masa_ref)^exp_eff)
        }
        t_vueltas <- t_peso + costos_neum
        bloques[[length(bloques) + 1L]] <- data.frame(
          n_paradas = rep.int(n, n_asig),
          paradas_en_vuelta = rep.int(laps_txt, n_asig),
          modo_repostaje = rep.int(modo, n_asig),
          compuestos = etiquetas_comp,
          total_s = t_vueltas + t_paradas,
          tiempo_vueltas_s = t_vueltas,
          tiempo_paradas_s = rep.int(t_paradas, n_asig),
          combustible_minimo_l = rep.int(comb_min, n_asig),
          stringsAsFactors = FALSE
        )
      }
    }
  }

  columnas <- c("n_paradas", "paradas_en_vuelta", "modo_repostaje", "compuestos",
                "total_s", "tiempo_vueltas_s", "tiempo_paradas_s",
                "combustible_minimo_l")
  if (length(bloques) == 0L) {
    vacio <- data.frame(n_paradas = integer(0), paradas_en_vuelta = character(0),
                        modo_repostaje = character(0), compuestos = character(0),
                        total_s = numeric(0), tiempo_vueltas_s = numeric(0),
                        tiempo_paradas_s = numeric(0), combustible_minimo_l = numeric(0),
                        stringsAsFactors = FALSE)
    return(vacio[, columnas])
  }
  resultado <- do.call(rbind, bloques)
  resultado <- resultado[order(resultado$total_s), , drop = FALSE]
  rownames(resultado) <- NULL
  utils::head(resultado, top_n)
}
