# Resumen de carrera, formato de tiempos y generación de informes (HTML y PDF).

# m:ss con redondeo ANTES de descomponer: antes 119.6 s se mostraba como
# "1:60" en lugar de "2:00".
formatear_tiempo <- function(s) {
  s <- as.numeric(s)
  salida <- rep("s/d", length(s))
  ok <- is.finite(s)
  total <- round(pmax(s[ok], 0))
  salida[ok] <- sprintf("%d:%02d", total %/% 60, total %% 60)
  salida
}

formatear_pct <- function(x) ifelse(is.na(x), "s/d", sprintf("%.1f %%", 100 * x))

resumen_carrera <- function(df) {
  por_coche <- split(seq_len(nrow(df)), list(df$carrera_id, df$coche), drop = TRUE)
  tiempo_total <- vapply(por_coche, function(idx) {
    t <- df$tiempo_acumulado_s[idx]
    t <- t[!is.na(t)]
    if (length(t) == 0) NA_real_ else max(t)
  }, numeric(1))

  list(
    n_vueltas = nrow(df),
    n_coches = length(unique(df$coche)),
    n_carreras = length(unique(df$carrera_id)),
    carreras = unique(df$carrera_id),
    coches = unique(df$coche),
    tiempo_total_s = tiempo_total,
    mejor_vuelta_s = min(df$tiempo_vuelta_s, na.rm = TRUE),
    vuelta_rapida = df$vuelta[which.min(df$tiempo_vuelta_s)],
    consumo_estimado_l_vuelta = estimar_consumo_l_vuelta(df),
    temperatura_media_c = if ("temperatura_pista" %in% names(df)) {
      mean(df$temperatura_pista, na.rm = TRUE)
    } else NA_real_,
    vueltas_sc = if ("flag" %in% names(df)) sum(!es_vuelta_verde(df$flag), na.rm = TRUE) else 0L
  )
}

.esc_html <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x
}

.tabla_html <- function(df, caption = NULL) {
  if (is.null(df) || nrow(df) == 0) {
    return("<p><em>Sin datos disponibles.</em></p>")
  }
  th <- paste0("<th>", .esc_html(names(df)), "</th>", collapse = "")
  filas <- vapply(seq_len(nrow(df)), function(i) {
    vals <- vapply(df[i, ], function(v) {
      if (is.numeric(v)) {
        if (is.na(v)) "s/d" else format(round(v, 3), trim = TRUE)
      } else if (is.logical(v)) {
        if (isTRUE(v)) "S\u00ed" else "No"
      } else {
        if (is.na(v)) "s/d" else as.character(v)
      }
    }, character(1))
    paste0("<tr>", paste0("<td>", .esc_html(vals), "</td>", collapse = ""), "</tr>")
  }, character(1))
  cap <- if (!is.null(caption)) paste0("<caption>", .esc_html(caption), "</caption>") else ""
  paste0("<table>", cap, "<thead><tr>", th, "</tr></thead><tbody>",
         paste(filas, collapse = ""), "</tbody></table>")
}

.png_base64 <- function(expr_fun, width = 820, height = 380) {
  tmp <- tempfile(fileext = ".png")
  on.exit(unlink(tmp), add = TRUE)
  grDevices::png(tmp, width = width, height = height, res = 110, bg = "#ffffff")
  tryCatch(expr_fun(), finally = grDevices::dev.off())
  if (!file.exists(tmp)) return("")
  raw_bytes <- readBin(tmp, what = "raw", n = file.info(tmp)$size)
  # Codificación base64 en R base puro (sin dependencias externas)
  alf <- c(LETTERS, letters, 0:9, "+", "/")
  n <- length(raw_bytes)
  if (n == 0L) return("")
  pad <- (3L - (n %% 3L)) %% 3L
  if (pad > 0L) raw_bytes <- c(raw_bytes, as.raw(rep(0L, pad)))
  ints <- as.integer(raw_bytes)
  mat <- matrix(ints, nrow = 3L)
  idx1 <- bitwShiftR(mat[1L, ], 2L) + 1L
  idx2 <- bitwOr(bitwShiftL(bitwAnd(mat[1L, ], 3L), 4L), bitwShiftR(mat[2L, ], 4L)) + 1L
  idx3 <- bitwOr(bitwShiftL(bitwAnd(mat[2L, ], 15L), 2L), bitwShiftR(mat[3L, ], 6L)) + 1L
  idx4 <- bitwAnd(mat[3L, ], 63L) + 1L
  chars <- as.character(rbind(alf[idx1], alf[idx2], alf[idx3], alf[idx4]))
  if (pad > 0L) chars[(length(chars) - pad + 1L):length(chars)] <- "="
  paste0("data:image/png;base64,", paste(chars, collapse = ""))
}

# Prepara los cálculos completos para el informe (HTML o PDF) usando tanto los
# escenarios base 1-3 como el plan personalizado del usuario.
preparar_datos_informe <- function(laps, parametros = list()) {
  resumen <- resumen_carrera(laps)
  num_or <- function(x, d) {
    if (is.null(x) || length(x) == 0 || is.na(x)) d else as.numeric(x)
  }
  capacidad_l <- num_or(parametros$capacidad_l, CFG$capacidad_l)
  combustible_inicial_l <- num_or(parametros$combustible_inicial_l, capacidad_l)
  consumo <- parametros$consumo_l_vuelta
  if (is.null(consumo) || length(consumo) == 0 || is.na(consumo)) {
    consumo <- estimar_consumo_l_vuelta(laps)
  }
  if (is.null(consumo) || length(consumo) == 0 || is.na(consumo)) {
    consumo <- CFG$consumo_l_vuelta
  }
  desvio <- estimar_desvio_consumo_l_vuelta(laps)
  if (is.na(desvio)) desvio <- 0.05 * consumo

  vueltas_totales <- num_or(parametros$vueltas_totales, max(laps$vuelta))
  verdes <- preparar_datos_neumaticos(laps)
  tiempo_base <- if (nrow(verdes) > 0) stats::median(verdes$tiempo_vuelta_s) else 90

  t_opt <- parametros$tiempo_optimo_s
  if (is.null(t_opt) || length(t_opt) == 0 || is.na(t_opt)) t_opt <- NA_real_ else t_opt <- as.numeric(t_opt)
  peso_kg <- num_or(parametros$peso_auto_piloto_kg, CFG$peso_auto_piloto_kg)
  densidad <- num_or(parametros$densidad_gasolina_kg_l, CFG$densidad_gasolina_kg_l)
  exp_peso <- num_or(parametros$exponente_peso, CFG$exponente_peso)
  deg <- num_or(parametros$degradacion_s_vuelta, 0)
  perdida_pit <- num_or(parametros$perdida_parada_s, CFG$perdida_parada_s)
  extra_pit <- num_or(parametros$tiempo_extra_parada_s, CFG$tiempo_extra_parada_s)
  reserva <- num_or(parametros$reserva_l, CFG$reserva_l)
  sc_cada <- max(1, num_or(parametros$sc_cada_n_vueltas, CFG$sc_cada_n_vueltas))
  sc_dur <- num_or(parametros$sc_duracion_media_vueltas, CFG$sc_duracion_media_vueltas)
  sc_pen <- num_or(parametros$sc_penalizacion_s_por_vuelta, CFG$sc_penalizacion_s_por_vuelta)
  sc_cons <- num_or(parametros$sc_factor_consumo, CFG$sc_factor_consumo)
  pit_sc <- num_or(parametros$perdida_parada_sc_s, CFG$perdida_parada_sc_s)
  n_sim <- as.integer(num_or(parametros$n_sim, CFG$n_sim))

  escenarios <- escenarios_paradas(
    vueltas_totales, capacidad_l, consumo,
    perdida_parada_s = perdida_pit, reserva_l = reserva,
    tiempo_extra_parada_s = extra_pit,
    combustible_inicial_l = combustible_inicial_l
  )
  escenarios$escenario <- sprintf("%d parada(s)", escenarios$n_paradas)

  args_mc <- list(
    vueltas_totales = vueltas_totales,
    capacidad_l = capacidad_l,
    combustible_inicial_l = combustible_inicial_l,
    consumo_medio_l_vuelta = consumo,
    consumo_sd_l_vuelta = desvio,
    perdida_parada_s = perdida_pit,
    sc_tasa_por_vuelta = 1 / sc_cada,
    sc_duracion_media_vueltas = sc_dur,
    sc_penalizacion_s_por_vuelta = sc_pen,
    sc_factor_consumo = sc_cons,
    perdida_parada_sc_s = pit_sc,
    reserva_l = reserva,
    tiempo_extra_parada_s = extra_pit,
    peso_auto_piloto_kg = peso_kg,
    densidad_gasolina_kg_l = densidad,
    exponente_peso = exp_peso,
    tiempo_optimo_s = t_opt,
    degradacion_s_vuelta = deg,
    tiempo_vuelta_base_s = tiempo_base,
    n_sim = n_sim,
    semilla = CFG$semilla
  )
  mc_base <- do.call(monte_carlo_escenarios, args_mc)
  mc_base$escenario <- sprintf("%d parada(s)", mc_base$n_paradas)
  comparativa <- merge(escenarios, mc_base, by = c("escenario", "n_paradas"), sort = FALSE)

  # Plan personalizado (si viene informado desde la app o CLI)
  plan_paradas_str <- parametros$plan_paradas
  plan_modo <- parametros$plan_modo_repostaje
  plan_cargas_str <- parametros$plan_repostajes_l
  plan_comp_str <- parametros$plan_compuestos
  plan_info <- NULL
  if (!is.null(plan_modo) && !is.na(plan_modo) && nzchar(plan_modo)) {
    p_laps <- if (!is.null(plan_paradas_str) && !is.na(plan_paradas_str) && nzchar(plan_paradas_str)) {
      as.integer(trimws(strsplit(as.character(plan_paradas_str), ",", fixed = TRUE)[[1]]))
    } else integer(0)
    p_cargas <- if (!is.null(plan_cargas_str) && !is.na(plan_cargas_str) && nzchar(plan_cargas_str)) {
      as.numeric(trimws(strsplit(as.character(plan_cargas_str), ",", fixed = TRUE)[[1]]))
    } else NULL
    p_comp <- if (!is.null(plan_comp_str) && !is.na(plan_comp_str) && nzchar(plan_comp_str)) {
      trimws(strsplit(as.character(plan_comp_str), ",", fixed = TRUE)[[1]])
    } else NULL
    pl <- construir_plan(
      vueltas_totales = vueltas_totales, capacidad_l = capacidad_l,
      consumo_l_vuelta = consumo, paradas = p_laps, repostajes_l = p_cargas,
      modo_repostaje = as.character(plan_modo), compuestos_nombres = p_comp,
      degradacion_s_vuelta = deg, reserva_l = reserva,
      perdida_parada_s = perdida_pit, tiempo_extra_parada_s = extra_pit,
      combustible_inicial_l = combustible_inicial_l
    )
    if (isTRUE(pl$valido)) {
      mc_custom <- do.call(simular_escenario_mc, c(args_mc, list(
        paradas = pl$paradas, repostajes_l = pl$repostajes_l,
        modo_repostaje = pl$modo_repostaje, compuestos = pl$compuestos
      )))
      mc_custom$escenario <- "Personalizado"
      res_c <- pl$detalle$resumen
      cols_e <- c("escenario", "n_paradas", "vueltas_por_stint_max",
                  "combustible_por_stint_max_l", "combustible_total_l",
                  "factible", "tiempo_perdido_paradas_s", "paradas_en_vuelta")
      fila_custom <- merge(res_c[, cols_e, drop = FALSE], mc_custom,
                           by = c("escenario", "n_paradas"), sort = FALSE)
      comparativa <- rbind(comparativa[, names(fila_custom)], fila_custom)
      plan_info <- pl
    }
  }

  ajuste <- ajustar_degradacion(
    laps, peso_auto_piloto_kg = peso_kg,
    densidad_gasolina_kg_l = densidad, exponente_peso = exp_peso
  )

  list(
    resumen = resumen,
    consumo = consumo,
    desvio = desvio,
    vueltas_totales = vueltas_totales,
    capacidad_l = capacidad_l,
    combustible_inicial_l = combustible_inicial_l,
    reserva_l = reserva,
    perdida_parada_s = perdida_pit,
    perdida_parada_sc_s = pit_sc,
    sc_cada_n_vueltas = sc_cada,
    comparativa = comparativa,
    plan = plan_info,
    ajuste = ajuste,
    stints = resumen_stints(laps),
    comparador = resumen_por_coche(laps)
  )
}

# Genera un informe HTML autocontenido (cero dependencias de Quarto o LaTeX),
# ideal para despliegues ligeros en nube y envío rápido al equipo.
generar_informe_html <- function(laps, parametros = list(), salida, duelo = NULL) {
  info <- preparar_datos_informe(laps, parametros)
  comp <- info$comparativa
  r <- info$resumen

  # Gráfico 1: combustible del plan personalizado (si existe) o el de mayor P(acabar)
  if (!is.null(info$plan)) {
    tray <- info$plan$detalle$trayectoria
    paradas_plot <- info$plan$paradas
    titulo_comb <- sprintf("Plan personalizado (%d parada(s), modo %s)",
                           length(paradas_plot), info$plan$modo_repostaje)
  } else {
    idx_mejor <- which.max(comp$prob_acabar)
    np_mejor <- comp$n_paradas[idx_mejor]
    paradas_plot <- paradas_equilibradas(info$vueltas_totales, np_mejor)
    tray <- combustible_restante_por_vuelta(
      info$vueltas_totales, info$capacidad_l, info$consumo, paradas_plot,
      combustible_inicial_l = info$combustible_inicial_l
    )
    titulo_comb <- sprintf("Escenario de menor riesgo: %d parada(s)", np_mejor)
  }

  img_comb <- .png_base64(function() {
    graphics::plot(tray$vuelta, tray$combustible_l, type = "l", lwd = 2.5,
                   col = "#e8491d", xlab = "Vuelta", ylab = "Combustible restante (l)",
                   main = titulo_comb)
    graphics::abline(h = info$reserva_l, col = "#d9534f", lty = 2)
    if (length(paradas_plot) > 0) graphics::abline(v = paradas_plot, col = "#f0ad4e", lty = 3)
  })

  img_deg <- ""
  if (!is.null(info$ajuste$modelo)) {
    base <- preparar_datos_neumaticos(laps)
    curva <- predecir_curva_degradacion(info$ajuste,
                                        seq_len(max(40, max(base$vueltas_stint))))
    img_deg <- .png_base64(function() {
      graphics::plot(base$vueltas_stint, base$tiempo_vuelta_s, pch = 16,
                     col = grDevices::adjustcolor("#2c7be5", 0.65),
                     xlab = "Vueltas del stint", ylab = "Tiempo de vuelta (s)",
                     main = "Curva de degradaci\u00f3n estimada")
      graphics::lines(curva$vueltas_stint, curva$tiempo_predicho_s,
                      col = "#e8491d", lwd = 2.5)
    })
  }

  tabla_comp_html <- .tabla_html(
    data.frame(
      Escenario = comp$escenario,
      Paradas = comp$n_paradas,
      "En vuelta" = comp$paradas_en_vuelta,
      Factible = comp$factible,
      "P(acabar)" = formatear_pct(comp$prob_acabar),
      "IC 95%" = sprintf("%s - %s", formatear_pct(comp$prob_acabar_ic_inf),
                         formatear_pct(comp$prob_acabar_ic_sup)),
      "Riesgo seco" = formatear_pct(comp$riesgo_sin_combustible),
      "Tiempo med." = formatear_tiempo(comp$tiempo_total_mediana_s),
      "P90" = formatear_tiempo(comp$tiempo_total_p90_s),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  )

  seccion_duelo <- ""
  if (!is.null(duelo)) {
    df_duelo <- data.frame(
      Indicador = c("Ritmo rival (s/vuelta)", "Prob. de quedar delante",
                    "IC 95%", "Vueltas pegado (mediana)",
                    "Tiempo perdido medio (s)", "Gap final mediano (s)"),
      Valor = c(
        sprintf("%.3f", duelo$rival_ritmo),
        formatear_pct(duelo$prob_objetivo),
        sprintf("%s - %s", formatear_pct(duelo$prob_objetivo_ic_inf),
                formatear_pct(duelo$prob_objetivo_ic_sup)),
        sprintf("%.0f", duelo$vueltas_detras_mediana),
        sprintf("%.1f", duelo$tiempo_perdido_medio_s),
        sprintf("%.1f", duelo$gap_final_mediano_s)
      ),
      stringsAsFactors = FALSE
    )
    seccion_duelo <- paste0("<h2>Duelo y adelantamiento</h2>", .tabla_html(df_duelo))
  }

  caida <- vuelta_caida_rendimiento(info$ajuste, umbral_s = 1)
  texto_deg <- if (is.null(info$ajuste$modelo)) {
    .esc_html(info$ajuste$mensaje)
  } else {
    sprintf("%s Degradaci\u00f3n estimada: <strong>%.3f s/vuelta</strong>. Ca\u00edda +1 s en vuelta %s del stint.",
            .esc_html(info$ajuste$mensaje),
            info$ajuste$coef_degradacion_s_vuelta,
            ifelse(is.na(caida), "\u2014 (no en el rango)", as.character(caida)))
  }

  html <- paste0(
    "<!DOCTYPE html><html lang='es'><head><meta charset='utf-8'>",
    "<title>Informe post-carrera \u2014 Race Strategy & Tyre Copilot</title>",
    "<style>body{font-family:system-ui,-apple-system,sans-serif;max-width:960px;margin:2rem auto;padding:0 1rem;color:#1f2937;line-height:1.5}",
    "h1{color:#e8491d;border-bottom:2px solid #e8491d;padding-bottom:.4rem}h2{margin-top:2rem;color:#111827}",
    "table{width:100%;border-collapse:collapse;margin:1rem 0;font-size:.92rem}",
    "th,td{border:1px solid #d1d5db;padding:.45rem .6rem;text-align:left}th{background:#f3f4f6}",
    ".kpi-grid{display:grid;grid-template-columns:repeat(auto-fit,minmax(180px,1fr));gap:.8rem;margin:1rem 0}",
    ".kpi{background:#f9fafb;border:1px solid #e5e7eb;border-radius:.5rem;padding:.75rem 1rem}",
    ".kpi strong{display:block;font-size:1.2rem;color:#111827}img{max-width:100%;height:auto;border:1px solid #e5e7eb;border-radius:.5rem}</style>",
    "</head><body>",
    "<h1>Informe post-carrera \u2014 Race Strategy &amp; Tyre Copilot</h1>",
    "<div class='kpi-grid'>",
    sprintf("<div class='kpi'><span>Carreras / Coches</span><strong>%d / %d</strong></div>", r$n_carreras, r$n_coches),
    sprintf("<div class='kpi'><span>Vueltas registradas</span><strong>%d</strong></div>", r$n_vueltas),
    sprintf("<div class='kpi'><span>Mejor vuelta</span><strong>%.3f s (v.%d)</strong></div>", r$mejor_vuelta_s, r$vuelta_rapida),
    sprintf("<div class='kpi'><span>Consumo usado</span><strong>%.2f l/v</strong></div>", info$consumo),
    "</div>",
    "<h2>Plan de paradas y simulaci\u00f3n de escenarios</h2>",
    tabla_comp_html,
    if (nzchar(img_comb)) paste0("<img src='", img_comb, "' alt='Combustible'/>") else "",
    "<h2>Neum\u00e1ticos y degradaci\u00f3n</h2>",
    "<p>", texto_deg, "</p>",
    if (nzchar(img_deg)) paste0("<img src='", img_deg, "' alt='Degradaci\u00f3n'/>") else "",
    if (nrow(info$stints) > 0) paste0("<h3>Resumen por stint</h3>", .tabla_html(info$stints)) else "",
    if (nrow(info$comparador) > 1) paste0("<h3>Comparador de coches</h3>", .tabla_html(info$comparador)) else "",
    seccion_duelo,
    "<p style='margin-top:2rem;color:#6b7280;font-size:.85rem'>Generado con Race Strategy &amp; Tyre Copilot.</p>",
    "</body></html>"
  )
  dir.create(dirname(salida), showWarnings = FALSE, recursive = TRUE)
  writeLines(html, salida, useBytes = TRUE)
  salida
}

# Renderiza el .qmd a PDF. Los argumentos con espacios van entrecomillados y se
# filtran valores NULL/NA/vacíos para no dejar flags `-P` huérfanos en Quarto.
render_informe_pdf <- function(qmd = "reports/informe-post-carrera.qmd",
                               parametros = list(), salida = NULL, raiz = NULL) {
  if (Sys.which("quarto") == "") {
    stop("Quarto no est\u00e1 en el PATH: inst\u00e1lalo desde https://quarto.org para generar el PDF.")
  }
  if (!file.exists(qmd)) stop(sprintf("No existe el informe: %s", qmd))

  if (!is.null(salida)) {
    dir_render <- dirname(salida)
    dir.create(dir_render, showWarnings = FALSE, recursive = TRUE)
    qmd_render <- file.path(dir_render, basename(qmd))
    if (!file.exists(qmd_render) ||
        normalizePath(qmd) != normalizePath(qmd_render, mustWork = FALSE)) {
      file.copy(qmd, qmd_render, overwrite = TRUE)
    }
    if (!is.null(raiz)) parametros$raiz_repo <- normalizePath(raiz, winslash = "/")
    wd_previo <- getwd()
    on.exit(setwd(wd_previo), add = TRUE)
    setwd(dir_render)
    args <- c("render", shQuote(basename(qmd_render)), "--to", "pdf",
              "-o", shQuote(basename(salida)))
  } else {
    args <- c("render", shQuote(qmd), "--to", "pdf")
  }
  for (nm in names(parametros)) {
    val <- parametros[[nm]]
    if (is.null(val) || length(val) != 1L || is.na(val)) next
    args <- c(args, "-P", shQuote(sprintf("%s=%s", nm, as.character(val))))
  }

  estado <- system2("quarto", args, stdout = TRUE, stderr = TRUE)
  codigo <- attr(estado, "status")
  if (!is.null(codigo) && codigo != 0) {
    stop(sprintf("Quarto fall\u00f3 (c\u00f3digo %s).\n%s", codigo, paste(estado, collapse = "\n")))
  }
  if (!is.null(salida)) {
    if (!file.exists(salida)) stop("Quarto termin\u00f3 pero no se gener\u00f3 el PDF esperado.")
    return(salida)
  }
  sub("\\.qmd$", ".pdf", qmd)
}

# Lanza el render en segundo plano (callr) para no bloquear la sesión Shiny.
# Si `duelo_args` viene informado, evalúa el duelo dentro del subproceso.
iniciar_informe_pdf <- function(raiz, qmd, parametros, salida, duelo_args = NULL) {
  resolver_duelo <- function() {
    if (is.null(duelo_args)) return(parametros)
    res_d <- tryCatch({
      args <- duelo_args
      args$n_sim <- 300
      args$semilla <- CFG$semilla
      do.call(simular_duelo, args)
    }, error = function(e) NULL)
    if (!is.null(res_d)) {
      parametros$duelo_rival_ritmo <- duelo_args$rival$ritmo_s
      parametros$duelo_prob_delante <- res_d$prob_objetivo
      parametros$duelo_prob_ic_inf <- res_d$prob_objetivo_ic_inf
      parametros$duelo_prob_ic_sup <- res_d$prob_objetivo_ic_sup
      parametros$duelo_vueltas_detras <- res_d$vueltas_detras_mediana
      parametros$duelo_tiempo_perdido <- res_d$tiempo_perdido_medio_s
      parametros$duelo_gap_final <- res_d$gap_final_mediano_s
    }
    parametros
  }

  if (!requireNamespace("callr", quietly = TRUE)) {
    p_final <- resolver_duelo()
    render_informe_pdf(qmd, parametros = p_final, salida = salida, raiz = raiz)
    return(NULL)
  }
  callr::r_bg(
    function(raiz, qmd, parametros, salida, duelo_args) {
      source(file.path(raiz, "R", "cargar_nucleo.R"), encoding = "UTF-8")
      cargar_nucleo(raiz)
      if (!is.null(duelo_args)) {
        res_d <- tryCatch({
          args <- duelo_args
          args$n_sim <- 300
          args$semilla <- CFG$semilla
          do.call(simular_duelo, args)
        }, error = function(e) NULL)
        if (!is.null(res_d)) {
          parametros$duelo_rival_ritmo <- duelo_args$rival$ritmo_s
          parametros$duelo_prob_delante <- res_d$prob_objetivo
          parametros$duelo_prob_ic_inf <- res_d$prob_objetivo_ic_inf
          parametros$duelo_prob_ic_sup <- res_d$prob_objetivo_ic_sup
          parametros$duelo_vueltas_detras <- res_d$vueltas_detras_mediana
          parametros$duelo_tiempo_perdido <- res_d$tiempo_perdido_medio_s
          parametros$duelo_gap_final <- res_d$gap_final_mediano_s
        }
      }
      render_informe_pdf(qmd, parametros = parametros, salida = salida, raiz = raiz)
    },
    args = list(raiz = raiz, qmd = qmd, parametros = parametros,
                salida = salida, duelo_args = duelo_args),
    supervise = TRUE
  )
}
