# Módulo de la vista Estrategia: simulación de escenarios, KPIs, gráficos,
# sugerencia automática y comparativa del plan personalizado.

mod_estrategia_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::nav_panel(
    title = "Estrategia",
    icon = fontawesome::fa("calculator"),
    shiny::tags$div(
      class = "hero",
      shiny::tags$h2("Estrategia de carrera en 30 segundos"),
      shiny::tags$p("Edita tus paradas en el panel izquierdo, en «Tu plan de paradas». ",
                    "El plan de combustible se actualiza solo; la simulación de escenarios se recalcula ",
                    "con el botón cuando cambies parámetros. Pasa el cursor sobre los ",
                    "gráficos para comparar escenarios vuelta a vuelta.")
    ),
    bslib::layout_columns(
      col_widths = c(4, 8),
      shiny::actionButton(ns("recalcular_mc"), label = "Recalcular simulación",
                          icon = fontawesome::fa("rotate-right"),
                          class = "btn-primary w-100"),
      shiny::uiOutput(ns("estado_mc")),
      fill = FALSE
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      shiny::uiOutput(ns("kpi_mejor_plan")),
      shiny::uiOutput(ns("kpi_prob_acabar")),
      shiny::uiOutput(ns("kpi_riesgo")),
      shiny::uiOutput(ns("kpi_tiempo")),
      fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("gas-pump"),
                         " Gasolina restante vuelta a vuelta — comparación de planes"),
      plotly::plotlyOutput(ns("grafico_combustible"), height = "380px"),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("stopwatch"),
                         " Tiempo total de carrera por estrategia (sin Safety Car)"),
      plotly::plotlyOutput(ns("grafico_tiempo_total"), height = "320px"),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("lightbulb"),
                         " Estrategia recomendada según tus datos"),
      shiny::uiOutput(ns("texto_recomendacion")),
      shiny::tags$div(class = "table-responsive", shiny::tableOutput(ns("tabla_recomendaciones"))),
      shiny::actionButton(ns("aplicar_recomendacion"),
                          label = "Aplicar la mejor estrategia a mi plan",
                          icon = fontawesome::fa("check"),
                          class = "btn-primary"),
      shiny::helpText("Prueba distintas combinaciones de paradas, momentos de entrada, ",
                      "carga de gasolina y neumáticos, y te propone la más rápida. ",
                      "Siempre puedes modificarla después en el panel izquierdo.")
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("table"),
                         " Comparativa de estrategias (tu plan aparece como «Personalizado»)"),
      shiny::tags$div(class = "table-responsive", shiny::tableOutput(ns("tabla_estrategia"))),
      shiny::tags$div(
        class = "d-flex gap-2 mt-2 flex-wrap",
        shiny::downloadButton(ns("descargar_comparativa"), "Exportar comparativa (CSV)",
                              class = "btn-outline-light btn-sm"),
        shiny::uiOutput(ns("exportar_plan_ui"))
      )
    )
  )
}

mod_estrategia_server <- function(id, parametros, plan, aplicar) {
  shiny::moduleServer(id, function(input, output, session) {

    escenarios <- shiny::reactive({
      p <- parametros()
      escenarios_paradas(p$vueltas_totales, p$capacidad_l, p$consumo,
                         perdida_parada_s = p$perdida_parada_s,
                         reserva_l = p$reserva_l,
                         tiempo_extra_parada_s = p$extra_parada_s,
                         combustible_inicial_l = p$combustible_inicial_l)
    })

    parametros_mc <- shiny::reactive({
      p <- parametros()
      m <- p$modelo
      sc <- p$sc
      list(
        vueltas_totales = p$vueltas_totales,
        capacidad_l = p$capacidad_l,
        combustible_inicial_l = p$combustible_inicial_l,
        consumo_medio_l_vuelta = p$consumo,
        consumo_sd_l_vuelta = p$desvio_consumo,
        perdida_parada_s = p$perdida_parada_s,
        sc_tasa_por_vuelta = sc$tasa,
        sc_duracion_media_vueltas = sc$duracion_media,
        sc_penalizacion_s_por_vuelta = sc$penalizacion,
        sc_factor_consumo = sc$factor_consumo,
        perdida_parada_sc_s = sc$perdida_parada_s,
        reserva_l = p$reserva_l,
        tiempo_extra_parada_s = p$extra_parada_s,
        peso_auto_piloto_kg = m$peso_auto_piloto_kg,
        densidad_gasolina_kg_l = m$densidad_gasolina_kg_l,
        exponente_peso = m$exponente_peso,
        tiempo_optimo_s = m$tiempo_optimo_s,
        degradacion_s_vuelta = m$degradacion_s_vuelta,
        tiempo_vuelta_base_s = p$tiempo_base,
        n_sim = p$n_sim,
        semilla = CFG$semilla
      )
    })

    clave_mc <- shiny::reactive({
      p <- parametros()
      simples <- p[vapply(p, function(x) {
        is.numeric(x) || is.character(x) || is.logical(x)
      }, logical(1))]
      anidados <- unlist(list(p$modelo, p$compuestos, p$sc), use.names = TRUE)
      paste(c(names(simples), unlist(simples, use.names = TRUE),
              anidados, plan()$clave), collapse = "|")
    })

    cache <- shiny::reactiveVal(NULL)
    cache_clicks <- shiny::reactiveVal(NULL)
    ultima_clave <- shiny::reactiveVal(NULL)

    montecarlo <- shiny::reactive({
      clicks <- num_input(input$recalcular_mc, 0L)
      if (is.null(cache()) || !identical(cache_clicks(), clicks)) {
        args <- parametros_mc()
        base <- do.call(monte_carlo_escenarios, args)
        pl <- plan()
        personalizado <- if (isTRUE(pl$valido)) {
          do.call(simular_escenario_mc, c(args, list(
            paradas = pl$paradas, repostajes_l = pl$repostajes_l,
            modo_repostaje = pl$modo_repostaje, compuestos = pl$compuestos
          )))
        } else {
          data.frame(
            n_paradas = length(pl$paradas), prob_acabar = NA_real_,
            prob_acabar_ic_inf = NA_real_, prob_acabar_ic_sup = NA_real_,
            riesgo_sin_combustible = NA_real_, sc_eventos_esperados = NA_real_,
            sc_vueltas_esperadas = NA_real_, tiempo_total_mediana_s = NA_real_,
            tiempo_total_p10_s = NA_real_, tiempo_total_p90_s = NA_real_,
            n_sim = NA_integer_, stringsAsFactors = FALSE
          )
        }
        cache(list(base = base, personalizado = personalizado,
                   clave = clave_mc()))
        cache_clicks(clicks)
        ultima_clave(clave_mc())
      }
      cache()
    })

    mc_desactualizado <- shiny::reactive({
      is.null(ultima_clave()) || !identical(ultima_clave(), clave_mc())
    })

    output$estado_mc <- shiny::renderUI({
      if (mc_desactualizado()) {
        shiny::tags$div(class = "alert alert-warning py-2 mb-0",
                        fontawesome::fa("triangle-exclamation"),
                        " Parámetros cambiados: la simulación mostrada es la anterior. ",
                        "Pulsa «Recalcular simulación».")
      } else {
        shiny::tags$div(class = "alert alert-success py-2 mb-0",
                        fontawesome::fa("circle-check"),
                        sprintf(" Simulación actualizada (%s sim./escenario).",
                                parametros()$n_sim))
      }
    })

    comparativa <- shiny::reactive({
      esc <- escenarios()
      esc$escenario <- sprintf("%d parada(s)", esc$n_paradas)
      pl <- plan()
      esc_custom <- if (isTRUE(pl$valido)) {
        pl$detalle$resumen
      } else {
        data.frame(
          n_paradas = length(pl$paradas), vueltas_por_stint_max = NA_real_,
          combustible_por_stint_max_l = NA_real_, combustible_total_l = NA_real_,
          factible = FALSE, combustible_minimo_l = NA_real_,
          tiempo_perdido_paradas_s = NA_real_,
          paradas_en_vuelta = paste(pl$paradas, collapse = ", "),
          escenario = "Personalizado", stringsAsFactors = FALSE
        )
      }
      cols <- c("n_paradas", "vueltas_por_stint_max", "combustible_por_stint_max_l",
                "combustible_total_l", "factible", "tiempo_perdido_paradas_s",
                "paradas_en_vuelta", "escenario")
      esc_all <- rbind(esc[, cols], esc_custom[, cols])

      mc <- montecarlo()
      mc_base <- mc$base
      mc_base$escenario <- sprintf("%d parada(s)", mc_base$n_paradas)
      mc_custom <- mc$personalizado
      mc_custom$escenario <- "Personalizado"
      mc_all <- rbind(mc_base, mc_custom)
      # Unir solo por `escenario` (y no por `n_paradas`) evita que la fila
      # "Personalizado" desaparezca al cambiar de número de paradas antes de recalcular.
      mc_all$n_paradas <- NULL
      out <- merge(esc_all, mc_all, by = "escenario", all.x = TRUE, sort = FALSE)
      # Si la clave cambió, los KPIs de MC corresponden al cálculo previo;
      # los dejamos visibles (el banner avisa) pero si cambió el n.º de paradas
      # de Personalizado limpiamos las métricas cacheadas inconsistentes.
      if (mc_desactualizado() && !identical(mc$personalizado$n_paradas, esc_custom$n_paradas)) {
        idx <- which(out$escenario == "Personalizado")
        cols_mc <- setdiff(names(mc_all), "escenario")
        out[idx, cols_mc] <- NA
      }
      out
    })

    mejor_escenario <- shiny::reactive({
      comp <- comparativa()
      candidatas <- comp[comp$factible & !is.na(comp$prob_acabar), , drop = FALSE]
      if (nrow(candidatas) == 0) candidatas <- comp[comp$factible, , drop = FALSE]
      if (nrow(candidatas) == 0) candidatas <- comp
      candidatas[order(-candidatas$prob_acabar, candidatas$tiempo_total_mediana_s), , drop = FALSE][1, ]
    })

    output$kpi_mejor_plan <- shiny::renderUI({
      m <- mejor_escenario()
      bslib::value_box(
        title = "Mejor plan",
        value = as.character(m$n_paradas),
        showcase = fontawesome::fa("flag-checkered"),
        theme = "primary",
        shiny::p(sprintf("parada(s) · en vuelta %s", m$paradas_en_vuelta))
      )
    })

    output$kpi_prob_acabar <- shiny::renderUI({
      m <- mejor_escenario()
      bslib::value_box(
        title = "Probabilidad de acabar",
        value = formatear_pct(m$prob_acabar),
        showcase = fontawesome::fa("shield"),
        theme = "success",
        shiny::p(sprintf("IC 95%%: %s–%s (simulación)",
                         formatear_pct(m$prob_acabar_ic_inf),
                         formatear_pct(m$prob_acabar_ic_sup)))
      )
    })

    output$kpi_riesgo <- shiny::renderUI({
      m <- mejor_escenario()
      bslib::value_box(
        title = "Riesgo sin combustible",
        value = formatear_pct(m$riesgo_sin_combustible),
        showcase = fontawesome::fa("gas-pump"),
        theme = if (isTRUE(!is.na(m$riesgo_sin_combustible) && m$riesgo_sin_combustible > 0.10)) "danger" else "warning",
        shiny::p(sprintf("Tanque: %g l · Consumo: %.2f l/vuelta",
                         parametros()$capacidad_l, parametros()$consumo))
      )
    })

    output$kpi_tiempo <- shiny::renderUI({
      m <- mejor_escenario()
      bslib::value_box(
        title = "Tiempo total estimado",
        value = formatear_tiempo(m$tiempo_total_mediana_s),
        showcase = fontawesome::fa("stopwatch"),
        theme = "info",
        shiny::p(sprintf("P90: %s (con SC desfavorable)", formatear_tiempo(m$tiempo_total_p90_s)))
      )
    })

    output$tabla_estrategia <- shiny::renderTable({
      comp <- comparativa()
      data.frame(
        Escenario = comp$escenario,
        Paradas = comp$n_paradas,
        "Paradas en vuelta" = comp$paradas_en_vuelta,
        "¿Factible?" = ifelse(comp$factible, "Sí", "No"),
        "Prob. acabar" = formatear_pct(comp$prob_acabar),
        "IC 95%" = sprintf("%s–%s", formatear_pct(comp$prob_acabar_ic_inf),
                           formatear_pct(comp$prob_acabar_ic_sup)),
        "Riesgo sin combustible" = formatear_pct(comp$riesgo_sin_combustible),
        "SC esperados" = round(comp$sc_eventos_esperados, 2),
        "Tiempo med. (m:ss)" = formatear_tiempo(comp$tiempo_total_mediana_s),
        "P90 (m:ss)" = formatear_tiempo(comp$tiempo_total_p90_s),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE)

    output$descargar_comparativa <- shiny::downloadHandler(
      filename = function() "comparativa-estrategias.csv",
      content = function(ruta_salida) {
        utils::write.csv(comparativa(), ruta_salida, row.names = FALSE, fileEncoding = "UTF-8")
      }
    )

    output$exportar_plan_ui <- shiny::renderUI({
      if (!isTRUE(plan()$valido)) return(NULL)
      shiny::downloadButton(session$ns("descargar_plan"), "Exportar plan (CSV)",
                            class = "btn-outline-light btn-sm")
    })

    output$descargar_plan <- shiny::downloadHandler(
      filename = function() "plan-paradas.csv",
      content = function(ruta_salida) {
        pl <- plan()
        if (!isTRUE(pl$valido)) stop("El plan no es válido.")
        utils::write.csv(pl$detalle$trayectoria, ruta_salida,
                         row.names = FALSE, fileEncoding = "UTF-8")
      }
    )

    output$grafico_combustible <- plotly::renderPlotly({
      p <- parametros()
      marcos <- lapply(CFG$escenarios_base, function(np) {
        paradas <- paradas_equilibradas(p$vueltas_totales, np)
        tray <- combustible_restante_por_vuelta(
          p$vueltas_totales, p$capacidad_l, p$consumo, paradas,
          combustible_inicial_l = p$combustible_inicial_l
        )
        tray$escenario <- sprintf("%d parada(s)", np)
        tray
      })
      pl <- plan()
      paradas_custom <- integer(0)
      if (isTRUE(pl$valido)) {
        tray_custom <- pl$detalle$trayectoria
        tray_custom$escenario <- "Personalizado"
        marcos[[length(marcos) + 1]] <- tray_custom
        paradas_custom <- pl$paradas
      }
      datos_plot <- do.call(rbind, marcos)
      paleta <- c("1 parada(s)" = "#ff6b35", "2 parada(s)" = "#4da3ff",
                  "3 parada(s)" = "#2ecc71", "Personalizado" = "#ffffff")
      formas <- lapply(paradas_custom, function(x) {
        list(type = "line", x0 = x, x1 = x, y0 = 0, y1 = p$capacidad_l,
             line = list(color = "rgba(255,255,255,.45)", dash = "dot", width = 1.5))
      })
      formas <- c(formas, list(list(type = "line", x0 = 0, x1 = p$vueltas_totales,
                                    y0 = p$reserva_l, y1 = p$reserva_l,
                                    line = list(color = "#ff4757", dash = "dash", width = 2))))
      plotly::plot_ly(datos_plot, x = ~vuelta, y = ~combustible_l, color = ~escenario,
                      colors = paleta[unique(datos_plot$escenario)],
                      type = "scatter", mode = "lines", line = list(width = 3),
                      hovertemplate = "Vuelta %{x}<br>%{y:.1f} l<extra>%{fullData.name}</extra>") |>
        aplicar_tema_plotly(
          title = list(text = "Combustible restante por vuelta"),
          xaxis = list(title = "Vuelta", gridcolor = "rgba(255,255,255,.08)"),
          yaxis = list(title = "Combustible (l)", gridcolor = "rgba(255,255,255,.08)",
                       rangemode = "tozero"),
          hovermode = "x unified",
          shapes = formas
        )
    })

    output$grafico_tiempo_total <- plotly::renderPlotly({
      p <- parametros()
      mp <- p$modelo
      esc_ref <- escenarios()
      planes <- lapply(CFG$escenarios_base, function(np) {
        if (!isTRUE(esc_ref$factible[esc_ref$n_paradas == np])) return(NULL)
        list(escenario = sprintf("%d parada(s)", np),
             paradas = paradas_equilibradas(p$vueltas_totales, np),
             modo = "lleno", cargas = NULL)
      })
      planes <- Filter(Negate(is.null), planes)
      pl <- plan()
      if (isTRUE(pl$valido) && isTRUE(pl$detalle$resumen$factible)) {
        planes[[length(planes) + 1]] <- list(
          escenario = "Personalizado", paradas = pl$paradas,
          modo = pl$modo_repostaje, cargas = pl$repostajes_l,
          compuestos = pl$compuestos
        )
      }
      filas <- lapply(planes, function(pp) {
        tt <- tiempo_total_plan(
          p$vueltas_totales, p$capacidad_l, p$consumo,
          paradas = pp$paradas, repostajes_l = pp$cargas, modo_repostaje = pp$modo,
          compuestos = pp$compuestos,
          reserva_l = p$reserva_l, perdida_parada_s = p$perdida_parada_s,
          tiempo_extra_parada_s = p$extra_parada_s,
          tiempo_optimo_s = mp$tiempo_optimo_s, tiempo_base_s = p$tiempo_base,
          peso_auto_piloto_kg = mp$peso_auto_piloto_kg,
          densidad_gasolina_kg_l = mp$densidad_gasolina_kg_l,
          exponente_peso = mp$exponente_peso,
          degradacion_s_vuelta = mp$degradacion_s_vuelta,
          combustible_inicial_l = p$combustible_inicial_l
        )
        data.frame(escenario = pp$escenario, tiempo_vueltas_s = tt$tiempo_vueltas_s,
                   tiempo_paradas_s = tt$tiempo_paradas_s, total_s = tt$total_s,
                   stringsAsFactors = FALSE)
      })
      df <- do.call(rbind, filas)
      if (is.null(df) || nrow(df) == 0) {
        return(aplicar_tema_plotly(
          plotly::plot_ly(),
          title = list(text = "Sin planes factibles con estos parámetros"),
          xaxis = list(visible = FALSE), yaxis = list(visible = FALSE)
        ))
      }
      plotly::plot_ly(df, x = ~escenario, y = ~tiempo_vueltas_s, type = "bar",
                      name = "Vueltas (peso + neumáticos)",
                      marker = list(color = "#4da3ff"),
                      customdata = ~total_s,
                      hovertemplate = "%{x}<br>Total: %{customdata:.0f} s<extra>Vueltas</extra>") |>
        plotly::add_bars(x = ~escenario, y = ~tiempo_paradas_s, name = "Paradas",
                         marker = list(color = "#ff6b35"),
                         customdata = ~total_s,
                         hovertemplate = "%{x}<br>Total: %{customdata:.0f} s<extra>Paradas</extra>",
                         inherit = FALSE) |>
        aplicar_tema_plotly(
          barmode = "stack",
          title = list(text = "Tiempo total estimado por estrategia (sin SC)"),
          xaxis = list(title = NULL, categoryorder = "array",
                       categoryarray = df$escenario),
          yaxis = list(title = "Tiempo total (s)"),
          annotations = lapply(seq_len(nrow(df)), function(i) {
            list(x = df$escenario[i], y = df$total_s[i],
                 text = formatear_tiempo(df$total_s[i]),
                 showarrow = FALSE, yanchor = "bottom",
                 font = list(color = "#ffffff", size = 13))
          })
        )
    })

    recomendacion_cruda <- shiny::reactive({
      p <- parametros()
      shiny::req(length(p$compuestos_disponibles) > 0)
      mp <- p$modelo
      pc <- p$compuestos
      buscar_estrategia_optima(
        vueltas_totales = p$vueltas_totales, capacidad_l = p$capacidad_l,
        consumo_l_vuelta = p$consumo, reserva_l = p$reserva_l,
        perdida_parada_s = p$perdida_parada_s,
        tiempo_extra_parada_s = p$extra_parada_s,
        tiempo_optimo_s = mp$tiempo_optimo_s, tiempo_base_s = p$tiempo_base,
        peso_auto_piloto_kg = mp$peso_auto_piloto_kg,
        densidad_gasolina_kg_l = mp$densidad_gasolina_kg_l,
        exponente_peso = mp$exponente_peso,
        degradacion_base_s_vuelta = mp$degradacion_s_vuelta,
        compuestos_disponibles = p$compuestos_disponibles,
        delta_blando_medio_s = pc$delta_blando_medio_s,
        delta_blando_duro_s = pc$delta_blando_duro_s,
        factor_degradacion_blando = pc$factor_degradacion_blando,
        factor_degradacion_duro = pc$factor_degradacion_duro,
        cliff_blando_vueltas = pc$cliff_blando_vueltas,
        cliff_medio_vueltas = pc$cliff_medio_vueltas,
        cliff_duro_vueltas = pc$cliff_duro_vueltas,
        combustible_inicial_l = p$combustible_inicial_l,
        max_paradas = CFG$max_paradas_busqueda, top_n = 3
      )
    })
    recomendacion <- shiny::debounce(recomendacion_cruda, 750)

    output$texto_recomendacion <- shiny::renderUI({
      rec <- recomendacion()
      if (nrow(rec) == 0) {
        return(shiny::tags$p(class = "alert alert-warning py-2 mb-0",
                             "Ninguna combinación es viable con estos datos y compuestos."))
      }
      r <- rec[1, ]
      shiny::tags$p(class = "mb-1",
                    sprintf("La más rápida predicha: %d parada(s) en vuelta %s, repostaje %s, compuestos %s → %s.",
                            r$n_paradas,
                            ifelse(r$paradas_en_vuelta == "", "—", r$paradas_en_vuelta),
                            ifelse(r$modo_repostaje == "justo", "justo por stint", "tanque lleno"),
                            r$compuestos, formatear_tiempo(r$total_s)),
                    " Revísala abajo y úsala en tu plan si te convence: la tuya puede ser mejor.")
    })

    output$tabla_recomendaciones <- shiny::renderTable({
      rec <- recomendacion()
      if (nrow(rec) == 0) {
        return(data.frame(Idea = "Sin opciones viables con estos compuestos",
                          check.names = FALSE))
      }
      data.frame(
        "#" = seq_len(nrow(rec)),
        Paradas = rec$n_paradas,
        "En vuelta" = ifelse(rec$paradas_en_vuelta == "", "—", rec$paradas_en_vuelta),
        Repostaje = ifelse(rec$modo_repostaje == "justo", "Justo", "Lleno"),
        Compuestos = rec$compuestos,
        "Total (m:ss)" = formatear_tiempo(rec$total_s),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE)

    shiny::observeEvent(input$aplicar_recomendacion, {
      rec <- recomendacion()
      shiny::req(nrow(rec) > 0)
      r <- rec[1, ]
      aplicar(list(
        n_paradas = r$n_paradas,
        paradas = if (r$n_paradas > 0) {
          as.integer(strsplit(r$paradas_en_vuelta, ",", fixed = TRUE)[[1]])
        } else {
          integer(0)
        },
        modo_repostaje = r$modo_repostaje,
        compuestos = trimws(strsplit(r$compuestos, "→", fixed = TRUE)[[1]])
      ))
      shiny::showNotification(
        "Recomendación aplicada a tu plan. Revisa las vueltas y recalcula la simulación.",
        type = "message", duration = 8)
    })
  })
}
