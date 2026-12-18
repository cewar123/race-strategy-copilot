# Módulo «Carrera»: duelo con el coche de delante, aire sucio, ventana de
# boxes y solver de ritmo necesario para ganar posiciones.

mod_carrera_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::nav_panel(
    title = "Carrera",
    icon = fontawesome::fa("flag-checkered"),
    shiny::tags$div(
      class = "hero",
      shiny::tags$h2("¿Puedes adelantar?"),
      shiny::tags$p("Ser más rápido en el papel no basta: aquí se modela el duelo ",
                    "con el coche de delante, el coste del aire sucio y la ventana ",
                    "de boxes. Ajusta el rival y mira cuánto ritmo te falta.")
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("sliders"), " Rival y pista"),
      bslib::layout_columns(
        col_widths = c(3, 3, 3, 3),
        shiny::numericInput(ns("gap_inicial_s"), "Gap inicial al rival (s)",
                            1, min = 0, step = 0.1),
        shiny::numericInput(ns("ritmo_rival_s"), "Ritmo rival (s/vuelta)",
                            NA_real_, min = 10, step = 0.1),
        shiny::numericInput(ns("desvio_rival_s"), "Desvío del rival (s)",
                            CFG$rival_desvio_s, min = 0, step = 0.05),
        shiny::sliderInput(ns("n_paradas_rival"), "Paradas del rival",
                           0, 4, CFG$rival_paradas, step = 1),
        fill = FALSE
      ),
      bslib::layout_columns(
        col_widths = c(4, 4, 4),
        shiny::sliderInput(ns("delta_umbral_s"), "Delta para 50% de pase (s/vuelta)",
                           0, 1.5, CFG$delta_umbral_adelantamiento_s, step = 0.05),
        shiny::sliderInput(ns("coste_aire_sucio_s"), "Coste de aire sucio (s/vuelta)",
                           0, 0.8, CFG$coste_aire_sucio_s, step = 0.05),
        shiny::sliderInput(ns("dificultad_pista"), "Dificultad de pista",
                           0.2, 1, CFG$dificultad_pista, step = 0.05),
        fill = FALSE
      ),
      shiny::actionButton(ns("rival_tipico"), "Rival típico según mis datos",
                          icon = fontawesome::fa("wand-magic-sparkles"),
                          class = "btn-outline-secondary btn-sm"),
      shiny::helpText("Supuestos editables: sin datos de velocidad por curva no se ",
                      "pueden calibrar. Dificultad 0.3 ≈ callejero, 1 ≈ pista rápida. ",
                      "El Safety Car usa la frecuencia y la pérdida de parada del panel izquierdo.")
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      shiny::uiOutput(ns("kpi_objetivo")),
      shiny::uiOutput(ns("kpi_vueltas")),
      shiny::uiOutput(ns("kpi_tiempo")),
      shiny::uiOutput(ns("kpi_gap")),
      fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("chart-area"),
                         " Gap al coche de delante (mediana y banda P10-P90)"),
      plotly::plotlyOutput(ns("grafico_gap"), height = "340px"),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header(fontawesome::fa("chart-line"),
                           " Sensibilidad: P(adelantar) vs delta de ritmo"),
        plotly::plotlyOutput(ns("grafico_sensibilidad"), height = "300px"),
        full_screen = TRUE, fill = FALSE
      ),
      bslib::card(
        bslib::card_header(fontawesome::fa("calculator"),
                           " ¿Cuánto ritmo necesito?"),
        bslib::layout_columns(
          col_widths = c(4, 4, 4),
          shiny::numericInput(ns("posicion_inicial"), "Posición actual",
                              8, min = 1, max = 30, step = 1),
          shiny::numericInput(ns("posicion_objetivo"), "Posición objetivo",
                              5, min = 1, max = 30, step = 1),
          shiny::numericInput(ns("confianza_pct"), "Confianza (%)",
                              80, min = 10, max = 99, step = 5),
          fill = FALSE
        ),
        shiny::actionButton(ns("calcular_delta"), "Calcular delta necesario",
                            icon = fontawesome::fa("magnifying-glass-chart"),
                            class = "btn-primary"),
        shiny::uiOutput(ns("texto_delta"))
      ),
      fill = FALSE
    ),
    shiny::helpText("El solver encadena un duelo por posición que hay que ganar y ",
                    "busca por bisección el ritmo extra que alcanza tu objetivo. ",
                    "Aproximación: no modela interacciones entre rivales ni SC.")
  )
}

mod_carrera_server <- function(id, parametros, plan) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    rival_ritmo <- shiny::reactive({
      v <- input$ritmo_rival_s
      if (is.null(v) || is.na(v)) parametros()$tiempo_base + 0.3 else v
    })

    # Rellena el ritmo rival con el ritmo de nuestros datos la primera vez.
    shiny::observeEvent(parametros()$tiempo_base, {
      if (is.null(input$ritmo_rival_s) || is.na(input$ritmo_rival_s)) {
        shiny::updateNumericInput(session, "ritmo_rival_s",
                                  value = round(parametros()$tiempo_base + 0.3, 2))
      }
    }, ignoreNULL = TRUE)

    shiny::observeEvent(input$rival_tipico, {
      p <- parametros()
      shiny::updateNumericInput(session, "gap_inicial_s", value = 1)
      shiny::updateNumericInput(session, "ritmo_rival_s",
                                value = round(p$tiempo_base + 0.3, 2))
      shiny::updateNumericInput(session, "desvio_rival_s", value = CFG$rival_desvio_s)
      shiny::updateSliderInput(session, "n_paradas_rival", value = CFG$rival_paradas)
    })

    parametros_duelo <- shiny::reactive({
      p <- parametros()
      m <- p$modelo
      pl <- plan()
      list(
        vueltas_totales = p$vueltas_totales,
        capacidad_l = p$capacidad_l,
        consumo_medio_l_vuelta = p$consumo,
        consumo_sd_l_vuelta = p$desvio_consumo,
        paradas = pl$paradas,
        repostajes_l = pl$repostajes_l,
        modo_repostaje = pl$modo_repostaje,
        reserva_l = p$reserva_l,
        perdida_parada_s = p$perdida_parada_s,
        tiempo_extra_parada_s = p$extra_parada_s,
        peso_auto_piloto_kg = m$peso_auto_piloto_kg,
        densidad_gasolina_kg_l = m$densidad_gasolina_kg_l,
        exponente_peso = m$exponente_peso,
        tiempo_optimo_s = m$tiempo_optimo_s,
        degradacion_s_vuelta = m$degradacion_s_vuelta,
        compuestos = pl$compuestos,
        tiempo_vuelta_base_s = p$tiempo_base,
        rival = list(
          gap_inicial_s = num_input(input$gap_inicial_s, 1),
          ritmo_s = rival_ritmo(),
          desvio_s = num_input(input$desvio_rival_s, CFG$rival_desvio_s),
          n_paradas = num_input(input$n_paradas_rival, CFG$rival_paradas)
        ),
        delta_umbral_s = num_input(input$delta_umbral_s, CFG$delta_umbral_adelantamiento_s),
        escala_s = CFG$escala_adelantamiento_s,
        coste_aire_sucio_s = num_input(input$coste_aire_sucio_s, CFG$coste_aire_sucio_s),
        dificultad_pista = num_input(input$dificultad_pista, CFG$dificultad_pista),
        umbral_pegado_s = CFG$umbral_pegado_s,
        # El SC reutiliza la configuración del panel izquierdo.
        sc_tasa_por_vuelta = p$sc$tasa,
        sc_duracion_media_vueltas = p$sc$duracion_media,
        sc_factor_consumo = p$sc$factor_consumo,
        perdida_parada_sc_s = p$sc$perdida_parada_s,
        n_sim = CFG$n_sim_duelo,
        semilla = CFG$semilla
      )
    })

    duelo <- shiny::reactive({
      shiny::req(isTRUE(plan()$valido))
      do.call(simular_duelo, c(parametros_duelo(), list(devolver_muestras = TRUE)))
    })

    output$kpi_objetivo <- shiny::renderUI({
      d <- duelo()$resumen
      bslib::value_box(
        title = "Prob. de quedar delante",
        value = sprintf("%.0f%%", 100 * d$prob_objetivo),
        showcase = fontawesome::fa("flag-checkered"),
        theme = if (isTRUE(d$prob_objetivo >= 0.5)) "success" else "danger",
        shiny::p(sprintf("IC 95%%: %.0f–%.0f %%",
                         100 * d$prob_objetivo_ic_inf, 100 * d$prob_objetivo_ic_sup))
      )
    })

    output$kpi_vueltas <- shiny::renderUI({
      d <- duelo()$resumen
      bslib::value_box(
        title = "Vueltas pegado",
        value = sprintf("%.0f", d$vueltas_detras_mediana),
        showcase = fontawesome::fa("hourglass-half"),
        theme = "warning",
        shiny::p("mediana de vueltas a menos de 0.5 s")
      )
    })

    output$kpi_tiempo <- shiny::renderUI({
      d <- duelo()$resumen
      bslib::value_box(
        title = "Tiempo perdido",
        value = sprintf("%.1f s", d$tiempo_perdido_medio_s),
        showcase = fontawesome::fa("stopwatch"),
        theme = "info",
        shiny::p("medio en aire sucio")
      )
    })

    output$kpi_gap <- shiny::renderUI({
      d <- duelo()$resumen
      bslib::value_box(
        title = "Gap final",
        value = sprintf("%.1f s", d$gap_final_mediano_s),
        showcase = fontawesome::fa("arrows-left-right"),
        theme = if (isTRUE(d$gap_final_mediano_s <= 0.5)) "success" else "secondary",
        shiny::p("mediana; 0 = ya delante")
      )
    })

    output$grafico_gap <- plotly::renderPlotly({
      tr <- duelo()$trayectoria
      tope <- 30
      plotly::plot_ly(tr) |>
        plotly::add_ribbons(x = ~vuelta, ymin = ~pmin(p10, tope), ymax = ~pmin(p90, tope),
                            name = "P10–P90", line = list(width = 0),
                            fillcolor = "rgba(255,107,53,.18)") |>
        plotly::add_lines(x = ~vuelta, y = ~pmin(mediana, tope), name = "Mediana",
                          line = list(color = "#ff6b35", width = 3)) |>
        plotly::layout(
          title = list(text = sprintf("Gap al de delante (recortado a %d s)", tope)),
          xaxis = list(title = "Vuelta", gridcolor = "rgba(255,255,255,.08)"),
          yaxis = list(title = "Gap (s)", gridcolor = "rgba(255,255,255,.08)"),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "#dee2e6"), hovermode = "x unified",
          margin = list(t = 50, b = 40, l = 60, r = 20)
        ) |>
        plotly::config(displaylogo = FALSE, responsive = TRUE)
    })

    output$grafico_sensibilidad <- plotly::renderPlotly({
      p <- parametros()
      deltas <- seq(-0.5, 1.5, by = 0.02)
      probs <- prob_pase(deltas,
                         num_input(input$delta_umbral_s, CFG$delta_umbral_adelantamiento_s),
                         CFG$escala_adelantamiento_s,
                         num_input(input$dificultad_pista, CFG$dificultad_pista))
      df <- data.frame(delta_s = deltas, prob = probs)
      delta_actual <- rival_ritmo() - p$tiempo_base
      plotly::plot_ly(df, x = ~delta_s, y = ~prob, type = "scatter", mode = "lines",
                      line = list(color = "#4da3ff", width = 3),
                      hovertemplate = "Delta %{x:.2f} s/vuelta<br>P(pase) %{y:.1%}<extra></extra>") |>
        plotly::add_markers(x = delta_actual,
                            y = prob_pase(delta_actual,
                                          num_input(input$delta_umbral_s, CFG$delta_umbral_adelantamiento_s),
                                          CFG$escala_adelantamiento_s,
                                          num_input(input$dificultad_pista, CFG$dificultad_pista)),
                            name = "Ahora (aprox.)",
                            marker = list(color = "#ff6b35", size = 12),
                            hovertemplate = "Delta actual ≈ %{x:.2f} s/vuelta<extra></extra>") |>
        plotly::layout(
          title = list(text = "Probabilidad de pase en una vuelta"),
          xaxis = list(title = "Delta de ritmo (s/vuelta)"),
          yaxis = list(title = "P(adelantar)", tickformat = ".0%"),
          showlegend = FALSE,
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "#dee2e6"),
          margin = list(t = 50, b = 40, l = 60, r = 20)
        ) |>
        plotly::config(displaylogo = FALSE, responsive = TRUE)
    })

    delta_resuelto <- shiny::eventReactive(input$calcular_delta, {
      shiny::req(isTRUE(plan()$valido))
      args <- parametros_duelo()
      args$n_sim <- NULL
      args$semilla <- NULL
      shiny::withProgress(message = "Resolviendo delta necesario...", value = 0.3, {
        res <- do.call(delta_necesario, c(
          list(
            objetivo_prob = input$confianza_pct / 100,
            posicion_inicial = input$posicion_inicial,
            posicion_objetivo = input$posicion_objetivo,
            n_sim = 120, n_sim_verificacion = 400,
            max_extra_s = 3, tolerancia_s = 0.05,
            semilla = CFG$semilla
          ),
          args
        ))
        list(res = res, inicial = input$posicion_inicial,
             objetivo = input$posicion_objetivo, confianza = input$confianza_pct)
      })
    })

    output$texto_delta <- shiny::renderUI({
      r <- delta_resuelto()
      if (r$res$k_posiciones == 0L) {
        return(shiny::tags$p(class = "alert alert-info mt-2 mb-0",
                             "La posición objetivo ya no exige adelantar."))
      }
      if (is.na(r$res$extra_s)) {
        return(shiny::tags$p(
          class = "alert alert-warning mt-2 mb-0",
          sprintf("Ni con +3 s/vuelta se alcanza P%d al %.0f%% (P = %.0f%%).",
                  r$objetivo, r$confianza, 100 * r$res$prob_alcanzada)))
      }
      shiny::tags$div(
        class = "alert alert-success mt-2 mb-0",
        sprintf("Para P%d al %.0f%% necesitas %s s/vuelta (ahora: %.0f%%; verificado: %.0f%%).",
                r$objetivo, r$confianza,
                if (r$res$extra_s == 0) "0 (ya lo tienes)" else sprintf("+%.2f", r$res$extra_s),
                100 * r$res$prob_actual, 100 * r$res$prob_alcanzada)
      )
    })

    # Se expone para que otras vistas (informe) reutilicen el duelo actual.
    parametros_duelo
  })
}
