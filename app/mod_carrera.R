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
                    "con el coche de delante (sin atravesar al rival), el aire sucio ",
                    "y la ventana de boxes. Ajusta o elige un rival real de tu CSV.")
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("sliders"), " Rival y pista"),
      shiny::uiOutput(ns("ui_rival_csv")),
      bslib::layout_columns(
        col_widths = c(3, 3, 3, 3),
        shiny::numericInput(ns("gap_inicial_s"), "Ventaja inicial del rival (s delante)",
                            1, min = 0, step = 0.1),
        shiny::numericInput(ns("ritmo_rival_s"), "Tiempo por vuelta del rival (s)",
                            NA_real_, min = 10, step = 0.1),
        shiny::numericInput(ns("desvio_rival_s"), "Variación de ritmo del rival (± s)",
                            CFG$rival_desvio_s, min = 0, step = 0.05),
        shiny::sliderInput(ns("n_paradas_rival"), "Paradas del rival",
                           0, 4, CFG$rival_paradas, step = 1),
        fill = FALSE
      ),
      bslib::layout_columns(
        col_widths = c(4, 4, 4),
        shiny::sliderInput(ns("delta_umbral_s"), "Ventaja de ritmo para adelantar (s/vuelta)",
                           0, 1.5, CFG$delta_umbral_adelantamiento_s, step = 0.05),
        shiny::sliderInput(ns("coste_aire_sucio_s"), "Pérdida por ir pegado detrás (aire sucio, s/vuelta)",
                           0, 0.8, CFG$coste_aire_sucio_s, step = 0.05),
        shiny::sliderInput(ns("dificultad_pista"), "Facilidad para adelantar en esta pista",
                           0.2, 1, CFG$dificultad_pista, step = 0.05),
        fill = FALSE
      ),
      shiny::actionButton(ns("rival_tipico"), "Rival típico según mis datos",
                          icon = fontawesome::fa("wand-magic-sparkles"),
                          class = "btn-outline-light btn-sm"),
      shiny::helpText("Facilidad para adelantar: 0.3 = muy difícil (circuito urbano), ",
                      "1.0 = muy fácil (rectas largas). El Safety Car usa los valores del panel izquierdo.")
    ),
    shiny::uiOutput(ns("aviso_plan_duelo")),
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
                         " Distancia en segundos al coche de delante (vuelta a vuelta)"),
      plotly::plotlyOutput(ns("grafico_gap"), height = "340px"),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header(fontawesome::fa("chart-line"),
                           " Probabilidad de adelantar según tu ventaja de ritmo"),
        plotly::plotlyOutput(ns("grafico_sensibilidad"), height = "300px"),
        full_screen = TRUE, fill = FALSE
      ),
      bslib::card(
        bslib::card_header(fontawesome::fa("calculator"),
                           " ¿Cuánto más rápido necesito ir para subir posiciones?"),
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
        shiny::actionButton(ns("calcular_delta"), "Calcular ritmo extra necesario",
                            icon = fontawesome::fa("magnifying-glass-chart"),
                            class = "btn-primary"),
        shiny::uiOutput(ns("texto_delta"))
      ),
      fill = FALSE
    ),
    shiny::helpText("Calcula cuántas décimas por vuelta te faltan para adelantar a los ",
                    "coches necesarios hasta tu posición objetivo con la confianza elegida.")
  )
}

mod_carrera_server <- function(id, parametros, plan, datos_todos = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Selector de rival real cuando el archivo trae más de un coche
    coches_disponibles <- shiny::reactive({
      if (is.null(datos_todos)) return(NULL)
      r <- resumen_por_coche(datos_todos())
      if (nrow(r) <= 1) return(NULL)
      r
    })

    output$ui_rival_csv <- shiny::renderUI({
      r <- coches_disponibles()
      if (is.null(r)) return(NULL)
      actual <- unique(parametros()$datos$coche)
      otros <- r[!r$coche %in% actual, , drop = FALSE]
      if (nrow(otros) == 0) otros <- r
      opciones <- c("Manual / típico" = "",
                    stats::setNames(
                      otros$coche,
                      sprintf("Coche %s (%s · med %.2f s)",
                              otros$coche, otros$pilotos, otros$mediana_s)
                    ))
      shiny::selectInput(ns("rival_csv"), "Cargar rival desde el CSV",
                         choices = opciones, selected = "")
    })

    shiny::observeEvent(input$rival_csv, {
      coche_r <- input$rival_csv
      if (is.null(coche_r) || !nzchar(coche_r)) return()
      r <- coches_disponibles()
      shiny::req(!is.null(r))
      fila <- r[r$coche == coche_r, , drop = FALSE]
      if (nrow(fila) == 0) return()
      shiny::updateNumericInput(session, "ritmo_rival_s", value = round(fila$mediana_s[1], 2))
      if (!is.na(fila$desvio_s[1])) {
        shiny::updateNumericInput(session, "desvio_rival_s", value = round(fila$desvio_s[1], 2))
      }
      shiny::showNotification(sprintf("Rival cargado desde CSV: coche %s.", coche_r),
                              type = "message", duration = 4)
    }, ignoreInit = TRUE)

    rival_ritmo <- shiny::reactive({
      v <- input$ritmo_rival_s
      if (is.null(v) || is.na(v)) parametros()$tiempo_base + 0.3 else v
    })

    ultima_huella <- shiny::reactiveVal(NULL)
    shiny::observeEvent(parametros()$huella_datos, {
      h <- parametros()$huella_datos
      tb <- parametros()$tiempo_base
      if (is.na(tb)) return()
      if (!identical(ultima_huella(), h) ||
          is.null(input$ritmo_rival_s) || is.na(input$ritmo_rival_s)) {
        ultima_huella(h)
        shiny::updateNumericInput(session, "ritmo_rival_s",
                                  value = round(tb + 0.3, 2))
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
        combustible_inicial_l = p$combustible_inicial_l,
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
        umbral_aire_sucio_s = CFG$umbral_aire_sucio_s,
        dificultad_pista = num_input(input$dificultad_pista, CFG$dificultad_pista),
        umbral_pegado_s = CFG$umbral_pegado_s,
        sc_tasa_por_vuelta = p$sc$tasa,
        sc_duracion_media_vueltas = p$sc$duracion_media,
        sc_factor_consumo = p$sc$factor_consumo,
        perdida_parada_sc_s = p$sc$perdida_parada_s,
        n_sim = CFG$n_sim_duelo,
        semilla = CFG$semilla
      )
    })

    # Debounce amplio para agrupar varios cambios rápidos antes de simular
    parametros_duelo_deb <- shiny::debounce(parametros_duelo, 700)

    output$aviso_plan_duelo <- shiny::renderUI({
      if (isTRUE(plan()$valido)) return(NULL)
      shiny::tags$div(class = "alert alert-warning",
                      fontawesome::fa("triangle-exclamation"),
                      " El plan de paradas actual no es válido: corrígelo en el panel izquierdo para simular el duelo.")
    })

    duelo <- shiny::reactive({
      shiny::req(isTRUE(plan()$valido))
      do.call(simular_duelo, c(parametros_duelo_deb(), list(devolver_muestras = TRUE)))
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
        shiny::p(sprintf("mediana de vueltas a menos de %.1f s", CFG$umbral_pegado_s))
      )
    })

    output$kpi_tiempo <- shiny::renderUI({
      d <- duelo()$resumen
      bslib::value_box(
        title = "Tiempo perdido",
        value = sprintf("%.1f s", d$tiempo_perdido_medio_s),
        showcase = fontawesome::fa("stopwatch"),
        theme = "info",
        shiny::p("medio en aire sucio y tráfico")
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
      plotly::plot_ly(tr) |>
        plotly::add_ribbons(x = ~vuelta, ymin = ~p10, ymax = ~p90,
                            name = "Rango probable (80 %)", line = list(width = 0),
                            fillcolor = "rgba(255,107,53,.18)",
                            hovertemplate = "Vuelta %{x}<br>Rango: %{y:.1f} s<extra></extra>") |>
        plotly::add_lines(x = ~vuelta, y = ~mediana, name = "Diferencia típica",
                          line = list(color = "#ff6b35", width = 3),
                          hovertemplate = "Vuelta %{x}<br>Diferencia típica: %{y:.1f} s<extra></extra>") |>
        aplicar_tema_plotly(
          title = list(text = "Distancia al rival por vuelta (0 = ya delante)"),
          xaxis = list(title = "Vuelta", gridcolor = "rgba(255,255,255,.08)"),
          yaxis = list(title = "Segundos detrás del rival",
                       gridcolor = "rgba(255,255,255,.08)",
                       rangemode = "tozero"),
          shapes = list(list(
            type = "line", x0 = min(tr$vuelta, na.rm = TRUE),
            x1 = max(tr$vuelta, na.rm = TRUE), y0 = 0, y1 = 0,
            line = list(color = "#2ecc71", dash = "dash", width = 1.5)
          )),
          hovermode = "x unified"
        )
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
                            name = "Ahora (aprox.)", inherit = FALSE,
                            marker = list(color = "#ff6b35", size = 12),
                            hovertemplate = "Delta actual ≈ %{x:.2f} s/vuelta<extra></extra>") |>
        aplicar_tema_plotly(
          title = list(text = "Probabilidad de pase en una vuelta"),
          xaxis = list(title = "Delta de ritmo (s/vuelta)"),
          yaxis = list(title = "P(adelantar)", tickformat = ".0%"),
          showlegend = FALSE
        )
    })

    clave_duelo_actual <- shiny::reactive({
      pd <- parametros_duelo()
      paste(c(unlist(pd$rival), pd$paradas, pd$delta_umbral_s,
              pd$coste_aire_sucio_s, pd$dificultad_pista,
              pd$vueltas_totales, pd$consumo_medio_l_vuelta), collapse = "|")
    })

    delta_resuelto <- shiny::eventReactive(input$calcular_delta, {
      shiny::req(isTRUE(plan()$valido))
      args <- parametros_duelo()
      args$n_sim <- NULL
      args$semilla <- NULL
      clave_snapshot <- clave_duelo_actual()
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
             objetivo = input$posicion_objetivo, confianza = input$confianza_pct,
             clave = clave_snapshot)
      })
    })

    output$texto_delta <- shiny::renderUI({
      r <- delta_resuelto()
      desactualizado <- !identical(r$clave, clave_duelo_actual())
      aviso <- if (desactualizado) {
        shiny::tags$small(class = "d-block text-warning mt-1",
                          "Parámetros cambiados: pulsa «Calcular delta necesario» para actualizar.")
      }
      if (r$res$k_posiciones == 0L) {
        return(shiny::tags$div(class = "alert alert-info mt-2 mb-0",
                               "La posición objetivo ya no exige adelantar.", aviso))
      }
      if (is.na(r$res$extra_s)) {
        return(shiny::tags$div(
          class = "alert alert-warning mt-2 mb-0",
          sprintf("Ni con +3 s/vuelta se alcanza P%d al %.0f%% (P = %.0f%%).",
                  r$objetivo, r$confianza, 100 * r$res$prob_alcanzada), aviso))
      }
      shiny::tags$div(
        class = "alert alert-success mt-2 mb-0",
        sprintf("Para P%d al %.0f%% necesitas %s s/vuelta (ahora: %.0f%%; verificado: %.0f%%).",
                r$objetivo, r$confianza,
                if (r$res$extra_s == 0) "0 (ya lo tienes)" else sprintf("+%.2f", r$res$extra_s),
                100 * r$res$prob_actual, 100 * r$res$prob_alcanzada),
        aviso
      )
    })

    parametros_duelo
  })
}
