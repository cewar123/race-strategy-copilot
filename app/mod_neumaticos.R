# Módulo de la vista Neumáticos: regresión de degradación, curva, coeficientes
# y tiempo de vuelta esperado según carga y desgaste.

mod_neumaticos_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::nav_panel(
    title = "Neumáticos",
    icon = fontawesome::fa("life-ring"),
    bslib::layout_columns(
      col_widths = c(4, 4, 4),
      shiny::uiOutput(ns("kpi_degradacion")),
      shiny::uiOutput(ns("kpi_caida")),
      shiny::uiOutput(ns("kpi_modelo")),
      fill = FALSE
    ),
    bslib::layout_columns(
      col_widths = c(4, 4, 4),
      shiny::uiOutput(ns("kpi_mejor_vuelta")),
      shiny::uiOutput(ns("kpi_consistencia")),
      shiny::uiOutput(ns("kpi_p90")),
      fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("chart-area"),
                         " Tiempos por vuelta de la carrera (SC sombreado)"),
      plotly::plotlyOutput(ns("grafico_tiempos_carrera"), height = "320px"),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("table-list"), " Resumen por stint"),
      shiny::tags$div(class = "table-responsive", shiny::tableOutput(ns("tabla_stints")))
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("chart-line"),
                         " Curva de degradación (vueltas en verde)"),
      plotly::plotlyOutput(ns("grafico_neumaticos"), height = "380px"),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("gauge-high"),
                         " Tiempo óptimo según gasolina a bordo y desgaste del stint"),
      plotly::plotlyOutput(ns("grafico_tiempo_optimo"), height = "340px"),
      shiny::helpText("Modelo: tiempo óptimo × (masa total / masa de referencia)^exponente ",
                      "+ degradación por vuelta de stint. Ajusta peso, densidad y ",
                      "exponente en el panel izquierdo («Modelo de rendimiento»)."),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::layout_columns(
      col_widths = c(5, 7),
      bslib::card(
        bslib::card_header(fontawesome::fa("list-check"),
                           " Coeficientes del modelo"),
        shiny::tags$div(class = "table-responsive", shiny::tableOutput(ns("tabla_coeficientes")))
      ),
      bslib::card(
        bslib::card_header(fontawesome::fa("comment-dots"), " Lectura del modelo"),
        shiny::uiOutput(ns("texto_neumaticos"))
      ),
      fill = FALSE
    )
  )
}

mod_neumaticos_server <- function(id, parametros, ajuste) {
  shiny::moduleServer(id, function(input, output, session) {

    consistencia <- shiny::reactive(resumen_consistencia(parametros()$datos))

    output$kpi_mejor_vuelta <- shiny::renderUI({
      c <- consistencia()
      bslib::value_box(
        title = "Mejor vuelta",
        value = formatear_tiempo(c$mejor_s),
        showcase = fontawesome::fa("bolt"),
        theme = "primary",
        shiny::p(sprintf("Mediana: %s", formatear_tiempo(c$mediana_s)))
      )
    })

    output$kpi_consistencia <- shiny::renderUI({
      c <- consistencia()
      bslib::value_box(
        title = "Consistencia",
        value = if (is.na(c$dentro_1s)) "s/d" else sprintf("%.0f %%", 100 * c$dentro_1s),
        showcase = fontawesome::fa("bullseye"),
        theme = "success",
        shiny::p("vueltas en verde dentro de +1 s de la mejor")
      )
    })

    output$kpi_p90 <- shiny::renderUI({
      c <- consistencia()
      bslib::value_box(
        title = "Vuelta P90",
        value = formatear_tiempo(c$p90_s),
        showcase = fontawesome::fa("gauge"),
        theme = "warning",
        shiny::p(if (is.na(c$desvio_s)) "desvío s/d" else
          sprintf("Desvío: %.2f s · n = %d", c$desvio_s, c$n))
      )
    })

    output$tabla_stints <- shiny::renderTable({
      r <- resumen_stints(parametros()$datos)
      if (nrow(r) == 0) {
        return(data.frame(Stint = "Sin vueltas en verde", check.names = FALSE))
      }
      data.frame(
        Stint = r$stint, Coche = r$coche, Compuesto = r$compuesto,
        Vueltas = r$vueltas,
        "Mejor (m:ss)" = formatear_tiempo(r$mejor_s),
        "Media (s)" = round(r$media_s, 3),
        "Desvío (s)" = round(r$desvio_s, 3),
        "Δ mejor (s)" = round(r$delta_mejor_s, 3),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE)

    output$grafico_tiempos_carrera <- plotly::renderPlotly({
      d <- parametros()$datos
      formas <- list()
      if ("flag" %in% names(d)) {
        no_verde <- !es_vuelta_verde(d$flag)
        if (any(no_verde)) {
          r <- rle(no_verde)
          fin <- cumsum(r$lengths)
          ini <- fin - r$lengths + 1L
          formas <- lapply(which(r$values), function(i) {
            list(type = "rect", x0 = d$vuelta[ini[i]], x1 = d$vuelta[fin[i]],
                 y0 = 0, y1 = 1, yref = "paper",
                 fillcolor = "rgba(255,200,0,.18)", line = list(width = 0))
          })
        }
      }
      plotly::plot_ly(d, x = ~vuelta, y = ~tiempo_vuelta_s, type = "scatter",
                      mode = "lines+markers",
                      line = list(color = "#4da3ff", width = 2),
                      marker = list(size = 5, color = "#4da3ff"),
                      hovertemplate = "Vuelta %{x}<br>%{y:.3f} s<extra></extra>") |>
        plotly::layout(
          title = list(text = "Tiempos por vuelta"),
          xaxis = list(title = "Vuelta", gridcolor = "rgba(255,255,255,.08)"),
          yaxis = list(title = "Tiempo (s)", gridcolor = "rgba(255,255,255,.08)"),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "#dee2e6"), shapes = formas,
          margin = list(t = 50, b = 40, l = 60, r = 20)
        ) |>
        plotly::config(displaylogo = FALSE, responsive = TRUE)
    })

    output$kpi_degradacion <- shiny::renderUI({
      aj <- ajuste()
      bslib::value_box(
        title = "Degradación",
        value = if (is.na(aj$coef_degradacion_s_vuelta)) "s/d" else sprintf("+%.3f", aj$coef_degradacion_s_vuelta),
        showcase = fontawesome::fa("arrow-trend-up"),
        theme = "danger",
        shiny::p("segundos por vuelta del stint")
      )
    })

    output$kpi_caida <- shiny::renderUI({
      caida <- vuelta_caida_rendimiento(ajuste(), umbral_s = 1)
      bslib::value_box(
        title = "Caída +1 s en la vuelta",
        value = if (is.na(caida)) "—" else as.character(caida),
        showcase = fontawesome::fa("circle-exclamation"),
        theme = "warning",
        shiny::p("Vuelta del stint donde se pierde 1 s vs. el inicio")
      )
    })

    output$kpi_modelo <- shiny::renderUI({
      aj <- ajuste()
      bslib::value_box(
        title = "Observaciones del modelo",
        value = as.character(aj$n_obs),
        showcase = fontawesome::fa("database"),
        theme = "info",
        shiny::p(sprintf("Predictores: %s", paste(aj$predictoras, collapse = " + ")))
      )
    })

    output$grafico_neumaticos <- plotly::renderPlotly({
      aj <- ajuste()
      base <- preparar_datos_neumaticos(parametros()$datos)
      curva <- predecir_curva_degradacion(
        aj, seq_len(max(40, max(base$vueltas_stint, na.rm = TRUE)))
      )
      p <- plotly::plot_ly(base, x = ~vueltas_stint, y = ~tiempo_vuelta_s,
                           type = "scatter", mode = "markers",
                           marker = list(color = "rgba(77,163,255,.65)", size = 8),
                           name = "Vueltas green",
                           hovertemplate = "Vuelta de stint %{x}<br>%{y:.2f} s<extra></extra>")
      if (!all(is.na(curva$tiempo_predicho_s))) {
        p <- p |> plotly::add_lines(
          data = curva, x = ~vueltas_stint, y = ~tiempo_predicho_s,
          inherit = FALSE, line = list(color = "#ff6b35", width = 3),
          name = "Curva estimada",
          hovertemplate = "Vuelta de stint %{x}<br>%{y:.2f} s<extra>Estimada</extra>"
        )
      }
      formas <- list()
      caida <- vuelta_caida_rendimiento(aj, umbral_s = 1)
      if (!is.na(caida)) {
        formas <- list(list(type = "line", x0 = caida, x1 = caida,
                            y0 = min(base$tiempo_vuelta_s, na.rm = TRUE),
                            y1 = max(base$tiempo_vuelta_s, na.rm = TRUE),
                            line = list(color = "#2ecc71", dash = "dash", width = 2)))
      }
      p |> plotly::layout(
        title = list(text = "Degradación de neumáticos"),
        xaxis = list(title = "Vueltas del stint", gridcolor = "rgba(255,255,255,.08)"),
        yaxis = list(title = "Tiempo de vuelta (s)", gridcolor = "rgba(255,255,255,.08)"),
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
        font = list(color = "#dee2e6"), hovermode = "closest",
        shapes = formas, margin = list(t = 50, b = 40, l = 60, r = 20)
      ) |>
        plotly::config(displaylogo = FALSE, responsive = TRUE)
    })

    output$grafico_tiempo_optimo <- plotly::renderPlotly({
      p <- parametros()
      mp <- p$modelo
      peso <- if (is.na(mp$peso_auto_piloto_kg)) CFG$peso_auto_piloto_kg else mp$peso_auto_piloto_kg
      t_opt <- if (is.na(mp$tiempo_optimo_s)) p$tiempo_base else mp$tiempo_optimo_s
      cargas <- sort(unique(pmin(c(0, 25, 50, 75, 100), p$capacidad_l)))
      marcos <- lapply(cargas, function(carga) {
        stint <- seq_len(40)
        data.frame(
          vueltas_stint = stint,
          tiempo_s = tiempo_vuelta_modelo(
            carga, stint, peso, mp$densidad_gasolina_kg_l, mp$exponente_peso,
            tiempo_optimo_s = t_opt, degradacion_s_vuelta = mp$degradacion_s_vuelta
          ),
          carga = sprintf("%g l", carga),
          stringsAsFactors = FALSE
        )
      })
      datos_curvas <- do.call(rbind, marcos)
      plotly::plot_ly(datos_curvas, x = ~vueltas_stint, y = ~tiempo_s, color = ~carga,
                      type = "scatter", mode = "lines", line = list(width = 3),
                      hovertemplate = "Stint %{x} · %{fullData.name}<br>%{y:.2f} s<extra></extra>") |>
        plotly::layout(
          title = list(text = "Tiempo de vuelta óptimo (modelo)"),
          xaxis = list(title = "Vueltas del stint", gridcolor = "rgba(255,255,255,.08)"),
          yaxis = list(title = "Tiempo de vuelta (s)", gridcolor = "rgba(255,255,255,.08)"),
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "#dee2e6"), hovermode = "x unified",
          margin = list(t = 50, b = 40, l = 60, r = 20)
        ) |>
        plotly::config(displaylogo = FALSE, responsive = TRUE)
    })

    output$tabla_coeficientes <- shiny::renderTable({
      aj <- ajuste()
      if (is.null(aj$modelo)) {
        data.frame(Término = "—", "Coeficiente (s)" = aj$mensaje, check.names = FALSE)
      } else {
        coefs <- stats::coef(aj$modelo)
        data.frame(
          Término = names(coefs),
          "Coeficiente (s)" = round(unname(coefs), 4),
          check.names = FALSE, stringsAsFactors = FALSE
        )
      }
    }, striped = TRUE, hover = TRUE)

    output$texto_neumaticos <- shiny::renderUI({
      aj <- ajuste()
      if (is.null(aj$modelo)) {
        return(shiny::tags$p(class = "text-warning", aj$mensaje,
                             sprintf(" Se necesitan al menos %d vueltas green con los predictores disponibles.",
                                     CFG$min_obs_regresion)))
      }
      caida <- vuelta_caida_rendimiento(aj, umbral_s = 1)
      shiny::tags$div(
        shiny::tags$p(aj$mensaje),
        shiny::tags$div(
          class = "recomendacion",
          shiny::tags$strong("Recomendación: "),
          if (is.na(caida)) {
            sprintf("con el umbral de +1 s el neumático llega al final del stint sin caída crítica en %d vueltas.",
                    CFG$max_vueltas_curva)
          } else {
            sprintf("el rendimiento cae +1 s hacia la vuelta %d del stint: planificar el cambio antes de ese punto.",
                    caida)
          }
        )
      )
    })
  })
}
