# Módulo Comparador: ritmo y consistencia entre los coches/pilotos del
# archivo cargado. Usa los datos completos (no el filtro carrera/coche del
# sidebar), que es justo lo que se quiere comparar.

mod_comparador_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::nav_panel(
    title = "Comparador",
    icon = fontawesome::fa("scale-balanced"),
    bslib::card(
      bslib::card_header(fontawesome::fa("users"), " Ritmo por coche / piloto"),
      shiny::tags$div(class = "table-responsive", shiny::tableOutput(ns("tabla_comparador")))
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header(fontawesome::fa("chart-simple"),
                           " Distribución de tiempos por coche"),
        plotly::plotlyOutput(ns("grafico_comparador"), height = "340px"),
        full_screen = TRUE, fill = FALSE
      ),
      bslib::card(
        bslib::card_header(fontawesome::fa("table-list"), " Stints por coche"),
        shiny::tags$div(class = "table-responsive", shiny::tableOutput(ns("tabla_stints")))
      ),
      fill = FALSE
    ),
    shiny::helpText("Compara todos los coches/pilotos del archivo (no solo el elegido ",
                    "en «Coche y carrera»). Las vueltas de SC/bandera no entran en las medias.")
  )
}

mod_comparador_server <- function(id, datos) {
  shiny::moduleServer(id, function(input, output, session) {

    resumen <- shiny::reactive(resumen_por_coche(datos()))

    output$tabla_comparador <- shiny::renderTable({
      r <- resumen()
      if (nrow(r) == 0) {
        return(data.frame(Info = "Sin vueltas en verde para comparar", check.names = FALSE))
      }
      data.frame(
        Carrera = r$carrera_id, Coche = r$coche, "Piloto(s)" = r$pilotos,
        Vueltas = r$vueltas,
        "Mejor (m:ss)" = formatear_tiempo(r$mejor_s),
        "Mediana (m:ss)" = formatear_tiempo(r$mediana_s),
        "P90 (m:ss)" = formatear_tiempo(r$p90_s),
        "Desvío (s)" = round(r$desvio_s, 3),
        "Consistencia" = formatear_pct(r$dentro_1s),
        "Δ mejor (s)" = round(r$delta_mejor_s, 3),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE)

    output$tabla_stints <- shiny::renderTable({
      r <- resumen_stints(datos())
      if (nrow(r) == 0) {
        return(data.frame(Info = "Sin vueltas en verde", check.names = FALSE))
      }
      data.frame(
        Coche = r$coche, Stint = r$stint, Compuesto = r$compuesto,
        Vueltas = r$vueltas,
        "Mejor (m:ss)" = formatear_tiempo(r$mejor_s),
        "Media (s)" = round(r$media_s, 3),
        "Desvío (s)" = round(r$desvio_s, 3),
        "Δ mejor (s)" = round(r$delta_mejor_s, 3),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE)

    output$grafico_comparador <- plotly::renderPlotly({
      d <- datos()
      plotly::plot_ly(d, x = ~coche, y = ~tiempo_vuelta_s, color = ~coche,
                      type = "box", boxpoints = "outliers",
                      hovertemplate = "Coche %{x}<br>%{y:.3f} s<extra></extra>") |>
        plotly::layout(
          title = list(text = "Distribución de tiempos de vuelta"),
          xaxis = list(title = "Coche"),
          yaxis = list(title = "Tiempo (s)", gridcolor = "rgba(255,255,255,.08)"),
          showlegend = FALSE,
          paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
          font = list(color = "#dee2e6"), margin = list(t = 50, b = 40, l = 60, r = 20)
        ) |>
        plotly::config(displaylogo = FALSE, responsive = TRUE)
    })
  })
}
