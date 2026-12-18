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
                           " Comparación de tiempos por coche (vueltas limpias)"),
        plotly::plotlyOutput(ns("grafico_comparador"), height = "340px"),
        full_screen = TRUE, fill = FALSE
      ),
      bslib::card(
        bslib::card_header(fontawesome::fa("table-list"), " Tramos (stints) por coche"),
        shiny::tags$div(class = "table-responsive", shiny::tableOutput(ns("tabla_stints")))
      ),
      fill = FALSE
    ),
    shiny::helpText("Compara todos los coches y pilotos del archivo completo. Las vueltas ",
                    "bajo Safety Car y las entradas a boxes quedan fuera para no distorsionar los promedios.")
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
      d <- preparar_datos_neumaticos(datos())
      if (nrow(d) == 0) d <- datos()
      d$etiqueta_coche <- sprintf("%s · %s", d$carrera_id, d$coche)
      plotly::plot_ly(d, x = ~etiqueta_coche, y = ~tiempo_vuelta_s, color = ~etiqueta_coche,
                      type = "box", boxpoints = "outliers",
                      hovertemplate = "%{x}<br>%{y:.3f} s<extra></extra>") |>
        aplicar_tema_plotly(
          title = list(text = "Distribución de tiempos en verde (sin SC ni boxes)"),
          xaxis = list(title = "Carrera · Coche"),
          yaxis = list(title = "Tiempo (s)", gridcolor = "rgba(255,255,255,.08)"),
          showlegend = FALSE
        )
    })
  })
}
