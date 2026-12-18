# Módulo de la vista Neumáticos: regresión de degradación, curva, coeficientes
# y tiempo de vuelta esperado según carga y desgaste.

mod_neumaticos_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::nav_panel(
    title = "Neumáticos",
    icon = fontawesome::fa("life-ring"),
    bslib::card(
      bslib::card_header(fontawesome::fa("sliders"),
                         " Ajustes de neumáticos (se sincronizan con Estrategia)"),
      bslib::layout_columns(
        col_widths = c(4, 4, 4),
        shiny::sliderInput(ns("umbral_caida_s"),
                           "Pérdida para avisar de caída (s)",
                           min = 0.5, max = 3.0, value = 1.0, step = 0.25),
        shiny::numericInput(ns("deg_override"),
                            "Desgaste manual (s/vuelta, vacío = auto)",
                            value = NA_real_, min = 0, step = 0.01),
        shiny::numericInput(ns("t_opt_override"),
                            "Mejor vuelta posible (s, vacío = auto)",
                            value = NA_real_, min = 10, step = 0.1),
        fill = FALSE
      ),
      bslib::layout_columns(
        col_widths = c(3, 3, 2, 2, 2),
        shiny::numericInput(ns("delta_bm_edit"), "Blanda vs. media (s/v)",
                            value = CFG$delta_blando_medio_s, min = 0, max = 1.5, step = 0.05),
        shiny::numericInput(ns("delta_bd_edit"), "Blanda vs. dura (s/v)",
                            value = CFG$delta_blando_duro_s, min = 0, max = 3, step = 0.05),
        shiny::numericInput(ns("cliff_b_edit"), "Caída blanda (v.)",
                            value = CFG$cliff_blando_vueltas, min = 1, max = 80, step = 1),
        shiny::numericInput(ns("cliff_m_edit"), "Caída media (v.)",
                            value = CFG$cliff_medio_vueltas, min = 1, max = 80, step = 1),
        shiny::numericInput(ns("cliff_d_edit"), "Caída dura (v.)",
                            value = CFG$cliff_duro_vueltas, min = 1, max = 80, step = 1),
        fill = FALSE
      ),
      shiny::tags$div(
        class = "d-flex gap-2 flex-wrap",
        shiny::actionButton(ns("aplicar_ajustes_neum"),
                            "Aplicar cambios a Estrategia",
                            icon = fontawesome::fa("check"),
                            class = "btn-primary btn-sm"),
        shiny::actionButton(ns("reset_ajustes_neum"),
                            "Volver a automático (mis datos)",
                            icon = fontawesome::fa("rotate-left"),
                            class = "btn-outline-light btn-sm")
      ),
      shiny::helpText("El deslizador de caída actualiza el aviso y la línea verde al instante. ",
                      "Los demás valores se sincronizan con el panel izquierdo al pulsar «Aplicar cambios» ",
                      "(la regresión observada debajo siempre refleja tus datos reales).")
    ),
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
                         " Tus tiempos vuelta a vuelta (en amarillo, vueltas bajo Safety Car)"),
      plotly::plotlyOutput(ns("grafico_tiempos_carrera"), height = "320px"),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("table-list"), " Resumen por tramo (stint)"),
      shiny::tags$div(class = "table-responsive", shiny::tableOutput(ns("tabla_stints")))
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("chart-line"),
                         " Cómo se desgastan tus neumáticos (vueltas limpias, sin boxes ni SC)"),
      plotly::plotlyOutput(ns("grafico_neumaticos"), height = "380px"),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::card(
      bslib::card_header(fontawesome::fa("gauge-high"),
                         " Cómo afectan el peso de la gasolina y el desgaste de gomas"),
      plotly::plotlyOutput(ns("grafico_tiempo_optimo"), height = "340px"),
      shiny::helpText("Cada línea muestra el ritmo según cuánta gasolina llevas encima ",
                      "(más gasolina = coche más pesado y lento). La subida hacia la derecha ",
                      "es el desgaste de la goma. Ajusta el peso en «Avanzado · Peso del coche y ritmo»."),
      full_screen = TRUE, fill = FALSE
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header(fontawesome::fa("list-check"),
                           " Detalles del cálculo y desgaste por neumático"),
        shiny::tags$div(class = "table-responsive", shiny::tableOutput(ns("tabla_coeficientes"))),
        shiny::tags$div(class = "table-responsive", shiny::tableOutput(ns("tabla_compuestos")))
      ),
      bslib::card(
        bslib::card_header(fontawesome::fa("comment-dots"), " Qué significan estos resultados"),
        shiny::uiOutput(ns("texto_neumaticos"))
      ),
      fill = FALSE
    )
  )
}

mod_neumaticos_server <- function(id, parametros, ajuste,
                                  aplicar_ajustes = NULL) {
  shiny::moduleServer(id, function(input, output, session) {

    umbral_caida <- shiny::reactive(num_input(input$umbral_caida_s, 1.0))

    # Mantiene los campos de la tarjeta sincronizados cuando el usuario cambia
    # un preset o edita el acordeón del panel izquierdo.
    shiny::observe({
      pc <- parametros()$compuestos
      if (is.null(pc)) return()
      shiny::updateNumericInput(session, "delta_bm_edit", value = pc$delta_blando_medio_s)
      shiny::updateNumericInput(session, "delta_bd_edit", value = pc$delta_blando_duro_s)
      shiny::updateNumericInput(session, "cliff_b_edit", value = pc$cliff_blando_vueltas)
      shiny::updateNumericInput(session, "cliff_m_edit", value = pc$cliff_medio_vueltas)
      shiny::updateNumericInput(session, "cliff_d_edit", value = pc$cliff_duro_vueltas)
    })

    shiny::observeEvent(input$aplicar_ajustes_neum, {
      if (is.null(aplicar_ajustes)) return()
      aplicar_ajustes(list(
        degradacion_s_vuelta = input$deg_override,
        tiempo_optimo_s = input$t_opt_override,
        delta_blando_medio_s = input$delta_bm_edit,
        delta_blando_duro_s = input$delta_bd_edit,
        cliff_blando_vueltas = input$cliff_b_edit,
        cliff_medio_vueltas = input$cliff_m_edit,
        cliff_duro_vueltas = input$cliff_d_edit
      ))
      shiny::showNotification(
        "Ajustes de neumáticos aplicados y sincronizados con Estrategia.",
        type = "message", duration = 4
      )
    })

    shiny::observeEvent(input$reset_ajustes_neum, {
      shiny::updateNumericInput(session, "deg_override", value = NA_real_)
      shiny::updateNumericInput(session, "t_opt_override", value = NA_real_)
      if (!is.null(aplicar_ajustes)) {
        aplicar_ajustes(list(
          degradacion_s_vuelta = NA_real_,
          tiempo_optimo_s = NA_real_,
          delta_blando_medio_s = CFG$delta_blando_medio_s,
          delta_blando_duro_s = CFG$delta_blando_duro_s,
          cliff_blando_vueltas = CFG$cliff_blando_vueltas,
          cliff_medio_vueltas = CFG$cliff_medio_vueltas,
          cliff_duro_vueltas = CFG$cliff_duro_vueltas
        ))
      }
      shiny::showNotification(
        "Valores restablecidos a estimación automática desde tus datos.",
        type = "message", duration = 4
      )
    })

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
      d_plot <- d
      d_plot$grupo <- if ("tipo_neumatico" %in% names(d) && !all(is.na(d$tipo_neumatico))) {
        ifelse(is.na(d$tipo_neumatico), "s/d", d$tipo_neumatico)
      } else {
        "Vueltas"
      }
      plotly::plot_ly(d_plot, x = ~vuelta, y = ~tiempo_vuelta_s, color = ~grupo,
                      type = "scatter", mode = "lines+markers",
                      line = list(width = 2), marker = list(size = 5),
                      hovertemplate = "Vuelta %{x} (%{fullData.name})<br>%{y:.3f} s<extra></extra>") |>
        aplicar_tema_plotly(
          title = list(text = "Tiempos por vuelta"),
          xaxis = list(title = "Vuelta", gridcolor = "rgba(255,255,255,.08)"),
          yaxis = list(title = "Tiempo (s)", gridcolor = "rgba(255,255,255,.08)"),
          shapes = formas
        )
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
      u <- umbral_caida()
      caida <- vuelta_caida_rendimiento(ajuste(), umbral_s = u)
      bslib::value_box(
        title = sprintf("Caída +%.2g s en la vuelta", u),
        value = if (is.na(caida)) "—" else as.character(caida),
        showcase = fontawesome::fa("circle-exclamation"),
        theme = "warning",
        shiny::p(sprintf("Vuelta del tramo donde se pierde %.2g s vs. el inicio", u))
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
      max_stint <- max(40L, max(base$vueltas_stint, na.rm = TRUE))
      base_plot <- base
      tiene_comp <- "tipo_neumatico" %in% names(base) &&
        length(unique(stats::na.omit(base$tipo_neumatico))) >= 1
      base_plot$comp <- if (tiene_comp) {
        ifelse(is.na(base$tipo_neumatico), "s/d", base$tipo_neumatico)
      } else {
        "Vueltas green"
      }
      p <- plotly::plot_ly(base_plot, x = ~vueltas_stint, y = ~tiempo_vuelta_s,
                           color = ~comp,
                           type = "scatter", mode = "markers",
                           marker = list(size = 8, opacity = 0.75),
                           hovertemplate = "Vuelta de stint %{x} (%{fullData.name})<br>%{y:.2f} s<extra></extra>")
      if (!is.null(aj$modelo)) {
        if ("tipo_neumatico" %in% aj$predictoras &&
            "tipo_neumatico" %in% names(aj$valores_referencia)) {
          niveles <- levels(aj$valores_referencia$tipo_neumatico)
          for (comp in niveles) {
            curva <- predecir_curva_degradacion(aj, seq_len(max_stint), compuesto = comp)
            p <- p |> plotly::add_lines(
              data = curva, x = ~vueltas_stint, y = ~tiempo_predicho_s,
              inherit = FALSE, line = list(width = 3),
              name = sprintf("Curva (%s)", comp),
              hovertemplate = sprintf("Stint %%{x} (%s)<br>%%{y:.2f} s<extra></extra>", comp)
            )
          }
        } else {
          curva <- predecir_curva_degradacion(aj, seq_len(max_stint))
          if (!all(is.na(curva$tiempo_predicho_s))) {
            p <- p |> plotly::add_lines(
              data = curva, x = ~vueltas_stint, y = ~tiempo_predicho_s,
              inherit = FALSE, line = list(color = "#ff6b35", width = 3),
              name = "Curva estimada",
              hovertemplate = "Vuelta de stint %{x}<br>%{y:.2f} s<extra>Estimada</extra>"
            )
          }
        }
      }
      formas <- list()
      caida <- vuelta_caida_rendimiento(aj, umbral_s = umbral_caida())
      if (!is.na(caida)) {
        formas <- list(list(type = "line", x0 = caida, x1 = caida,
                            y0 = min(base$tiempo_vuelta_s, na.rm = TRUE),
                            y1 = max(base$tiempo_vuelta_s, na.rm = TRUE),
                            line = list(color = "#2ecc71", dash = "dash", width = 2)))
      }
      p |> aplicar_tema_plotly(
        title = list(text = "Degradación de neumáticos"),
        xaxis = list(title = "Vueltas del stint", gridcolor = "rgba(255,255,255,.08)"),
        yaxis = list(title = "Tiempo de vuelta (s)", gridcolor = "rgba(255,255,255,.08)"),
        hovermode = "closest",
        shapes = formas
      )
    })

    output$grafico_tiempo_optimo <- plotly::renderPlotly({
      p <- parametros()
      mp <- p$modelo
      peso <- if (is.na(mp$peso_auto_piloto_kg)) CFG$peso_auto_piloto_kg else mp$peso_auto_piloto_kg
      t_opt <- if (is.na(mp$tiempo_optimo_s)) p$tiempo_base else mp$tiempo_optimo_s
      cargas <- sort(unique(pmin(c(0, 25, 50, 75, 100), p$capacidad_l)), decreasing = TRUE)
      etiquetas_carga <- sprintf("%g l", cargas)
      max_stint <- max(40L, max(p$datos$vueltas_stint, na.rm = TRUE))
      stint <- seq_len(max_stint)
      marcos <- lapply(seq_along(cargas), function(i) {
        carga <- cargas[i]
        data.frame(
          vueltas_stint = stint,
          tiempo_s = tiempo_vuelta_modelo(
            carga, stint, peso, mp$densidad_gasolina_kg_l, mp$exponente_peso,
            tiempo_optimo_s = t_opt, degradacion_s_vuelta = mp$degradacion_s_vuelta
          ),
          carga = factor(etiquetas_carga[i], levels = etiquetas_carga),
          stringsAsFactors = FALSE
        )
      })
      datos_curvas <- do.call(rbind, marcos)
      plotly::plot_ly(datos_curvas, x = ~vueltas_stint, y = ~tiempo_s, color = ~carga,
                      type = "scatter", mode = "lines", line = list(width = 3),
                      hovertemplate = "Stint %{x} · %{fullData.name}<br>%{y:.2f} s<extra></extra>") |>
        aplicar_tema_plotly(
          title = list(text = "Impacto del peso de gasolina y desgaste en el tiempo de vuelta"),
          xaxis = list(title = "Vueltas del stint", gridcolor = "rgba(255,255,255,.08)"),
          yaxis = list(title = "Tiempo de vuelta estimado (s)", gridcolor = "rgba(255,255,255,.08)"),
          legend = list(title = list(text = "Gasolina a bordo")),
          hovermode = "x unified"
        )
    })

    output$tabla_coeficientes <- shiny::renderTable({
      aj <- ajuste()
      if (is.null(aj$modelo)) {
        return(data.frame(
          Factor = "—",
          "Valor (s)" = "—",
          "Qué significa" = aj$mensaje,
          check.names = FALSE, stringsAsFactors = FALSE
        ))
      }
      coefs <- stats::coef(aj$modelo)
      # Nivel base del factor `tipo_neumatico` en lm() (primer nivel alfabético)
      comp_base <- NULL
      if (!is.null(aj$modelo$xlevels$tipo_neumatico)) {
        comp_base <- aj$modelo$xlevels$tipo_neumatico[1]
      }

      etiquetar <- function(nm, val) {
        if (nm == "(Intercept)") {
          desc <- if (!is.null(comp_base)) {
            sprintf("Tiempo base estimado (%s, goma nueva)", comp_base)
          } else {
            "Tiempo base estimado (goma nueva)"
          }
          return(c("Tiempo base", desc))
        }
        if (nm == "vueltas_stint") {
          lbl <- if (!is.null(comp_base)) {
            sprintf("Desgaste por vuelta (%s)", comp_base)
          } else {
            "Desgaste por vuelta"
          }
          return(c(lbl, sprintf("%+.3f s por cada vuelta del tramo", val)))
        }
        if (nm == "temperatura_pista") {
          return(c("Temperatura de pista",
                   sprintf("%+.3f s por cada +1 °C del asfalto", val)))
        }
        if (grepl("^tipo_neumatico", nm)) {
          comp <- sub("^tipo_neumatico", "", nm)
          ref <- if (!is.null(comp_base)) comp_base else "referencia"
          return(c(
            sprintf("Ritmo inicial · %s", etiqueta_compuesto(comp)),
            sprintf("%+.3f s frente a %s al empezar el tramo", val, ref)
          ))
        }
        if (grepl("^vueltas_stint:tipo_neumatico", nm)) {
          comp <- sub("^vueltas_stint:tipo_neumatico", "", nm)
          ref <- if (!is.null(comp_base)) comp_base else "referencia"
          dir <- if (is.na(val)) {
            "sin datos suficientes"
          } else if (val < 0) {
            sprintf("%.3f s/vuelta menos desgaste que %s", abs(val), ref)
          } else {
            sprintf("%.3f s/vuelta más desgaste que %s", abs(val), ref)
          }
          return(c(sprintf("Diferencia de desgaste · %s", etiqueta_compuesto(comp)), dir))
        }
        c(gsub("_", " ", gsub(":", " × ", nm, fixed = TRUE), fixed = TRUE),
          sprintf("%+.3f s por unidad", val))
      }

      filas <- mapply(etiquetar, names(coefs), unname(coefs), SIMPLIFY = FALSE)
      data.frame(
        Factor = vapply(filas, `[[`, character(1), 1),
        "Valor (s)" = sprintf("%.3f", unname(coefs)),
        "Qué significa" = vapply(filas, `[[`, character(1), 2),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE)

    output$tabla_compuestos <- shiny::renderTable({
      pc <- ajuste()$por_compuesto
      if (is.null(pc) || nrow(pc) == 0) return(NULL)
      data.frame(
        Neumático = vapply(pc$compuesto, etiqueta_compuesto, character(1)),
        Vueltas = pc$n_obs,
        "Desgaste (s/vuelta)" = sprintf("%.3f", pc$degradacion_s_vuelta),
        "Ajuste (R²)" = sprintf("%.2f", pc$r2),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE)

    output$texto_neumaticos <- shiny::renderUI({
      aj <- ajuste()
      if (is.null(aj$modelo)) {
        return(shiny::tags$p(class = "text-warning", aj$mensaje,
                             sprintf(" Se necesitan al menos %d vueltas green con los predictores disponibles.",
                                     CFG$min_obs_regresion)))
      }
      u <- umbral_caida()
      caida <- vuelta_caida_rendimiento(aj, umbral_s = u)
      shiny::tags$div(
        shiny::tags$p(aj$mensaje),
        shiny::tags$div(
          class = "recomendacion",
          shiny::tags$strong("Recomendación: "),
          if (is.na(caida)) {
            sprintf("con el umbral de +%.2g s el neumático llega al final del tramo sin caída crítica en %d vueltas.",
                    u, CFG$max_vueltas_curva)
          } else {
            sprintf("el rendimiento cae +%.2g s hacia la vuelta %d del tramo: planificar el cambio antes de ese punto.",
                    u, caida)
          }
        )
      )
    })
  })
}
