# Módulo del plan de paradas personalizado.
#
# Es dueño de los inputs dinámicos (n.º de paradas, vuelta de cada parada,
# litros manuales y compuesto por stint) y devuelve el plan ya construido y
# validado (`plan()`). El resumen visual se renderiza fuera del módulo para
# conservar el orden actual del sidebar.

mod_plan_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::sliderInput(ns("n_paradas_plan"), "N.º de paradas",
                       min = 0, max = CFG$max_paradas_plan, value = 2, step = 1),
    shiny::radioButtons(ns("modo_repostaje"), "Repostaje de tu plan",
                        choices = c("Tanque lleno" = "lleno",
                                    "Justo por stint" = "justo",
                                    "Litros manuales" = "manual"),
                        selected = "lleno", inline = TRUE),
    shiny::helpText("«Justo por stint»: carga solo lo del siguiente stint (+ margen de seguridad) ",
                    "y llegas a cada parada/meta casi en vacío."),
    shiny::uiOutput(ns("plan_inputs_ui")),
    shiny::actionButton(ns("reset_plan"), "Restablecer plan",
                        icon = fontawesome::fa("rotate-left"),
                        class = "btn-outline-secondary btn-sm mt-1")
  )
}

# Alerta con el resumen del plan (fuera del módulo, en el sidebar).
ui_resumen_plan <- function(plan, reserva) {
  if (!isTRUE(plan$valido)) {
    return(shiny::tags$div(
      class = "alert alert-danger py-2 mb-0",
      fontawesome::fa("triangle-exclamation"),
      sprintf(" Plan no válido: %s Revisa las vueltas de parada.", plan$mensaje)
    ))
  }
  d <- plan$detalle
  r <- d$resumen
  segmentos_txt <- paste(
    sprintf("%dv / %.1f l", d$segmentos$vueltas, d$segmentos$consumo_l),
    collapse = " → "
  )
  estado_txt <- if (r$factible && !isTRUE(r$excede_capacidad)) {
    sprintf("Factible con margen de %.1f l", reserva)
  } else if (r$factible) {
    "Factible, pero una carga supera el tanque (se llenará hasta arriba)"
  } else {
    sprintf("No factible: baja del margen de %.1f l", reserva)
  }
  shiny::tags$div(
    class = ifelse(r$factible && !isTRUE(r$excede_capacidad),
                   "alert alert-success py-2 mb-0",
                   "alert alert-warning py-2 mb-0"),
    sprintf("Stints: %s · %s · Combustible mínimo: %.1f l · %s",
            segmentos_txt,
            paste0("Compuestos: ", paste(plan$nombres_compuestos, collapse = " → ")),
            r$combustible_minimo_l, estado_txt)
  )
}

mod_plan_server <- function(id, parametros, vueltas_totales, capacidad_l,
                            compuestos_disponibles, aplicar = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Estado que decide si al re-renderizar mandan los valores por defecto
    # (cambió n.º de paradas/vueltas) o lo ya tecleado (cambió otra cosa).
    estado <- shiny::reactiveValues(n = NULL, vueltas = NULL)
    # Recomendación pendiente de volcar en los inputs (la pone Estrategia).
    sugerencia <- shiny::reactiveVal(NULL)

    shiny::observeEvent(aplicar(), {
      a <- aplicar()
      shiny::req(a)
      sugerencia(a)
      shiny::updateSliderInput(session, "n_paradas_plan", value = a$n_paradas)
      shiny::updateRadioButtons(session, "modo_repostaje", selected = a$modo_repostaje)
    })

    # Restablece el plan a los valores por defecto. Poner estado$n a NULL
    # invalida el renderUI y hace que el próximo render use los defaults.
    shiny::observeEvent(input$reset_plan, {
      estado$n <- NULL
      estado$vueltas <- NULL
      shiny::updateSliderInput(session, "n_paradas_plan", value = 2)
      shiny::updateRadioButtons(session, "modo_repostaje", selected = "lleno")
    })

    output$plan_inputs_ui <- shiny::renderUI({
      n <- as.integer(num_input(input$n_paradas_plan, 0))
      vueltas <- vueltas_totales()
      capacidad <- capacidad_l()
      disponibles <- compuestos_disponibles()
      sin_paradas <- n == 0
      defecto <- paradas_equilibradas(vueltas, n)
      manual <- identical(input$modo_repostaje, "manual")
      anteriores <- c(0, defecto[-length(defecto)])
      cambio_estructura <- !identical(estado$n, n) || !identical(estado$vueltas, vueltas)
      estado$n <- n
      estado$vueltas <- vueltas
      # isolate(): leer estos inputs al renderizar sin suscribirse a ellos;
      # si no, cada edición recrea la UI (pierde foco y salta el scroll).
      valor_actual <- function(id, defecto_valor) {
        if (cambio_estructura) return(defecto_valor)
        v <- shiny::isolate(input[[id]])
        if (is.null(v) || is.na(v)) defecto_valor else v
      }

      sug <- shiny::isolate(sugerencia())
      usar_sug <- !is.null(sug) && identical(as.integer(sug$n_paradas), n) &&
        length(sug$paradas) == n
      if (usar_sug) sugerencia(NULL)

      consumo_defecto <- shiny::isolate(parametros()$consumo)
      filas <- lapply(seq_len(n), function(i) {
        lap_defecto <- if (usar_sug) sug$paradas[i] else defecto[i]
        lap <- shiny::numericInput(
          paste0("parada_lap_", i), sprintf("Parada %d tras la vuelta", i),
          value = valor_actual(paste0("parada_lap_", i), lap_defecto), min = 1,
          max = max(1, vueltas - 1), step = 1, width = "100%"
        )
        if (manual) {
          carga_defecto <- round(min(capacidad, consumo_defecto * (defecto[i] - anteriores[i])))
          if (usar_sug && length(sug$repostajes_l) >= i && !is.na(sug$repostajes_l[i])) {
            carga_defecto <- sug$repostajes_l[i]
          }
          carga <- shiny::numericInput(
            paste0("repostaje_litros_", i), "Litros a cargar",
            value = valor_actual(paste0("repostaje_litros_", i), carga_defecto),
            min = 0, max = capacidad, step = 1, width = "100%"
          )
          bslib::layout_columns(col_widths = c(6, 6), lap, carga, fill = FALSE)
        } else {
          lap
        }
      })

      valor_comp <- function(id) {
        defecto_comp <- if ("medio" %in% disponibles) "medio" else disponibles[1]
        if (usar_sug && length(sug$compuestos) >= 1) {
          i <- as.integer(sub(".*_", "", id))
          if (i <= length(sug$compuestos) && sug$compuestos[i] %in% disponibles) {
            return(sug$compuestos[i])
          }
        }
        if (cambio_estructura) return(defecto_comp)
        v <- shiny::isolate(input[[id]])
        if (is.null(v) || is.na(v) || !v %in% disponibles) defecto_comp else v
      }
      selects <- lapply(seq_len(n + 1), function(i) {
        id <- paste0("compuesto_stint_", i)
        shiny::tags$div(
          class = "col-6",
          shiny::selectInput(
            id, sprintf("Stint %d", i),
            choices = stats::setNames(disponibles, vapply(disponibles, etiqueta_compuesto, character(1))),
            selected = valor_comp(id), width = "100%"
          )
        )
      })
      shiny::tags$div(
        if (sin_paradas) {
          shiny::tags$p(class = "text-muted mb-1",
                        "Sin paradas: todo el tanque para la carrera completa.")
        },
        filas,
        shiny::tags$p(class = "small text-muted mb-1 mt-1", "Compuesto por stint:"),
        shiny::tags$div(class = "row", selects)
      )
    })

    shiny::reactive({
      p <- parametros()
      n <- as.integer(num_input(input$n_paradas_plan, 0))
      defecto <- paradas_equilibradas(p$vueltas_totales, n)
      laps <- if (n == 0) integer(0) else vapply(seq_len(n), function(i) {
        round(num_input(input[[paste0("parada_lap_", i)]], defecto[i]))
      }, numeric(1))

      cargas <- NULL
      if (identical(input$modo_repostaje, "manual") && n > 0) {
        anteriores <- c(0, defecto[-length(defecto)])
        cargas <- vapply(seq_len(n), function(i) {
          v <- input[[paste0("repostaje_litros_", i)]]
          if (is.null(v)) {
            # Aún sin sincronizar desde el cliente: estimación por defecto.
            min(p$capacidad_l, p$consumo * (defecto[i] - anteriores[i]))
          } else if (is.na(v)) {
            0  # campo vaciado a mano = sin carga en esa parada
          } else {
            v
          }
        }, numeric(1))
      }

      nombres_comp <- vapply(seq_len(n + 1), function(i) {
        v <- input[[paste0("compuesto_stint_", i)]]
        if (is.null(v) || is.na(v) || !v %in% compuestos_predefinidos()$nombre) "medio" else v
      }, character(1))

      plan <- construir_plan(
        p$vueltas_totales, p$capacidad_l, p$consumo,
        paradas = laps, repostajes_l = cargas,
        modo_repostaje = num_input(input$modo_repostaje, "lleno"),
        compuestos_nombres = nombres_comp,
        degradacion_s_vuelta = p$modelo$degradacion_s_vuelta,
        params_compuestos = p$compuestos,
        reserva_l = p$reserva_l,
        perdida_parada_s = p$perdida_parada_s,
        tiempo_extra_parada_s = p$extra_parada_s
      )
      plan$clave <- clave_plan(plan)
      plan
    })
  })
}
