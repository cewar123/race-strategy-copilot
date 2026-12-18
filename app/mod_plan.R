# Módulo «Tu plan de paradas»: permite editar n.º de paradas, vueltas,
# modo de repostaje (lleno / justo / litros manuales) y compuesto por stint.
# La construcción/validación pura vive en R/plan.R (`construir_plan()`).

mod_plan_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::sliderInput(ns("n_paradas_plan"), "¿Cuántas veces vas a parar en boxes?",
                       min = 0, max = CFG$max_paradas_plan, value = 2, step = 1),
    shiny::radioButtons(
      ns("modo_repostaje"), "¿Cuánta gasolina cargas en cada parada?",
      choices = c("Lleno hasta arriba" = "lleno",
                  "Solo la necesaria" = "justo",
                  "Yo elijo los litros" = "manual"),
      selected = "lleno", inline = TRUE
    ),
    shiny::helpText("«Solo la necesaria» carga lo justo para llegar a la siguiente parada: ",
                    "el coche pesa menos y va más rápido, pero con menos margen."),
    shiny::uiOutput(ns("plan_inputs_ui")),
    shiny::actionButton(ns("reset_plan"), "Restablecer plan",
                        icon = fontawesome::fa("rotate-left"),
                        class = "btn-outline-light btn-sm w-100 mb-2")
  )
}

ui_resumen_plan <- function(pl, reserva) {
  if (!isTRUE(pl$valido)) {
    return(shiny::tags$p(class = "small text-danger mb-2",
                         fontawesome::fa("triangle-exclamation"),
                         paste0(" ", pl$mensaje)))
  }
  r <- pl$detalle$resumen
  s <- pl$detalle$segmentos
  stints <- paste(sprintf("Tramo %d: %d vueltas", s$stint, s$vueltas), collapse = " · ")
  cargas <- pl$detalle$cargas_efectivas_l
  info_cargas <- if (length(cargas) > 0) {
    sprintf("Cargas en boxes: %s litros", paste(round(cargas), collapse = " / "))
  } else NULL
  aviso_cap <- if (isTRUE(r$excede_capacidad)) {
    shiny::tags$span(class = "text-warning d-block",
                     "Has pedido más litros de los que caben: se llena hasta arriba.")
  }
  clase <- if (r$factible) "small text-success mb-2" else "small text-danger mb-2"
  estado <- if (r$factible) {
    sprintf("✔ Te alcanza la gasolina (lo mínimo que te queda: %.1f l).", r$combustible_minimo_l)
  } else {
    sprintf("✖ No te alcanza: bajarías a %.1f l (tu mínimo de seguridad es %g l). Añade una parada o carga más.",
            r$combustible_minimo_l, reserva)
  }
  shiny::tags$div(
    class = clase,
    shiny::tags$strong(class = "d-block", estado),
    shiny::tags$span(class = "d-block", stints),
    if (!is.null(info_cargas)) shiny::tags$span(class = "d-block", info_cargas),
    aviso_cap
  )
}

mod_plan_server <- function(id, parametros, vueltas_totales, capacidad_l,
                            compuestos_disponibles, aplicar = shiny::reactiveVal(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    estado <- shiny::reactiveValues(n = NULL, vueltas = NULL, ver = 0L)
    sugerencia <- shiny::reactiveVal(NULL)
    version_aplicar <- shiny::reactiveVal(0L)

    shiny::observeEvent(aplicar(), {
      a <- aplicar()
      shiny::req(a)
      sugerencia(a)
      # Incrementar `version_aplicar` garantiza que `plan_inputs_ui` siempre se
      # invalide y aplique paradas/compuestos incluso si `n_paradas` y
      # `modo_repostaje` ya coincidían con los actuales.
      version_aplicar(version_aplicar() + 1L)
      shiny::updateSliderInput(session, "n_paradas_plan", value = a$n_paradas)
      shiny::updateRadioButtons(session, "modo_repostaje", selected = a$modo_repostaje)
    })

    shiny::observeEvent(input$reset_plan, {
      estado$n <- NULL
      estado$vueltas <- NULL
      sugerencia(NULL)
      version_aplicar(version_aplicar() + 1L)
      shiny::updateSliderInput(session, "n_paradas_plan", value = 2)
      shiny::updateRadioButtons(session, "modo_repostaje", selected = "lleno")
    })

    output$plan_inputs_ui <- shiny::renderUI({
      n <- as.integer(num_input(input$n_paradas_plan, 0))
      vueltas <- vueltas_totales()
      capacidad <- capacidad_l()
      disponibles <- compuestos_disponibles()
      ver_ap <- version_aplicar()
      sin_paradas <- n == 0
      defecto <- paradas_equilibradas(vueltas, n)
      manual <- identical(input$modo_repostaje, "manual")
      anteriores <- c(0, defecto[-length(defecto)])

      sug <- shiny::isolate(sugerencia())
      usar_sug <- !is.null(sug) && identical(as.integer(sug$n_paradas), n) &&
        length(sug$paradas) == n
      if (usar_sug) sugerencia(NULL)

      cambio_estructura <- !identical(estado$n, n) || !identical(estado$vueltas, vueltas) ||
        (!identical(estado$ver, ver_ap) && is.null(sug))
      estado$n <- n
      estado$vueltas <- vueltas
      estado$ver <- ver_ap

      # Al aplicar una sugerencia o cambiar estructura, prevalece el valor nuevo
      # frente al input previo en `isolate()`.
      valor_actual <- function(id, defecto_valor) {
        if (usar_sug || cambio_estructura) return(defecto_valor)
        v <- shiny::isolate(input[[id]])
        if (is.null(v) || is.na(v)) defecto_valor else v
      }

      consumo_defecto <- shiny::isolate(parametros()$consumo)
      filas <- lapply(seq_len(n), function(i) {
        lap_defecto <- if (usar_sug) sug$paradas[i] else defecto[i]
        lap <- shiny::numericInput(
          ns(paste0("parada_lap_", i)), sprintf("Parada %d (al acabar la vuelta)", i),
          value = valor_actual(paste0("parada_lap_", i), lap_defecto), min = 1,
          max = max(1, vueltas - 1), step = 1, width = "100%"
        )
        if (manual) {
          carga_defecto <- round(min(capacidad, consumo_defecto * (defecto[i] - anteriores[i])))
          if (usar_sug && length(sug$repostajes_l) >= i && !is.na(sug$repostajes_l[i])) {
            carga_defecto <- sug$repostajes_l[i]
          }
          carga <- shiny::numericInput(
            ns(paste0("repostaje_litros_", i)), "Litros a cargar",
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
            ns(id), sprintf("Tramo %d", i),
            choices = stats::setNames(disponibles, vapply(disponibles, etiqueta_compuesto, character(1))),
            selected = valor_comp(id), width = "100%"
          )
        )
      })
      shiny::tags$div(
        if (sin_paradas) {
          shiny::tags$p(class = "text-muted mb-1",
                        "Sin paradas: correrás toda la carrera con la gasolina de salida.")
        },
        filas,
        shiny::tags$p(class = "small text-muted mb-1 mt-1", "Neumático en cada tramo:"),
        shiny::tags$div(class = "row", selects)
      )
    })

    shiny::reactive({
      p <- parametros()
      n <- as.integer(num_input(input$n_paradas_plan, 0))
      defecto <- paradas_equilibradas(p$vueltas_totales, n)
      laps <- if (n == 0) integer(0) else vapply(seq_len(n), function(i) {
        v <- num_input(input[[paste0("parada_lap_", i)]], defecto[i])
        # Durante transiciones de vueltas_totales (ej. de 120v a 60v), acota al rango válido
        # si aún está pendiente el refresco del input desde el cliente.
        round(min(max(1, v), max(1, p$vueltas_totales - 1L)))
      }, numeric(1))

      cargas <- NULL
      if (identical(input$modo_repostaje, "manual") && n > 0) {
        anteriores <- c(0, defecto[-length(defecto)])
        cargas <- vapply(seq_len(n), function(i) {
          sug_carga <- round(min(p$capacidad_l, p$consumo * (defecto[i] - anteriores[i])))
          max(0, num_input(input[[paste0("repostaje_litros_", i)]], sug_carga))
        }, numeric(1))
      }

      disponibles <- p$compuestos_disponibles
      defecto_comp <- if ("medio" %in% disponibles) "medio" else disponibles[1]
      nombres_comp <- vapply(seq_len(n + 1), function(i) {
        v <- input[[paste0("compuesto_stint_", i)]]
        if (is.null(v) || is.na(v) || !v %in% disponibles) defecto_comp else v
      }, character(1))

      pc <- p$compuestos
      pl <- construir_plan(
        vueltas_totales = p$vueltas_totales,
        capacidad_l = p$capacidad_l,
        consumo_l_vuelta = p$consumo,
        paradas = laps,
        repostajes_l = cargas,
        modo_repostaje = num_input(input$modo_repostaje, "lleno"),
        compuestos_nombres = nombres_comp,
        degradacion_s_vuelta = p$modelo$degradacion_s_vuelta,
        params_compuestos = list(
          delta_blando_medio_s = pc$delta_blando_medio_s,
          delta_blando_duro_s = pc$delta_blando_duro_s,
          factor_degradacion_blando = pc$factor_degradacion_blando,
          factor_degradacion_duro = pc$factor_degradacion_duro,
          cliff_blando_vueltas = pc$cliff_blando_vueltas,
          cliff_medio_vueltas = pc$cliff_medio_vueltas,
          cliff_duro_vueltas = pc$cliff_duro_vueltas
        ),
        reserva_l = p$reserva_l,
        perdida_parada_s = p$perdida_parada_s,
        tiempo_extra_parada_s = p$extra_parada_s,
        combustible_inicial_l = p$combustible_inicial_l
      )
      pl$clave <- clave_plan(pl)
      pl
    })
  })
}
