# Módulo de la vista Informe: resumen de carrera y generación del informe
# en HTML instantáneo (cero dependencias externas) o PDF (Quarto en callr).

mod_informe_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::nav_panel(
    title = "Informe",
    icon = fontawesome::fa("file-pdf"),
    bslib::card(
      bslib::card_header(fontawesome::fa("flag-checkered"), " Resumen de la carrera"),
      shiny::tags$div(class = "table-responsive", shiny::tableOutput(ns("tabla_resumen")))
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header(fontawesome::fa("globe"), " Informe rápido en HTML"),
        shiny::downloadButton(ns("descargar_html"), "Descargar informe HTML",
                              class = "btn-success btn-lg w-100"),
        shiny::helpText("Se genera al instante y se abre en cualquier navegador sin instalar ",
                        "nada extra. Incluye tu plan personalizado, tablas y gráficos listos para compartir.")
      ),
      bslib::card(
        bslib::card_header(fontawesome::fa("file-pdf"), " Informe en PDF (Quarto)"),
        shiny::actionButton(ns("generar_pdf"), "Generar informe PDF",
                            icon = fontawesome::fa("file-arrow-down"),
                            class = "btn-primary btn-lg w-100"),
        shiny::uiOutput(ns("estado_informe")),
        shiny::uiOutput(ns("boton_descarga")),
        shiny::helpText("Genera un documento PDF listo para imprimir o enviar al equipo. ",
                        "Requiere tener Quarto y LaTeX (TinyTeX) instalados en el equipo.")
      ),
      fill = FALSE
    )
  )
}

mod_informe_server <- function(id, parametros, plan = NULL, raiz, duelo = NULL) {
  shiny::moduleServer(id, function(input, output, session) {

    output$tabla_resumen <- shiny::renderTable({
      r <- resumen_carrera(parametros()$datos)
      data.frame(
        Indicador = c("Vueltas registradas", "Coches", "Carreras", "Mejor vuelta (s)",
                      "Tiempo total (m:ss)", "Consumo estimado (l/vuelta)",
                      "Temperatura media de pista (°C)", "Vueltas bajo SC/VSC"),
        Valor = c(r$n_vueltas, r$n_coches, r$n_carreras, round(r$mejor_vuelta_s, 3),
                  formatear_tiempo(unname(r$tiempo_total_s[1])),
                  ifelse(is.na(r$consumo_estimado_l_vuelta), "s/d",
                         round(r$consumo_estimado_l_vuelta, 3)),
                  ifelse(is.na(r$temperatura_media_c), "s/d",
                         round(r$temperatura_media_c, 1)),
                  r$vueltas_sc),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE)

    # Construye la lista común de parámetros para HTML y PDF, manteniendo
    # fidelidad con el modelo de la app (sin doble conteo de peso) e
    # incluyendo el plan personalizado si es válido.
    armar_parametros_informe <- function(laps_path = NULL) {
      p <- parametros()
      m <- p$modelo
      sc <- p$sc
      pl <- if (!is.null(plan)) plan() else NULL
      out <- list(
        laps_path = laps_path,
        capacidad_l = p$capacidad_l,
        combustible_inicial_l = p$combustible_inicial_l,
        consumo_l_vuelta = p$consumo,
        vueltas_totales = p$vueltas_totales,
        perdida_parada_s = p$perdida_parada_s,
        sc_cada_n_vueltas = 1 / sc$tasa,
        sc_duracion_media_vueltas = sc$duracion_media,
        sc_penalizacion_s_por_vuelta = sc$penalizacion,
        sc_factor_consumo = sc$factor_consumo,
        perdida_parada_sc_s = sc$perdida_parada_s,
        reserva_l = p$reserva_l,
        tiempo_extra_parada_s = p$extra_parada_s,
        peso_auto_piloto_kg = if (is.na(m$peso_auto_piloto_kg)) CFG$peso_auto_piloto_kg else m$peso_auto_piloto_kg,
        densidad_gasolina_kg_l = m$densidad_gasolina_kg_l,
        exponente_peso = m$exponente_peso,
        tiempo_optimo_s = m$tiempo_optimo_s,
        degradacion_s_vuelta = num_input(m$degradacion_s_vuelta, 0),
        n_sim = p$n_sim
      )
      if (!is.null(pl) && isTRUE(pl$valido)) {
        out$plan_modo_repostaje <- pl$modo_repostaje
        out$plan_paradas <- paste(pl$paradas, collapse = ",")
        out$plan_compuestos <- paste(pl$nombres_compuestos, collapse = ",")
        if (!is.null(pl$repostajes_l) && length(pl$repostajes_l) > 0) {
          out$plan_repostajes_l <- paste(pl$repostajes_l, collapse = ",")
        }
      }
      out
    }

    output$descargar_html <- shiny::downloadHandler(
      filename = function() sprintf("informe-post-carrera-%s.html", format(Sys.Date(), "%Y%m%d")),
      content = function(ruta_salida) {
        p <- parametros()
        params_inf <- armar_parametros_informe()
        resumen_duelo <- tryCatch({
          if (is.null(duelo)) {
            NULL
          } else {
            args <- duelo()
            args$n_sim <- 250
            args$semilla <- CFG$semilla
            res_d <- do.call(simular_duelo, args)
            res_d$rival_ritmo <- args$rival$ritmo_s
            res_d
          }
        }, error = function(e) NULL)
        generar_informe_html(p$datos, params_inf, salida = ruta_salida, duelo = resumen_duelo)
      }
    )

    dir_trabajo <- file.path(tempdir(), paste0("informe-shiny-", session$token))
    dir.create(dir_trabajo, showWarnings = FALSE, recursive = TRUE)
    session$onSessionEnded(function() unlink(dir_trabajo, recursive = TRUE))

    proceso <- shiny::reactiveVal(NULL)
    salida_pdf <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$generar_pdf, {
      p <- parametros()
      anterior <- proceso()
      if (!is.null(anterior) && anterior$is_alive()) anterior$kill()
      salida_pdf(NULL)
      unlink(list.files(dir_trabajo, full.names = TRUE), recursive = TRUE)

      rds <- file.path(dir_trabajo, "laps.rds")
      saveRDS(p$datos, rds)
      salida <- file.path(dir_trabajo, "informe-post-carrera.pdf")
      qmd <- normalizePath(file.path(raiz, "reports", "informe-post-carrera.qmd"),
                           winslash = "/", mustWork = TRUE)

      parametros_qmd <- armar_parametros_informe(
        laps_path = normalizePath(rds, winslash = "/")
      )
      duelo_args <- tryCatch(if (is.null(duelo)) NULL else duelo(), error = function(e) NULL)

      proceso(iniciar_informe_pdf(raiz, qmd, parametros_qmd, salida, duelo_args = duelo_args))
      salida_pdf(salida)
    })

    estado <- shiny::reactivePoll(
      400, session,
      checkFunc = function() {
        pr <- proceso()
        if (is.null(pr)) return("vacio")
        if (pr$is_alive()) return("corriendo")
        paste0("fin-", pr$get_exit_status())
      },
      valueFunc = function() {
        pr <- proceso()
        if (is.null(pr)) return(list(estado = "vacio"))
        if (pr$is_alive()) return(list(estado = "corriendo"))
        if (pr$get_exit_status() != 0) {
          return(list(estado = "error",
                      mensaje = paste(utils::tail(pr$read_error(), 20), collapse = "\n")))
        }
        list(estado = "listo")
      }
    )

    output$estado_informe <- shiny::renderUI({
      e <- estado()
      switch(e$estado,
        vacio = shiny::helpText("Aún no has generado el PDF en esta sesión."),
        corriendo = shiny::tags$div(class = "alert alert-info py-2 mt-2",
                                    fontawesome::fa("spinner"),
                                    " Generando el PDF en segundo plano..."),
        error = shiny::tags$div(class = "alert alert-danger py-2 mt-2",
                                "No se pudo generar el PDF. ",
                                shiny::tags$pre(class = "small mb-0", e$mensaje)),
        listo = shiny::tags$div(class = "alert alert-success py-2 mt-2",
                                fontawesome::fa("circle-check"),
                                " Informe PDF listo.")
      )
    })

    output$boton_descarga <- shiny::renderUI({
      e <- estado()
      if (!identical(e$estado, "listo")) return(NULL)
      shiny::downloadButton(session$ns("descargar_pdf"), "Descargar informe PDF",
                            class = "btn-success btn-lg w-100 mt-2")
    })

    output$descargar_pdf <- shiny::downloadHandler(
      filename = function() "informe-post-carrera.pdf",
      content = function(ruta_salida) {
        pdf <- salida_pdf()
        if (is.null(pdf) || !file.exists(pdf)) {
          stop("El informe aún no está listo: genéralo primero.")
        }
        ok <- file.copy(pdf, ruta_salida, overwrite = TRUE)
        if (!isTRUE(ok)) stop("No se pudo copiar el PDF generado.")
      }
    )
  })
}
