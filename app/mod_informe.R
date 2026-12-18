# Módulo de la vista Informe: resumen de carrera y generación del PDF.
#
# La generación corre en segundo plano (callr) para no bloquear la sesión:
# el botón lanza el proceso, la UI consulta su estado con reactivePoll y la
# descarga solo aparece cuando el PDF existe.

mod_informe_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::nav_panel(
    title = "Informe",
    icon = fontawesome::fa("file-pdf"),
    bslib::card(
      bslib::card_header(fontawesome::fa("flag-checkered"), " Resumen de la carrera"),
      shiny::tags$div(class = "table-responsive", shiny::tableOutput(ns("tabla_resumen")))
    ),
    bslib::card(
      shiny::actionButton(ns("generar_pdf"), "Generar informe PDF (Quarto)",
                          icon = fontawesome::fa("file-arrow-down"),
                          class = "btn-primary btn-lg w-100"),
      shiny::uiOutput(ns("estado_informe")),
      shiny::uiOutput(ns("boton_descarga")),
      shiny::helpText("El PDF se genera con Quarto desde reports/informe-post-carrera.qmd ",
                      "en un proceso aparte y queda listo para enviar al equipo. ",
                      "Requiere Quarto + LaTeX (TinyTeX).")
    )
  )
}

mod_informe_server <- function(id, parametros, raiz, duelo = NULL) {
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

      m <- p$modelo
      sc <- p$sc
      # Quarto recibe todo como texto: nada de NA (romperían el .qmd).
      parametros_qmd <- list(
        laps_path = normalizePath(rds, winslash = "/"),
        capacidad_l = p$capacidad_l,
        consumo_l_vuelta = p$consumo,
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
        tiempo_optimo_s = if (is.na(m$tiempo_optimo_s)) num_input(p$tiempo_base, 90) else m$tiempo_optimo_s,
        degradacion_s_vuelta = num_input(m$degradacion_s_vuelta, 0)
      )

      # Resumen del duelo para el PDF: se calcula aquí (en la app) y el .qmd
      # solo lo presenta. Si algo falla, el informe sale sin esa sección.
      resumen_duelo <- tryCatch({
        if (is.null(duelo)) {
          NULL
        } else {
          args <- duelo()
          args$n_sim <- NULL
          args$semilla <- NULL
          do.call(simular_duelo, c(args, list(n_sim = 300)))
        }
      }, error = function(e) NULL)
      if (!is.null(resumen_duelo)) {
        parametros_qmd$duelo_rival_ritmo <- duelo()$rival$ritmo_s
        parametros_qmd$duelo_prob_delante <- resumen_duelo$prob_objetivo
        parametros_qmd$duelo_prob_ic_inf <- resumen_duelo$prob_objetivo_ic_inf
        parametros_qmd$duelo_prob_ic_sup <- resumen_duelo$prob_objetivo_ic_sup
        parametros_qmd$duelo_vueltas_detras <- resumen_duelo$vueltas_detras_mediana
        parametros_qmd$duelo_tiempo_perdido <- resumen_duelo$tiempo_perdido_medio_s
        parametros_qmd$duelo_gap_final <- resumen_duelo$gap_final_mediano_s
      }

      proceso(iniciar_informe_pdf(raiz, qmd, parametros_qmd, salida))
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
        vacio = shiny::helpText("Aún no has generado el informe en esta sesión."),
        corriendo = shiny::tags$div(class = "alert alert-info py-2 mt-2",
                                    fontawesome::fa("spinner"),
                                    " Generando el PDF en segundo plano..."),
        error = shiny::tags$div(class = "alert alert-danger py-2 mt-2",
                                "No se pudo generar el PDF. ",
                                shiny::tags$pre(class = "small mb-0", e$mensaje)),
        listo = shiny::tags$div(class = "alert alert-success py-2 mt-2",
                                fontawesome::fa("circle-check"),
                                " Informe listo.")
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
