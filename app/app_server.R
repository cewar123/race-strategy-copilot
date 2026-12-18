# Servidor de la app: estado compartido (datos, parámetros, modelo) y
# orquestación de los módulos. Cada vista vive en su propio mod_*.R.

server <- function(input, output, session) {

  # --- Archivo subido vs demo (permite limpiar el archivo sin recargar) ----
  archivo_activo <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$archivo, {
    archivo_activo(input$archivo)
  })
  shiny::observeEvent(input$limpiar_archivo, {
    archivo_activo(NULL)
  })

  output$ui_limpiar_archivo <- shiny::renderUI({
    if (is.null(archivo_activo())) return(NULL)
    shiny::actionButton("limpiar_archivo", "Volver a carreras de ejemplo",
                        icon = fontawesome::fa("xmark"),
                        class = "btn-outline-light btn-sm w-100 mb-2")
  })

  # El selector de ejemplos se oculta cuando el usuario sube su propio archivo
  # para mantener el panel limpio.
  output$ui_demo_sel <- shiny::renderUI({
    if (!is.null(archivo_activo())) return(NULL)
    actual <- shiny::isolate(num_input(input$demo_sel, "sprint"))
    shiny::selectInput("demo_sel", "O prueba con una carrera de ejemplo",
                       choices = stats::setNames(names(ETIQUETAS_DEMO), ETIQUETAS_DEMO),
                       selected = actual)
  })

  # --- Datos ---------------------------------------------------------------
  datos <- shiny::reactive({
    archivo <- archivo_activo()
    if (is.null(archivo)) {
      elegida <- num_input(input$demo_sel, "sprint")
      ruta <- if (elegida %in% names(RUTA_DEMOS)) RUTA_DEMOS[[elegida]] else RUTA_DEMOS[[1]]
      nombre <- ruta
    } else {
      ruta <- archivo$datapath
      nombre <- archivo$name
    }
    tryCatch(cargar_vueltas_csv(ruta, nombre = nombre),
             error = function(e) e)
  })

  datos_validos <- shiny::reactive({
    d <- datos()
    mensaje <- if (inherits(d, "error")) conditionMessage(d) else NULL
    shiny::validate(shiny::need(is.null(mensaje), mensaje))
    d
  })

  combinaciones <- shiny::reactive(unique(datos_validos()[c("carrera_id", "coche")]))

  output$selector_coche <- shiny::renderUI({
    comb <- combinaciones()
    if (nrow(comb) <= 1) return(NULL)
    shiny::selectInput(
      "coche_sel", "Carrera / coche",
      choices = stats::setNames(
        sprintf("%s||%s", comb$carrera_id, comb$coche),
        sprintf("%s · coche %s", comb$carrera_id, comb$coche)
      )
    )
  })

  # Si el CSV trae varios coches/carreras, se analiza el seleccionado.
  datos_carrera <- shiny::reactive({
    d <- datos_validos()
    sel <- input$coche_sel
    if (is.null(sel) || length(sel) != 1 || is.na(sel)) return(d)
    partes <- strsplit(sel, "||", fixed = TRUE)[[1]]
    if (length(partes) != 2) return(d)
    filtrado <- d[d$carrera_id == partes[1] & d$coche == partes[2], , drop = FALSE]
    if (nrow(filtrado) == 0) d else filtrado
  })

  shiny::observeEvent(datos_carrera(), {
    shiny::updateNumericInput(session, "vueltas_totales",
                              value = max(datos_carrera()$vuelta))
  })

  # --- Presets de categoría ------------------------------------------------
  shiny::observeEvent(input$preset_categoria, {
    key <- input$preset_categoria
    if (is.null(key) || !nzchar(key) || !key %in% names(PRESETS_CATEGORIA)) return()
    pr <- PRESETS_CATEGORIA[[key]]
    shiny::updateNumericInput(session, "capacidad_l", value = pr$capacidad_l)
    shiny::updateNumericInput(session, "combustible_inicial_l", value = pr$capacidad_l)
    shiny::updateNumericInput(session, "consumo_manual", value = pr$consumo_manual)
    shiny::updateNumericInput(session, "peso_auto_piloto_kg", value = pr$peso_auto_piloto_kg)
    shiny::updateNumericInput(session, "perdida_parada_s", value = pr$perdida_parada_s)
    shiny::updateNumericInput(session, "perdida_parada_sc_s", value = pr$perdida_parada_sc_s)
    shiny::updateNumericInput(session, "tiempo_extra_parada_s", value = pr$tiempo_extra_parada_s)
    shiny::updateNumericInput(session, "sc_cada_n_vueltas", value = pr$sc_cada_n_vueltas)
    shiny::updateNumericInput(session, "sc_duracion_media_vueltas", value = pr$sc_duracion_media_vueltas)
    shiny::updateSliderInput(session, "delta_blando_medio_s", value = pr$delta_blando_medio_s)
    shiny::updateSliderInput(session, "delta_blando_duro_s", value = pr$delta_blando_duro_s)
    shiny::updateNumericInput(session, "cliff_blando_vueltas", value = pr$cliff_blando_vueltas)
    shiny::updateNumericInput(session, "cliff_medio_vueltas", value = pr$cliff_medio_vueltas)
    shiny::updateNumericInput(session, "cliff_duro_vueltas", value = pr$cliff_duro_vueltas)
    shiny::showNotification(sprintf("Preset aplicado: %s", pr$nombre),
                            type = "message", duration = 4)
  }, ignoreInit = TRUE)

  # --- Parámetros derivados ------------------------------------------------
  # Evita que restaurar_campos() o presets disparen la desactivación automática
  # de `usar_consumo_estimado`.
  ignorando_consumo_manual <- shiny::reactiveVal(FALSE)

  consumo <- shiny::reactive({
    estimado <- estimar_consumo_l_vuelta(datos_carrera())
    if (isTRUE(input$usar_consumo_estimado) && !is.na(estimado)) {
      estimado
    } else {
      num_input(input$consumo_manual, CFG$consumo_l_vuelta)
    }
  })

  shiny::observeEvent(input$consumo_manual, {
    if (isTRUE(ignorando_consumo_manual())) {
      ignorando_consumo_manual(FALSE)
      return()
    }
    if (!is.null(input$consumo_manual) && !is.na(input$consumo_manual)) {
      shiny::updateCheckboxInput(session, "usar_consumo_estimado", value = FALSE)
    }
  }, ignoreInit = TRUE)

  desvio_consumo <- shiny::reactive({
    estimado <- estimar_desvio_consumo_l_vuelta(datos_carrera())
    if (!is.na(estimado)) estimado else 0.05 * consumo()
  })

  tiempo_base <- shiny::reactive({
    t <- preparar_datos_neumaticos(datos_carrera())$tiempo_vuelta_s
    if (length(t) == 0) NA_real_ else stats::median(t)
  })

  ajuste <- shiny::reactive({
    peso <- num_input(input$peso_auto_piloto_kg, CFG$peso_auto_piloto_kg)
    dens <- num_input(input$densidad_gasolina_kg_l, CFG$densidad_gasolina_kg_l)
    expp <- num_input(input$exponente_peso, CFG$exponente_peso)
    ajustar_degradacion(datos_carrera(),
                        peso_auto_piloto_kg = peso,
                        densidad_gasolina_kg_l = dens,
                        exponente_peso = expp)
  })

  reserva <- shiny::reactive(num_input(input$reserva_l, CFG$reserva_l))
  extra_parada <- shiny::reactive(num_input(input$tiempo_extra_parada_s,
                                           CFG$tiempo_extra_parada_s))
  vueltas_totales_r <- shiny::reactive({
    max(1L, as.integer(num_input(input$vueltas_totales, max(datos_carrera()$vuelta))))
  })
  capacidad_r <- shiny::reactive(max(1, num_input(input$capacidad_l, CFG$capacidad_l)))
  combustible_inicial_r <- shiny::reactive({
    cap <- capacidad_r()
    v <- num_input(input$combustible_inicial_l, cap)
    min(cap, max(1, v))
  })
  compuestos_disponibles <- shiny::reactive({
    v <- input$compuestos_disponibles
    if (is.null(v) || length(v) == 0) "medio" else v
  })

  # Modelo peso+neumáticos; si faltan datos, queda inactivo (tiempo_optimo NA)
  # y la simulación usa el tiempo base constante.
  modelo_peso <- shiny::reactive({
    peso <- input$peso_auto_piloto_kg
    t_opt <- input$tiempo_optimo_s
    if (is.null(t_opt) || is.na(t_opt)) {
      verdes <- preparar_datos_neumaticos(datos_carrera())
      t_opt <- if (nrow(verdes) > 0) {
        unname(stats::quantile(verdes$tiempo_vuelta_s, 0.05, na.rm = TRUE))
      } else {
        NA_real_
      }
    }
    deg <- input$degradacion_s_vuelta
    if (is.null(deg) || is.na(deg)) {
      aj <- ajuste()
      deg <- if (!is.null(aj) && !is.na(aj$coef_degradacion_s_vuelta)) {
        max(0, aj$coef_degradacion_s_vuelta)
      } else {
        0
      }
    }
    if (is.null(peso) || is.na(peso) || peso <= 0 ||
        is.null(t_opt) || is.na(t_opt) || t_opt <= 0) {
      return(list(peso_auto_piloto_kg = NA_real_,
                  densidad_gasolina_kg_l = CFG$densidad_gasolina_kg_l,
                  exponente_peso = CFG$exponente_peso,
                  tiempo_optimo_s = NA_real_, degradacion_s_vuelta = 0))
    }
    list(
      peso_auto_piloto_kg = peso,
      densidad_gasolina_kg_l = num_input(input$densidad_gasolina_kg_l,
                                         CFG$densidad_gasolina_kg_l),
      exponente_peso = num_input(input$exponente_peso, CFG$exponente_peso),
      tiempo_optimo_s = t_opt,
      degradacion_s_vuelta = deg
    )
  })

  params_compuestos <- shiny::reactive({
    list(
      delta_blando_medio_s = num_input(input$delta_blando_medio_s, CFG$delta_blando_medio_s),
      delta_blando_duro_s = num_input(input$delta_blando_duro_s, CFG$delta_blando_duro_s),
      factor_degradacion_blando = num_input(input$factor_degradacion_blando, CFG$factor_degradacion_blando),
      factor_degradacion_duro = num_input(input$factor_degradacion_duro, CFG$factor_degradacion_duro),
      cliff_blando_vueltas = num_input(input$cliff_blando_vueltas, CFG$cliff_blando_vueltas),
      cliff_medio_vueltas = num_input(input$cliff_medio_vueltas, CFG$cliff_medio_vueltas),
      cliff_duro_vueltas = num_input(input$cliff_duro_vueltas, CFG$cliff_duro_vueltas)
    )
  })

  # Lista única de parámetros que consumen los módulos. Es la fuente de la
  # clave de caché de la simulación (no se enumeran inputs a mano).
  parametros <- shiny::reactive({
    d <- datos_carrera()
    list(
      datos = d,
      huella_datos = sprintf("%d:%.3f", nrow(d), sum(d$tiempo_vuelta_s)),
      vueltas_totales = vueltas_totales_r(),
      capacidad_l = capacidad_r(),
      combustible_inicial_l = combustible_inicial_r(),
      consumo = consumo(),
      desvio_consumo = desvio_consumo(),
      tiempo_base = tiempo_base(),
      reserva_l = reserva(),
      extra_parada_s = extra_parada(),
      perdida_parada_s = num_input(input$perdida_parada_s, CFG$perdida_parada_s),
      modelo = modelo_peso(),
      compuestos = params_compuestos(),
      compuestos_disponibles = compuestos_disponibles(),
      sc = list(
        tasa = 1 / max(1, num_input(input$sc_cada_n_vueltas, CFG$sc_cada_n_vueltas)),
        duracion_media = num_input(input$sc_duracion_media_vueltas,
                                   CFG$sc_duracion_media_vueltas),
        penalizacion = num_input(input$sc_penalizacion_s_por_vuelta,
                                 CFG$sc_penalizacion_s_por_vuelta),
        factor_consumo = min(1, max(0.01,
                                    num_input(input$sc_consumo_pct, 100 * CFG$sc_factor_consumo) / 100)),
        perdida_parada_s = num_input(input$perdida_parada_sc_s, CFG$perdida_parada_sc_s)
      ),
      n_sim = as.integer(num_input(input$n_sim_mc, CFG$n_sim))
    )
  })

  # --- Textos del sidebar --------------------------------------------------
  output$texto_fuente <- shiny::renderUI({
    archivo <- archivo_activo()
    if (!is.null(archivo)) {
      d <- datos()
      if (inherits(d, "error")) {
        return(shiny::tags$p(class = "small text-danger mb-1",
                             fontawesome::fa("circle-exclamation"),
                             sprintf(" Error en %s: %s", archivo$name, conditionMessage(d))))
      }
      return(shiny::tags$p(class = "small text-success mb-1",
                           fontawesome::fa("file-csv"),
                           sprintf(" %s (%d vueltas)", archivo$name, nrow(d))))
    }
    elegida <- num_input(input$demo_sel, "sprint")
    etiqueta <- if (elegida %in% names(ETIQUETAS_DEMO)) ETIQUETAS_DEMO[[elegida]] else elegida
    shiny::tags$p(class = "small text-muted mb-1",
                  fontawesome::fa("database"),
                  sprintf(" Demo sintética: %s", etiqueta))
  })

  output$descargar_plantilla <- shiny::downloadHandler(
    filename = function() "laps_template.csv",
    content = function(ruta_salida) {
      ok <- file.copy(file.path(raiz, "data", "templates", "laps_template.csv"),
                      ruta_salida, overwrite = TRUE)
      if (!isTRUE(ok)) stop("No se pudo copiar la plantilla.")
    }
  )

  output$texto_consumo_efectivo <- shiny::renderUI({
    estimado <- estimar_consumo_l_vuelta(datos_carrera())
    if (isTRUE(input$usar_consumo_estimado) && !is.na(estimado)) {
      shiny::tags$p(class = "small text-success mb-1",
                    sprintf("Gasto en uso: %.2f l/vuelta (calculado con tus datos). Si editas el campo manual, pasa a modo manual.",
                            estimado))
    } else {
      shiny::tags$p(class = "small text-warning mb-1",
                    sprintf("Gasto en uso: %.2f l/vuelta (valor manual).", consumo()))
    }
  })

  output$texto_masas <- shiny::renderUI({
    mp <- modelo_peso()
    if (is.na(mp$tiempo_optimo_s)) {
      return(shiny::tags$p(class = "small text-warning",
                           "Indica el peso y la mejor vuelta para calcular el efecto del peso."))
    }
    masa_ref <- mp$peso_auto_piloto_kg + CFG$combustible_referencia_l * mp$densidad_gasolina_kg_l
    masa_lleno <- mp$peso_auto_piloto_kg + capacidad_r() * mp$densidad_gasolina_kg_l
    delta <- mp$tiempo_optimo_s * ((masa_lleno / masa_ref)^mp$exponente_peso - 1)
    shiny::tags$p(class = "small text-muted",
                  sprintf("Peso vacío: %g kg · con tanque lleno: %g kg · llevarlo lleno cuesta ≈ %.2f s/vuelta.",
                          masa_ref, masa_lleno, delta))
  })

  output$texto_sc_derivado <- shiny::renderUI({
    tasa <- parametros()$sc$tasa
    vueltas <- vueltas_totales_r()
    shiny::tags$p(class = "small text-muted",
                  sprintf("En %g vueltas: se esperan %.1f Safety Cars · %.0f%% de probabilidad de que salga al menos uno.",
                          vueltas, vueltas * tasa, 100 * prob_al_menos_un_sc(tasa, vueltas)))
  })

  # --- Módulos -------------------------------------------------------------
  aplicar <- shiny::reactiveVal(NULL)
  plan <- mod_plan_server(
    "plan",
    parametros = parametros,
    vueltas_totales = vueltas_totales_r,
    capacidad_l = capacidad_r,
    compuestos_disponibles = compuestos_disponibles,
    aplicar = aplicar
  )

  output$resumen_plan <- shiny::renderUI({
    ui_resumen_plan(plan(), reserva())
  })

  mod_estrategia_server("estrategia", parametros = parametros, plan = plan,
                        aplicar = aplicar)
  parametros_duelo <- mod_carrera_server("carrera", parametros = parametros,
                                         plan = plan, datos_todos = datos_validos)
  aplicar_ajustes_neumaticos <- function(vals) {
    if ("degradacion_s_vuelta" %in% names(vals)) {
      shiny::updateNumericInput(session, "degradacion_s_vuelta", value = vals$degradacion_s_vuelta)
    }
    if ("tiempo_optimo_s" %in% names(vals)) {
      shiny::updateNumericInput(session, "tiempo_optimo_s", value = vals$tiempo_optimo_s)
    }
    if (!is.null(vals$delta_blando_medio_s) && !is.na(vals$delta_blando_medio_s)) {
      shiny::updateSliderInput(session, "delta_blando_medio_s", value = vals$delta_blando_medio_s)
    }
    if (!is.null(vals$delta_blando_duro_s) && !is.na(vals$delta_blando_duro_s)) {
      shiny::updateSliderInput(session, "delta_blando_duro_s", value = vals$delta_blando_duro_s)
    }
    if (!is.null(vals$cliff_blando_vueltas) && !is.na(vals$cliff_blando_vueltas)) {
      shiny::updateNumericInput(session, "cliff_blando_vueltas", value = vals$cliff_blando_vueltas)
    }
    if (!is.null(vals$cliff_medio_vueltas) && !is.na(vals$cliff_medio_vueltas)) {
      shiny::updateNumericInput(session, "cliff_medio_vueltas", value = vals$cliff_medio_vueltas)
    }
    if (!is.null(vals$cliff_duro_vueltas) && !is.na(vals$cliff_duro_vueltas)) {
      shiny::updateNumericInput(session, "cliff_duro_vueltas", value = vals$cliff_duro_vueltas)
    }
  }

  mod_neumaticos_server("neumaticos", parametros = parametros, ajuste = ajuste,
                        aplicar_ajustes = aplicar_ajustes_neumaticos)
  mod_comparador_server("comparador", datos = datos_validos)
  mod_informe_server("informe", parametros = parametros, plan = plan,
                     raiz = raiz, duelo = parametros_duelo)

  # --- Guardar / cargar sesión ---------------------------------------------
  output$guardar_sesion <- shiny::downloadHandler(
    filename = function() sprintf("sesion-%s.rds", format(Sys.time(), "%Y%m%d-%H%M")),
    content = function(ruta_salida) {
      saveRDS(sesion_actual(input, plan()), ruta_salida)
    }
  )

  shiny::observeEvent(input$archivo_sesion, {
    archivo <- input$archivo_sesion
    shiny::req(archivo)
    sesion <- tryCatch(leer_sesion(archivo$datapath), error = function(e) e)
    if (inherits(sesion, "error")) {
      shiny::showNotification(conditionMessage(sesion), type = "error", duration = 10)
      return()
    }
    if (!is.null(sesion$campos$consumo_manual)) {
      ignorando_consumo_manual(TRUE)
    }
    restaurar_campos(session, sesion)
    if (!is.null(sesion$plan)) aplicar(sesion$plan)
    shiny::showNotification("Sesión restaurada: revisa los parámetros del panel.",
                            type = "message", duration = 8)
  })
}
